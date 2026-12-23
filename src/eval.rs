// Used in some TODO that eventually should handle Err properly.
#![allow(clippy::manual_flatten)]

use std::cell::RefCell;
use std::collections::hash_map::Entry;
use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::time::Instant;

use normalize_path::NormalizePath as _;
use rand::Rng;
use rustc_hash::{FxHashMap, FxHashSet};

use crate::checks::{check_loops, check_toplevel_items, check_toplevel_items_in_env};
use crate::diagnostics::{format_exception_with_stack, Diagnostic, Severity};
use crate::env::{EnclosingSymbol, Env, StackFrame};
use crate::garden_type::{is_subtype, Type, TypeDefKind, TypeVarEnv, UnwrapOrErrTy};
use crate::json_session::{print_as_json, Response, ResponseKind};
use crate::namespaces::NamespaceInfo;
use crate::parser::ast::{
    AssignUpdateKind, AstId, BinaryOperatorKind, BinaryOperatorSymbol, Block, BuiltInMethodKind,
    EnumInfo, Expression, ExpressionWithComma, Expression_, FunInfo, IdGenerator, ImportInfo,
    InternedSymbolId, LetDestination, MethodInfo, MethodKind, ParenthesizedArguments,
    ParenthesizedParameters, Pattern, Symbol, SymbolName, SymbolWithHint, SyntaxId, TestInfo,
    ToplevelItem, TypeHint, TypeName, TypeSymbol, Visibility,
};
use crate::parser::diagnostics::MessagePart::*;
use crate::parser::diagnostics::{ErrorMessage, MessagePart};
use crate::parser::position::Position;
use crate::parser::vfs::{Vfs, VfsPathBuf};
use crate::parser::{lex, parse_toplevel_items, placeholder_symbol, set_observed_expr_value_used};
use crate::pos_to_id::{find_expr_of_id, find_item_at};
use crate::type_defs::TypeDef;
use crate::values::{type_representation, BlockBindings, BuiltInFunctionKind, Value, Value_};
use crate::{msgcode, msgtext};

/// The bindings in the current scope. This is a vec of block
/// bindings, because exiting a block will remove some bindings.
#[derive(Debug, Clone)]
pub(crate) struct Bindings {
    pub(crate) block_bindings: Vec<BlockBindings>,
}

impl Bindings {
    pub(crate) fn push_block(&mut self) {
        self.block_bindings.push(BlockBindings::default());
    }

    pub(crate) fn pop_block(&mut self) {
        self.block_bindings.pop();
        assert!(!self.block_bindings.is_empty());
    }

    fn new_with(outer_scope: FxHashMap<InternedSymbolId, Value>) -> Self {
        Self {
            block_bindings: vec![BlockBindings {
                values: outer_scope,
            }],
        }
    }

    fn get(&self, interned_id: InternedSymbolId) -> Option<Value> {
        // TODO: this allows shadowing. Is that desirable -- does it
        // make REPL workflows less convenient when it's harder to inspect?
        //
        // (Probably not, as long as users can inspect everything.)
        for block_bindings in self.block_bindings.iter().rev() {
            if let Some(value) = block_bindings.values.get(&interned_id) {
                return Some(value.clone());
            }
        }
        None
    }

    pub(crate) fn has(&self, interned_id: InternedSymbolId) -> bool {
        self.get(interned_id).is_some()
    }

    /// Remove `sym` from bindings. If this variable is shadowed,
    /// remove the innermost binding.
    pub(crate) fn remove(&mut self, interned_id: InternedSymbolId) {
        for block_bindings in self.block_bindings.iter_mut().rev() {
            if block_bindings.values.contains_key(&interned_id) {
                block_bindings.values.remove(&interned_id);
            }
        }
    }

    fn add_new(&mut self, sym: &Symbol, value: Value) {
        if sym.name.is_underscore() {
            return;
        }

        let block_bindings = self
            .block_bindings
            .last_mut()
            .expect("Vec of bindings should always be non-empty");
        block_bindings.values.insert(sym.interned_id, value);
    }

    fn set_existing(&mut self, sym: &Symbol, value: Value) {
        for block_bindings in self.block_bindings.iter_mut().rev() {
            if let Entry::Occupied(mut e) = block_bindings.values.entry(sym.interned_id) {
                e.insert(value);
                return;
            }
        }
        unreachable!()
    }

    pub(crate) fn all(&self) -> Vec<(InternedSymbolId, Value)> {
        let mut res = vec![];
        for block_bindings in self.block_bindings.iter().rev() {
            for (k, v) in block_bindings.values.iter() {
                res.push((*k, v.clone()));
            }
        }

        res
    }
}

impl Default for Bindings {
    fn default() -> Self {
        Self {
            block_bindings: vec![BlockBindings::default()],
        }
    }
}

/// For expressions that have multiple steps of evaluation, track what
/// step we've done so far.
///
/// Applies to `for ... in`, `while`, `match` and `if`. See
/// `ExpressionState::PartiallyEvaluated` for further discussion.
#[allow(clippy::enum_variant_names)]
#[derive(Debug, Clone, Copy)]
pub(crate) enum BlockState {
    WillRunBlock,
    DoneRunBlock { values_on_entry: usize },
    // TODO: Clean up function calls and assertions, and we will
    // always be entering blocks for this expression state.
    //
    // Alternatively, keep using this, so we can support short-circuit
    // evaluation of && and ||.
    NotBlock,
}

#[derive(Debug, Clone, Copy)]
pub(crate) enum ExpressionState {
    /// This expression has not been evaluated at all.
    NotEvaluated,
    /// We have evaluated some of the subexpressions, but not
    /// all. This occurs in conditionally evaluated expressions and
    /// expressions where there's a specific order.
    ///
    /// Examples:
    ///
    /// * In `while foo() { bar() }` we have evaluated `foo()` but
    ///   not yet `bar()`.
    /// * In `foo(bar)` we've evaluated `foo` but not yet `bar` nor
    ///   called the receiver function.
    /// * In `assert(foo() == bar())` we've evaluated `foo()` and
    ///   `bar()` but not yet compared them.
    PartiallyEvaluated(BlockState),
    /// This expression has had its children evaluated, but hasn't
    /// been evaluated itself. For example, in `foo(bar())` we have
    /// evaluated `bar()` but not yet called `foo()` with the result.
    ///
    /// Note that all expressions *must* enter the
    /// EvaluatedSubexpressions state. We use it for eval-up-to to
    /// track when the evaluation finishes.
    EvaluatedSubexpressions,
}

impl ExpressionState {
    pub(crate) fn done_subexpressions(&self) -> bool {
        matches!(self, ExpressionState::EvaluatedSubexpressions)
    }
}

/// Find the candidate in `available` closest to `name`, using
/// Damerau-Levenshtein distance. This catches common typos such as
/// transpositions (`trmi` vs `trim`) that bigram-based metrics like
/// Sørensen-Dice score poorly.
///
/// The maximum allowed distance scales with the length of `name`, so
/// short unrelated names (e.g. `zzz`) don't produce spurious
/// suggestions. Ties are broken by choosing the alphabetically first
/// candidate, so the result doesn't depend on hash map iteration
/// order.
pub(crate) fn most_similar(available: &[&SymbolName], name: &SymbolName) -> Option<SymbolName> {
    let max_distance = std::cmp::max(1, name.text.len() / 3);

    let mut candidates: Vec<&SymbolName> = available.to_vec();
    candidates.sort_by(|a, b| a.text.cmp(&b.text));

    candidates
        .into_iter()
        .map(|candidate| {
            (
                candidate,
                strsim::damerau_levenshtein(&candidate.text, &name.text),
            )
        })
        .filter(|(_, distance)| *distance <= max_distance)
        .min_by_key(|(_, distance)| *distance)
        .map(|(candidate, _)| candidate.clone())
}

fn most_similar_var(name: &SymbolName, env: &Env) -> Option<SymbolName> {
    let ns = env.current_namespace();
    let ns = ns.borrow();
    let file_level_names: Vec<_> = ns.values.keys().collect();

    let local_names: Vec<SymbolName> = env
        .current_frame()
        .bindings
        .all()
        .into_iter()
        .filter_map(|(interned_id, _)| env.id_gen.intern_id_to_name.get(&interned_id).cloned())
        .collect();

    let available: Vec<&SymbolName> = file_level_names
        .into_iter()
        .chain(local_names.iter())
        .collect();

    most_similar(&available, name)
}

fn get_var(sym: &Symbol, env: &Env) -> Option<Value> {
    if let Some(value) = env.current_frame().bindings.get(sym.interned_id) {
        return Some(value);
    }

    let ns = env.current_namespace();
    if let Some(value) = ns.borrow().values.get(&sym.name) {
        return Some(value.clone());
    }

    None
}

#[derive(Debug)]
pub(crate) enum StdoutJsonFormat {
    ReplSession,
    Playground,
}

/// How output from `print()`, `println()`, `eprint()` and `eprintln()`
/// is handled.
#[derive(Debug)]
pub(crate) enum StdoutStderrMode {
    /// Write the string to stdout (or stderr for `eprint`/`eprintln`)
    /// unmodified.
    WriteDirectly,
    /// Write the string to stdout in a JSON format, so we can can
    /// consume stdout in a REPL session or the playground backend
    /// without getting confused. `eprint`/`eprintln` output is sent
    /// to stdout in this mode as a `printed_stderr` JSON response,
    /// so the playground can display it alongside stdout.
    WriteJson(StdoutJsonFormat),
    /// Append output to the given buffers instead of writing it
    /// anywhere. Used by the nREPL server to capture output and send
    /// it back to the connected client. `print`/`println` go to
    /// `stdout_buf`; `eprint`/`eprintln` go to `stderr_buf`.
    WriteToNReplBuffers {
        stdout_buf: Arc<std::sync::Mutex<String>>,
        stderr_buf: Arc<std::sync::Mutex<String>>,
    },
    /// Don't write anything when `print`/`println`/`eprint`/`eprintln`
    /// are called, treat them as a no-op. This is used when running
    /// tests in a sandbox.
    DoNotWrite,
}

#[derive(Debug)]
pub(crate) struct Session {
    pub(crate) interrupted: Arc<AtomicBool>,
    /// Whether `print()` should write to stdout directly, or if we
    /// should write a JSON message to stdout summarising the print.
    pub(crate) stdout_stderr_mode: StdoutStderrMode,
    pub(crate) start_time: Instant,
    pub(crate) trace_exprs: bool,
    /// Whether JSON should be pretty-printed. This applies to any
    /// time the interpreter writes out JSON, both in REPL session
    /// output as well as stdout JSON output used in the playground.
    pub(crate) pretty_print_json: bool,
}

#[derive(Debug, Clone)]
pub(crate) struct ExceptionInfo {
    pub(crate) position: Position,
    pub(crate) message: ErrorMessage,
}

#[derive(Debug, Clone)]
pub(crate) enum EvalError {
    /// User pressed ctrl-c.
    Interrupted,
    /// Normal userland error, e.g. `throw()` was called. This cannot
    /// be handled in normal code (unlike Result), but may be resumed
    /// within the IDE (i.e the stack is not unwound).
    Exception(ExceptionInfo),
    /// `assert()` failed.
    AssertionFailed(Position, ErrorMessage),
    /// Ran out of ticks (i.e. program did not terminate in time).
    ReachedTickLimit(Position),
    /// Runtime stack exceeded the limit (typically infinite
    /// recursion).
    ReachedStackLimit(Position),
    /// Tried to execute a function that isn't permitted in the
    /// sandbox.
    ForbiddenInSandbox(Position),
}

#[derive(Debug)]
pub(crate) struct ToplevelEvalSummary {
    pub(crate) values: Vec<Value>,
    pub(crate) new_syms: Vec<SymbolName>,
    pub(crate) diagnostics: Vec<Diagnostic>,
    /// Which tests were run, and how each one went.
    pub(crate) tests: Vec<TestOutcome>,
}

/// The result of running a single test.
#[derive(Debug)]
pub(crate) struct TestOutcome {
    pub(crate) test_sym: Symbol,
    /// The error, if the test failed.
    pub(crate) err: Option<EvalError>,
    /// The position of the failure within the test body, if the
    /// failure occurred in a function called from the test.
    pub(crate) test_body_err_pos: Option<Position>,
    /// The stack trace at the point of failure, formatted for
    /// display.
    pub(crate) trace: Option<String>,
}

/// Load, but do not evaluate, `items`.
///
/// Function definitions and method definitions are inserted into the
/// environment, but tests are not executed and toplevel expressions
/// are skipped.
pub(crate) fn load_toplevel_items(
    items: &[ToplevelItem],
    env: &mut Env,
    namespace: Rc<RefCell<NamespaceInfo>>,
) -> (Vec<Diagnostic>, Vec<SymbolName>) {
    let mut paths_seen = FxHashSet::default();
    load_toplevel_items_(items, env, &mut paths_seen, namespace, false)
}

pub(crate) fn load_toplevel_items_with_stubs(
    items: &[ToplevelItem],
    env: &mut Env,
    namespace: Rc<RefCell<NamespaceInfo>>,
) -> (Vec<Diagnostic>, Vec<SymbolName>) {
    let mut paths_seen = FxHashSet::default();
    load_toplevel_items_(items, env, &mut paths_seen, namespace, true)
}

fn load_toplevel_items_(
    items: &[ToplevelItem],
    env: &mut Env,
    paths_seen: &mut FxHashSet<PathBuf>,
    namespace: Rc<RefCell<NamespaceInfo>>,
    vivify_types: bool,
) -> (Vec<Diagnostic>, Vec<SymbolName>) {
    let mut diagnostics: Vec<Diagnostic> = vec![];
    let mut new_syms: Vec<SymbolName> = vec![];

    let mut enum_infos: Vec<&EnumInfo> = vec![];

    // Load types first, so we known which types are defined when we
    // start loading methods.
    let mut items = items.to_vec();
    items.sort_by_key(|item| match item {
        ToplevelItem::Enum(_) | ToplevelItem::Struct(_) => 0,
        _ => 1,
    });

    for item in &items {
        match &item {
            ToplevelItem::Fun(name_symbol, fun_info, visibility) => {
                if is_built_in_stub(fun_info) {
                    update_built_in_fun_info(
                        fun_info,
                        env,
                        Rc::clone(&namespace),
                        &mut diagnostics,
                    );
                } else {
                    let runtime_type =
                        Type::from_fun_info(fun_info, &env.types, &env.stack.type_bindings())
                            .unwrap_or_err_ty();
                    namespace.borrow_mut().values.insert(
                        name_symbol.name.clone(),
                        Value::new(Value_::Fun {
                            name_sym: Box::new(name_symbol.clone()),
                            fun_info: Rc::new(fun_info.clone()),
                            runtime_type,
                        }),
                    );
                }

                match visibility {
                    Visibility::Public(_) => {
                        namespace
                            .borrow_mut()
                            .exported_syms
                            .insert(name_symbol.name.clone());
                    }
                    Visibility::CurrentFile => {
                        namespace
                            .borrow_mut()
                            .exported_syms
                            .remove(&name_symbol.name);
                    }
                }

                new_syms.push(name_symbol.name.clone());
            }
            ToplevelItem::Method(meth_info, _) => {
                if let MethodKind::UserDefinedMethod(fun_info) = &meth_info.kind {
                    if is_built_in_stub(fun_info) {
                        update_built_in_meth_info(meth_info, fun_info, env, &mut diagnostics);
                    } else {
                        env.add_method(meth_info, vivify_types);
                    }
                }

                new_syms.push(SymbolName {
                    text: meth_info.full_name().into(),
                });
            }
            ToplevelItem::Test(test) => {
                env.tests.insert(test.name_sym.name.clone(), test.clone());
            }
            ToplevelItem::Enum(enum_info) => {
                // Add the enum definition to the type environment.
                env.add_type(
                    enum_info.name_sym.name.clone(),
                    TypeDef::Enum(enum_info.clone()),
                    Rc::clone(&namespace),
                );

                enum_infos.push(enum_info);

                let name_as_sym = SymbolName {
                    text: Rc::clone(&enum_info.name_sym.name.text),
                };
                new_syms.push(name_as_sym);
            }
            ToplevelItem::Struct(struct_info) => {
                // For built-in types like `Fun` that have a prelude
                // stub but require special type-checker handling,
                // preserve the BuiltIn variant and attach the
                // prelude's struct info (for doc comments etc).
                let new_def = match env.types.get(&struct_info.name_sym.name) {
                    Some(td) => match &td.def {
                        TypeDef::BuiltIn(kind, _) => {
                            TypeDef::BuiltIn(*kind, Some(struct_info.clone()))
                        }
                        _ => TypeDef::Struct(struct_info.clone()),
                    },
                    None => TypeDef::Struct(struct_info.clone()),
                };

                env.add_type(
                    struct_info.name_sym.name.clone(),
                    new_def,
                    Rc::clone(&namespace),
                );

                let name_as_sym = SymbolName {
                    text: Rc::clone(&struct_info.name_sym.name.text),
                };
                new_syms.push(name_as_sym);
            }
            ToplevelItem::Expr(_) => {}
            ToplevelItem::Block(_) => {}
            ToplevelItem::Import(import_info) => {
                let position = item.position();
                let Some(enclosing_dir) = position.path.parent() else {
                    diagnostics.push(Diagnostic {
                        message: ErrorMessage(vec![Text(format!(
                            "Could not find parent directory of `{}`.",
                            import_info.path.display()
                        ))]),
                        position,
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                    });

                    continue;
                };

                let abs_path = if import_info.path.display().to_string().starts_with("__") {
                    import_info.path.to_owned()
                } else {
                    let norm_path = enclosing_dir.join(&import_info.path).normalize();

                    if norm_path.is_absolute() {
                        norm_path
                    } else {
                        env.working_directory.join(norm_path)
                    }
                };

                if paths_seen.contains(&abs_path) {
                    // Already loaded this file, so we have a cyclic
                    // import. We don't need to load the namespace
                    // again, but we do need to add the values to the
                    // current namespace.
                    let imported_ns = env.get_namespace(&abs_path).unwrap();
                    insert_imported_namespace(
                        &import_info.namespace_sym,
                        Rc::clone(&namespace),
                        imported_ns,
                    );

                    continue;
                }
                paths_seen.insert(abs_path.clone());

                let src = match read_src(&abs_path, import_info) {
                    Ok(src) => src,
                    Err(diagnostic) => {
                        diagnostics.push(diagnostic);

                        // We couldn't read the file that we want to
                        // import. Insert a stub namespace so we can give more
                        // precise typechecker errors for usage of this
                        // namespace.
                        insert_placeholder_namespace(
                            abs_path.clone(),
                            &import_info.namespace_sym,
                            Rc::clone(&namespace),
                        );

                        continue;
                    }
                };

                let vfs_path = env.vfs.insert(Rc::new(abs_path.clone()), src.clone());

                let (imported_items, parse_errors) =
                    parse_toplevel_items(&vfs_path, &src, &mut env.id_gen);
                if !parse_errors.is_empty() {
                    for error in parse_errors {
                        diagnostics.push(Diagnostic {
                            message: ErrorMessage(vec![Text(error.message().as_string())]),
                            position: error.position().clone(),
                            notes: vec![],
                            fixes: vec![],
                            severity: Severity::Error,
                        });
                    }
                    continue;
                }

                // Load into its own namespace.
                let destination_ns = env.get_or_create_namespace(&abs_path);
                let (import_diagnostics, _) = load_toplevel_items_(
                    &imported_items,
                    env,
                    paths_seen,
                    Rc::clone(&destination_ns),
                    vivify_types,
                );

                let imported_sym = insert_imported_namespace(
                    &import_info.namespace_sym,
                    Rc::clone(&namespace),
                    destination_ns,
                );

                diagnostics.extend(import_diagnostics);
                new_syms.push(imported_sym);
            }
        }
    }

    // We've loaded all the toplevel items, so we can now create enum
    // constructor values knowing that all types have been loaded.
    for enum_info in enum_infos {
        // Add the values in the enum to the value environment.
        for (variant_idx, variant_sym) in enum_info.variants.iter().enumerate() {
            let enum_value = if let Some(variant_payload_hint) = &variant_sym.payload_hint {
                let runtime_type = enum_constructor_type(env, enum_info, variant_payload_hint);
                Value::new(Value_::EnumConstructor {
                    type_name: enum_info.name_sym.name.clone(),
                    variant_idx,
                    runtime_type,
                })
            } else {
                let runtime_type =
                    enum_value_runtime_type(env, &enum_info.name_sym.name, variant_idx, &Type::Any)
                        .unwrap_or(Type::no_value());

                Value::new(Value_::EnumVariant {
                    type_name: enum_info.name_sym.name.clone(),
                    runtime_type,
                    variant_idx,
                    payload: None,
                })
            };

            // TODO: warn if we're clobbering a name from a
            // different enum (i.e. not just redefining the
            // current enum).
            let mut ns = namespace.borrow_mut();
            ns.values
                .insert(variant_sym.name_sym.name.clone(), enum_value);
            match variant_sym.visibility {
                Visibility::Public(_) => {
                    ns.exported_syms.insert(variant_sym.name_sym.name.clone());
                }
                Visibility::CurrentFile => {
                    ns.exported_syms.remove(&variant_sym.name_sym.name);
                }
            }
        }
    }

    (diagnostics, new_syms)
}

fn insert_placeholder_namespace(
    abs_path: PathBuf,
    namespace_sym: &Symbol,
    current_ns: Rc<RefCell<NamespaceInfo>>,
) {
    let mut values = FxHashMap::default();
    values.insert(
        SymbolName {
            text: "__PLACEHOLDER_NAMESPACE".into(),
        },
        Value::unit(),
    );

    let ns_info = NamespaceInfo {
        abs_path: Rc::new(abs_path),
        values,
        exported_syms: FxHashSet::default(),
        types: FxHashMap::default(),
    };
    let v = Value::new(Value_::Namespace {
        ns_info: Rc::new(RefCell::new(ns_info)),
        imported_name_sym: namespace_sym.clone(),
    });

    current_ns
        .borrow_mut()
        .values
        .insert(namespace_sym.name.clone(), v);
}

/// Bind `imported_ns` to `namespace_sym` in `current_ns`, and return
/// the bound name.
fn insert_imported_namespace(
    namespace_sym: &Symbol,
    current_ns: Rc<RefCell<NamespaceInfo>>,
    imported_ns: Rc<RefCell<NamespaceInfo>>,
) -> SymbolName {
    let v = Value::new(Value_::Namespace {
        ns_info: imported_ns,
        imported_name_sym: namespace_sym.clone(),
    });
    current_ns
        .borrow_mut()
        .values
        .insert(namespace_sym.name.clone(), v);

    namespace_sym.name.clone()
}

pub(crate) const BUILT_IN_FILES: &[(&str, &str)] = &[
    ("__prelude.gdn", include_str!("__prelude.gdn")),
    ("__fs.gdn", include_str!("__fs.gdn")),
    ("__random.gdn", include_str!("__random.gdn")),
    ("__reflect.gdn", include_str!("__reflect.gdn")),
    ("__shell.gdn", include_str!("__shell.gdn")),
    ("__strings.gdn", include_str!("__strings.gdn")),
    ("__time.gdn", include_str!("__time.gdn")),
];

fn join_with_and(items: &[&str]) -> String {
    match items.len() {
        0 => String::new(),
        1 => items[0].to_owned(),
        2 => format!("{} and {}", items[0], items[1]),
        _ => {
            let last = items.last().unwrap();
            let rest = &items[..items.len() - 1];
            format!("{} and {}", rest.join(", "), last)
        }
    }
}

fn read_src(abs_path: &Path, import_info: &ImportInfo) -> Result<String, Diagnostic> {
    for (file_name, content) in BUILT_IN_FILES {
        if import_info.path == PathBuf::from(*file_name) {
            return Ok((*content).to_owned());
        }
    }

    // Check if the path starts with __ but isn't one of the allowed built-in files
    if let Some(file_name) = import_info.path.file_name() {
        if let Some(name_str) = file_name.to_str() {
            if name_str.starts_with("__") {
                let file_names: Vec<&str> = BUILT_IN_FILES.iter().map(|(name, _)| *name).collect();
                let available_built_ins = join_with_and(&file_names);
                return Err(Diagnostic {
                    message: ErrorMessage(vec![
                        msgtext!("Unknown built-in file "),
                        msgcode!("{}", import_info.path.display()),
                        msgtext!(
                            ". The available built-in files are {}.",
                            available_built_ins
                        ),
                    ]),
                    position: import_info.path_pos.clone(),
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                });
            }
        }
    }

    let src_bytes = match std::fs::read(abs_path) {
        Ok(src_bytes) => src_bytes,
        Err(e) => {
            return Err(Diagnostic {
                // TODO: pass the absolute path, and find
                // a nice way to ensure that Garden tests
                // still work on any machine.
                message: describe_read_error(&import_info.path, &e),
                position: import_info.path_pos.clone(),
                notes: vec![],
                fixes: vec![],
                severity: Severity::Error,
            });
        }
    };

    let Ok(src) = String::from_utf8(src_bytes) else {
        return Err(Diagnostic {
            message: ErrorMessage(vec![
                msgtext!("The file "),
                msgcode!("{}", import_info.path.display()),
                msgtext!(" is not valid UTF-8."),
            ]),
            position: import_info.path_pos.clone(),
            notes: vec![],
            fixes: vec![],
            severity: Severity::Error,
        });
    };

    Ok(src)
}

fn describe_read_error(path: &Path, e: &std::io::Error) -> ErrorMessage {
    let parts = match e.kind() {
        std::io::ErrorKind::NotFound => {
            vec![
                msgtext!("No such file "),
                msgcode!("{}", path.display()),
                msgtext!("."),
            ]
        }
        std::io::ErrorKind::PermissionDenied => {
            vec![
                msgtext!("Permission denied when reading "),
                msgcode!("{}", path.display()),
                msgtext!("."),
            ]
        }
        _ => {
            // TODO: specific error on the file being a directory.
            vec![
                msgtext!("Could not read file "),
                msgcode!("{}", path.display()),
                msgtext!(", got error {}", e.kind()),
            ]
        }
    };

    ErrorMessage(parts)
}

/// Evaluate all toplevel items: definitions, then tests, then
/// expressions.
pub(crate) fn eval_toplevel_exprs_and_tests(
    vfs_path: &VfsPathBuf,
    items: &[ToplevelItem],
    env: &mut Env,
    session: &Session,
) -> Result<ToplevelEvalSummary, EvalError> {
    let mut defs = vec![];
    let mut exprs: Vec<Expression> = vec![];
    for item in items {
        match &item {
            ToplevelItem::Expr(toplevel_expression) => {
                exprs.push(toplevel_expression.0.clone());
            }
            ToplevelItem::Block(block) => {
                for expr in &block.exprs {
                    exprs.push(expr.as_ref().clone());
                }
            }
            _ => {
                defs.push(item.clone());
            }
        }
    }

    let ns = env.current_namespace();
    let (mut diagnostics, new_syms) = load_toplevel_items(&defs, env, Rc::clone(&ns));
    diagnostics.extend(check_loops(items));
    for diagnostic in diagnostics.iter() {
        if matches!(diagnostic.severity, Severity::Error) {
            return Err(EvalError::Exception(ExceptionInfo {
                position: diagnostic.position.clone(),
                message: diagnostic.message.clone(),
            }));
        }
    }

    diagnostics.extend(check_toplevel_items_in_env(vfs_path, items, env, ns));

    let mut summary = eval_tests(items, env, session);
    summary.diagnostics.extend(diagnostics);
    summary.new_syms.extend(new_syms);

    if !exprs.is_empty() {
        let values = eval_toplevel_exprs(&exprs, env, session)?;
        summary.values = values;
    }

    Ok(summary)
}

pub(crate) fn eval_tests_until_error(
    items: &[ToplevelItem],
    env: &mut Env,
    session: &Session,
) -> Result<ToplevelEvalSummary, EvalError> {
    let mut test_defs = vec![];
    for item in items {
        if let ToplevelItem::Test(test) = item {
            test_defs.push(test);
        }
    }

    // Update all the test definitions in the environment before
    // evaluating anything.
    for test in &test_defs {
        env.tests
            .insert(test.name_sym.name.clone(), (*test).clone());
    }

    let mut tests = vec![];
    for test in test_defs {
        push_test_stackframe(test, env);

        eval(env, session)?;
        tests.push(TestOutcome {
            test_sym: test.name_sym.clone(),
            err: None,
            test_body_err_pos: None,
            trace: None,
        });

        env.stack.pop_to_toplevel();
    }

    Ok(ToplevelEvalSummary {
        values: vec![],
        new_syms: vec![],
        diagnostics: vec![],
        tests,
    })
}

/// Evaluate these tests.
pub(crate) fn eval_tests(
    items: &[ToplevelItem],
    env: &mut Env,
    session: &Session,
) -> ToplevelEvalSummary {
    let mut tests: Vec<TestOutcome> = vec![];

    let mut test_defs = vec![];
    for item in items {
        if let ToplevelItem::Test(test) = item {
            test_defs.push(test);
        }
    }

    // Update all the test definitions in the environment before
    // evaluating anything.
    for test in &test_defs {
        env.tests
            .insert(test.name_sym.name.clone(), (*test).clone());
    }

    for test in test_defs {
        push_test_stackframe(test, env);

        match eval(env, session) {
            Ok(_) => {
                tests.push(TestOutcome {
                    test_sym: test.name_sym.clone(),
                    err: None,
                    test_body_err_pos: None,
                    trace: None,
                });
            }
            Err(e) => {
                // If we errored when calling something from the test
                // (i.e. not an assertion in the test body), return
                // that position too so we can highlight it.
                let mut test_body_err_pos = None;
                if let Some(stack_frame) = env.stack.0.get(2) {
                    // The stack has the toplevel frame, then the
                    // frame that contains the test body, then the
                    // function called from the test.
                    //
                    // We want to find the caller position in the test
                    // body from the callee frame.
                    test_body_err_pos = stack_frame.caller_pos.clone();
                }

                // Format the stack trace now, before we unwind the
                // stack.
                let trace = match &e {
                    EvalError::Exception(ExceptionInfo { position, message })
                    | EvalError::AssertionFailed(position, message) => {
                        Some(format_exception_with_stack(
                            message,
                            position,
                            &env.stack.0,
                            &env.vfs,
                            &env.project_root,
                        ))
                    }
                    _ => None,
                };

                tests.push(TestOutcome {
                    test_sym: test.name_sym.clone(),
                    err: Some(e.clone()),
                    test_body_err_pos,
                    trace,
                });
                if matches!(e, EvalError::Interrupted) {
                    break;
                }
            }
        }

        env.stack.pop_to_toplevel();
    }

    ToplevelEvalSummary {
        values: vec![],
        new_syms: vec![],
        diagnostics: vec![],
        tests,
    }
}

/// If we have a function that was previously called, and `id`
/// corresponds to one of its parameters, return the position of that
/// parameter along with the last saved value.
pub(crate) fn eval_up_to_param(
    env: &Env,
    items: &[ToplevelItem],
    id: SyntaxId,
) -> Option<(Value, Position)> {
    for item in items {
        match &item {
            ToplevelItem::Fun(name_sym, fun_info, _) => {
                let prev_args = match env
                    .prev_call_args
                    .get(&(name_sym.name.clone(), name_sym.position.path.to_path_buf()))
                {
                    _ if fun_info.params.params.is_empty() => vec![],
                    Some(prev_args) => prev_args.clone(),
                    None => {
                        continue;
                    }
                };

                for (i, param) in fun_info.params.params.iter().enumerate() {
                    if param.symbol.id != id {
                        continue;
                    }

                    if let Some(value) = prev_args.get(i) {
                        return Some((value.clone(), param.symbol.position.clone()));
                    }
                }
            }
            ToplevelItem::Method(meth_info, _) => {
                let Some(prev_calls_on_type) = env
                    .prev_method_call_args
                    .get(&meth_info.receiver_hint.sym.name)
                else {
                    continue;
                };

                let Some(fun_info) = meth_info.fun_info() else {
                    continue;
                };

                let (prev_receiver, prev_args) = match prev_calls_on_type
                    .get(&meth_info.name_sym.name)
                {
                    Some((prev_receiver, prev_args)) => (prev_receiver.clone(), prev_args.clone()),
                    None => continue,
                };

                if meth_info.receiver_sym.id == id {
                    return Some((prev_receiver, meth_info.receiver_sym.position.clone()));
                }

                for (i, param) in fun_info.params.params.iter().enumerate() {
                    if param.symbol.id != id {
                        continue;
                    }

                    if let Some(value) = prev_args.get(i) {
                        return Some((value.clone(), param.symbol.position.clone()));
                    }
                }
            }
            _ => {}
        }
    }

    None
}

pub(crate) enum EvalUpToErr {
    EvalError(EvalError),
    NoExpressionFound,
    NoValueAvailable,
}

/// Try to evaluate items up to the syntax ID specified.
///
/// Returns None if we couldn't find anything to evaluate (not an error).
pub(crate) fn eval_up_to(
    vfs_path: &VfsPathBuf,
    env: &mut Env,
    session: &Session,
    items: &[ToplevelItem],
    offset: usize,
) -> Result<(Value, Position), EvalUpToErr> {
    let syn_ids = find_item_at(items, offset, offset);

    let mut expr_id: Option<SyntaxId> = None;
    let mut position = None;
    for syn_id in syn_ids.iter().rev() {
        // TODO: this is iterating items twice, which will be slower.
        if let Some(expr) = find_expr_of_id(items, syn_id.id()) {
            expr_id = Some(expr.id);
            position = Some(expr.position);
            break;
        }
    }

    let Some(expr_id) = expr_id else {
        // We didn't find an expression with this ID, try to
        // evaluate a parameter with the ID.
        if let Some(AstId::Sym(syn_id)) = syn_ids.last() {
            if let Some((value, pos)) = eval_up_to_param(env, items, *syn_id) {
                return Ok((value, pos));
            }
        }

        return Err(EvalUpToErr::NoExpressionFound);
    };

    let Some(position) = position else {
        return Err(EvalUpToErr::NoExpressionFound);
    };

    // Treat the expression we're stopping at as having its value used,
    // so stopping on a statement still produces a value to inspect.
    let mut items = items.to_vec();
    set_observed_expr_value_used(&mut items, expr_id);

    let Some(item) = items
        .iter()
        .find(|&item| item.position().contains_offset(offset))
    else {
        return Err(EvalUpToErr::NoExpressionFound);
    };

    // TODO: this evaluates to the innermost enclosing expr. For
    // destructuring tuples, we want to return the tuple element and
    // position.

    let mut res: Result<_, EvalError> = match &item {
        ToplevelItem::Fun(name_sym, fun_info, _) => {
            let ns = env.current_namespace();
            load_toplevel_items(std::slice::from_ref(item), env, ns);

            let args = match env
                .prev_call_args
                .get(&(name_sym.name.clone(), name_sym.position.path.to_path_buf()))
            {
                _ if fun_info.params.params.is_empty() => vec![],
                Some(prev_args) => prev_args.clone(),
                None => {
                    // We don't have any known values that we can use, give up.
                    return Err(EvalUpToErr::NoValueAvailable);
                }
            };

            env.eval_up_to_expr_id = Some(expr_id);
            let res = eval_toplevel_call(&name_sym.name, &args, env, session, vfs_path);
            env.eval_up_to_expr_id = None;

            res.map(|v| (v, position))
        }
        ToplevelItem::Method(method_info, _) => {
            let ns = env.current_namespace();
            load_toplevel_items(std::slice::from_ref(item), env, ns);

            let type_name = &method_info.receiver_hint.sym.name;

            let Some(prev_calls_for_type) = env.prev_method_call_args.get(type_name).cloned()
            else {
                return Err(EvalUpToErr::NoValueAvailable);
            };
            let Some((prev_recv, prev_args)) = prev_calls_for_type.get(&method_info.name_sym.name)
            else {
                return Err(EvalUpToErr::NoValueAvailable);
            };

            env.eval_up_to_expr_id = Some(expr_id);
            let res = eval_toplevel_method_call(
                prev_recv,
                &method_info.name_sym.name,
                prev_args,
                env,
                session,
                vfs_path,
            );
            env.eval_up_to_expr_id = None;

            res.map(|v| (v, position))
        }
        ToplevelItem::Test(test) => {
            env.eval_up_to_expr_id = Some(expr_id);

            push_test_stackframe(test, env);
            let res = eval(env, session);
            env.eval_up_to_expr_id = None;

            res.map(|v| (v, position))
        }
        ToplevelItem::Enum(_) | ToplevelItem::Struct(_) | ToplevelItem::Import(_) => {
            // nothing to do
            return Err(EvalUpToErr::NoExpressionFound);
        }
        ToplevelItem::Expr(_) | ToplevelItem::Block(_) => {
            env.eval_up_to_expr_id = Some(expr_id);

            let res =
                eval_toplevel_exprs_and_tests(vfs_path, std::slice::from_ref(item), env, session);
            env.eval_up_to_expr_id = None;

            match res {
                Ok(mut eval_summary) => {
                    let Some(value) = eval_summary.values.pop() else {
                        env.stack.pop_to_toplevel();
                        return Err(EvalUpToErr::NoExpressionFound);
                    };
                    Ok((value, position))
                }
                Err(e) => Err(e),
            }
        }
    };

    if let Ok((value, pos)) = &mut res {
        // If the user asked for a single position in a let or a let with
        // tuple destructuring, handle it here.
        if let Some((var_value, var_pos)) = let_var_pos(value, &items, &syn_ids) {
            *value = var_value;
            *pos = var_pos;
        }

        // For assignments and update assignments, return the newly
        // assigned value. E.g. for `foo += bar` we want the new value
        // for `foo`, not `Unit` (which is the value of the assignment
        // expression).
        if let Some((var_value, var_pos)) = assign_var_pos(env, &items, &syn_ids) {
            *value = var_value;
            *pos = var_pos;
        }
    }

    env.stack.pop_to_toplevel();

    res.map_err(EvalUpToErr::EvalError)
}

/// If the AstId corresponded to a let variable or a destructuring let
/// variable, return the inner value and position.
///
/// ```garden
/// let (x, y) = (1, 2)
/// //      ^
/// ```
///
/// In this example, we want the position to be the position of `y`,
/// and the value to be `2`, not `(1, 2)`.
fn let_var_pos(
    value: &Value,
    items: &[ToplevelItem],
    ast_ids: &[AstId],
) -> Option<(Value, Position)> {
    let innermost_id = ast_ids.last()?;

    for syn_id in ast_ids.iter().rev() {
        let Some(expr) = find_expr_of_id(items, syn_id.id()) else {
            continue;
        };

        let dest = match &expr.expr_ {
            Expression_::ForIn(dest, _, _) => dest,
            Expression_::Let(dest, _, _) => dest,
            _ => continue,
        };

        match dest {
            LetDestination::Symbol(symbol) => {
                if &AstId::Sym(symbol.id) != innermost_id {
                    return None;
                }

                return Some((value.clone(), symbol.position.clone()));
            }
            LetDestination::Destructure(symbols) => {
                let mut matching_sym_i: Option<usize> = None;
                for (i, symbol) in symbols.iter().enumerate() {
                    if &AstId::Sym(symbol.id) == innermost_id {
                        matching_sym_i = Some(i);
                        break;
                    }
                }
                let matching_sym_i = matching_sym_i?;

                match value.as_ref() {
                    Value_::Tuple { items, .. } => {
                        let tuple_item = items.get(matching_sym_i)?;
                        return Some((
                            tuple_item.clone(),
                            symbols[matching_sym_i].position.clone(),
                        ));
                    }
                    _ => return None,
                }
            }
        };
    }

    None
}

/// If the AstId corresponded to a variable assignment, return the
/// inner value and position.
///
/// ```garden
/// foo_bar += baz
/// //  ^
/// ```
///
/// In this example, we want the value returned to be the value of
/// `foo_bar` after the assignment.
fn assign_var_pos(
    env: &Env,
    items: &[ToplevelItem],
    ast_ids: &[AstId],
) -> Option<(Value, Position)> {
    for syn_id in ast_ids.iter().rev() {
        let Some(expr) = find_expr_of_id(items, syn_id.id()) else {
            continue;
        };

        match &expr.expr_ {
            Expression_::Assign(symbol, _) | Expression_::AssignUpdate(symbol, _, _) => {
                let value = get_var(symbol, env)?;
                return Some((value, symbol.position.clone()));
            }
            Expression_::ForIn(dest, _, _) => match dest {
                LetDestination::Symbol(symbol) => {
                    let value = get_var(symbol, env)?;
                    return Some((value, symbol.position.clone()));
                }
                LetDestination::Destructure(_) => {
                    // TODO: handle eval-up-to on destructuring for
                    // loop variables.
                    break;
                }
            },
            _ => {
                break;
            }
        };
    }

    None
}

/// Helper for starting evaluation with a function call. Used when
/// running 'eval up to ID' in a function body.
pub(crate) fn eval_toplevel_call(
    name: &SymbolName,
    args: &[Value],
    env: &mut Env,
    session: &Session,
    vfs_path: &VfsPathBuf,
) -> Result<Value, EvalError> {
    let ns = env.current_namespace();

    // TODO: return an Err() rather than kludging a runtime string and letting
    // eval_env() return a type error.
    let recv_value = ns.borrow().values.get(name).cloned().unwrap_or_else(|| {
        Value::new(Value_::String(
            "ERROR: Tried to call a function that isn't defined".to_owned(),
        ))
    });
    env.push_value(recv_value);

    for value in args.iter().rev() {
        env.push_value(value.clone());
    }

    let recv_expr = Expression {
        position: Position::todo(vfs_path),
        expr_: Expression_::Variable(Symbol::new(
            Position::todo(vfs_path),
            &name.text,
            &mut env.id_gen,
        )),
        value_is_used: true,
        id: env.id_gen.next(),
    };

    let mut arguments = vec![];
    for _ in 0..args.len() {
        let pos = Position::todo(vfs_path);
        let expr = Rc::new(Expression::invalid(pos, env.id_gen.next()));
        arguments.push(ExpressionWithComma { expr, comma: None });
    }

    let paren_args = ParenthesizedArguments {
        open_paren: Position::todo(vfs_path),
        arguments,
        close_paren: Position::todo(vfs_path),
    };

    let call_expr = Expression {
        position: Position::todo(vfs_path),
        expr_: Expression_::FunctionCall(Rc::new(recv_expr), paren_args),
        value_is_used: true,
        id: env.id_gen.next(),
    };
    env.push_expr_to_eval(ExpressionState::EvaluatedSubexpressions, call_expr.into());

    eval(env, session)
}

/// Helper for starting evaluation with a method call. Used for
/// eval-up-to when the cursor is inside a method body.
pub(crate) fn eval_toplevel_method_call(
    recv_value: &Value,
    meth_name: &SymbolName,
    args: &[Value],
    env: &mut Env,
    session: &Session,
    vfs_path: &VfsPathBuf,
) -> Result<Value, EvalError> {
    env.push_value(recv_value.clone());
    for value in args.iter().rev() {
        env.push_value(value.clone());
    }

    // Just create a placeholder symbol for the receiver. Since we
    // don't evaluate children, it doesn't matter.
    let recv_expr = Expression {
        position: Position::todo(vfs_path),
        expr_: Expression_::Variable(placeholder_symbol(
            Position::todo(vfs_path),
            &mut env.id_gen,
        )),
        value_is_used: true,
        id: env.id_gen.next(),
    };

    let meth_sym = Symbol {
        position: Position::todo(vfs_path),
        name: meth_name.clone(),
        id: env.id_gen.next(),
        interned_id: env.id_gen.intern_symbol(meth_name),
    };

    let mut arguments = vec![];
    for _ in 0..args.len() {
        let pos = Position::todo(vfs_path);
        let expr = Rc::new(Expression::invalid(pos, env.id_gen.next()));
        arguments.push(ExpressionWithComma { expr, comma: None });
    }

    let paren_args = ParenthesizedArguments {
        open_paren: Position::todo(vfs_path),
        arguments,
        close_paren: Position::todo(vfs_path),
    };

    let call_expr = Expression {
        position: Position::todo(vfs_path),
        expr_: Expression_::MethodCall(Rc::new(recv_expr), meth_sym, paren_args),
        value_is_used: true,
        id: env.id_gen.next(),
    };
    env.push_expr_to_eval(ExpressionState::EvaluatedSubexpressions, call_expr.into());

    eval(env, session)
}

pub(crate) fn push_test_stackframe(test: &TestInfo, env: &mut Env) {
    let mut exprs_to_eval = vec![];
    for expr in test.body.exprs.iter().rev() {
        exprs_to_eval.push((ExpressionState::NotEvaluated, Rc::clone(expr)));
    }

    let namespace = env.get_or_create_namespace(&test.name_sym.position.path);

    let stack_frame = StackFrame {
        namespace,
        enclosing_name: EnclosingSymbol::Test(test.name_sym.clone()),
        return_hint: None,
        caller_pos: None,
        caller_expr_id: None,
        bindings: Bindings::default(),
        type_bindings: FxHashMap::default(),
        bindings_next_block: vec![],
        exprs_to_eval,
        evalled_values: vec![Value::unit()],
        caller_uses_value: true,
    };
    env.stack.0.push(stack_frame);
}

/// Update the built-in method described by `meth_info`, using
/// `fun_info` for position data.
fn update_built_in_meth_info(
    meth_info: &MethodInfo,
    fun_info: &FunInfo,
    env: &mut Env,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let type_name = &meth_info.receiver_hint.sym.name;

    let Some(type_def_and_methods) = env.types.get_mut(type_name) else {
        diagnostics.push(Diagnostic {
            notes: vec![],
            fixes: vec![],
            severity: Severity::Warning,
            message: ErrorMessage(vec![Text(format!(
                "Tried to update a built-in stub for a type {type_name} that doesn't exist."
            ))]),
            position: meth_info.receiver_hint.sym.position.clone(),
        });
        return;
    };

    match type_def_and_methods
        .methods
        .entry(meth_info.name_sym.name.clone())
    {
        Entry::Occupied(entry) => {
            let curr_meth_info = entry.into_mut();

            let MethodKind::BuiltinMethod(kind, _) = &curr_meth_info.kind else {
                diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Warning,
                    message: ErrorMessage(vec![Text(format!(
                        // TODO: we need a better design principle around
                        // warning phrasing. It should probably always include
                        // an explanation of what will happen (in this case
                        // nothing).
                        "{}::{} is not a built-in method.",
                        type_name, meth_info.name_sym.name
                    ))]),
                    position: meth_info.name_sym.position.clone(),
                });
                return;
            };

            // Prefer hints and symbols from __prelude.gdn, as they have
            // better positions and full type parameters.
            curr_meth_info.receiver_hint = meth_info.receiver_hint.clone();
            curr_meth_info.receiver_sym = meth_info.receiver_sym.clone();
            curr_meth_info.name_sym = meth_info.name_sym.clone();

            curr_meth_info.kind = MethodKind::BuiltinMethod(*kind, Some(fun_info.clone()));
        }
        Entry::Vacant(entry) => {
            // Loading a stub for a built-in method that we haven't
            // seen before.
            entry.insert(meth_info.clone());
        }
    }
}

fn update_built_in_fun_info(
    fun_info: &FunInfo,
    env: &mut Env,
    namespace: Rc<RefCell<NamespaceInfo>>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let Some(symbol) = &fun_info.name_sym else {
        return;
    };

    let mut ns = namespace.borrow_mut();
    let Some(value) = ns.values.get(&symbol.name).cloned() else {
        diagnostics.push(Diagnostic {
            notes: vec![],
            fixes: vec![],
            severity: Severity::Warning,
            message: ErrorMessage(vec![Text(format!(
                "Tried to update a built-in stub for a function `{}` that doesn't exist.",
                symbol.name
            ))]),
            position: symbol.position.clone(),
        });

        let runtime_type = Type::from_fun_info(fun_info, &env.types, &env.stack.type_bindings())
            .unwrap_or_err_ty();

        // The built-in function doesn't exist, presumably the Garden
        // maintainer is still writing it. Add the function as-is to
        // the environment, so we can still type check call sites.
        ns.values.insert(
            symbol.name.clone(),
            Value::new(Value_::Fun {
                name_sym: Box::new(symbol.clone()),
                fun_info: Rc::new(fun_info.clone()),
                runtime_type,
            }),
        );

        return;
    };

    let Value_::BuiltInFunction(kind, _, _) = value.as_ref() else {
        diagnostics.push(Diagnostic {
            notes: vec![],
            fixes: vec![],
            severity: Severity::Warning,
            message: ErrorMessage(vec![Text(format!(
                "Tried to update a built-in stub but `{}` isn't a built-in function (it's a {}).",
                symbol.name,
                Type::from_value(&value),
            ))]),
            position: symbol.position.clone(),
        });
        return;
    };

    let runtime_type =
        Type::from_fun_info(fun_info, &env.types, &env.stack.type_bindings()).unwrap_or_err_ty();

    ns.values.insert(
        symbol.name.clone(),
        Value::new(Value_::BuiltInFunction(
            *kind,
            Some(Rc::new(fun_info.clone())),
            Some(runtime_type),
        )),
    );
}

fn is_built_in_stub(fun_info: &FunInfo) -> bool {
    let exprs = &fun_info.body.exprs;
    if exprs.len() != 1 {
        return false;
    }

    let expr_ = &exprs[0].expr_;
    match expr_ {
        Expression_::Variable(variable) => variable.name.as_str() == "__BUILT_IN_IMPLEMENTATION",
        _ => false,
    }
}

// If value is a list of strings, return the strings as a vec. Return
// an error otherwise.
fn as_string_list(value: &Value) -> Result<Vec<String>, Value> {
    match value.as_ref() {
        Value_::List { items, .. } => {
            // TODO: check runtime_type instead.
            let mut res: Vec<String> = vec![];
            for item in items {
                match item.as_ref() {
                    Value_::String(s) => {
                        res.push(s.clone());
                    }
                    _ => {
                        return Err(item.clone());
                    }
                }
            }

            Ok(res)
        }
        _ => Err(value.clone()),
    }
}

/// Restore `stack_frame` by putting back evaluated values and
/// expressions to evaluate.
///
/// This enables evaluation to halt in a state where the user can
/// choose to try again if they wish.
fn restore_stack_frame(
    env: &mut Env,
    expr_to_eval: (ExpressionState, Rc<Expression>),
    evalled_values: &[Value],
) {
    for value in evalled_values {
        env.push_value(value.clone());
    }

    let (state, expr) = expr_to_eval;
    env.push_expr_to_eval(state, expr);
}

/// Values to push back to the evalled_values stack if we encounter an
/// error, so we can resume.
#[derive(Debug, Clone)]
struct RestoreValues(Vec<Value>);

fn eval_if(
    env: &mut Env,
    expr_value_is_used: bool,
    bool_position: &Position,
    then_body: &Block,
    else_body: Option<&Block>,
) -> Result<(), (RestoreValues, EvalError)> {
    let condition_value = env
        .pop_value()
        .expect("Popped an empty value stack for if condition");

    if let Some(b) = condition_value.as_rust_bool() {
        // When there's no else, the if always evaluates to Unit
        // regardless of the then block's type, so the branch's value
        // is not used. The Unit is pushed by the if's
        // EvaluatedSubexpressions continuation.
        let branch_value_used = expr_value_is_used && else_body.is_some();

        if b {
            eval_block(env, branch_value_used, then_body);
        } else if let Some(else_body) = else_body {
            eval_block(env, branch_value_used, else_body);
        } else {
            // Ensure we always push a bindings block.
            env.push_binding_block();
        }
    } else {
        return Err((
            RestoreValues(vec![condition_value.clone()]),
            EvalError::Exception(ExceptionInfo {
                position: bool_position.clone(),
                message: format_type_error(
                    &TypeName {
                        text: "Bool".into(),
                    },
                    &condition_value,
                    env,
                ),
            }),
        ));
    }

    Ok(())
}

fn eval_while_body(
    env: &mut Env,
    expr_value_is_used: bool,
    condition_pos: &Position,
    expr: Rc<Expression>,
    body: &Block,
) -> Result<(), (RestoreValues, EvalError)> {
    let condition_value = env
        .pop_value()
        .expect("Popped an empty value stack for while loop");

    let Some(b) = condition_value.as_rust_bool() else {
        return Err((
            RestoreValues(vec![condition_value.clone()]),
            EvalError::Exception(ExceptionInfo {
                position: condition_pos.clone(),
                message: format_type_error(
                    &TypeName {
                        text: "Bool".into(),
                    },
                    &condition_value,
                    env,
                ),
            }),
        ));
    };

    let stack_frame = env.current_frame_mut();
    if b {
        // Once we've evaluated the body on this iteration, we might
        // want to evaluate again.
        stack_frame.exprs_to_eval.push((
            ExpressionState::PartiallyEvaluated(BlockState::DoneRunBlock {
                values_on_entry: stack_frame.evalled_values.len(),
            }),
            Rc::clone(&expr),
        ));

        // Evaluate the body. A loop body's value is never used.
        eval_block(env, false, body);
    } else {
        // Loop is done.
        stack_frame
            .exprs_to_eval
            .push((ExpressionState::EvaluatedSubexpressions, Rc::clone(&expr)));

        if expr_value_is_used {
            env.push_value(Value::unit());
        }
    }

    Ok(())
}

fn eval_for_in(
    env: &mut Env,
    expr_value_is_used: bool,
    iter_dest: &LetDestination,
    iteree_pos: &Position,
    outer_expr: Rc<Expression>,
    body: &Block,
) -> Result<(), (RestoreValues, EvalError)> {
    let iteree_value = env
        .pop_value()
        .expect("Popped an empty value stack for `for` loop iterated value");

    let iteree_idx = env
        .pop_value()
        .expect("Popped an empty value stack for `for` loop index");

    let iteree_idx = match iteree_idx.as_ref() {
        Value_::Int(i) => *i,
        _ => {
            unreachable!(
                "`for` loop index should always be an `Int`, got `{}`: {}",
                iteree_idx.display(env),
                outer_expr.position.as_ide_string(&env.project_root)
            )
        }
    };

    let Value_::List { items, .. } = iteree_value.as_ref() else {
        return Err((
            RestoreValues(vec![iteree_value.clone()]),
            EvalError::Exception(ExceptionInfo {
                position: iteree_pos.clone(),
                message: format_type_error(
                    &TypeName {
                        text: "List".into(),
                    },
                    &iteree_value,
                    env,
                ),
            }),
        ));
    };

    if iteree_idx as usize >= items.len() {
        // Normal loop termination. We've popped the iteree value, so
        // the value stack discipline is correct.
        //
        // Push a bindings block and an EvaluatedSubexpressions
        // state so the loop expression evaluates to Unit and its
        // outer EvaluatedSubexpressions pops a balancing block.
        env.push_binding_block();
        env.push_expr_to_eval(
            ExpressionState::EvaluatedSubexpressions,
            Rc::clone(&outer_expr),
        );
        if expr_value_is_used {
            env.push_value(Value::unit());
        }
        return Ok(());
    }

    // After this iteration's body, a DoneRunBlock step (see the
    // `ForIn` dispatch) pops the bindings block that `eval_block`
    // pushes, before the next iteration runs.
    env.push_expr_to_eval(
        ExpressionState::PartiallyEvaluated(BlockState::DoneRunBlock {
            values_on_entry: env.current_frame().evalled_values.len(),
        }),
        Rc::clone(&outer_expr),
    );

    // Push the iterated value and the index for the next time we call
    // this function.
    env.push_value(Value::new(Value_::Int(iteree_idx + 1)));
    env.push_value(iteree_value.clone());

    let mut bindings: Vec<(Symbol, Value)> = vec![];
    let iteree_current_elem = items[iteree_idx as usize].clone();

    match iter_dest {
        LetDestination::Symbol(symbol) => {
            if !symbol.name.is_underscore() {
                bindings.push((symbol.clone(), iteree_current_elem));
            }
        }
        LetDestination::Destructure(symbols) => match iteree_current_elem.as_ref() {
            Value_::Tuple { items, .. } => {
                if items.len() != symbols.len() {
                    return Err((
                        RestoreValues(vec![iteree_current_elem.clone()]),
                        EvalError::Exception(ExceptionInfo {
                            position: iteree_pos.clone(),
                            message: ErrorMessage(vec![Text(format!(
                                "Expected a tuple with {} items, got a tuple with {} items.",
                                symbols.len(),
                                items.len(),
                            ))]),
                        }),
                    ));
                }

                for (symbol, item) in symbols.iter().zip(items) {
                    if symbol.name.is_underscore() {
                        continue;
                    }

                    bindings.push((symbol.clone(), item.clone()));
                }
            }
            _ => {
                return Err((
                    RestoreValues(vec![iteree_current_elem.clone()]),
                    EvalError::Exception(ExceptionInfo {
                        position: iteree_pos.clone(),
                        message: format_type_error(
                            &TypeName {
                                text: "Tuple".into(),
                            },
                            &iteree_current_elem,
                            env,
                        ),
                    }),
                ));
            }
        },
    }

    let stack_frame = env.current_frame_mut();
    stack_frame.bindings_next_block = bindings;
    eval_block(env, false, body);

    Ok(())
}

fn eval_assign_update(
    env: &mut Env,
    expr_value_is_used: bool,
    position: &Position,
    variable: &Symbol,
    op: AssignUpdateKind,
) -> Result<(), (RestoreValues, EvalError)> {
    let var_name = &variable.name;

    let Some(var_value) = get_var(variable, env) else {
        return Err((
            RestoreValues(vec![]),
            EvalError::Exception(ExceptionInfo {
                position: variable.position.clone(),
                message: ErrorMessage(vec![Text(format!(
                    "{var_name} is not currently bound. Try `let {var_name} = something`."
                ))]),
            }),
        ));
    };
    let Value_::Int(var_value_num) = var_value.as_ref() else {
        return Err((
            RestoreValues(vec![]),
            EvalError::Exception(ExceptionInfo {
                position: position.clone(),
                message: format_type_error(&TypeName { text: "Int".into() }, &var_value, env),
            }),
        ));
    };

    let rhs_value = env
        .pop_value()
        .unwrap_or_else(|| panic!("Popped an empty value stack for `{}`", op.as_src()));
    let Value_::Int(rhs_num) = *rhs_value.as_ref() else {
        return Err((
            RestoreValues(vec![rhs_value.clone()]),
            EvalError::Exception(ExceptionInfo {
                position: position.clone(),
                message: format_type_error(&TypeName { text: "Int".into() }, &rhs_value, env),
            }),
        ));
    };

    let (new_value_num, operator) = match op {
        AssignUpdateKind::Add => (var_value_num.checked_add(rhs_num), "+"),
        AssignUpdateKind::Subtract => (var_value_num.checked_sub(rhs_num), "-"),
    };
    let new_value_num = new_value_num.ok_or_else(|| {
        (
            RestoreValues(vec![rhs_value]),
            integer_overflow_error(position, *var_value_num, operator, rhs_num),
        )
    })?;
    env.current_frame_mut()
        .bindings
        .set_existing(variable, Value::new(Value_::Int(new_value_num)));

    if expr_value_is_used {
        env.push_value(Value::unit());
    }

    Ok(())
}

fn eval_assign(
    env: &mut Env,
    expr_value_is_used: bool,
    variable: &Symbol,
) -> Result<(), (RestoreValues, EvalError)> {
    let var_name = &variable.name;
    if !env.current_frame_mut().bindings.has(variable.interned_id) {
        return Err((
            RestoreValues(vec![]),
            EvalError::Exception(ExceptionInfo {
                position: variable.position.clone(),
                message: ErrorMessage(vec![Text(format!(
                    "{var_name} is not currently bound. Try `let {var_name} = something`."
                ))]),
            }),
        ));
    }

    let expr_value = env
        .pop_value()
        .expect("Popped an empty value stack for let value");

    env.stack
        .0
        .last_mut()
        .unwrap()
        .bindings
        .set_existing(variable, expr_value);

    if expr_value_is_used {
        env.push_value(Value::unit());
    }

    Ok(())
}

/// Bind `variable` in the current local environment.
fn eval_let(
    env: &mut Env,
    expr_value_is_used: bool,
    destination: &LetDestination,
    init_value_pos: &Position,
    hint: &Option<TypeHint>,
) -> Result<(), (RestoreValues, EvalError)> {
    let expr_value = env
        .pop_value()
        .expect("Popped an empty value stack for let value");

    if let Some(hint) = hint {
        let stack_frame = env.current_frame();
        let expected_ty = match Type::from_hint(hint, &env.types, &stack_frame.type_bindings) {
            Ok(ty) => ty,
            Err(e) => {
                return Err((
                    RestoreValues(vec![]),
                    EvalError::Exception(ExceptionInfo {
                        position: hint.position.clone(),
                        message: ErrorMessage(vec![msgtext!("Unbound type in hint: "), Code(e)]),
                    }),
                ));
            }
        };

        if let Err(msg) = check_type(&expr_value, &expected_ty, env) {
            return Err((
                RestoreValues(vec![expr_value]),
                EvalError::Exception(ExceptionInfo {
                    position: init_value_pos.clone(),
                    message: msg,
                }),
            ));
        };
    }

    let stack_frame = env.current_frame_mut();
    match destination {
        LetDestination::Symbol(symbol) => stack_frame.bindings.add_new(symbol, expr_value),
        LetDestination::Destructure(symbols) => match expr_value.as_ref() {
            Value_::Tuple { items, .. } => {
                if items.len() != symbols.len() {
                    return Err((
                        RestoreValues(vec![expr_value.clone()]),
                        EvalError::Exception(ExceptionInfo {
                            position: init_value_pos.clone(),
                            message: ErrorMessage(vec![Text(format!(
                                "Expected a tuple with {} items, got a tuple with {} items.",
                                symbols.len(),
                                items.len(),
                            ))]),
                        }),
                    ));
                }

                for (symbol, item) in symbols.iter().zip(items) {
                    stack_frame.bindings.add_new(symbol, item.clone());
                }
            }
            _ => {
                let message = format_type_error(
                    &TypeName {
                        text: "Tuple".into(),
                    },
                    &expr_value,
                    env,
                );
                return Err((
                    RestoreValues(vec![expr_value]),
                    EvalError::Exception(ExceptionInfo {
                        position: init_value_pos.clone(),
                        message,
                    }),
                ));
            }
        },
    }

    // `let x = 1` should always evaluate to Unit. This is slightly
    // annoying when incrementally writing a block, but makes it
    // easier when incrementally writing a function.
    //
    // ```
    // fun foo(): Unit {
    //     let just_added_this_var = 1;
    // }
    // ```
    if expr_value_is_used {
        env.push_value(Value::unit());
    }

    Ok(())
}

fn format_type_error_with_suggestion<T: ToString + ?Sized>(
    expected: &T,
    value: &Value,
    env: &Env,
    mut suggestion: Vec<MessagePart>,
) -> ErrorMessage {
    let actual_ty = Type::from_value(value);

    let mut parts = vec![
        msgtext!("Expected "),
        msgcode!("{}", expected.to_string()),
        msgtext!(" but "),
        msgcode!("{}", value.display(env)),
        msgtext!(" has type "),
        msgcode!("{}", actual_ty),
        msgtext!("."),
    ];
    parts.append(&mut suggestion);

    ErrorMessage(parts)
}

/// Format a runtime type error: show the value, its actual type, and the expected type.
fn format_type_error<T: ToString + ?Sized>(expected: &T, value: &Value, env: &Env) -> ErrorMessage {
    let actual_ty = Type::from_value(value);

    let parts = if actual_ty.is_unit() {
        vec![
            msgtext!("Expected "),
            msgcode!("{}", expected.to_string()),
            msgtext!(" but got "),
            msgcode!("Unit"),
            msgtext!("."),
        ]
    } else {
        vec![
            msgtext!("Expected "),
            msgcode!("{}", expected.to_string()),
            msgtext!(" but "),
            msgcode!("{}", value.display(env)),
            msgtext!(" has type "),
            msgcode!("{}", actual_ty),
            msgtext!("."),
        ]
    };

    ErrorMessage(parts)
}

fn eval_boolean_binop(
    env: &mut Env,
    expr_value_is_used: bool,
    lhs_position: &Position,
    rhs_position: &Position,
    op: &BinaryOperatorSymbol,
) -> Result<(), (RestoreValues, EvalError)> {
    {
        let rhs_value = env
            .pop_value()
            .expect("Popped an empty value stack for RHS of binary operator");
        let lhs_value = env
            .pop_value()
            .expect("Popped an empty value stack for LHS of binary operator");

        let Some(lhs_bool) = lhs_value.as_rust_bool() else {
            return Err((
                RestoreValues(vec![lhs_value.clone(), rhs_value]),
                EvalError::Exception(ExceptionInfo {
                    position: lhs_position.clone(),
                    message: format_type_error(
                        &TypeName {
                            text: "Bool".into(),
                        },
                        &lhs_value,
                        env,
                    ),
                }),
            ));
        };

        let Some(rhs_bool) = rhs_value.as_rust_bool() else {
            return Err((
                RestoreValues(vec![lhs_value, rhs_value.clone()]),
                EvalError::Exception(ExceptionInfo {
                    position: rhs_position.clone(),
                    message: format_type_error(
                        &TypeName {
                            text: "Bool".into(),
                        },
                        &rhs_value,
                        env,
                    ),
                }),
            ));
        };

        if expr_value_is_used {
            match op.kind {
                BinaryOperatorKind::And => {
                    env.push_value(Value::bool(lhs_bool && rhs_bool));
                }
                BinaryOperatorKind::Or => {
                    env.push_value(Value::bool(lhs_bool || rhs_bool));
                }
                _ => unreachable!(),
            }
        }
    }
    Ok(())
}

fn eval_equality_binop(env: &mut Env, expr_value_is_used: bool, op: &BinaryOperatorSymbol) {
    let rhs_value = env
        .pop_value()
        .expect("Popped an empty value stack for RHS of binary operator");
    let lhs_value = env
        .pop_value()
        .expect("Popped an empty value stack for LHS of binary operator");

    if expr_value_is_used {
        match op.kind {
            BinaryOperatorKind::Equal => {
                env.push_value(Value::bool(lhs_value == rhs_value));
            }
            BinaryOperatorKind::NotEqual => {
                env.push_value(Value::bool(lhs_value != rhs_value));
            }
            _ => unreachable!(),
        }
    }
}

fn integer_overflow_error(position: &Position, lhs: i64, operator: &str, rhs: i64) -> EvalError {
    EvalError::Exception(ExceptionInfo {
        position: position.clone(),
        message: ErrorMessage(vec![
            msgtext!("Integer overflow in "),
            msgcode!("{lhs} {operator} {rhs}"),
            msgtext!("."),
        ]),
    })
}

fn eval_int_binop(
    env: &mut Env,
    expr_value_is_used: bool,
    position: &Position,
    lhs_position: &Position,
    rhs_position: &Position,
    op: &BinaryOperatorSymbol,
) -> Result<(), (RestoreValues, EvalError)> {
    let rhs_value = env
        .pop_value()
        .expect("Popped an empty value stack for RHS of binary operator");
    let lhs_value = env
        .pop_value()
        .expect("Popped an empty value stack for LHS of binary operator");

    let lhs_num = match lhs_value.as_ref() {
        Value_::Int(i) => *i,
        Value_::Float(_) => {
            let message = format_type_error_with_suggestion(
                &TypeName { text: "Int".into() },
                &lhs_value,
                env,
                vec![
                    msgtext!(" Consider using a float operator (such as "),
                    msgcode!("+."),
                    msgtext!(" instead of "),
                    msgcode!("+"),
                    msgtext!(") or using rounding methods like "),
                    msgcode!(".floor()"),
                    msgtext!("."),
                ],
            );

            return Err((
                RestoreValues(vec![lhs_value.clone(), rhs_value]),
                EvalError::Exception(ExceptionInfo {
                    position: lhs_position.clone(),
                    message,
                }),
            ));
        }
        _ => {
            return Err((
                RestoreValues(vec![lhs_value.clone(), rhs_value]),
                EvalError::Exception(ExceptionInfo {
                    position: lhs_position.clone(),
                    message: format_type_error(&TypeName { text: "Int".into() }, &lhs_value, env),
                }),
            ));
        }
    };
    let rhs_num = match rhs_value.as_ref() {
        Value_::Int(i) => *i,
        _ => {
            return Err((
                RestoreValues(vec![lhs_value, rhs_value.clone()]),
                EvalError::Exception(ExceptionInfo {
                    position: rhs_position.clone(),
                    message: format_type_error(&TypeName { text: "Int".into() }, &rhs_value, env),
                }),
            ));
        }
    };

    let checked_int = |result: Option<i64>| {
        result
            .map(|num| Value::new(Value_::Int(num)))
            .ok_or_else(|| {
                (
                    RestoreValues(vec![lhs_value.clone(), rhs_value.clone()]),
                    integer_overflow_error(position, lhs_num, op.kind.as_src(), rhs_num),
                )
            })
    };

    let value = match op.kind {
        BinaryOperatorKind::Add => checked_int(lhs_num.checked_add(rhs_num))?,
        BinaryOperatorKind::Subtract => checked_int(lhs_num.checked_sub(rhs_num))?,
        BinaryOperatorKind::Multiply => checked_int(lhs_num.checked_mul(rhs_num))?,
        BinaryOperatorKind::Divide => {
            if rhs_num == 0 {
                return Err((
                    RestoreValues(vec![lhs_value.clone(), rhs_value.clone()]),
                    EvalError::Exception(ExceptionInfo {
                        position: position.clone(),
                        message: ErrorMessage(vec![Text(format!(
                            "Tried to divide {} by zero.",
                            lhs_value.display(env)
                        ))]),
                    }),
                ));
            }

            checked_int(lhs_num.checked_div(rhs_num))?
        }
        BinaryOperatorKind::Modulo => {
            if rhs_num == 0 {
                return Err((
                    RestoreValues(vec![lhs_value.clone(), rhs_value.clone()]),
                    EvalError::Exception(ExceptionInfo {
                        position: position.clone(),
                        message: ErrorMessage(vec![Text(format!(
                            "Tried to calculate the remainder of dividing {} by zero.",
                            lhs_value.display(env),
                        ))]),
                    }),
                ));
            }

            checked_int(lhs_num.checked_rem_euclid(rhs_num))?
        }
        BinaryOperatorKind::Exponent => {
            if rhs_num < 0 {
                return Err((
                    RestoreValues(vec![lhs_value.clone(), rhs_value.clone()]),
                    EvalError::Exception(ExceptionInfo {
                        position: position.clone(),
                        message: ErrorMessage(vec![Text(format!(
                            "Cannot raise an integer to a negative power, got {}.^ {}",
                            lhs_value.display(env),
                            rhs_value.display(env),
                        ))]),
                    }),
                ));
            }

            if rhs_num > u32::MAX as i64 {
                return Err((
                    RestoreValues(vec![lhs_value.clone(), rhs_value.clone()]),
                    EvalError::Exception(ExceptionInfo {
                        position: position.clone(),
                        message: ErrorMessage(vec![Text(format!(
                            "Exponent is too large, got {}.^ {}",
                            lhs_value.display(env),
                            rhs_value.display(env),
                        ))]),
                    }),
                ));
            }

            checked_int(lhs_num.checked_pow(rhs_num as u32))?
        }
        BinaryOperatorKind::BitwiseAnd => Value::new(Value_::Int(lhs_num & rhs_num)),
        BinaryOperatorKind::BitwiseOr => Value::new(Value_::Int(lhs_num | rhs_num)),
        BinaryOperatorKind::LessThan => Value::bool(lhs_num < rhs_num),
        BinaryOperatorKind::GreaterThan => Value::bool(lhs_num > rhs_num),
        BinaryOperatorKind::LessThanOrEqual => Value::bool(lhs_num <= rhs_num),
        BinaryOperatorKind::GreaterThanOrEqual => Value::bool(lhs_num >= rhs_num),
        _ => {
            unreachable!()
        }
    };

    if expr_value_is_used {
        env.push_value(value);
    }

    Ok(())
}

fn eval_float_binop(
    env: &mut Env,
    expr_value_is_used: bool,
    position: &Position,
    lhs_position: &Position,
    rhs_position: &Position,
    op: &BinaryOperatorSymbol,
) -> Result<(), (RestoreValues, EvalError)> {
    let rhs_value = env
        .pop_value()
        .expect("Popped an empty value stack for RHS of binary operator");
    let lhs_value = env
        .pop_value()
        .expect("Popped an empty value stack for LHS of binary operator");

    let lhs_float = match lhs_value.as_ref() {
        Value_::Float(f) => *f,
        Value_::Int(_) => {
            let message = format_type_error_with_suggestion(
                &TypeName {
                    text: "Float".into(),
                },
                &lhs_value,
                env,
                vec![
                    msgtext!(" Consider using an int operator (such as "),
                    msgcode!("+"),
                    msgtext!(" instead of "),
                    msgcode!("+."),
                    msgtext!(")."),
                ],
            );

            return Err((
                RestoreValues(vec![lhs_value.clone(), rhs_value]),
                EvalError::Exception(ExceptionInfo {
                    position: lhs_position.clone(),
                    message,
                }),
            ));
        }
        _ => {
            return Err((
                RestoreValues(vec![lhs_value.clone(), rhs_value]),
                EvalError::Exception(ExceptionInfo {
                    position: lhs_position.clone(),
                    message: format_type_error(
                        &TypeName {
                            text: "Float".into(),
                        },
                        &lhs_value,
                        env,
                    ),
                }),
            ));
        }
    };
    let rhs_float = match rhs_value.as_ref() {
        Value_::Float(f) => *f,
        Value_::Int(_) => {
            let message = format_type_error_with_suggestion(
                &TypeName {
                    text: "Float".into(),
                },
                &lhs_value,
                env,
                vec![
                    msgtext!(" Consider using an int operator (such as "),
                    msgcode!("+"),
                    msgtext!(" instead of  "),
                    msgcode!("+."),
                    msgtext!(")."),
                ],
            );

            return Err((
                RestoreValues(vec![lhs_value, rhs_value]),
                EvalError::Exception(ExceptionInfo {
                    position: lhs_position.clone(),
                    message,
                }),
            ));
        }
        _ => {
            return Err((
                RestoreValues(vec![lhs_value, rhs_value.clone()]),
                EvalError::Exception(ExceptionInfo {
                    position: rhs_position.clone(),
                    message: format_type_error(
                        &TypeName {
                            text: "Float".into(),
                        },
                        &rhs_value,
                        env,
                    ),
                }),
            ));
        }
    };

    let value = match op.kind {
        BinaryOperatorKind::AddFloat => Value::new(Value_::Float(lhs_float + rhs_float)),
        BinaryOperatorKind::SubtractFloat => Value::new(Value_::Float(lhs_float - rhs_float)),
        BinaryOperatorKind::MultiplyFloat => Value::new(Value_::Float(lhs_float * rhs_float)),
        BinaryOperatorKind::DivideFloat => {
            if rhs_float == 0.0 {
                return Err((
                    RestoreValues(vec![lhs_value.clone(), rhs_value]),
                    EvalError::Exception(ExceptionInfo {
                        position: position.clone(),
                        message: ErrorMessage(vec![Text(format!(
                            "Tried to divide {} by zero.",
                            lhs_value.display(env)
                        ))]),
                    }),
                ));
            }

            Value::new(Value_::Float(lhs_float / rhs_float))
        }
        BinaryOperatorKind::LessThanFloat => Value::bool(lhs_float < rhs_float),
        BinaryOperatorKind::LessThanOrEqualFloat => Value::bool(lhs_float <= rhs_float),
        BinaryOperatorKind::GreaterThanFloat => Value::bool(lhs_float > rhs_float),
        BinaryOperatorKind::GreaterThanOrEqualFloat => Value::bool(lhs_float >= rhs_float),
        _ => {
            unreachable!()
        }
    };

    if expr_value_is_used {
        env.push_value(value);
    }

    Ok(())
}

fn eval_string_concat(
    env: &mut Env,
    expr_value_is_used: bool,
    lhs_position: &Position,
    rhs_position: &Position,
) -> Result<(), (RestoreValues, EvalError)> {
    {
        let rhs_value = env
            .pop_value()
            .expect("Popped an empty value stack for RHS of `^`.");
        let lhs_value = env
            .pop_value()
            .expect("Popped an empty value stack for LHS of `^`.");

        let lhs_str = check_string(
            &lhs_value,
            lhs_position,
            vec![lhs_value.clone(), rhs_value.clone()],
            env,
        )?;
        let rhs_str = check_string(
            &rhs_value,
            rhs_position,
            vec![lhs_value.clone(), rhs_value.clone()],
            env,
        )?;

        let mut out_str = String::with_capacity(lhs_str.len() + rhs_str.len());
        out_str.push_str(lhs_str);
        out_str.push_str(rhs_str);

        let value = Value::new(Value_::String(out_str));

        if expr_value_is_used {
            env.push_value(value);
        }
    }
    Ok(())
}

fn check_arity(
    fun_name: impl std::fmt::Display,
    receiver_value: &Value,
    receiver_pos: &Position,
    expected: usize,
    arg_positions: &[Position],
    arg_values: &[Value],
) -> Result<(), (RestoreValues, EvalError)> {
    if arg_values.len() != expected {
        let mut saved_values = vec![receiver_value.clone()];
        for value in arg_values.iter().rev() {
            saved_values.push(value.clone());
        }

        let error_position = if arg_values.len() > expected {
            arg_positions[expected].clone()
        } else {
            // TODO: for methods it would be better to highlight the
            // position of the method name at the call site, not the
            // receiver.
            receiver_pos.clone()
        };

        return Err((
            RestoreValues(saved_values),
            EvalError::Exception(ExceptionInfo {
                position: error_position,
                message: ErrorMessage(vec![Text(format!(
                    "Function {} requires {} argument{}, but got {}",
                    fun_name,
                    expected,
                    if expected == 1 { "" } else { "s" },
                    arg_values.len()
                ))]),
            }),
        ));
    }

    Ok(())
}

/// Check that `value` has `expected` type.
fn check_type(value: &Value, expected: &Type, env: &Env) -> Result<(), ErrorMessage> {
    let value_type = Type::from_value(value);

    if is_subtype(&value_type, expected) {
        Ok(())
    } else {
        Err(format_type_error(expected, value, env))
    }
}

/// A character encoding from the `Encoding` type in `__strings.gdn`.
enum Encoding {
    Utf8,
    Utf16,
}

/// If `value` is an `Encoding`, return it, otherwise return a type
/// error.
fn check_encoding(
    value: &Value,
    pos: &Position,
    saved_values: Vec<Value>,
    env: &Env,
) -> Result<Encoding, (RestoreValues, EvalError)> {
    if let Value_::EnumVariant {
        type_name,
        variant_idx,
        ..
    } = value.as_ref()
    {
        if type_name.text.as_ref() == "Encoding" {
            match variant_idx {
                0 => return Ok(Encoding::Utf8),
                1 => return Ok(Encoding::Utf16),
                _ => {}
            }
        }
    }

    let message = format_type_error(
        &TypeName {
            text: "Encoding".into(),
        },
        value,
        env,
    );
    Err((
        RestoreValues(saved_values),
        EvalError::Exception(ExceptionInfo {
            position: pos.clone(),
            message,
        }),
    ))
}

/// If `value` is a `List<Int>`, return its items, otherwise return a
/// type error.
fn check_int_list(
    value: &Value,
    pos: &Position,
    saved_values: Vec<Value>,
    env: &Env,
) -> Result<Vec<i64>, (RestoreValues, EvalError)> {
    if let Value_::List { items, .. } = value.as_ref() {
        let ints = items
            .iter()
            .map(|item| match item.as_ref() {
                Value_::Int(i) => Some(*i),
                _ => None,
            })
            .collect::<Option<Vec<_>>>();
        if let Some(ints) = ints {
            return Ok(ints);
        }
    }

    let message = format_type_error("List<Int>", value, env);
    Err((
        RestoreValues(saved_values),
        EvalError::Exception(ExceptionInfo {
            position: pos.clone(),
            message,
        }),
    ))
}

/// If `value` is a string, return its content, otherwise return a
/// type error.
fn check_string<'a>(
    value: &'a Value,
    pos: &Position,
    saved_values: Vec<Value>,
    env: &Env,
) -> Result<&'a String, (RestoreValues, EvalError)> {
    match value.as_ref() {
        Value_::String(s) => Ok(s),
        _ => {
            let message = format_type_error(
                &TypeName {
                    text: "String".into(),
                },
                value,
                env,
            );
            Err((
                RestoreValues(saved_values),
                EvalError::Exception(ExceptionInfo {
                    position: pos.clone(),
                    message,
                }),
            ))
        }
    }
}

fn as_int_str_tuple(i: i64, s: &str) -> Value {
    let items = vec![
        Value::new(Value_::Int(i)),
        Value::new(Value_::String(s.to_owned())),
    ];

    Value::new(Value_::Tuple {
        items,
        item_types: vec![Type::int(), Type::string()],
    })
}

fn eval_built_in_call(
    env: &mut Env,
    kind: BuiltInFunctionKind,
    receiver_value: &Value,
    receiver_pos: &Position,
    arg_positions: &[Position],
    arg_values: &[Value],
    expr_value_is_used: bool,
    position: &Position,
    session: &Session,
) -> Result<(), (RestoreValues, EvalError)> {
    match kind {
        BuiltInFunctionKind::PreludeThrow => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let msg = check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;
            let message = ErrorMessage(vec![Text(msg.clone())]);
            return Err((
                RestoreValues(saved_values),
                EvalError::Exception(ExceptionInfo {
                    position: position.clone(),
                    message,
                }),
            ));
        }
        BuiltInFunctionKind::PreludePrint => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;
            match &session.stdout_stderr_mode {
                StdoutStderrMode::WriteDirectly => {
                    use std::io::Write as _;
                    print!("{s}");
                    let _ = std::io::stdout().flush();
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::ReplSession) => {
                    let response = Response {
                        kind: ResponseKind::Printed { s: s.clone() },
                        position: None,
                        id: None,
                    };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::Playground) => {
                    let response = ResponseKind::Printed { s: s.clone() };
                    // needs a test
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteToNReplBuffers { stdout_buf, .. } => {
                    stdout_buf
                        .lock()
                        .expect("stdout buffer poisoned")
                        .push_str(s);
                }
                StdoutStderrMode::DoNotWrite => {}
            }

            if expr_value_is_used {
                env.push_value(Value::unit());
            }
        }
        BuiltInFunctionKind::PreludePrintln => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;
            match &session.stdout_stderr_mode {
                StdoutStderrMode::WriteDirectly => {
                    println!("{s}");
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::ReplSession) => {
                    let response = Response {
                        kind: ResponseKind::Printed {
                            s: format!("{s}\n"),
                        },
                        position: None,
                        id: None,
                    };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::Playground) => {
                    let response = ResponseKind::Printed {
                        s: format!("{s}\n"),
                    };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteToNReplBuffers { stdout_buf, .. } => {
                    let mut b = stdout_buf.lock().expect("stdout buffer poisoned");
                    b.push_str(s);
                    b.push('\n');
                }
                StdoutStderrMode::DoNotWrite => {}
            }

            if expr_value_is_used {
                env.push_value(Value::unit());
            }
        }
        BuiltInFunctionKind::PreludeEprint => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;
            match &session.stdout_stderr_mode {
                StdoutStderrMode::WriteDirectly => {
                    eprint!("{s}");
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::ReplSession) => {
                    let response = Response {
                        kind: ResponseKind::PrintedStderr { s: s.clone() },
                        position: None,
                        id: None,
                    };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::Playground) => {
                    let response = ResponseKind::PrintedStderr { s: s.clone() };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteToNReplBuffers { stderr_buf, .. } => {
                    stderr_buf
                        .lock()
                        .expect("stderr buffer poisoned")
                        .push_str(s);
                }
                StdoutStderrMode::DoNotWrite => {}
            }

            if expr_value_is_used {
                env.push_value(Value::unit());
            }
        }
        BuiltInFunctionKind::PreludeEprintln => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;
            match &session.stdout_stderr_mode {
                StdoutStderrMode::WriteDirectly => {
                    eprintln!("{s}");
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::ReplSession) => {
                    let response = Response {
                        kind: ResponseKind::PrintedStderr {
                            s: format!("{s}\n"),
                        },
                        position: None,
                        id: None,
                    };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::Playground) => {
                    let response = ResponseKind::PrintedStderr {
                        s: format!("{s}\n"),
                    };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteToNReplBuffers { stderr_buf, .. } => {
                    let mut b = stderr_buf.lock().expect("stderr buffer poisoned");
                    b.push_str(s);
                    b.push('\n');
                }
                StdoutStderrMode::DoNotWrite => {}
            }

            if expr_value_is_used {
                env.push_value(Value::unit());
            }
        }
        BuiltInFunctionKind::PreludeReadLine => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut line = String::new();
            let v = match std::io::stdin().read_line(&mut line) {
                Ok(0) => Value::ok(Value::none()),
                Ok(_) => {
                    // Remove trailing newline if present
                    if line.ends_with('\n') {
                        line.pop();
                        if line.ends_with('\r') {
                            line.pop();
                        }
                    }
                    Value::ok(Value::some(Value::new(Value_::String(line))))
                }
                Err(e) => {
                    let s = Value::new(Value_::String(format!("{e}")));
                    Value::err(s)
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ShellRun => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;
            match as_string_list(&arg_values[1]) {
                Ok(items) => {
                    let mut command = std::process::Command::new(s);
                    for item in items {
                        command.arg(item);
                    }

                    let v = match command.output() {
                        Ok(output) => {
                            // TODO: complain if output is not UTF-8.
                            let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
                            let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
                            let exit_code = output.status.code().unwrap_or(-1);

                            Value::new(Value_::Tuple {
                                items: vec![
                                    Value::new(Value_::Int(exit_code as i64)),
                                    Value::new(Value_::String(stdout)),
                                    Value::new(Value_::String(stderr)),
                                ],
                                item_types: vec![Type::int(), Type::string(), Type::string()],
                            })
                        }
                        Err(e) => Value::new(Value_::Tuple {
                            items: vec![
                                Value::new(Value_::Int(-1)),
                                Value::new(Value_::String(String::new())),
                                Value::new(Value_::String(format!("{e}"))),
                            ],
                            item_types: vec![Type::int(), Type::string(), Type::string()],
                        }),
                    };

                    if expr_value_is_used {
                        env.push_value(v);
                    }
                }
                Err(v) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    let message = format_type_error(
                        &TypeName {
                            text: "List".into(),
                        },
                        &v,
                        env,
                    );
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message,
                        }),
                    ));
                }
            }
        }
        BuiltInFunctionKind::PreludeStringRepr => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            if expr_value_is_used {
                env.push_value(Value::new(Value_::String(arg_values[0].display(env))));
            }
        }
        BuiltInFunctionKind::PreludeDbg => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let rel_path =
                crate::parser::vfs::to_project_relative(&position.path, &env.project_root);
            let value_repr = arg_values[0].display(env);
            let arg_src = env.vfs.pos_src(&arg_positions[0]).unwrap_or("").to_owned();

            let header = format!(
                "[{}:{}:{}]",
                rel_path.display(),
                position.line_number + 1,
                position.column + 1,
            );
            let line = if arg_src.is_empty() {
                format!("{header} //-> {value_repr}\n")
            } else {
                format!("{header} {arg_src} //-> {value_repr}\n")
            };

            match &session.stdout_stderr_mode {
                StdoutStderrMode::WriteDirectly => {
                    eprint!("{line}");
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::ReplSession) => {
                    let response = Response {
                        kind: ResponseKind::PrintedStderr { s: line },
                        position: None,
                        id: None,
                    };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteJson(StdoutJsonFormat::Playground) => {
                    let response = ResponseKind::PrintedStderr { s: line };
                    print_as_json(&response, session.pretty_print_json);
                }
                StdoutStderrMode::WriteToNReplBuffers { stderr_buf, .. } => {
                    let mut b = stderr_buf.lock().expect("stderr buffer poisoned");
                    b.push_str(&line);
                }
                StdoutStderrMode::DoNotWrite => {}
            }

            if expr_value_is_used {
                env.push_value(arg_values[0].clone());
            }
        }
        BuiltInFunctionKind::ReflectNamespaceFunctions => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let Value_::Namespace {
                ns_info: namespace_info,
                ..
            } = arg_values[0].as_ref()
            else {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                let message = format_type_error(
                    &TypeName {
                        text: "Namespace".into(),
                    },
                    &arg_values[0],
                    env,
                );
                return Err((
                    RestoreValues(saved_values),
                    EvalError::Exception(ExceptionInfo {
                        position: arg_positions[0].clone(),
                        message,
                    }),
                ));
            };

            let mut fun_names = vec![];

            let ns = namespace_info.borrow();
            for (sym_name, value) in &ns.values {
                let is_fun = matches!(
                    value.as_ref(),
                    Value_::Fun { .. } | Value_::BuiltInFunction(..)
                );
                if is_fun && ns.exported_syms.contains(sym_name) {
                    fun_names.push(sym_name.text.to_string());
                }
            }

            fun_names.sort();
            let items = fun_names
                .into_iter()
                .map(|n| Value::new(Value_::String(n)))
                .collect::<rpds::Vector<_>>();

            if expr_value_is_used {
                env.push_value(Value::new(Value_::List {
                    items,
                    elem_type: Type::string(),
                }));
            }
        }
        BuiltInFunctionKind::ReflectMethodsForType => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let type_name = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let mut method_names = vec![];

            if let Some(type_def_and_methods) = env.types.get(&TypeName::from(type_name)) {
                for method_name in type_def_and_methods.methods.keys() {
                    method_names.push(method_name.text.to_string());
                }
            }

            method_names.sort();
            let items = method_names
                .into_iter()
                .map(|n| Value::new(Value_::String(n)))
                .collect::<rpds::Vector<_>>();

            if expr_value_is_used {
                env.push_value(Value::new(Value_::List {
                    items,
                    elem_type: Type::string(),
                }));
            }
        }
        BuiltInFunctionKind::FsListDirectory => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let path = PathBuf::from(&path_s);
            let path = if path.is_relative() {
                env.working_directory.join(path)
            } else {
                path
            };

            let value = match path.read_dir() {
                Ok(dir_iter) => {
                    let mut items = rpds::Vector::new();
                    for entry in dir_iter {
                        // TODO: don't silently discard errors.
                        if let Ok(entry) = entry {
                            items.push_back_mut(Value::path(entry.path().display().to_string()));
                        }
                    }

                    Value::ok(Value::new(Value_::List {
                        items,
                        elem_type: Type::path(),
                    }))
                }
                Err(e) => {
                    let s = Value::new(Value_::String(format!(
                        "Could not read directory `{path_s}`. {e}"
                    )));
                    Value::err(s)
                }
            };

            if expr_value_is_used {
                env.push_value(value);
            }
        }
        BuiltInFunctionKind::ReflectSourceFile => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let v = match std::fs::canonicalize(position.path.as_ref()) {
                Ok(abspath) => Value::some(Value::path(abspath.display().to_string())),
                Err(_) => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::PreludeShellArguments => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            if expr_value_is_used {
                let items = env
                    .cli_args
                    .iter()
                    .map(|arg| Value::new(Value_::String(arg.clone())))
                    .collect::<rpds::Vector<_>>();

                env.push_value(Value::new(Value_::List {
                    items,
                    elem_type: Type::string(),
                }));
            }
        }
        BuiltInFunctionKind::ShellGetEnv => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let env_var_name = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let value = match std::env::var(env_var_name) {
                Ok(val) => Value::some(Value::new(Value_::String(val))),
                Err(_) => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(value);
            }
        }
        BuiltInFunctionKind::ShellIsTty => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            if expr_value_is_used {
                use std::io::IsTerminal as _;
                env.push_value(Value::bool(std::io::stdout().is_terminal()));
            }
        }
        BuiltInFunctionKind::ReflectKeywords => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;
            if expr_value_is_used {
                let mut keywords = crate::parser::KEYWORDS
                    .iter()
                    .map(|k| k.to_string())
                    .collect::<Vec<_>>();
                keywords.sort();
                let items = keywords
                    .into_iter()
                    .map(|k| Value::new(Value_::String(k)))
                    .collect::<rpds::Vector<_>>();
                env.push_value(Value::new(Value_::List {
                    items,
                    elem_type: Type::string(),
                }));
            }
        }
        BuiltInFunctionKind::FsSetWorkingDirectory => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let path = PathBuf::from(path_s);
            env.working_directory = path;

            let v = Value::ok(Value::unit());

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsWorkingDirectory => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let path = env.working_directory.clone();

            if expr_value_is_used {
                env.push_value(Value::path(path.display().to_string()));
            }
        }
        BuiltInFunctionKind::FsWriteFile => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let content_s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let path_s = match unwrap_path(&arg_values[1], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let path = PathBuf::from(&path_s);
            let path = if path.is_relative() {
                env.working_directory.join(path)
            } else {
                path
            };

            let v = match std::fs::write(&path, content_s) {
                Ok(()) => Value::ok(Value::unit()),
                Err(e) => {
                    let msg = format!("Could not write `{path_s}`. {e}");
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsWriteBytes => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let items = match arg_values[0].as_ref() {
                Value_::List { items, .. } => items.clone(),
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "List".into(),
                                },
                                &arg_values[0],
                                env,
                            ),
                        }),
                    ));
                }
            };

            let mut bytes: Vec<u8> = Vec::with_capacity(items.len());
            for item in items.iter() {
                let i = match item.as_ref() {
                    Value_::Int(i) => *i,
                    _ => {
                        let mut saved_values = vec![];
                        for value in arg_values.iter().rev() {
                            saved_values.push(value.clone());
                        }
                        saved_values.push(receiver_value.clone());

                        return Err((
                            RestoreValues(saved_values),
                            EvalError::Exception(ExceptionInfo {
                                position: arg_positions[0].clone(),
                                message: format_type_error(
                                    &TypeName { text: "Int".into() },
                                    item,
                                    env,
                                ),
                            }),
                        ));
                    }
                };

                if !(0..=255).contains(&i) {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message: ErrorMessage(vec![
                                msgtext!("Byte values must be in the range 0 to 255, got "),
                                msgcode!("{}", i),
                                msgtext!("."),
                            ]),
                        }),
                    ));
                }

                bytes.push(i as u8);
            }

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let path_s = match unwrap_path(&arg_values[1], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let path = PathBuf::from(&path_s);
            let path = if path.is_relative() {
                env.working_directory.join(path)
            } else {
                path
            };

            let v = match std::fs::write(&path, &bytes) {
                Ok(()) => Value::ok(Value::unit()),
                Err(e) => {
                    let msg = format!("Could not write `{path_s}`. {e}");
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsCreateDir => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(message) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message,
                        }),
                    ));
                }
            };

            let path = PathBuf::from(&path_s);
            let path = if path.is_relative() {
                env.working_directory.join(path)
            } else {
                path
            };
            let v = match std::fs::create_dir(&path) {
                Ok(()) => Value::ok(Value::unit()),
                Err(e) => {
                    let msg = format!("Could not create directory `{path_s}`. {e}");
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsRemoveDir => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(message) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message,
                        }),
                    ));
                }
            };

            let path = PathBuf::from(&path_s);
            let path = if path.is_relative() {
                env.working_directory.join(path)
            } else {
                path
            };
            let v = match std::fs::remove_dir(&path) {
                Ok(()) => Value::ok(Value::unit()),
                Err(e) => {
                    let msg = format!("Could not remove directory `{path_s}`. {e}");
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsCopyFile => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let src_path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let dest_path_s = match unwrap_path(&arg_values[1], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let src_path = PathBuf::from(&src_path_s);
            let src_path = if src_path.is_relative() {
                env.working_directory.join(src_path)
            } else {
                src_path
            };
            let dest_path = PathBuf::from(&dest_path_s);
            let dest_path = if dest_path.is_relative() {
                env.working_directory.join(dest_path)
            } else {
                dest_path
            };
            let v = match std::fs::copy(&src_path, &dest_path) {
                Ok(_) => Value::ok(Value::unit()),
                Err(e) => {
                    let msg = format!("Could not copy `{src_path_s}` to `{dest_path_s}`. {e}");
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsReadFile => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let orig_path = PathBuf::from(path_s.clone());
            let path = if orig_path.is_relative() {
                env.working_directory.join(&orig_path)
            } else {
                orig_path.clone()
            };

            let v = match std::fs::read_to_string(&path) {
                Ok(s) => Value::ok(Value::new(Value_::String(s))),
                Err(e) => {
                    let reason = match e.kind() {
                        std::io::ErrorKind::NotFound => "No such file".to_owned(),
                        std::io::ErrorKind::PermissionDenied => "Permission denied".to_owned(),
                        std::io::ErrorKind::IsADirectory => "Is a directory".to_owned(),
                        kind => format!("{kind}"),
                    };
                    let msg = if orig_path.is_relative() {
                        format!(
                            "Could not read `{path_s}` (relative to `{}`). {reason}.",
                            env.working_directory.display()
                        )
                    } else {
                        format!("Could not read `{path_s}`. {reason}.")
                    };
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsReadFileBytes => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let orig_path = PathBuf::from(path_s.clone());
            let path = if orig_path.is_relative() {
                env.working_directory.join(&orig_path)
            } else {
                orig_path.clone()
            };

            let v = match std::fs::read(&path) {
                Ok(bytes) => {
                    let items = bytes
                        .into_iter()
                        .map(|b| Value::new(Value_::Int(b as i64)))
                        .collect();
                    Value::ok(Value::new(Value_::List {
                        items,
                        elem_type: Type::int(),
                    }))
                }
                Err(e) => {
                    let reason = match e.kind() {
                        std::io::ErrorKind::NotFound => "No such file".to_owned(),
                        std::io::ErrorKind::PermissionDenied => "Permission denied".to_owned(),
                        std::io::ErrorKind::IsADirectory => "Is a directory".to_owned(),
                        kind => format!("{kind}"),
                    };
                    let msg = if orig_path.is_relative() {
                        format!(
                            "Could not read `{path_s}` (relative to `{}`). {reason}.",
                            env.working_directory.display()
                        )
                    } else {
                        format!("Could not read `{path_s}`. {reason}.")
                    };
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::FsRemoveFile => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(&arg_values[0], env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let path = PathBuf::from(&path_s);
            let path = if path.is_relative() {
                env.working_directory.join(path)
            } else {
                path
            };
            let v = match std::fs::remove_file(&path) {
                Ok(()) => Value::ok(Value::unit()),
                Err(e) => {
                    let msg = format!("Could not remove file `{path_s}`. {e}");
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ReflectCheckSnippet => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let snippet =
                check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;

            let path_s = match unwrap_path(&arg_values[1], env) {
                Ok(s) => s,
                Err(msg) => {
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[1].clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let v = check_snippet(snippet, PathBuf::from(path_s), env);
            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ReflectLex => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let src = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let path = Rc::new(PathBuf::from("__snippet"));
            let vfs_path = env.vfs.insert(Rc::clone(&path), src.clone());

            let (mut token_stream, _lex_errors) = lex::lex(&vfs_path, src);

            let mut items = rpds::Vector::new();
            while let Some(token) = token_stream.pop() {
                for (pos, comment_str) in &token.preceding_comments {
                    items.push_back_mut(as_int_str_tuple(pos.start_offset as i64, comment_str));
                }

                items.push_back_mut(as_int_str_tuple(
                    token.position.start_offset as i64,
                    token.text,
                ));
            }

            for (pos, comment_str) in &token_stream.trailing_comments {
                items.push_back_mut(as_int_str_tuple(pos.start_offset as i64, comment_str));
            }

            let v = Value_::List {
                items,
                elem_type: Type::Tuple(vec![Type::int(), Type::string()]),
            };
            if expr_value_is_used {
                env.push_value(Value::new(v));
            }
        }
        BuiltInFunctionKind::ReflectDocComment => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let namespace = match arg_values[0].as_ref() {
                Value_::Namespace { ns_info, .. } => ns_info,
                _ => {
                    let message = format_type_error(
                        &TypeName {
                            text: "Namespace".into(),
                        },
                        &arg_values[0],
                        env,
                    );
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message,
                        }),
                    ));
                }
            };

            let target_name = check_string(&arg_values[1], &arg_positions[1], saved_values, env)?;

            let ns = namespace.borrow();

            let mut ret_value = Value::none();
            for (name, value) in &ns.values {
                if *name.text == *target_name {
                    if let Some(doc_comment_text) = value.doc_comment() {
                        ret_value = Value::some(Value::new(Value_::String(doc_comment_text)));
                    }
                    break;
                }
            }

            if expr_value_is_used {
                env.push_value(ret_value);
            }
        }
        BuiltInFunctionKind::ReflectDocCommentForType => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let name = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let v = match env.types.get(&TypeName::from(name)) {
                Some(ty) => {
                    let doc_comment: Option<String> = match &ty.def {
                        TypeDef::BuiltIn(_, struct_info) => {
                            struct_info.as_ref().and_then(|si| si.doc_comment.clone())
                        }
                        TypeDef::Enum(enum_info) => enum_info.doc_comment.clone(),
                        TypeDef::Struct(struct_info) => struct_info.doc_comment.clone(),
                    };

                    match doc_comment {
                        Some(s) => Value::some(Value::new(Value_::String(s))),
                        None => Value::none(),
                    }
                }
                None => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ReflectDocCommentForMethod => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let type_name =
                check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;
            let method_name = check_string(&arg_values[1], &arg_positions[1], saved_values, env)?;

            let v = match env.types.get(&TypeName::from(type_name)) {
                Some(type_def_and_methods) => {
                    match type_def_and_methods
                        .methods
                        .get(&SymbolName::from(method_name.as_str()))
                    {
                        Some(method_info) => match method_info.fun_info() {
                            Some(fun_info) => match &fun_info.doc_comment {
                                Some(s) => Value::some(Value::new(Value_::String(s.clone()))),
                                None => Value::none(),
                            },
                            None => Value::none(),
                        },
                        None => Value::none(),
                    }
                }
                None => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ReflectSourceForFun => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let Value_::Namespace { ns_info, .. } = arg_values[0].as_ref() else {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                let message = format_type_error(
                    &TypeName {
                        text: "Namespace".into(),
                    },
                    &arg_values[0],
                    env,
                );
                return Err((
                    RestoreValues(saved_values),
                    EvalError::Exception(ExceptionInfo {
                        position: arg_positions[0].clone(),
                        message,
                    }),
                ));
            };

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let name = check_string(&arg_values[1], &arg_positions[1], saved_values, env)?;

            let namespace_info = ns_info.borrow();
            let v = match namespace_info.values.get(&SymbolName::from(name.as_str())) {
                Some(ns_value) => {
                    let fun_info = match ns_value.as_ref() {
                        Value_::Fun { fun_info, .. } => Some(fun_info),
                        Value_::Closure(_, fun_info, ..) => Some(fun_info),
                        Value_::BuiltInFunction(_, fun_info, _) => fun_info.as_ref(),
                        _ => None,
                    };

                    let src =
                        fun_info.and_then(|fi| env.vfs.pos_src(&fi.pos).map(|s| s.to_owned()));

                    match src {
                        Some(s) => Value::some(Value::new(Value_::String(s))),
                        None => Value::none(),
                    }
                }
                None => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ReflectSourceForMethod => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let type_name =
                check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;
            let method_name = check_string(&arg_values[1], &arg_positions[1], saved_values, env)?;

            let mut v = Value::none();
            if let Some(ty) = env.types.get(&TypeName::from(type_name)) {
                if let Some(meth_info) = ty.methods.get(&SymbolName {
                    text: method_name.as_str().into(),
                }) {
                    if let Some(src) = env.vfs.pos_src(&meth_info.pos) {
                        v = Value::some(Value::new(Value_::String(src.to_owned())));
                    }
                }
            }

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ReflectSourceForType => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![receiver_value.clone()];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }

            let name = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let v = match env.types.get(&TypeName::from(name)) {
                Some(ty) => {
                    let src: Option<String> = match &ty.def {
                        TypeDef::BuiltIn(_, Some(struct_info)) => {
                            env.vfs.pos_src(&struct_info.pos).map(|s| s.to_owned())
                        }
                        TypeDef::BuiltIn(_, None) => None,
                        TypeDef::Enum(enum_info) => {
                            env.vfs.pos_src(&enum_info.pos).map(|s| s.to_owned())
                        }
                        TypeDef::Struct(struct_info) => {
                            env.vfs.pos_src(&struct_info.pos).map(|s| s.to_owned())
                        }
                    };

                    match src {
                        Some(s) => Value::some(Value::new(Value_::String(s))),
                        None => Value::none(),
                    }
                }
                None => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::ReflectPreludeTypes => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut names = env
                .prelude_namespace
                .borrow()
                .types
                .keys()
                .map(|k| k.text.to_string())
                .collect::<Vec<_>>();
            names.sort();

            let items = names
                .into_iter()
                .map(|n| Value::new(Value_::String(n)))
                .collect::<rpds::Vector<_>>();

            let v = Value::new(Value_::List {
                items,
                elem_type: Type::string(),
            });

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInFunctionKind::RandomRandomInt => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut rng = rand::rng();
            let random_value: i64 = rng.random();

            if expr_value_is_used {
                env.push_value(Value::new(Value_::Int(random_value)));
            }
        }
        BuiltInFunctionKind::StringsEncode => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;
            let encoding = check_encoding(&arg_values[1], &arg_positions[1], saved_values, env)?;

            let units: Vec<i64> = match encoding {
                Encoding::Utf8 => s.bytes().map(i64::from).collect(),
                Encoding::Utf16 => s.encode_utf16().map(i64::from).collect(),
            };

            if expr_value_is_used {
                env.push_value(Value::new(Value_::List {
                    items: units
                        .into_iter()
                        .map(|i| Value::new(Value_::Int(i)))
                        .collect(),
                    elem_type: Type::int(),
                }));
            }
        }
        BuiltInFunctionKind::StringsDecode => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let units =
                check_int_list(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;
            let encoding = check_encoding(&arg_values[1], &arg_positions[1], saved_values, env)?;

            let decoded = match encoding {
                Encoding::Utf8 => units
                    .iter()
                    .map(|i| u8::try_from(*i).map_err(|_| *i))
                    .collect::<Result<Vec<_>, _>>()
                    .map_err(|i| format!("UTF-8 byte {i} is outside the range 0 to 255."))
                    .and_then(|bytes| String::from_utf8(bytes).map_err(|e| e.to_string())),
                Encoding::Utf16 => units
                    .iter()
                    .map(|i| u16::try_from(*i).map_err(|_| *i))
                    .collect::<Result<Vec<_>, _>>()
                    .map_err(|i| format!("UTF-16 code unit {i} is outside the range 0 to 65535."))
                    .and_then(|code_units| {
                        String::from_utf16(&code_units).map_err(|e| e.to_string())
                    }),
            };

            if expr_value_is_used {
                env.push_value(match decoded {
                    Ok(s) => Value::ok(Value::new(Value_::String(s))),
                    Err(msg) => Value::err(Value::new(Value_::String(msg))),
                });
            }
        }
        BuiltInFunctionKind::StringsFromCodepoint => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let Value_::Int(codepoint) = arg_values[0].as_ref() else {
                return Err((
                    RestoreValues(vec![arg_values[0].clone(), receiver_value.clone()]),
                    EvalError::Exception(ExceptionInfo {
                        position: arg_positions[0].clone(),
                        message: format_type_error(&Type::int(), &arg_values[0], env),
                    }),
                ));
            };

            if expr_value_is_used {
                let character = u32::try_from(*codepoint).ok().and_then(char::from_u32);
                env.push_value(match character {
                    Some(c) => Value::some(Value::new(Value_::String(c.to_string()))),
                    None => Value::none(),
                });
            }
        }
        BuiltInFunctionKind::TimeUnixtime => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let timestamp = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_secs() as i64;

            if expr_value_is_used {
                env.push_value(Value::new(Value_::Int(timestamp)));
            }
        }
        BuiltInFunctionKind::ReflectBuiltInFiles => {
            check_arity(
                kind,
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let items: rpds::Vector<Value> = BUILT_IN_FILES
                .iter()
                .map(|(name, _)| Value::new(Value_::String((*name).to_owned())))
                .collect();

            if expr_value_is_used {
                env.push_value(Value::new(Value_::List {
                    items,
                    elem_type: Type::string(),
                }));
            }
        }
    }

    Ok(())
}

fn check_snippet(src: &str, path: PathBuf, env: &Env) -> Value {
    let mut check_env = env
        .initial_state
        .as_ref()
        .map(|e| e.as_ref().clone())
        .unwrap_or_else(|| Env::new(IdGenerator::default(), Vfs::default()));

    let vfs_path = check_env.vfs.insert(Rc::new(path), src.to_owned());
    let (items, syntax_errors) = parse_toplevel_items(&vfs_path, src, &mut check_env.id_gen);

    let mut error_messages = rpds::Vector::new();
    for err in syntax_errors {
        error_messages.push_back_mut(Value::new(Value_::String(err.message().as_string())));
    }

    for Diagnostic {
        message, severity, ..
    } in check_toplevel_items(&vfs_path, &items, &check_env)
    {
        match severity {
            Severity::Warning => {}
            Severity::Error => {
                error_messages.push_back_mut(Value::new(Value_::String(message.as_string())));
            }
        }
    }

    if error_messages.is_empty() {
        Value::ok(Value::unit())
    } else {
        Value::err(Value::new(Value_::List {
            items: error_messages,
            elem_type: Type::string(),
        }))
    }
}

/// Evaluate a function call.
///
/// If we're calling a userland function, return the new stackframe to
/// evaluate next.
fn eval_call(
    env: &mut Env,
    expr_value_is_used: bool,
    caller_expr: Rc<Expression>,
    paren_args: &ParenthesizedArguments,
    session: &Session,
) -> Result<Option<StackFrame>, (RestoreValues, EvalError)> {
    let mut arg_values = vec![];
    let mut arg_positions = vec![];

    for arg in &paren_args.arguments {
        arg_values.push(
            env.pop_value()
                .expect("Popped an empty value for stack for call arguments"),
        );
        arg_positions.push(arg.expr.position.clone());
    }
    arg_values.reverse();
    let receiver_value = env
        .pop_value()
        .expect("Popped an empty value stack for call receiver");

    let stack_frame = env.current_frame_mut();

    match receiver_value.as_ref() {
        Value_::Closure(bindings, fun_info, _, closure_type_bindings) => {
            let mut bindings = bindings.clone();

            if fun_info.params.params.len() != arg_values.len() {
                let mut saved_values = vec![receiver_value.clone()];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }

                let message = ErrorMessage(vec![Text(format!(
                    "Closure expects {} argument{}, but got {}",
                    fun_info.params.params.len(),
                    if fun_info.params.params.len() == 1 {
                        ""
                    } else {
                        "s"
                    },
                    arg_values.len()
                ))]);
                return Err((
                    RestoreValues(saved_values),
                    EvalError::Exception(ExceptionInfo {
                        position: caller_expr.position.clone(),
                        message,
                    }),
                ));
            }

            let mut fun_subexprs = vec![];
            for expr in fun_info.body.exprs.iter().rev() {
                fun_subexprs.push((ExpressionState::NotEvaluated, Rc::clone(expr)));
            }

            let mut fun_bindings = FxHashMap::default();
            for (param, value) in fun_info.params.params.iter().zip(arg_values.iter()) {
                if !param.symbol.name.is_underscore() {
                    fun_bindings.insert(param.symbol.interned_id, value.clone());
                }
            }

            let mut type_bindings = closure_type_bindings.clone();
            for type_param in &fun_info.type_params {
                // TODO: compute the value of these type params properly.
                type_bindings.insert(type_param.name.clone(), Some(Type::Any));
            }

            bindings.push(BlockBindings {
                values: fun_bindings,
            });

            let namespace = env.get_or_create_namespace(&fun_info.pos.path);

            return Ok(Some(StackFrame {
                namespace,
                caller_pos: Some(caller_expr.position.clone()),
                caller_expr_id: Some(caller_expr.id),
                bindings: Bindings {
                    block_bindings: bindings,
                },
                type_bindings,
                bindings_next_block: vec![],
                exprs_to_eval: fun_subexprs,
                evalled_values: vec![Value::unit()],
                return_hint: fun_info.return_hint.clone(),
                enclosing_name: EnclosingSymbol::Closure,
                caller_uses_value: expr_value_is_used,
            }));
        }
        Value_::Fun {
            name_sym,
            fun_info: fi,
            ..
        } => {
            let FunInfo {
                params: ParenthesizedParameters { params, .. },
                body,
                ..
            } = fi.as_ref();
            // Calling a user-defined function.

            check_arity(
                &name_sym.name,
                &receiver_value,
                &caller_expr.position,
                params.len(),
                &arg_positions,
                &arg_values,
            )?;

            let enclosing_name = EnclosingSymbol::Fun(name_sym.as_ref().clone());
            let is_self_call = enclosing_name == stack_frame.enclosing_name;

            // For eval_up_to we're generally interested in the most recent
            // arguments, they tend to be the most relevant to the user.
            //
            // The only exception is self-recursive functions, where the
            // arguments at function entry are generally the most interesting.
            if !is_self_call && env.eval_up_to_active {
                env.prev_call_args.insert(
                    (name_sym.name.clone(), name_sym.position.path.to_path_buf()),
                    arg_values.to_vec(),
                );
            }

            let mut type_bindings = TypeVarEnv::default();
            for param_sym in &fi.type_params {
                // TODO: calculate the value of type parameters properly.
                type_bindings.insert(param_sym.name.clone(), Some(Type::Any));
            }

            check_param_types(
                env,
                &receiver_value,
                params,
                &arg_positions,
                &arg_values,
                &type_bindings,
            )?;

            let mut fun_subexprs = vec![];
            for expr in body.exprs.iter().rev() {
                fun_subexprs.push((ExpressionState::NotEvaluated, Rc::clone(expr)));
            }

            let mut fun_bindings = FxHashMap::default();
            for (param, value) in params.iter().zip(arg_values.iter()) {
                if !param.symbol.name.is_underscore() {
                    fun_bindings.insert(param.symbol.interned_id, value.clone());
                }
            }

            let namespace = env.get_or_create_namespace(&fi.pos.path);

            return Ok(Some(StackFrame {
                namespace,
                return_hint: fi.return_hint.clone(),
                caller_pos: Some(caller_expr.position.clone()),
                caller_expr_id: Some(caller_expr.id),
                enclosing_name,
                bindings: Bindings::new_with(fun_bindings),
                type_bindings,
                bindings_next_block: vec![],
                exprs_to_eval: fun_subexprs,
                evalled_values: vec![Value::unit()],
                caller_uses_value: expr_value_is_used,
            }));
        }
        Value_::BuiltInFunction(kind, _, _) => eval_built_in_call(
            env,
            *kind,
            &receiver_value,
            &caller_expr.position,
            &arg_positions,
            &arg_values,
            expr_value_is_used,
            &caller_expr.position,
            session,
        )?,
        Value_::EnumConstructor {
            type_name,
            variant_idx,
            ..
        } => {
            check_arity(
                type_name,
                &receiver_value,
                &caller_expr.position,
                1,
                &arg_positions,
                &arg_values,
            )?;

            let runtime_type = enum_value_runtime_type(
                env,
                type_name,
                *variant_idx,
                &Type::from_value(&arg_values[0]),
            )
            .unwrap_or(Type::no_value());

            let value = Value::new(Value_::EnumVariant {
                type_name: type_name.clone(),
                variant_idx: *variant_idx,
                // TODO: check type of arg_values[0] is compatible
                // with the declared type of the variant.
                payload: Some(Box::new(arg_values[0].clone())),
                runtime_type,
            });

            if expr_value_is_used {
                env.push_value(value);
            }
        }
        _ => {
            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let message = format_type_error(
                &TypeName {
                    text: "Function".into(),
                },
                &receiver_value,
                env,
            );
            return Err((
                RestoreValues(saved_values),
                EvalError::Exception(ExceptionInfo {
                    position: caller_expr.position.clone(),
                    message,
                }),
            ));
        }
    }

    Ok(None)
}

fn eval_assert(
    env: &mut Env,
    expr_value_is_used: bool,
    recv_expr: &Rc<Expression>,
) -> Result<(), (RestoreValues, EvalError)> {
    let receiver_value = env
        .pop_value()
        .expect("Popped an empty value stack for call receiver");

    // Unconditionally pop the LHS and RHS values, even if the assert
    // succeeds, so we maintain stack discipline.
    let subexpr_values = match binop_for_assert(recv_expr) {
        Some((_, kind, _)) => {
            let rhs_value = env
                .pop_value()
                .expect("Popped an empty value stack in assert");
            let lhs_value = env
                .pop_value()
                .expect("Popped an empty value stack in assert");

            Some((lhs_value, kind, rhs_value))
        }
        None => None,
    };

    if let Some(b) = receiver_value.as_rust_bool() {
        if !b {
            let message = match subexpr_values {
                Some((lhs_value, BinaryOperatorKind::Equal, rhs_value)) => {
                    // Convention: we the expected value is the RHS,
                    // so `assert(value == expected_value)`.
                    vec![
                        msgtext!("Expected "),
                        msgcode!("{}", rhs_value.display(env),),
                        msgtext!(" but got "),
                        msgcode!("{}", lhs_value.display(env),),
                        msgtext!("."),
                    ]
                }
                Some((lhs_value, kind, rhs_value)) => {
                    vec![
                        msgtext!("Assertion failed: "),
                        msgcode!(
                            "{} {} {}",
                            lhs_value.display(env),
                            kind.as_src(),
                            rhs_value.display(env),
                        ),
                        msgtext!("."),
                    ]
                }
                None => vec![msgtext!("Assertion failed.")],
            };

            return Err((
                RestoreValues(vec![receiver_value]),
                EvalError::AssertionFailed(recv_expr.position.clone(), ErrorMessage(message)),
            ));
        }
    } else {
        let message = format_type_error(
            &TypeName {
                text: "Bool".into(),
            },
            &receiver_value,
            env,
        );
        return Err((
            RestoreValues(vec![receiver_value]),
            EvalError::Exception(ExceptionInfo {
                position: recv_expr.position.clone(),
                message,
            }),
        ));
    }

    if expr_value_is_used {
        env.push_value(Value::unit());
    }

    Ok(())
}

/// Given an enum constructor, e.g. `Some`, return the function type
/// it represents (e.g. `T -> Option<T>` in this case).
fn enum_constructor_type(env: &Env, enum_info: &EnumInfo, payload_hint: &TypeHint) -> Type {
    let type_params = enum_info
        .type_params
        .iter()
        .map(|sym| sym.name.clone())
        .collect();

    let enum_type_param_names: HashSet<&TypeName> =
        enum_info.type_params.iter().map(|tp| &tp.name).collect();

    let arg_ty = if enum_type_param_names.contains(&payload_hint.sym.name) {
        // Enum variant payload is a generic type.
        Type::TypeParameter(payload_hint.sym.name.clone())
    } else {
        // Enum variant payload is a concrete type.
        Type::from_hint(payload_hint, &env.types, &env.stack.type_bindings()).unwrap_or_err_ty()
    };

    let type_args: Vec<Type> = enum_info
        .type_params
        .iter()
        .map(|tp| Type::TypeParameter(tp.name.clone()))
        .collect();

    let return_ = Type::UserDefined {
        kind: TypeDefKind::Enum,
        name: enum_info.name_sym.name.clone(),
        args: type_args,
    };

    Type::Fun {
        name_sym: None,
        type_params,
        params: vec![arg_ty],
        return_: Box::new(return_),
    }
}

fn enum_value_runtime_type(
    env: &Env,
    type_name: &TypeName,
    variant_idx: usize,
    payload_value_type: &Type,
) -> Option<Type> {
    let TypeDef::Enum(enum_info) = env.get_type_def(type_name)? else {
        return None;
    };

    let variant_info = enum_info.variants.get(variant_idx)?;

    if let Some(hint) = &variant_info.payload_hint {
        // If this variant has a payload whose type is a type
        // parameter, fill in that type argument accordingly.
        let mut args = vec![];
        for type_param in &enum_info.type_params {
            if type_param.name == hint.sym.name {
                args.push(payload_value_type.clone());
            } else {
                args.push(Type::no_value());
            }
        }

        Some(Type::UserDefined {
            kind: TypeDefKind::Enum,
            name: enum_info.name_sym.name.clone(),
            args,
        })
    } else {
        let args = vec![Type::no_value(); enum_info.type_params.len()];

        // This variant does not have a payload. Resolve all the
        // type parameters in this enum definition to NoValue.
        Some(Type::UserDefined {
            kind: TypeDefKind::Enum,
            name: enum_info.name_sym.name.clone(),
            args,
        })
    }
}

fn check_param_types(
    env: &Env,
    receiver_value: &Value,
    params: &[SymbolWithHint],
    arg_positions: &[Position],
    arg_values: &[Value],
    type_bindings: &TypeVarEnv,
) -> Result<(), (RestoreValues, EvalError)> {
    for (i, (param, arg_value)) in params.iter().zip(arg_values).enumerate() {
        if let Some(param_hint) = &param.hint {
            let param_ty = match Type::from_hint(param_hint, &env.types, type_bindings) {
                Ok(ty) => ty,
                Err(e) => {
                    return Err((
                        RestoreValues(vec![]),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[i].clone(),
                            message: ErrorMessage(vec![
                                msgtext!("Unbound type in hint: "),
                                msgcode!("{}", e),
                            ]),
                        }),
                    ));
                }
            };

            if let Err(msg) = check_type(arg_value, &param_ty, env) {
                let mut saved_values = vec![];
                saved_values.push(receiver_value.clone());
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }

                return Err((
                    RestoreValues(saved_values),
                    EvalError::Exception(ExceptionInfo {
                        position: arg_positions[i].clone(),
                        message: msg,
                    }),
                ));
            }
        }
    }

    Ok(())
}

/// Is the innermost pending work an assignment of the current method
/// call's result to `variable`?
///
/// This is `x = x.append(y)`, or `x = x.set(i, y).or_throw()` when
/// `via_or_throw` is true.
fn result_is_assigned_to(frame: &StackFrame, variable: &Symbol, via_or_throw: bool) -> bool {
    let mut pending = frame.exprs_to_eval.iter().rev().map(|(_, expr)| expr);

    if via_or_throw {
        let Some(Expression_::MethodCall(_, meth_name, paren_args)) =
            pending.next().map(|expr| &expr.expr_)
        else {
            return false;
        };
        if meth_name.name.as_str() != "or_throw" || !paren_args.arguments.is_empty() {
            return false;
        }
    }

    matches!(
        pending.next().map(|expr| &expr.expr_),
        Some(Expression_::Assign(dest, _)) if dest.interned_id == variable.interned_id
    )
}

/// Evaluate `x = x.append(y)` and `x = x.set(i, y).or_throw()` without
/// copying the list, if `x` holds the only reference to it.
///
/// The arguments must already be evaluated. Returns false, leaving
/// `env` unchanged, if the call needs to be evaluated normally.
///
/// `x` is updated before the assignment itself is evaluated, so we
/// require that nothing between the two can throw or observe `x`.
fn update_list_in_place(
    env: &mut Env,
    receiver_expr: &Expression,
    meth_name: &SymbolName,
    paren_args: &ParenthesizedArguments,
) -> bool {
    let Expression_::Variable(variable) = &receiver_expr.expr_ else {
        return false;
    };
    let is_set = match (meth_name.as_str(), paren_args.arguments.len()) {
        ("append", 1) => false,
        ("set", 2) => true,
        _ => return false,
    };
    if !result_is_assigned_to(env.current_frame(), variable, is_set) {
        return false;
    }

    // Eval-up-to can stop before the assignment, and can evaluate the
    // same expression repeatedly.
    if env.eval_up_to_expr_id.is_some() {
        return false;
    }

    let list_type_name = TypeName {
        text: "List".into(),
    };

    // The first call must be evaluated normally, so its arguments are
    // recorded for eval-up-to.
    if !env
        .prev_method_call_args
        .get(&list_type_name)
        .is_some_and(|calls| calls.contains_key(meth_name))
    {
        return false;
    }

    let get_method = |type_name: &TypeName, name: &SymbolName| {
        Some(&env.types.get(type_name)?.methods.get(name)?.kind)
    };
    let Some(MethodKind::BuiltinMethod(_, Some(built_in_info))) =
        get_method(&list_type_name, meth_name)
    else {
        return false;
    };
    if is_set {
        // A user-defined replacement for `Option::or_throw` might throw.
        let option_type_name = TypeName {
            text: "Option".into(),
        };
        match get_method(&option_type_name, &SymbolName::from("or_throw")) {
            Some(MethodKind::UserDefinedMethod(fun_info))
                if fun_info.pos.path == built_in_info.pos.path => {}
            _ => return false,
        }
    }

    let frame = env.current_frame_mut();
    let receiver_idx = frame.evalled_values.len() - paren_args.arguments.len() - 1;
    let receiver_value = &frame.evalled_values[receiver_idx];

    let Some(bound_value) = frame
        .bindings
        .block_bindings
        .iter_mut()
        .rev()
        .find_map(|block| block.values.get_mut(&variable.interned_id))
    else {
        return false;
    };

    // The variable may have been reassigned while evaluating the
    // arguments. If it wasn't, a uniquely owned list has two
    // references: the variable and the value stack.
    if !Rc::ptr_eq(&bound_value.0, &receiver_value.0) || Rc::strong_count(&bound_value.0) != 2 {
        return false;
    }

    let Value_::List { items, .. } = receiver_value.as_ref() else {
        return false;
    };
    let index = if is_set {
        let Value_::Int(i) = frame.evalled_values[receiver_idx + 1].as_ref() else {
            return false;
        };
        match usize::try_from(*i) {
            Ok(i) if i < items.len() => Some(i),
            _ => return false,
        }
    } else {
        None
    };

    let new_item = frame
        .evalled_values
        .pop()
        .expect("Value stack should contain the method arguments");
    frame.evalled_values.truncate(receiver_idx);

    let Some(Value_::List { items, elem_type }) = Rc::get_mut(&mut bound_value.0) else {
        unreachable!("The variable should hold the only reference to a list")
    };
    *elem_type = Type::from_value(&new_item);
    match index {
        Some(index) => {
            items.set_mut(index, new_item);
        }
        None => items.push_back_mut(new_item),
    }

    let result = bound_value.clone();
    env.push_value(if is_set { Value::some(result) } else { result });
    true
}

/// Evaluate a method call.
///
/// If we're calling a userland method, return the new stackframe to
/// evaluate next.
fn eval_method_call(
    env: &mut Env,
    expr_value_is_used: bool,
    caller_expr: Rc<Expression>,
    meth_name: &Symbol,
    paren_args: &ParenthesizedArguments,
) -> Result<Option<StackFrame>, (RestoreValues, EvalError)> {
    let mut arg_values: Vec<Value> = Vec::with_capacity(paren_args.arguments.len());
    let mut arg_positions: Vec<Position> = Vec::with_capacity(paren_args.arguments.len());
    for arg in &paren_args.arguments {
        arg_values.push(
            env.pop_value()
                .expect("Popped an empty value for stack for method call arguments."),
        );
        arg_positions.push(arg.expr.position.clone());
    }
    arg_values.reverse();
    let receiver_value = env
        .pop_value()
        .expect("Popped an empty value stack for method call receiver.");

    let receiver_type_name = type_representation(&receiver_value);

    let prev_meth_calls_for_ty = env
        .prev_method_call_args
        .entry(receiver_type_name.clone())
        .or_default();

    if !prev_meth_calls_for_ty.contains_key(&meth_name.name) {
        prev_meth_calls_for_ty.insert(
            meth_name.name.clone(),
            (receiver_value.clone(), arg_values.clone()),
        );
    }

    let Some(receiver_type_and_methods) = env.types.get(&receiver_type_name) else {
        let mut saved_values = vec![receiver_value.clone()];
        for value in arg_values.iter().rev() {
            saved_values.push(value.clone());
        }

        return Err((
            RestoreValues(saved_values),
            EvalError::Exception(ExceptionInfo {
                position: meth_name.position.clone(),
                message: ErrorMessage(vec![Text(format!(
                    "No methods defined on `{receiver_type_name}`."
                ))]),
            }),
        ));
    };

    let Some(receiver_method) = receiver_type_and_methods.methods.get(&meth_name.name) else {
        let mut saved_values = vec![receiver_value.clone()];
        for value in arg_values.iter().rev() {
            saved_values.push(value.clone());
        }

        return Err((
            RestoreValues(saved_values),
            EvalError::Exception(ExceptionInfo {
                position: meth_name.position.clone(),
                message: ErrorMessage(vec![
                    msgcode!("{}", receiver_value.display(env)),
                    msgtext!(" has type "),
                    msgcode!("{}", receiver_type_name),
                    msgtext!(" which has no method named "),
                    msgcode!("{}", meth_name.name),
                    msgtext!("."),
                ]),
            }),
        ));
    };

    let fun_info = match &receiver_method.kind {
        MethodKind::BuiltinMethod(kind, _) => {
            eval_built_in_method_call(
                env,
                *kind,
                &receiver_value,
                &caller_expr.position,
                &arg_positions,
                &arg_values,
                expr_value_is_used,
            )?;
            return Ok(None);
        }
        MethodKind::UserDefinedMethod(fun_info) => fun_info,
    };

    let mut method_subexprs = vec![];
    for expr in fun_info.body.exprs.iter().rev() {
        method_subexprs.push((ExpressionState::NotEvaluated, Rc::clone(expr)));
    }

    // TODO: use a fully qualified method name here?
    check_arity(
        &meth_name.name,
        &receiver_value,
        &caller_expr.position,
        fun_info.params.params.len(),
        &arg_positions,
        &arg_values,
    )?;

    // TODO: check for duplicate parameter names.
    // TODO: parameter names must not clash with the receiver name.
    let mut fun_bindings: FxHashMap<InternedSymbolId, Value> = FxHashMap::default();
    for (param, value) in fun_info.params.params.iter().zip(arg_values.iter()) {
        fun_bindings.insert(param.symbol.interned_id, value.clone());
    }
    fun_bindings.insert(receiver_method.receiver_sym.interned_id, receiver_value);

    let mut type_bindings = TypeVarEnv::default();
    for type_param in &fun_info.type_params {
        // TODO: compute the value of these type params properly.
        type_bindings.insert(type_param.name.clone(), Some(Type::Any));
    }

    let return_hint = fun_info.return_hint.clone();

    let namespace_path = Rc::clone(&fun_info.pos.path);
    let namespace = env.get_or_create_namespace(&namespace_path);

    Ok(Some(StackFrame {
        namespace,
        return_hint,
        enclosing_name: EnclosingSymbol::Method(receiver_type_name, meth_name.clone()),
        caller_pos: Some(caller_expr.position.clone()),
        caller_expr_id: Some(caller_expr.id),
        bindings: Bindings::new_with(fun_bindings),
        type_bindings,
        bindings_next_block: vec![],
        exprs_to_eval: method_subexprs,
        evalled_values: vec![Value::unit()],
        caller_uses_value: expr_value_is_used,
    }))
}

fn unwrap_path(value: &Value, env: &Env) -> Result<String, ErrorMessage> {
    let Value_::Struct {
        type_name, fields, ..
    } = value.as_ref()
    else {
        return Err(format_type_error(
            &TypeName {
                text: "Path".into(),
            },
            value,
            env,
        ));
    };

    if type_name.as_str() != "Path" {
        return Err(format_type_error(
            &TypeName {
                text: "Path".into(),
            },
            value,
            env,
        ));
    }

    let Some((field_name, field_value)) = fields.first() else {
        return Err(ErrorMessage(vec![Text(
            "Malformed `Path` struct (expected some fields).".to_owned(),
        )]));
    };
    if field_name.as_str() != "p" {
        return Err(ErrorMessage(vec![Text(format!(
            "Malformed `Path` struct (expected a field named `p`, got `{field_name}`).",
        ))]));
    }

    match field_value.as_ref() {
        Value_::String(s) => Ok(s.clone()),
        _ => Err(ErrorMessage(vec![Text(format!(
            "Malformed `Path` struct (expected `p` to contain a string, got `{}`).",
            field_value.display(env),
        ))])),
    }
}

fn eval_built_in_method_call(
    env: &mut Env,
    kind: BuiltInMethodKind,
    receiver_value: &Value,
    receiver_pos: &Position,
    arg_positions: &[Position],
    arg_values: &[Value],
    expr_value_is_used: bool,
) -> Result<(), (RestoreValues, EvalError)> {
    match kind {
        BuiltInMethodKind::DictGet => {
            check_arity(
                "Dict::get",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let expected_key =
                check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;

            match receiver_value.as_ref() {
                Value_::Dict { items, .. } => {
                    let value = match items.get(expected_key) {
                        Some(found_value) => Value::some(found_value.clone()),
                        None => Value::none(),
                    };

                    if expr_value_is_used {
                        env.push_value(value);
                    }
                }
                _ => {
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Dict".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::DictItems => {
            check_arity(
                "Dict::items",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::Dict { items, value_type } => {
                    let mut list_items_rust = vec![];
                    for (item_key, item_value) in items.iter() {
                        list_items_rust.push((item_key.clone(), item_value.clone()));
                    }

                    list_items_rust.sort_by_key(|(k, _v)| k.clone());

                    let mut list_items = rpds::Vector::new();
                    for (item_key, item_value) in list_items_rust.iter() {
                        let key_str = Value::new(Value_::String(item_key.clone()));
                        let tuple_items = vec![key_str, item_value.clone()];

                        let tuple = Value::new(Value_::Tuple {
                            items: tuple_items,
                            item_types: vec![Type::string(), value_type.clone()],
                        });
                        list_items.push_back_mut(tuple);
                    }

                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::List {
                            items: list_items,
                            elem_type: Type::Tuple(vec![Type::string(), value_type.clone()]),
                        }));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Dict".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::DictLen => {
            check_arity(
                "Dict::len",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::Dict { items, .. } => {
                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::Int(items.size() as i64)));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Dict".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::DictRemove => {
            check_arity(
                "Dict::remove",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let key_to_remove =
                check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;

            match receiver_value.as_ref() {
                Value_::Dict { items, value_type } => {
                    let items = items.remove(key_to_remove);

                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::Dict {
                            items,
                            value_type: value_type.clone(),
                        }));
                    }
                }
                _ => {
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Dict".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::DictSet => {
            check_arity(
                "Dict::set",
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let key_to_insert =
                check_string(&arg_values[0], &arg_positions[0], saved_values.clone(), env)?;
            let value_to_insert = &arg_values[1];

            match receiver_value.as_ref() {
                Value_::Dict { items, .. } => {
                    let items = items.insert(key_to_insert.clone(), value_to_insert.clone());

                    if expr_value_is_used {
                        // TODO: check that the new value has the same
                        // type as the existing dict values.
                        let value_type = Type::from_value(&arg_values[1]);

                        env.push_value(Value::new(Value_::Dict { items, value_type }));
                    }
                }
                _ => {
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Dict".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::FloatCeil => {
            check_arity(
                "Float::ceil",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::Float(f) => {
                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::Int(f.ceil() as i64)));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Float".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::FloatFloor => {
            check_arity(
                "Float::floor",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::Float(f) => {
                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::Int(f.floor() as i64)));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Float".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::FloatPow => {
            check_arity(
                "Float::pow",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            match (receiver_value.as_ref(), arg_values[0].as_ref()) {
                (Value_::Float(f), Value_::Float(exponent)) => {
                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::Float(f.powf(*exponent))));
                    }
                }
                (_, Value_::Float(_)) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Float".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
                (_, _) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "Float".into(),
                                },
                                &arg_values[0],
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::IntAsFloat => {
            check_arity(
                "Int::as_float",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::Int(i) => {
                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::Float(*i as f64)));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName { text: "Int".into() },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::ListAppend => {
            check_arity(
                "List::append",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::List { items, .. } => {
                    let new_items = items.push_back(arg_values[0].clone());

                    if expr_value_is_used {
                        let elem_type = Type::from_value(&arg_values[0]);

                        // TODO: check that the new value has the same
                        // type as the existing list items.
                        env.push_value(Value::new(Value_::List {
                            items: new_items,
                            elem_type,
                        }));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "List".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::ListContains => {
            check_arity(
                "List::contains",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let needle = &arg_values[0];
            match receiver_value.as_ref() {
                Value_::List { items, .. } => {
                    let mut present = false;
                    for item in items {
                        if item == needle {
                            present = true;
                            break;
                        }
                    }

                    if expr_value_is_used {
                        env.push_value(Value::bool(present));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "List".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::ListGet => {
            check_arity(
                "List::get",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            match (receiver_value.as_ref(), arg_values[0].as_ref()) {
                (Value_::List { items, .. }, Value_::Int(i)) => {
                    let v = if *i >= items.len() as i64 || *i < 0 {
                        Value::none()
                    } else {
                        Value::some(items.get(*i as usize).unwrap().clone())
                    };

                    if expr_value_is_used {
                        env.push_value(v);
                    }
                }
                (_, Value_::Int(_)) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "List".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
                (_, _) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message: format_type_error(
                                &TypeName { text: "Int".into() },
                                &arg_values[0],
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::ListLen => {
            check_arity(
                "List::len",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::List { items, .. } => {
                    if expr_value_is_used {
                        env.push_value(Value::new(Value_::Int(items.len() as i64)));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "List".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::ListReverse => {
            check_arity(
                &SymbolName {
                    text: "List::reverse".into(),
                },
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            match receiver_value.as_ref() {
                Value_::List { items, elem_type } => {
                    if expr_value_is_used {
                        let new_items: rpds::Vector<Value> = items.iter().rev().cloned().collect();
                        env.push_value(Value::new(Value_::List {
                            items: new_items,
                            elem_type: elem_type.clone(),
                        }));
                    }
                }
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "List".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            }
        }
        BuiltInMethodKind::ListSet => {
            check_arity(
                "List::set",
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let (items, index) = match (receiver_value.as_ref(), arg_values[0].as_ref()) {
                (Value_::List { items, .. }, Value_::Int(index)) => (items, *index),
                (_, arg) => {
                    let (expected, value, position) = if matches!(arg, Value_::Int(_)) {
                        ("List", receiver_value, receiver_pos)
                    } else {
                        ("Int", &arg_values[0], &arg_positions[0])
                    };
                    return Err((
                        RestoreValues(vec![
                            arg_values[1].clone(),
                            arg_values[0].clone(),
                            receiver_value.clone(),
                        ]),
                        EvalError::Exception(ExceptionInfo {
                            position: position.clone(),
                            message: format_type_error(expected, value, env),
                        }),
                    ));
                }
            };

            if expr_value_is_used {
                let value = &arg_values[1];
                let updated = usize::try_from(index)
                    .ok()
                    .and_then(|index| items.set(index, value.clone()));
                env.push_value(match updated {
                    Some(items) => Value::some(Value::new(Value_::List {
                        items,
                        elem_type: Type::from_value(value),
                    })),
                    None => Value::none(),
                });
            }
        }
        BuiltInMethodKind::ListSlice => {
            check_arity(
                "List::slice",
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let (items, elem_type) = match receiver_value.as_ref() {
                Value_::List { items, elem_type } => (items, elem_type),
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: format_type_error(
                                &TypeName {
                                    text: "List".into(),
                                },
                                receiver_value,
                                env,
                            ),
                        }),
                    ));
                }
            };

            let i_arg = match arg_values[0].as_ref() {
                Value_::Int(i) => *i,
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message: format_type_error(
                                &TypeName { text: "Int".into() },
                                &arg_values[0],
                                env,
                            ),
                        }),
                    ));
                }
            };
            let j_arg = match arg_values[1].as_ref() {
                Value_::Int(j) => *j,
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[1].clone(),
                            message: format_type_error(
                                &TypeName { text: "Int".into() },
                                &arg_values[1],
                                env,
                            ),
                        }),
                    ));
                }
            };

            let len = items.len() as i64;
            let j_adjusted = if j_arg < 0 { len + j_arg } else { j_arg };

            let start = i_arg.max(0).min(len) as usize;
            let end = j_adjusted.max(0).min(len) as usize;
            let end = end.max(start);

            if expr_value_is_used {
                let new_items: rpds::Vector<Value> = items
                    .iter()
                    .skip(start)
                    .take(end - start)
                    .cloned()
                    .collect();
                env.push_value(Value::new(Value_::List {
                    items: new_items,
                    elem_type: elem_type.clone(),
                }));
            }
        }
        BuiltInMethodKind::PathExists => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                "Path::exists",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(receiver_value, env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            if expr_value_is_used {
                let path = PathBuf::from(path_s);
                let path = if path.is_relative() {
                    env.working_directory.join(path)
                } else {
                    path
                };
                env.push_value(Value::bool(path.exists()));
            }
        }
        BuiltInMethodKind::PathInfo => {
            if env.enforce_sandbox {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::ForbiddenInSandbox(receiver_pos.clone()),
                ));
            }

            check_arity(
                "Path::info",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let path_s = match unwrap_path(receiver_value, env) {
                Ok(s) => s,
                Err(msg) => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                        saved_values.push(receiver_value.clone());
                    }
                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: receiver_pos.clone(),
                            message: msg,
                        }),
                    ));
                }
            };

            let orig_path = PathBuf::from(path_s.clone());
            let path = if orig_path.is_relative() {
                env.working_directory.join(&orig_path)
            } else {
                orig_path.clone()
            };

            let v = match std::fs::symlink_metadata(&path) {
                Ok(metadata) => {
                    let file_type = metadata.file_type();
                    let fields = vec![
                        (
                            SymbolName::from("is_file"),
                            Value::bool(file_type.is_file()),
                        ),
                        (
                            SymbolName::from("is_directory"),
                            Value::bool(file_type.is_dir()),
                        ),
                        (
                            SymbolName::from("is_symlink"),
                            Value::bool(file_type.is_symlink()),
                        ),
                        (
                            SymbolName::from("size"),
                            Value::new(Value_::Int(metadata.len() as i64)),
                        ),
                    ];
                    let info = Value::new(Value_::Struct {
                        type_name: TypeName {
                            text: "PathInfo".into(),
                        },
                        fields,
                        runtime_type: Type::UserDefined {
                            kind: TypeDefKind::Struct,
                            name: TypeName {
                                text: "PathInfo".into(),
                            },
                            args: vec![],
                        },
                    });
                    Value::ok(info)
                }
                Err(e) => {
                    let reason = match e.kind() {
                        std::io::ErrorKind::NotFound => "No such file or directory".to_owned(),
                        std::io::ErrorKind::PermissionDenied => "Permission denied".to_owned(),
                        kind => format!("{kind}"),
                    };
                    let msg = if orig_path.is_relative() {
                        format!(
                            "Could not read info for `{path_s}` (relative to `{}`). {reason}.",
                            env.working_directory.display()
                        )
                    } else {
                        format!("Could not read info for `{path_s}`. {reason}.")
                    };
                    Value::err(Value::new(Value_::String(msg)))
                }
            };

            if expr_value_is_used {
                env.push_value(v);
            }
        }
        BuiltInMethodKind::StringAsFloat => {
            check_arity(
                "String::as_float",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(receiver_value, receiver_pos, saved_values, env)?;
            let value = match s.parse::<f64>() {
                Ok(parsed_float) => Value::some(Value::new(Value_::Float(parsed_float))),
                Err(_) => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(value);
            }
        }
        BuiltInMethodKind::StringAsInt => {
            check_arity(
                "String::as_int",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(receiver_value, receiver_pos, saved_values, env)?;
            let value = match s.parse::<i64>() {
                Ok(parsed_int) => Value::some(Value::new(Value_::Int(parsed_int))),
                Err(_) => Value::none(),
            };

            if expr_value_is_used {
                env.push_value(value);
            }
        }
        BuiltInMethodKind::StringChars => {
            check_arity(
                "String::chars",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(receiver_value, receiver_pos, saved_values, env)?;
            let mut items = rpds::Vector::new();
            for (_, c) in s.char_indices() {
                items.push_back_mut(Value::new(Value_::String(format!("{c}"))));
            }
            let chars_list = Value::new(Value_::List {
                items,
                elem_type: Type::string(),
            });

            if expr_value_is_used {
                env.push_value(chars_list);
            }
        }
        BuiltInMethodKind::StringIndexOf => {
            check_arity(
                "String::index_of",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let receiver_s = check_string(receiver_value, receiver_pos, saved_values.clone(), env)?;
            let arg_s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let mut value = Value::none();
            if let Some(needle_byte_offset) = receiver_s.find(arg_s) {
                for (i, (byte_offset, _)) in receiver_s.char_indices().enumerate() {
                    if byte_offset == needle_byte_offset {
                        value = Value::some(Value::new(Value_::Int(i as i64)));
                        break;
                    }
                }
            }

            if expr_value_is_used {
                env.push_value(value);
            }
        }
        BuiltInMethodKind::StringStartsWith => {
            check_arity(
                "String::starts_with",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let receiver_s = check_string(receiver_value, receiver_pos, saved_values.clone(), env)?;
            let arg_s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let value = Value::bool(receiver_s.starts_with(arg_s));
            if expr_value_is_used {
                env.push_value(value);
            }
        }
        BuiltInMethodKind::StringEndsWith => {
            check_arity(
                "String::ends_with",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let receiver_s = check_string(receiver_value, receiver_pos, saved_values.clone(), env)?;
            let arg_s = check_string(&arg_values[0], &arg_positions[0], saved_values, env)?;

            let value = Value::bool(receiver_s.ends_with(arg_s));
            if expr_value_is_used {
                env.push_value(value);
            }
        }
        BuiltInMethodKind::StringJoin => {
            check_arity(
                "String::join",
                receiver_value,
                receiver_pos,
                1,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let receiver_s = check_string(receiver_value, receiver_pos, saved_values.clone(), env)?;

            let items = &arg_values[0];
            let Value_::List { items, elem_type } = items.as_ref() else {
                return Err((
                    RestoreValues(saved_values.clone()),
                    EvalError::Exception(ExceptionInfo {
                        position: receiver_pos.clone(),
                        message: format_type_error(
                            &TypeName {
                                text: "List".into(),
                            },
                            receiver_value,
                            env,
                        ),
                    }),
                ));
            };

            if !is_subtype(elem_type, &Type::string()) {
                return Err((
                    RestoreValues(saved_values.clone()),
                    EvalError::Exception(ExceptionInfo {
                        position: arg_positions[0].clone(),
                        message: format_type_error("List<String>", &arg_values[0], env),
                    }),
                ));
            }

            let mut joined_str = String::new();
            for (i, item) in items.iter().enumerate() {
                let item_s = check_string(item, &arg_positions[0], saved_values.clone(), env)?;

                if i != 0 {
                    joined_str.push_str(receiver_s);
                }
                joined_str.push_str(item_s);
            }

            if expr_value_is_used {
                env.push_value(Value::new(Value_::String(joined_str)));
            }
        }
        BuiltInMethodKind::StringLen => {
            check_arity(
                "String::len",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(receiver_value, receiver_pos, saved_values, env)?;
            if expr_value_is_used {
                env.push_value(Value::new(Value_::Int(s.chars().count() as i64)));
            }
        }
        BuiltInMethodKind::StringLines => {
            check_arity(
                "String::lines",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(receiver_value, receiver_pos, saved_values, env)?;
            let lines = s
                .lines()
                .map(|line| Value::new(Value_::String(line.to_owned())))
                .collect::<rpds::Vector<_>>();

            let elem_type = if lines.is_empty() {
                Type::no_value()
            } else {
                Type::string()
            };

            if expr_value_is_used {
                env.push_value(Value::new(Value_::List {
                    items: lines,
                    elem_type,
                }));
            }
        }

        BuiltInMethodKind::StringSubstring => {
            check_arity(
                "String::substring",
                receiver_value,
                receiver_pos,
                2,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s_arg = check_string(receiver_value, receiver_pos, saved_values.clone(), env)?;
            let from_arg = match arg_values[0].as_ref() {
                Value_::Int(i) => i,
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[0].clone(),
                            message: format_type_error(
                                &TypeName { text: "Int".into() },
                                &arg_values[0],
                                env,
                            ),
                        }),
                    ));
                }
            };
            let to_arg = match arg_values[1].as_ref() {
                Value_::Int(i) => i,
                _ => {
                    let mut saved_values = vec![];
                    for value in arg_values.iter().rev() {
                        saved_values.push(value.clone());
                    }
                    saved_values.push(receiver_value.clone());

                    return Err((
                        RestoreValues(saved_values),
                        EvalError::Exception(ExceptionInfo {
                            position: arg_positions[1].clone(),
                            message: format_type_error(
                                &TypeName { text: "Int".into() },
                                &arg_values[1],
                                env,
                            ),
                        }),
                    ));
                }
            };

            if *from_arg < 0 {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                return Err((
                    RestoreValues(saved_values),
                    EvalError::Exception(ExceptionInfo {
                        position: arg_positions[0].clone(),
                        message: ErrorMessage(vec![
                            msgtext!("The first argument to "),
                            msgcode!("String::substring()"),
                            msgtext!(" must be greater than 0, but got {}.", from_arg),
                        ]),
                    }),
                ));
            }

            if from_arg > to_arg {
                let mut saved_values = vec![];
                for value in arg_values.iter().rev() {
                    saved_values.push(value.clone());
                }
                saved_values.push(receiver_value.clone());

                let s_len = s_arg.chars().count();
                return Err((
                    RestoreValues(saved_values),
                    EvalError::Exception(ExceptionInfo {
                        position: arg_positions[1].clone(),
                        message: ErrorMessage(vec![
                            msgtext!("The first argument ({}) to ", from_arg),
                            msgcode!("String::substring()"),
                            msgtext!(" cannot be greater than than the second ({}). ", to_arg),
                            msgtext!(
                                "The string itself is {} character{} long.",
                                s_len,
                                if s_len == 1 { "" } else { "s" }
                            ),
                        ]),
                    }),
                ));
            }

            if expr_value_is_used {
                env.push_value(Value::new(Value_::String(
                    s_arg
                        .chars()
                        .skip(*from_arg as usize)
                        .take((to_arg - from_arg) as usize)
                        .collect(),
                )));
            }
        }
        BuiltInMethodKind::StringToAsciiLowercase => {
            check_arity(
                "String::to_ascii_lowercase",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(receiver_value, receiver_pos, saved_values, env)?;
            if expr_value_is_used {
                env.push_value(Value::new(Value_::String(s.to_ascii_lowercase())));
            }
        }
        BuiltInMethodKind::StringToAsciiUppercase => {
            check_arity(
                "String::to_ascii_uppercase",
                receiver_value,
                receiver_pos,
                0,
                arg_positions,
                arg_values,
            )?;

            let mut saved_values = vec![];
            for value in arg_values.iter().rev() {
                saved_values.push(value.clone());
            }
            saved_values.push(receiver_value.clone());

            let s = check_string(receiver_value, receiver_pos, saved_values, env)?;
            if expr_value_is_used {
                env.push_value(Value::new(Value_::String(s.to_ascii_uppercase())));
            }
        }
    }

    Ok(())
}

/// Evaluate `outer_expr`. If it's a function call, return the new
/// stack frame.
fn eval_expr(
    env: &mut Env,
    session: &Session,
    outer_expr: Rc<Expression>,
    expr_state: &mut ExpressionState,
) -> Result<Option<StackFrame>, (RestoreValues, EvalError)> {
    let expr_position = &outer_expr.position;
    let expr_value_is_used = outer_expr.value_is_used;

    match &outer_expr.expr_ {
        Expression_::Match(scrutinee, cases) => match expr_state {
            ExpressionState::NotEvaluated => {
                env.push_expr_to_eval(
                    ExpressionState::PartiallyEvaluated(BlockState::WillRunBlock),
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(scrutinee));
            }
            ExpressionState::PartiallyEvaluated(_) => {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                eval_match_cases(env, expr_value_is_used, &scrutinee.position, cases)
                    .map_err(|e| (RestoreValues(vec![]), e))?;
            }
            ExpressionState::EvaluatedSubexpressions => {
                env.current_frame_mut().bindings.pop_block();
            }
        },
        Expression_::If(condition, ref then_body, ref else_body) => match expr_state {
            ExpressionState::NotEvaluated => {
                env.push_expr_to_eval(
                    ExpressionState::PartiallyEvaluated(BlockState::WillRunBlock),
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(condition));
            }
            ExpressionState::PartiallyEvaluated(_) => {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                eval_if(
                    env,
                    expr_value_is_used,
                    &condition.position,
                    then_body,
                    else_body.as_ref(),
                )?;
            }
            ExpressionState::EvaluatedSubexpressions => {
                env.current_frame_mut().bindings.pop_block();

                if expr_value_is_used && else_body.is_none() {
                    env.push_value(Value::unit());
                }
            }
        },
        Expression_::While(condition, ref body) => {
            match expr_state {
                ExpressionState::NotEvaluated => {
                    // Once we've evaluated the condition, we can consider evaluating the body.
                    env.push_expr_to_eval(
                        ExpressionState::PartiallyEvaluated(BlockState::WillRunBlock),
                        Rc::clone(&outer_expr),
                    );
                    // Evaluate the loop condition first.
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(condition));
                }
                ExpressionState::PartiallyEvaluated(block_state) => {
                    match block_state {
                        BlockState::WillRunBlock => {
                            // Evaluated condition, can possibly evaluate body.
                            eval_while_body(
                                env,
                                expr_value_is_used,
                                &condition.position,
                                Rc::clone(&outer_expr),
                                body,
                            )?;
                        }
                        BlockState::DoneRunBlock { values_on_entry: _ } => {
                            env.current_frame_mut().bindings.pop_block();

                            env.push_expr_to_eval(
                                ExpressionState::PartiallyEvaluated(BlockState::WillRunBlock),
                                Rc::clone(&outer_expr),
                            );
                            env.push_expr_to_eval(
                                ExpressionState::NotEvaluated,
                                Rc::clone(condition),
                            );
                        }
                        BlockState::NotBlock => unreachable!(),
                    }
                }
                ExpressionState::EvaluatedSubexpressions => {
                    // Done with loop.
                }
            }
        }
        Expression_::ForIn(sym, expr, body) => {
            match expr_state {
                ExpressionState::NotEvaluated => {
                    // The initial value of the loop index.
                    env.push_value(Value::new(Value_::Int(0)));

                    env.push_expr_to_eval(
                        ExpressionState::PartiallyEvaluated(BlockState::WillRunBlock),
                        Rc::clone(&outer_expr),
                    );

                    // First, we're going to evaluate the value
                    // that we want to iterate over.
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(expr));
                }
                ExpressionState::PartiallyEvaluated(block_state) => {
                    match block_state {
                        BlockState::WillRunBlock => {
                            eval_for_in(
                                env,
                                expr_value_is_used,
                                sym,
                                &expr.position,
                                Rc::clone(&outer_expr),
                                body,
                            )?;
                        }
                        BlockState::DoneRunBlock { values_on_entry: _ } => {
                            // Pop this iteration's bindings block, then
                            // schedule the next iteration.
                            env.current_frame_mut().bindings.pop_block();

                            env.push_expr_to_eval(
                                ExpressionState::PartiallyEvaluated(BlockState::WillRunBlock),
                                Rc::clone(&outer_expr),
                            );
                        }
                        BlockState::NotBlock => unreachable!(),
                    }
                }
                ExpressionState::EvaluatedSubexpressions => {
                    // Pop the terminal block pushed in `eval_for_in`.
                    // The loop's overall value is pushed by
                    // `eval_for_in` in the terminating branch.
                    env.current_frame_mut().bindings.pop_block();
                }
            }
        }
        Expression_::Try(try_body, _catch_sym, _catch_body) => match expr_state {
            ExpressionState::NotEvaluated => {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                eval_block(env, expr_value_is_used, try_body);
            }
            ExpressionState::PartiallyEvaluated(_) => {
                unreachable!("Try should not be in PartiallyEvaluated state");
            }
            ExpressionState::EvaluatedSubexpressions => {
                env.current_frame_mut().bindings.pop_block();
            }
        },
        Expression_::Return(expr) => {
            if expr_state.done_subexpressions() {
                // No more expressions to evaluate in this function, we're returning.
                let stack_frame = env.current_frame_mut();
                stack_frame.exprs_to_eval.clear();
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                if let Some(expr) = expr {
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(expr));
                } else {
                    // `return` is the same as `return Unit`.
                    env.push_value(Value::unit());
                }
            }
        }
        Expression_::Assign(variable, expr) => {
            if expr_state.done_subexpressions() {
                eval_assign(env, expr_value_is_used, variable)?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(expr));
            }
        }
        Expression_::AssignUpdate(variable, op, expr) => {
            if expr_state.done_subexpressions() {
                eval_assign_update(env, expr_value_is_used, expr_position, variable, *op)?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(expr));
            }
        }
        Expression_::Let(destination, hint, expr) => {
            if expr_state.done_subexpressions() {
                eval_let(env, expr_value_is_used, destination, &expr.position, hint)?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(expr));
            }
        }
        Expression_::IntLiteral(i) => {
            *expr_state = ExpressionState::EvaluatedSubexpressions;
            if expr_value_is_used {
                env.push_value(Value::new(Value_::Int(*i)));
            }
        }
        Expression_::FloatLiteral(f) => {
            *expr_state = ExpressionState::EvaluatedSubexpressions;
            if expr_value_is_used {
                env.push_value(Value::new(Value_::Float(f.into_inner())));
            }
        }
        Expression_::StringLiteral(s) => {
            *expr_state = ExpressionState::EvaluatedSubexpressions;
            if expr_value_is_used {
                env.push_value(Value::new(Value_::String(s.clone())));
            }
        }
        Expression_::ListLiteral(items) => {
            if expr_state.done_subexpressions() {
                let mut list_values: rpds::Vector<Value> = rpds::Vector::new();
                let mut element_type = Type::no_value();

                for _ in 0..items.len() {
                    let element = env
                        .pop_value()
                        .expect("Value stack should have sufficient items for the list literal");
                    // TODO: check that all elements are of a compatible type.
                    // [1, None] should be an error.
                    element_type = Type::from_value(&element);
                    list_values.push_back_mut(element);
                }

                if expr_value_is_used {
                    env.push_value(Value::new(Value_::List {
                        items: list_values,
                        elem_type: element_type,
                    }));
                }
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                for item in items.iter() {
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&item.expr));
                }
            }
        }
        Expression_::DictLiteral(item_exprs) => {
            if expr_state.done_subexpressions() {
                let mut items: rpds::HashTrieMap<String, Value> = rpds::HashTrieMap::new();
                let mut value_type = Type::no_value();

                for kv in item_exprs {
                    // The evaluated value of key-value pair.
                    let value_value = env
                        .pop_value()
                        .expect("Value stack should have sufficient items for the dict literal");

                    // TODO: check that all elements are of a compatible type.
                    // Dict[1 => 1, 2 => ""] should be a runtime error.
                    value_type = Type::from_value(&value_value);

                    let key_value = env
                        .pop_value()
                        .expect("Value stack should have sufficient items for the dict literal");

                    let key_str = check_string(
                        &key_value,
                        &kv.key.position,
                        // TODO: set saved_values properly here.
                        vec![],
                        env,
                    )?;

                    items.insert_mut(key_str.clone(), value_value);
                }

                if expr_value_is_used {
                    env.push_value(Value::new(Value_::Dict { items, value_type }));
                }
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                for kv in item_exprs.iter() {
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&kv.value));
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&kv.key));
                }
            }
        }
        Expression_::TupleLiteral(items) => {
            if expr_state.done_subexpressions() {
                let mut items_values: Vec<Value> = Vec::with_capacity(items.len());
                let mut item_types: Vec<Type> = Vec::with_capacity(items.len());

                for _ in 0..items.len() {
                    let element = env
                        .pop_value()
                        .expect("Value stack should have sufficient items for the tuple literal");

                    item_types.push(Type::from_value(&element));
                    items_values.push(element);
                }

                if expr_value_is_used {
                    env.push_value(Value::new(Value_::Tuple {
                        items: items_values,
                        item_types,
                    }));
                }
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                for item in items.iter() {
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(item));
                }
            }
        }
        Expression_::StructLiteral(type_sym, field_exprs) => {
            if expr_state.done_subexpressions() {
                eval_struct_value(
                    env,
                    &outer_expr.position,
                    expr_value_is_used,
                    type_sym.clone(),
                    field_exprs,
                )?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                for (_, field_expr) in field_exprs.iter() {
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(field_expr));
                }
            }
        }
        Expression_::Variable(name_sym) => {
            if let Some(value) = get_var(name_sym, env) {
                *expr_state = ExpressionState::EvaluatedSubexpressions;

                if expr_value_is_used {
                    env.push_value(value);
                }
            } else {
                let mut message = vec![
                    msgtext!("No such variable "),
                    msgcode!("{}", name_sym.name),
                    msgtext!("."),
                ];

                if let Some(closest_name) = most_similar_var(&name_sym.name, env) {
                    message.push(msgtext!(" Did you mean "));
                    message.push(msgcode!("{}", closest_name));
                    message.push(msgtext!(" instead?"));
                }

                return Err((
                    RestoreValues(vec![]),
                    EvalError::Exception(ExceptionInfo {
                        position: name_sym.position.clone(),
                        message: ErrorMessage(message),
                    }),
                ));
            }
        }
        Expression_::BinaryOperator(
            lhs,
            op @ BinaryOperatorSymbol {
                kind:
                    BinaryOperatorKind::Add
                    | BinaryOperatorKind::Subtract
                    | BinaryOperatorKind::Multiply
                    | BinaryOperatorKind::Divide
                    | BinaryOperatorKind::Modulo
                    | BinaryOperatorKind::Exponent
                    | BinaryOperatorKind::BitwiseAnd
                    | BinaryOperatorKind::BitwiseOr
                    | BinaryOperatorKind::LessThan
                    | BinaryOperatorKind::LessThanOrEqual
                    | BinaryOperatorKind::GreaterThan
                    | BinaryOperatorKind::GreaterThanOrEqual,
                ..
            },
            rhs,
        ) => {
            if expr_state.done_subexpressions() {
                eval_int_binop(
                    env,
                    expr_value_is_used,
                    expr_position,
                    &lhs.position,
                    &rhs.position,
                    op,
                )?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(rhs));
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(lhs));
            }
        }
        Expression_::BinaryOperator(
            lhs,
            op @ BinaryOperatorSymbol {
                kind:
                    BinaryOperatorKind::AddFloat
                    | BinaryOperatorKind::SubtractFloat
                    | BinaryOperatorKind::MultiplyFloat
                    | BinaryOperatorKind::DivideFloat
                    | BinaryOperatorKind::LessThanFloat
                    | BinaryOperatorKind::LessThanOrEqualFloat
                    | BinaryOperatorKind::GreaterThanFloat
                    | BinaryOperatorKind::GreaterThanOrEqualFloat,
                ..
            },
            rhs,
        ) => {
            if expr_state.done_subexpressions() {
                eval_float_binop(
                    env,
                    expr_value_is_used,
                    expr_position,
                    &lhs.position,
                    &rhs.position,
                    op,
                )?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(rhs));
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(lhs));
            }
        }
        Expression_::BinaryOperator(
            lhs,
            op @ BinaryOperatorSymbol {
                kind: BinaryOperatorKind::Equal | BinaryOperatorKind::NotEqual,
                ..
            },
            rhs,
        ) => {
            if expr_state.done_subexpressions() {
                eval_equality_binop(env, expr_value_is_used, op)
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(rhs));
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(lhs));
            }
        }
        Expression_::BinaryOperator(
            lhs,
            op @ BinaryOperatorSymbol {
                kind: BinaryOperatorKind::And | BinaryOperatorKind::Or,
                ..
            },
            rhs,
        ) => {
            if expr_state.done_subexpressions() {
                eval_boolean_binop(env, expr_value_is_used, &lhs.position, &rhs.position, op)?;
            } else {
                // TODO: do short-circuit evaluation of && and ||.
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(rhs));
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(lhs));
            }
        }
        Expression_::BinaryOperator(
            lhs,
            BinaryOperatorSymbol {
                kind: BinaryOperatorKind::StringConcat,
                ..
            },
            rhs,
        ) => {
            if expr_state.done_subexpressions() {
                eval_string_concat(env, expr_value_is_used, &lhs.position, &rhs.position)?;
            } else {
                // TODO: do short-circuit evaluation of && and ||.
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(rhs));
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(lhs));
            }
        }
        Expression_::FunLiteral(fun_info) => {
            *expr_state = ExpressionState::EvaluatedSubexpressions;

            if expr_value_is_used {
                let stack_frame = env.current_frame_mut();
                let bindings = stack_frame.bindings.block_bindings.clone();
                let type_bindings = env.stack.type_bindings();
                let runtime_type =
                    Type::from_fun_info(fun_info, &env.types, &type_bindings).unwrap_or_err_ty();

                env.push_value(Value::new(Value_::Closure(
                    bindings,
                    Rc::new(fun_info.clone()),
                    runtime_type,
                    type_bindings,
                )));
            }
        }
        Expression_::FunctionCall(receiver, paren_args) => match expr_state {
            ExpressionState::NotEvaluated => {
                env.push_expr_to_eval(
                    ExpressionState::PartiallyEvaluated(BlockState::NotBlock),
                    Rc::clone(&outer_expr),
                );

                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(receiver));
            }
            ExpressionState::PartiallyEvaluated(_) => {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                for arg in paren_args.arguments.iter().rev() {
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&arg.expr));
                }
            }
            ExpressionState::EvaluatedSubexpressions => {
                // Preserve the evaluated receiver and arguments in stack order
                // so failed calls can resume without reevaluating arguments.
                let values = &env.current_frame().evalled_values;
                let saved_values = values[values.len() - paren_args.arguments.len() - 1..].to_vec();
                match eval_call(
                    env,
                    expr_value_is_used,
                    Rc::clone(&outer_expr),
                    paren_args,
                    session,
                )
                .map_err(|(_, error)| (RestoreValues(saved_values), error))?
                {
                    Some(new_stack_frame) => {
                        return Ok(Some(new_stack_frame));
                    }
                    None => {}
                }
            }
        },
        Expression_::MethodCall(receiver_expr, meth_name, paren_args) => {
            if expr_state.done_subexpressions() {
                if update_list_in_place(env, receiver_expr, &meth_name.name, paren_args) {
                    return Ok(None);
                }

                let values = &env.current_frame().evalled_values;
                let saved_values = values[values.len() - paren_args.arguments.len() - 1..].to_vec();
                match eval_method_call(
                    env,
                    expr_value_is_used,
                    Rc::clone(&outer_expr),
                    meth_name,
                    paren_args,
                )
                .map_err(|(_, error)| (RestoreValues(saved_values), error))?
                {
                    Some(new_stack_frame) => {
                        return Ok(Some(new_stack_frame));
                    }
                    None => {}
                }
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );

                for arg in paren_args.arguments.iter().rev() {
                    env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&arg.expr));
                }
                // Push the receiver after arguments, so
                // we evaluate it before arguments.
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(receiver_expr));
            }
        }
        Expression_::DotAccess(recv, sym) => {
            if expr_state.done_subexpressions() {
                eval_dot_access(env, expr_value_is_used, sym, &recv.position)?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(recv));
            }
        }
        Expression_::NamespaceAccess(recv, sym) => {
            if expr_state.done_subexpressions() {
                eval_namespace_access(env, expr_value_is_used, sym, &recv.position)?;
            } else {
                env.push_expr_to_eval(
                    ExpressionState::EvaluatedSubexpressions,
                    Rc::clone(&outer_expr),
                );
                env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(recv));
            }
        }
        Expression_::Break => {
            *expr_state = ExpressionState::EvaluatedSubexpressions;
            eval_break(env, expr_value_is_used);
        }
        Expression_::Continue => {
            *expr_state = ExpressionState::EvaluatedSubexpressions;
            eval_continue(env);
        }
        Expression_::Parentheses(paren) => {
            env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&paren.expr));
        }
        Expression_::Invalid => {
            return Err((RestoreValues(vec![]),
                        (EvalError::Exception(ExceptionInfo { position: expr_position.clone(), message: ErrorMessage(vec![msgtext!("Tried to evaluate a syntactically invalid expression. Check your code parses correctly.")]) }))));
        }
        Expression_::Assert(expr) => {
            match expr_state {
                ExpressionState::NotEvaluated => match binop_for_assert(expr) {
                    Some((lhs, _, rhs)) => {
                        // Intercept evaluation of LHS and RHS, so we
                        // can show their values if we show an
                        // assertion failure message.

                        env.push_expr_to_eval(
                            ExpressionState::PartiallyEvaluated(BlockState::NotBlock),
                            Rc::clone(&outer_expr),
                        );

                        env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&rhs));
                        env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(&lhs));
                    }
                    None => {
                        env.push_expr_to_eval(
                            ExpressionState::EvaluatedSubexpressions,
                            Rc::clone(&outer_expr),
                        );

                        env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(expr));
                    }
                },
                ExpressionState::PartiallyEvaluated(_) => {
                    // Duplicate the LHS and RHS values.

                    let rhs_value = env
                        .pop_value()
                        .expect("Popped an empty value stack for RHS of binary operator");
                    let lhs_value = env
                        .pop_value()
                        .expect("Popped an empty value stack for LHS of binary operator");

                    env.push_value(lhs_value.clone());
                    env.push_value(rhs_value.clone());
                    env.push_value(lhs_value);
                    env.push_value(rhs_value);

                    env.push_expr_to_eval(
                        ExpressionState::EvaluatedSubexpressions,
                        Rc::clone(&outer_expr),
                    );

                    env.push_expr_to_eval(
                        ExpressionState::EvaluatedSubexpressions,
                        Rc::clone(expr),
                    );
                }
                ExpressionState::EvaluatedSubexpressions => {
                    eval_assert(env, expr_value_is_used, expr)?;
                }
            }
        }
    }

    Ok(None)
}

fn binop_for_assert(
    expr: &Rc<Expression>,
) -> Option<(Rc<Expression>, BinaryOperatorKind, Rc<Expression>)> {
    match &expr.expr_ {
        Expression_::BinaryOperator(lhs, op_sym, rhs) => {
            Some((Rc::clone(lhs), op_sym.kind, Rc::clone(rhs)))
        }
        _ => None,
    }
}

/// Start evaluation of the expressions in the current stack frame.
pub(crate) fn eval(env: &mut Env, session: &Session) -> Result<Value, EvalError> {
    if env.stack.0.len() == 1 && env.current_frame().exprs_to_eval.is_empty() {
        // We expect to evaluate a non-zero number of expressions, so
        // we have values pushed to the value stack. This isn't true
        // when running :resume at the toplevel, so return early.
        return Ok(Value::unit());
    }

    loop {
        if let Some((mut expr_state, outer_expr)) = env.current_frame_mut().exprs_to_eval.pop() {
            env.ticks += 1;

            if session.interrupted.load(Ordering::SeqCst) {
                session.interrupted.store(false, Ordering::SeqCst);
                restore_stack_frame(env, (expr_state, outer_expr), &[]);
                return Err(EvalError::Interrupted);
            }

            if let Some(tick_limit) = env.tick_limit {
                if env.ticks >= tick_limit {
                    let position = outer_expr.position.clone();
                    restore_stack_frame(env, (expr_state, outer_expr), &[]);
                    return Err(EvalError::ReachedTickLimit(position));
                }
            }
            if let Some(recursion_limit) = env.stack_limit {
                if env.stack.0.len() > recursion_limit {
                    let position = outer_expr.position.clone();
                    restore_stack_frame(env, (expr_state, outer_expr), &[]);
                    return Err(EvalError::ReachedStackLimit(position));
                }
            }

            if session.trace_exprs {
                println!("{:?}:\n  {:?}", expr_state, outer_expr.expr_,);
                println!(
                    "  Stack frame counts: exprs_to_eval:{} evalled_values:{}\n",
                    env.current_frame().exprs_to_eval.len(),
                    env.current_frame().evalled_values.len()
                );
            }

            // Print the whole call stack every 10,000 ticks if
            // profiling is enabled, for basic profiling.
            if env.ticks.is_multiple_of(10_000) && env.profile {
                for (i, frame) in env.stack.0.iter().enumerate() {
                    print!(
                        "{}{}",
                        if i == 0 { "" } else { " > " },
                        frame.enclosing_name
                    );
                }
                println!();
            }

            match eval_expr(env, session, Rc::clone(&outer_expr), &mut expr_state) {
                Err((RestoreValues(restore_values), eval_err)) => {
                    restore_stack_frame(env, (expr_state, Rc::clone(&outer_expr)), &restore_values);
                    return Err(eval_err);
                }
                Ok(Some(new_stack_frame)) => {
                    env.stack.0.push(new_stack_frame);
                    continue;
                }
                Ok(None) => {}
            }

            // If we've just finished evaluating the expression that
            // we were requested to stop at, return that value
            // immediately.
            //
            if env.eval_up_to_expr_id.is_some()
                && env.eval_up_to_expr_id.as_ref() == Some(&outer_expr.id)
            {
                if expr_state.done_subexpressions() {
                    let v = if let Some(value) = env.current_frame().evalled_values.last().cloned()
                    {
                        value
                    } else {
                        // TODO: this should probably be an Err() case.
                        Value::new(Value_::String(
                            "__ERROR: no expressions evaluated. This is a bug.".to_owned(),
                        ))
                    };

                    return Ok(v);
                }

                // `for x in y { z }` loops are a special case. We
                // want to evaluate `y`, enter the block, then stop
                // evaluation, so we know the first value of `x`.
                if matches!(outer_expr.expr_, Expression_::ForIn(_, _, _))
                    && matches!(expr_state, ExpressionState::PartiallyEvaluated(_))
                {
                    return Ok(Value::unit());
                }
            }
        } else {
            // No more expressions in this stack frame.
            if env.stack.0.len() == 1 {
                // Don't pop the outer scope: that's for the top level environment. We're done.
                break;
            }

            // Check that the value matches the return type.
            let return_value = env.pop_value().expect("Should have a value");

            let type_bindings = env.current_frame().type_bindings.clone();
            if let Some(return_hint) = &env.current_frame().return_hint {
                let err_pos = return_hint.position.clone();

                let return_ty = match Type::from_hint(return_hint, &env.types, &type_bindings) {
                    Ok(ty) => ty,
                    Err(e) => {
                        return Err(EvalError::Exception(ExceptionInfo {
                            position: err_pos,
                            message: ErrorMessage(vec![Text(e)]),
                        }));
                    }
                };

                if let Err(msg) = check_type(&return_value, &return_ty, env) {
                    env.push_value(return_value.clone());
                    return Err(EvalError::Exception(ExceptionInfo {
                        position: err_pos,
                        message: msg,
                    }));
                }
            }

            // We've just finished evaluating a call and we were
            // requested to stop at this call expression and return
            // that result.
            if env.current_frame().caller_expr_id.is_some()
                && env.eval_up_to_expr_id == env.current_frame().caller_expr_id
            {
                env.stack.0.pop();
                return Ok(return_value);
            }

            let caller_uses_value = env.current_frame().caller_uses_value;

            // Stack frame is now done.
            env.stack.0.pop();

            // The final evaluation result of the function
            // call should be used in the previous stack
            // frame.
            if caller_uses_value {
                env.push_value(return_value);
            }
        }
    }

    Ok(env
        .pop_value()
        .expect("Should have a value from the last expression"))
}

fn eval_block(env: &mut Env, expr_value_is_used: bool, block: &Block) {
    env.push_binding_block();

    let stack_frame = env.current_frame_mut();
    let bindings_next_block = std::mem::take(&mut stack_frame.bindings_next_block);
    for (sym, expr) in bindings_next_block {
        stack_frame.bindings.add_new(&sym, expr);
    }

    for expr in block.exprs.iter().rev() {
        env.push_expr_to_eval(ExpressionState::NotEvaluated, Rc::clone(expr));
    }

    // If this is an empty block, it should evaluate to Unit.
    if expr_value_is_used && block.exprs.is_empty() {
        env.push_value(Value::unit());
    }
}

fn eval_break(env: &mut Env, expr_value_is_used: bool) {
    // Pop all the currently evaluating expressions until we are no
    // longer inside the innermost loop.
    while let Some((expr_state, expr)) = env.current_frame_mut().exprs_to_eval.pop() {
        // `exprs_to_eval` contains all the expressions from the current block,
        // including those after the one currently being evaluated.
        //
        // Those later body expressions might themselves be loops, so ensure we
        // don't confuse them with the outer loop that we've partially
        // evaluated.
        if matches!(expr_state, ExpressionState::NotEvaluated) {
            continue;
        }

        match &expr.expr_ {
            Expression_::While(_, _) => {
                env.current_frame_mut()
                    .exprs_to_eval
                    .push((ExpressionState::EvaluatedSubexpressions, Rc::clone(&expr)));

                break;
            }
            Expression_::ForIn(_, _, _) => {
                // We're exiting the loop early, we need to follow the
                // pattern of `eval_for_in` and maintain stack
                // discipline for values pushed for the loop body.
                env.pop_value()
                    .expect("Value used by `for` should be present");
                env.pop_value()
                    .expect("Index used by `for` should be present");

                env.current_frame_mut()
                    .exprs_to_eval
                    .push((ExpressionState::EvaluatedSubexpressions, Rc::clone(&expr)));

                break;
            }
            _ => {
                // We're exiting a block that wasn't part of a loop
                // (i.e. a match case or an if/else block), so we
                // should pop the bindings block here too.
                if matches!(
                    expr_state,
                    ExpressionState::PartiallyEvaluated(BlockState::DoneRunBlock {
                        values_on_entry: _
                    })
                ) {
                    env.current_frame_mut().bindings.pop_block();
                }

                // TODO: this needs to clean up any items pushed to the value stack.
                // E.g. in `1 + break`.
            }
        }
    }

    // Loops always evaluate to unit.
    if expr_value_is_used {
        env.push_value(Value::unit());
    }
}

fn eval_continue(env: &mut Env) {
    // Pop all the currently evaluating expressions until we are back
    // at the loop.
    while let Some((expr_state, expr)) = env.current_frame_mut().exprs_to_eval.pop() {
        // `exprs_to_eval` contains all the expressions from the current block,
        // including those after the one currently being evaluated.
        //
        // Those later body expressions might themselves be loops, so ensure we
        // don't confuse them with the outer loop that we've partially
        // evaluated.
        if matches!(expr_state, ExpressionState::NotEvaluated) {
            continue;
        }

        match &expr.expr_ {
            Expression_::While(_, _) => {
                let ExpressionState::PartiallyEvaluated(BlockState::DoneRunBlock {
                    values_on_entry: vals_on_entry,
                }) = expr_state
                else {
                    unreachable!();
                };

                env.current_frame_mut()
                    .evalled_values
                    .truncate(vals_on_entry);
                env.push_expr_to_eval(expr_state, expr);

                break;
            }
            Expression_::ForIn(_, _, _) => {
                let ExpressionState::PartiallyEvaluated(BlockState::DoneRunBlock {
                    values_on_entry: vals_on_entry,
                }) = expr_state
                else {
                    unreachable!();
                };

                // Don't pop the list iteree value or current list
                // item from values, so +2.
                env.current_frame_mut()
                    .evalled_values
                    .truncate(vals_on_entry + 2);
                env.push_expr_to_eval(expr_state, expr);

                break;
            }
            _ => {}
        }
    }
}

fn eval_namespace_access(
    env: &mut Env,
    expr_value_is_used: bool,
    symbol: &Symbol,
    recv_pos: &Position,
) -> Result<(), (RestoreValues, EvalError)> {
    let recv_value = env
        .pop_value()
        .expect("Popped an empty value when evaluating namespace access");

    match recv_value.as_ref() {
        Value_::Namespace { ns_info, .. } => {
            let ns_info = ns_info.borrow();

            match ns_info.values.get(&symbol.name) {
                Some(v) => {
                    if !ns_info.exported_syms.contains(&symbol.name) {
                        return Err((
                            RestoreValues(vec![recv_value.clone()]),
                            EvalError::Exception(ExceptionInfo {
                                position: symbol.position.clone(),
                                message: ErrorMessage(vec![
                                    msgcode!("{}", symbol.name),
                                    msgtext!(" is not marked as "),
                                    msgcode!("public"),
                                    msgtext!(" in "),
                                    msgcode!(
                                        "{}",
                                        env.relative_to_project(&ns_info.abs_path).display()
                                    ),
                                    msgtext!(". "),
                                ]),
                            }),
                        ));
                    }

                    if expr_value_is_used {
                        env.push_value(v.clone());
                    }
                }
                None => {
                    return Err((
                        RestoreValues(vec![recv_value.clone()]),
                        EvalError::Exception(ExceptionInfo {
                            position: symbol.position.clone(),
                            message: ErrorMessage(vec![
                                msgtext!("Namespace "),
                                msgcode!(
                                    "{}",
                                    env.relative_to_project(&ns_info.abs_path).display()
                                ),
                                msgtext!(" does not contain a function named "),
                                msgcode!("{}", symbol.name),
                                msgtext!(". "),
                            ]),
                        }),
                    ));
                }
            }
        }
        _ => {
            return Err((
                RestoreValues(vec![recv_value.clone()]),
                EvalError::Exception(ExceptionInfo {
                    position: recv_pos.clone(),
                    message: format_type_error("namespace", &recv_value, env),
                }),
            ));
        }
    }

    Ok(())
}

fn eval_dot_access(
    env: &mut Env,
    expr_value_is_used: bool,
    symbol: &Symbol,
    recv_pos: &Position,
) -> Result<(), (RestoreValues, EvalError)> {
    let recv_value = env
        .pop_value()
        .expect("Popped an empty value when evaluating dot access");

    match recv_value.as_ref() {
        Value_::Struct { ref fields, .. } => {
            let mut found = false;

            for (field_name, field_value) in fields {
                if *field_name == symbol.name {
                    if expr_value_is_used {
                        env.push_value(field_value.clone());
                    }

                    found = true;
                    break;
                }
            }

            if !found {
                return Err((
                    RestoreValues(vec![recv_value]),
                    EvalError::Exception(ExceptionInfo {
                        position: symbol.position.clone(),
                        message: ErrorMessage(vec![Text(format!(
                            "This struct has no field named `{}`.",
                            symbol.name
                        ))]),
                    }),
                ));
            }
        }
        _ => {
            return Err((
                RestoreValues(vec![recv_value.clone()]),
                EvalError::Exception(ExceptionInfo {
                    position: recv_pos.clone(),
                    message: format_type_error("struct", &recv_value, env),
                }),
            ));
        }
    }

    Ok(())
}

fn eval_struct_value(
    env: &mut Env,
    outer_expr_pos: &Position,
    expr_value_is_used: bool,
    type_symbol: TypeSymbol,
    field_exprs: &[(Symbol, Rc<Expression>)],
) -> Result<(), (RestoreValues, EvalError)> {
    let Some(type_info) = env.get_type_def(&type_symbol.name) else {
        return Err((
            RestoreValues(vec![]),
            EvalError::Exception(ExceptionInfo {
                position: type_symbol.position.clone(),
                message: ErrorMessage(vec![Text(format!(
                    "No type exists named `{}`.",
                    type_symbol.name
                ))]),
            }),
        ));
    };
    let TypeDef::Struct(struct_info) = type_info.clone() else {
        let message = ErrorMessage(vec![Text(format!(
            "`{}` is not a struct, so it cannot be initialized with struct syntax.",
            type_symbol.name,
        ))]);

        return Err((
            RestoreValues(vec![]),
            EvalError::Exception(ExceptionInfo {
                position: type_symbol.position.clone(),
                message,
            }),
        ));
    };

    let type_params: HashSet<_> = struct_info.type_params.iter().map(|p| &p.name).collect();
    let mut type_arg_bindings = FxHashMap::default();

    let mut expected_fields_by_name = FxHashMap::default();
    for field_info in &struct_info.fields {
        expected_fields_by_name.insert(&field_info.sym.name, field_info.clone());
    }

    let mut fields = vec![];

    let type_bindings = env.current_frame().type_bindings.clone();
    for (field_sym, field_expr) in field_exprs {
        let field_value = env
            .pop_value()
            .expect("Value stack should have sufficient items for the struct literal");

        let Some(field_info) = expected_fields_by_name.remove(&field_sym.name) else {
            // TODO: this would be a good candidate for additional
            // positions, in this case the definition site of the
            // struct.
            let is_duplicate = struct_info
                .fields
                .iter()
                .any(|f| f.sym.name == field_sym.name);
            let message = if is_duplicate {
                ErrorMessage(vec![
                    msgtext!("Duplicate field "),
                    msgcode!("{}", field_sym.name),
                    msgtext!(" in struct literal."),
                ])
            } else {
                ErrorMessage(vec![Text(format!(
                    "`{}` does not have a field named `{}`.",
                    type_symbol.name, field_sym.name
                ))])
            };

            return Err((
                RestoreValues(vec![]), // TODO
                EvalError::Exception(ExceptionInfo {
                    position: field_sym.position.clone(),
                    message,
                }),
            ));
        };

        if type_params.contains(&field_info.hint.sym.name) {
            type_arg_bindings.insert(
                field_info.hint.sym.name.clone(),
                Type::from_value(&field_value),
            );
        }

        let expected_ty =
            Type::from_hint(&field_info.hint, &env.types, &type_bindings).unwrap_or_err_ty();
        if let Err(msg) = check_type(&field_value, &expected_ty, env) {
            return Err((
                RestoreValues(vec![]), // TODO
                EvalError::Exception(ExceptionInfo {
                    position: field_expr.position.clone(),
                    message: ErrorMessage(vec![Text(format!(
                        "Incorrect type for field: {}",
                        msg.as_string()
                    ))]),
                }),
            ));
        }

        fields.push((field_sym.name.clone(), field_value));
    }

    if !expected_fields_by_name.is_empty() {
        // TODO: print the missing field names too.
        let missing: Vec<_> = expected_fields_by_name
            .into_keys()
            .map(|sn| format!("`{}`", sn.text))
            .collect();
        let message = ErrorMessage(vec![Text(format!(
            "Missing fields from `{}`: {}.",
            type_symbol.name,
            missing.join(", ")
        ))]);

        return Err((
            RestoreValues(vec![]), // TODO
            EvalError::Exception(ExceptionInfo {
                position: outer_expr_pos.clone(),
                message,
            }),
        ));
    }

    let mut type_args = vec![];
    for type_param in &struct_info.type_params {
        let param_value = type_arg_bindings
            .get(&type_param.name)
            .cloned()
            .unwrap_or(Type::no_value());
        type_args.push(param_value);
    }

    let runtime_type = Type::UserDefined {
        kind: TypeDefKind::Struct,
        name: type_symbol.name.clone(),
        args: type_args,
    };

    if expr_value_is_used {
        env.push_value(Value::new(Value_::Struct {
            type_name: type_symbol.name,
            fields,
            runtime_type,
        }));
    }

    Ok(())
}

fn eval_match_cases(
    env: &mut Env,
    expr_value_is_used: bool,
    scrutinee_pos: &Position,
    cases: &[(Pattern, Block)],
) -> Result<(), EvalError> {
    let scrutinee_value = env
        .pop_value()
        .expect("Popped an empty value stack for match");

    let Value_::EnumVariant {
        type_name: value_type_name,
        variant_idx: value_variant_idx,
        payload: value_payload,
        ..
    } = scrutinee_value.as_ref()
    else {
        let msg = ErrorMessage(vec![Text(format!(
            "Expected an enum value, but got {}: {}",
            Type::from_value(&scrutinee_value),
            scrutinee_value.display(env)
        ))]);
        return Err(EvalError::Exception(ExceptionInfo {
            position: scrutinee_pos.clone(),
            message: msg,
        }));
    };

    let Some(_type) = env.get_type_def(value_type_name) else {
        let msg = ErrorMessage(vec![Text(format!(
            "Could not find an enum type named {value_type_name}"
        ))]);
        return Err(EvalError::Exception(ExceptionInfo {
            position: scrutinee_pos.clone(),
            message: msg,
        }));
    };

    for (pattern, case_expr) in cases {
        if pattern.variant_sym.name.is_underscore() {
            eval_block(env, expr_value_is_used, case_expr);
            return Ok(());
        }

        let Some(value) = get_var(&pattern.variant_sym, env) else {
            let msg = ErrorMessage(vec![
                msgtext!("Expected an enum variant named "),
                msgcode!("{}", pattern.variant_sym.name),
                msgtext!(" but nothing is defined with that name."),
            ]);
            return Err(EvalError::Exception(ExceptionInfo {
                position: pattern.variant_sym.position.clone(),
                message: msg,
            }));
        };

        let (pattern_type_name, pattern_variant_idx) = match value.as_ref() {
            Value_::EnumVariant {
                type_name,
                variant_idx,
                ..
            } => (type_name, *variant_idx),
            Value_::EnumConstructor {
                type_name,
                variant_idx,
                ..
            } => (type_name, *variant_idx),
            _ => {
                // TODO: error messages should include examples of valid code.
                let msg = ErrorMessage(vec![Text(format!(
                    "Patterns must be enum variants, got `{}`",
                    value.display(env)
                ))]);
                return Err(EvalError::Exception(ExceptionInfo {
                    position: pattern.variant_sym.position.clone(),
                    message: msg,
                }));
            }
        };

        if value_type_name == pattern_type_name && *value_variant_idx == pattern_variant_idx {
            let mut bindings: Vec<(Symbol, Value)> = vec![];
            match (&value_payload, &pattern.payload) {
                (Some(payload), Some(payload_dest)) => match payload_dest {
                    LetDestination::Symbol(symbol) => {
                        if !symbol.name.is_underscore() {
                            bindings.push((symbol.clone(), (**payload).clone()));
                        }
                    }
                    LetDestination::Destructure(symbols) => {
                        let items = match payload.as_ref().as_ref() {
                            Value_::Tuple { items, .. } => items,
                            _ => {
                                let msg = ErrorMessage(vec![
                                    msgtext!(
                                        "Expected a tuple of {} items, but got ",
                                        symbols.len(),
                                    ),
                                    msgcode!("{}", type_representation(payload.as_ref())),
                                    msgtext!("."),
                                ]);
                                return Err(EvalError::Exception(ExceptionInfo {
                                    position: pattern.variant_sym.position.clone(),
                                    message: msg,
                                }));
                            }
                        };

                        if items.len() != symbols.len() {
                            let msg = ErrorMessage(vec![msgtext!(
                                "Expected a tuple of {} items, but got a tuple of {} items.",
                                symbols.len(),
                                items.len(),
                            )]);
                            return Err(EvalError::Exception(ExceptionInfo {
                                position: pattern.variant_sym.position.clone(),
                                message: msg,
                            }));
                        }

                        for (symbol, value) in symbols.iter().zip(items) {
                            if symbol.name.is_underscore() {
                                continue;
                            }

                            bindings.push((symbol.clone(), value.clone()));
                        }
                    }
                },
                (None, None) => {}
                _ => {
                    // This variant has been redefined and previously
                    // had/didn't have a payload. Ignore it.
                    continue;
                }
            }

            let stack_frame = env.current_frame_mut();
            stack_frame.bindings_next_block = bindings;
            eval_block(env, expr_value_is_used, case_expr);
            return Ok(());
        }
    }

    let msg = ErrorMessage(vec![Text(
        "No cases in this `match` statement were reached.".to_owned(),
    )]);
    Err(EvalError::Exception(ExceptionInfo {
        position: scrutinee_pos.clone(),
        message: msg,
    }))
}

/// Evaluate the toplevel expressions provided, and then stop. If we
/// had previously interrupted execution, we should still be
/// interrupted at the same place.
pub(crate) fn eval_toplevel_exprs_then_stop(
    items: &[ToplevelItem],
    env: &mut Env,
    session: &Session,
    namespace: Rc<RefCell<NamespaceInfo>>,
) -> Result<Option<Value>, EvalError> {
    let mut exprs = vec![];
    for item in items {
        match &item {
            ToplevelItem::Expr(expr) => {
                exprs.push(expr.0.clone());
            }
            ToplevelItem::Block(block) => {
                for expr in &block.exprs {
                    exprs.push(expr.as_ref().clone());
                }
            }
            _ => {}
        }
    }

    // Switch the namespace of the toplevel stack frame to the
    // namespace given. This ensures that we can access whatever
    // toplevel items we've just loaded in that namespace.
    if env.stack.0.len() == 1 {
        let top_stack = env.current_frame_mut();
        top_stack.namespace = namespace;
    }

    let Some(last_expr) = exprs.last() else {
        return Ok(None);
    };

    let old_stop_at_expr_id = env.eval_up_to_expr_id;
    env.eval_up_to_expr_id = Some(last_expr.id);

    let eval_result = eval_toplevel_exprs(&exprs, env, session);
    env.eval_up_to_expr_id = old_stop_at_expr_id;

    let mut values = eval_result?;
    Ok(values.pop())
}

pub(crate) fn eval_toplevel_exprs(
    exprs: &[Expression],
    env: &mut Env,
    session: &Session,
) -> Result<Vec<Value>, EvalError> {
    if exprs.is_empty() {
        return Ok(vec![]);
    }

    let mut exprs_to_eval: Vec<(ExpressionState, Rc<Expression>)> = vec![];
    for expr in exprs.iter().rev() {
        exprs_to_eval.push((ExpressionState::NotEvaluated, expr.clone().into()));
    }

    let top_stack = env
        .stack
        .0
        .last_mut()
        .expect("Stack should always be non-empty.");
    // TODO: do this setup outside of this function.
    top_stack.exprs_to_eval = exprs_to_eval;

    let value = eval(env, session)?;
    Ok(vec![value])
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use crate::parser::ast::IdGenerator;
    use crate::ParseError;

    fn load_toplevel_items(items: &[ToplevelItem], env: &mut Env) {
        let ns = env.current_namespace();
        super::load_toplevel_items(items, env, ns);
    }

    fn parse_toplevel_items(
        src: &str,
        vfs: &mut Vfs,
        id_gen: &mut IdGenerator,
    ) -> (Vec<ToplevelItem>, Vec<ParseError>) {
        let path = Rc::new(PathBuf::from("__test.gdn"));
        let vfs_path = vfs.insert(path, src.to_owned());
        super::parse_toplevel_items(&vfs_path, src, id_gen)
    }

    fn parse_items_from_str(
        src: &str,
        vfs: &mut Vfs,
        id_gen: &mut IdGenerator,
    ) -> Vec<ToplevelItem> {
        let (items, errors) = parse_toplevel_items(src, vfs, id_gen);
        assert!(errors.is_empty());

        items
    }

    fn parse_exprs_from_str(src: &str, vfs: &mut Vfs, id_gen: &mut IdGenerator) -> Vec<Expression> {
        let (items, errors) = parse_toplevel_items(src, vfs, id_gen);
        assert!(errors.is_empty());

        let mut exprs = vec![];
        for item in items {
            match item {
                ToplevelItem::Expr(e) => exprs.push(e.0),
                ToplevelItem::Block(b) => {
                    for e in &b.exprs {
                        exprs.push(e.as_ref().clone());
                    }
                }
                _ => unreachable!(),
            }
        }

        exprs
    }

    use super::*;

    fn eval_exprs(exprs: &[Expression], env: &mut Env) -> Result<Value, EvalError> {
        let interrupted = Arc::new(AtomicBool::new(false));
        let session = Session {
            interrupted,
            stdout_stderr_mode: StdoutStderrMode::WriteDirectly,
            start_time: Instant::now(),
            trace_exprs: false,
            pretty_print_json: true,
        };

        let mut values = super::eval_toplevel_exprs(exprs, env, &session)?;
        Ok(values.pop().unwrap_or(Value::unit()))
    }

    #[test]
    fn test_eval_equality() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("\"a\" == \"b\"", &mut vfs, &mut id_gen);

        let id_gen = IdGenerator::default();
        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::bool(false));
    }

    #[test]
    fn test_eval_persist_env() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let exprs = parse_exprs_from_str("let foo = 123", &mut env.vfs, &mut env.id_gen);
        eval_exprs(&exprs, &mut env).unwrap();

        let exprs = parse_exprs_from_str("foo", &mut env.vfs, &mut env.id_gen);
        eval_exprs(&exprs, &mut env).unwrap();
    }

    #[test]
    fn test_eval_multiple_exprs() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("True False", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::bool(false));
    }

    #[test]
    fn test_eval_add() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("1 + 2", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(3)));
    }

    /// Evaluate a `for` loop that accumulates into an enclosing-scope
    /// variable and return the peak bindings-block depth reached.
    fn peak_binding_depth_for_loop(iterations: i64) -> usize {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let src =
            format!("let total = 0\nfor i in range(0, {iterations}) {{\n  total = total + i\n}}");
        let exprs = parse_exprs_from_str(&src, &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        eval_exprs(&exprs, &mut env).unwrap();
        env.peak_binding_depth
    }

    #[test]
    fn test_loops_do_not_leak_bindings_blocks() {
        // The peak bindings-block depth depends only on lexical
        // nesting, so a short loop and a long loop reach the same
        // depth.
        let small = peak_binding_depth_for_loop(10);
        let large = peak_binding_depth_for_loop(10000);

        assert_eq!(
            small, large,
            "peak binding depth grew with iteration count ({small} vs {large}), \
             a loop is leaking a bindings block per iteration"
        );
        assert!(large < 8, "unexpectedly deep bindings nesting: {large}");
    }

    #[test]
    fn test_eval_less_than() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("1 < 2", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::bool(true));
    }

    #[test]
    fn test_eval_less_than_or_equal() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("3 <= 2", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::bool(false));
    }

    #[test]
    fn test_eval_list_literal() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("[1 + 2, 3 * 4]", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(
            value,
            Value::new(Value_::List {
                items: [Value::new(Value_::Int(3)), Value::new(Value_::Int(12))]
                    .into_iter()
                    .collect(),
                elem_type: Type::int()
            })
        );
    }

    #[test]
    fn test_eval_block() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("{ let x = 1 x + 1 }", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(2)));
    }

    #[test]
    fn test_eval_let() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("let foo = True foo", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::bool(true));
    }

    #[test]
    fn test_eval_if() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str(
            "let foo = if True { 1 } else { 2 } foo",
            &mut vfs,
            &mut id_gen,
        );

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(1)));
    }

    #[test]
    fn test_eval_if_block_scope() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("if True { let x = 1 } x", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_empty() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&[], &mut env).unwrap();
        assert_eq!(value, Value::unit());
    }

    #[test]
    fn test_eval_list_append() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("[1, 2].append(3)", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(
            value,
            Value::new(Value_::List {
                items: [
                    Value::new(Value_::Int(1)),
                    Value::new(Value_::Int(2)),
                    Value::new(Value_::Int(3))
                ]
                .into_iter()
                .collect(),
                elem_type: Type::int()
            })
        );
    }

    #[test]
    fn test_eval_list_length() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("[0, 1].len()", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(2)));
    }

    #[test]
    fn test_eval_string_length() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("\"abc\".len()", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(3)));
    }

    #[test]
    fn test_eval_string_substring() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str("\"abcdef\".substring(1, 3)", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::String("bc".into())));
    }

    #[test]
    fn test_eval_call() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f() { True }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::bool(true));
    }

    #[test]
    fn test_eval_call_with_arg() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f(x) { x }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f(123)", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(123)));
    }

    #[test]
    fn test_eval_call_second_arg() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f(x, y) { y }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f(1, 2)", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(2)));
    }

    #[test]
    fn test_eval_call_closure_immediately() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str(
            "fun f() { let x = 1 let f = fun() { x } f() }",
            &mut env.vfs,
            &mut env.id_gen,
        );
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(1)));
    }

    #[test]
    fn test_eval_call_bad_arity() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f(x) { }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_return_closure_and_call() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str(
            "fun f() { let x = 1 fun() { x } }",
            &mut env.vfs,
            &mut env.id_gen,
        );
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("let y = f() y()", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(1)));
    }

    #[test]
    fn test_eval_method_call() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str(
            "method f(this: String) { True }",
            &mut env.vfs,
            &mut env.id_gen,
        );
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("\"\".f()", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::bool(true));
    }

    #[test]
    fn test_eval_method_call_bad_arity() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str(
            "method f(this: String) { True }",
            &mut env.vfs,
            &mut env.id_gen,
        );
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("\"\".f(123)", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_while() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs =
            parse_exprs_from_str("let i = 0 while i < 5 { i = i + 1 }", &mut vfs, &mut id_gen);

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::unit());
    }

    #[test]
    fn test_eval_while_block_scope_does_not_leak() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str(
            "let i = 0 while i < 5 { i = i + 1 let x = 1 }",
            &mut vfs,
            &mut id_gen,
        );

        let mut env = Env::new(id_gen, vfs);
        assert!(eval_exprs(&exprs, &mut env).is_ok());
    }

    #[test]
    fn test_eval_env_after_call() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun id(x) { x }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("let i = 0 id(i) i", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(0)));
    }

    #[test]
    fn test_eval_return() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f() { return 1 2 }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(1)));
    }

    #[test]
    fn test_eval_correct_return_type() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f(): Int { 1 }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_ok());
    }

    #[test]
    fn test_eval_wrong_argument_type() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f(x: Int) { }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f(True)", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_wrong_return_type() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f(): String { 1 }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_wrong_return_type_early_return() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str(
            "fun f(): String { return 1 }",
            &mut env.vfs,
            &mut env.id_gen,
        );
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_underscore_param_not_bound() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f(_) { _ }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f(1)", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_local_underscore_not_bound() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str("fun f() { let _ = 1 xy }", &mut env.vfs, &mut env.id_gen);
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_err());
    }

    #[test]
    fn test_eval_local_underscore_repeated() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let mut env = Env::new(id_gen, vfs);

        let items = parse_items_from_str(
            "fun f() { let _ = 1 let _ = 2 }",
            &mut env.vfs,
            &mut env.id_gen,
        );
        load_toplevel_items(&items, &mut env);

        let exprs = parse_exprs_from_str("f()", &mut env.vfs, &mut env.id_gen);
        assert!(eval_exprs(&exprs, &mut env).is_ok());
    }

    #[test]
    fn test_eval_match() {
        let mut id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();
        let exprs = parse_exprs_from_str(
            "let x = Some(1) match x { Some(i) => i + 1 _ => {} }",
            &mut vfs,
            &mut id_gen,
        );

        let mut env = Env::new(id_gen, vfs);
        let value = eval_exprs(&exprs, &mut env).unwrap();
        assert_eq!(value, Value::new(Value_::Int(2)));
    }

    #[test]
    fn test_eval_empty_test() {
        let interrupted = Arc::new(AtomicBool::new(false));
        let session = Session {
            interrupted,
            stdout_stderr_mode: StdoutStderrMode::WriteDirectly,
            start_time: Instant::now(),
            trace_exprs: false,
            pretty_print_json: true,
        };

        let id_gen = IdGenerator::default();
        let mut vfs = Vfs::default();

        let path = Rc::new(PathBuf::from("__test.gdn"));
        let src = "test f {}";
        let vfs_path = vfs.insert(path, src.to_owned());

        let mut env = Env::new(id_gen, vfs);

        let (defs, errors) = super::parse_toplevel_items(&vfs_path, src, &mut env.id_gen);
        assert!(errors.is_empty());
        let eval_result = eval_toplevel_exprs_and_tests(&vfs_path, &defs, &mut env, &session);
        assert!(eval_result.is_ok());
    }
}
