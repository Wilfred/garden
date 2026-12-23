//! A bidirectional type checker.
//!
//! ## Resources
//!
//! Bidirectional Typing Rules: A Tutorial
//! <https://davidchristiansen.dk/tutorials/bidirectional.pdf>
//!
//! Bidirectional typing for a simply typed lambda calculus
//! <https://github.com/brendanzab/language-garden/tree/main/elab-stlc-bidirectional>
//!
//! Bidirectional typing for higher-rank polymorphism
//! <https://github.com/brendanzab/language-garden/tree/main/elab-system-f-bidirectional>

use std::cell::RefCell;
use std::collections::HashSet;
use std::path::PathBuf;
use std::rc::Rc;

use normalize_path::NormalizePath as _;
use rustc_hash::FxHashMap;

use super::loops::while_diverges;

use crate::diagnostics::{Autofix, Diagnostic, Severity};
use crate::env::Env;
use crate::eval::most_similar;
use crate::garden_type::{
    is_subtype, is_subtype_not_error, Type, TypeDefKind, TypeVarEnv, UnwrapOrErrTy as _,
};
use crate::namespaces::NamespaceInfo;
use crate::parser::ast::{
    BinaryOperatorKind, BinaryOperatorSymbol, Block, EnumInfo, Expression, Expression_, FunInfo,
    LetDestination, MethodInfo, ParenthesizedArguments, Pattern, StructInfo, Symbol, SymbolName,
    SymbolWithHint, SyntaxId, TestInfo, ToplevelExpression, ToplevelItem, ToplevelItemId, TypeHint,
    TypeName, VariantInfo,
};
use crate::parser::diagnostics::ErrorMessage;
use crate::parser::diagnostics::MessagePart::*;
use crate::parser::position::Position;
use crate::parser::vfs::{VfsId, VfsPathBuf};
use crate::parser::visitor::Visitor;
use crate::type_defs::TypeDef;
use crate::values::{Value, Value_};
use crate::{msgcode, msglink, msgtext};

#[derive(Debug)]
pub(crate) struct TCSummary {
    /// Warnings and errors emitting during type checking.
    pub diagnostics: Vec<Diagnostic>,
    /// A mapping of syntax IDs to their inferred types, used for
    /// hover information.
    pub id_to_ty: FxHashMap<SyntaxId, Type>,
    /// A mapping of syntax IDs to the doc comment of their
    /// definitions.
    pub id_to_doc_comment: FxHashMap<SyntaxId, String>,
    /// A mapping of syntax IDs to their definition positions.
    ///
    /// E.g. if we see an occurrence of `None`, we map the ID of this
    /// occurrence to the definition position of `Option::None`.
    pub id_to_def_pos: FxHashMap<SyntaxId, Position>,
    /// A mapping from each toplevel definition to the other functions
    /// it calls. Does not include calls from tests, which are
    /// tracked in `test_callees`.
    pub callees: FxHashMap<Option<ToplevelItemId>, HashSet<ToplevelItemId>>,
    /// The functions called directly from test bodies.
    pub test_callees: HashSet<ToplevelItemId>,
    /// A mapping of expression IDs to the local bindings visible at
    /// that position. Used for code completion.
    pub id_to_bindings: FxHashMap<SyntaxId, Vec<(SymbolName, Type)>>,
}

pub(crate) fn check_types(
    path: &VfsPathBuf,
    items: &[ToplevelItem],
    env: &Env,
    _namespace: Rc<RefCell<NamespaceInfo>>,
) -> TCSummary {
    let mut visitor = TypeCheckVisitor {
        path: path.to_owned(),
        env,
        diagnostics: vec![],
        bindings: LocalBindings::new(env),
        id_to_ty: FxHashMap::default(),
        id_to_doc_comment: FxHashMap::default(),
        id_to_def_pos: FxHashMap::default(),
        callees: FxHashMap::default(),
        test_callees: HashSet::default(),
        id_to_bindings: FxHashMap::default(),
        current_item: None,
        in_test: false,
    };
    for item in items {
        visitor.visit_toplevel_item(item);
    }

    TCSummary {
        diagnostics: visitor.diagnostics,
        id_to_ty: visitor.id_to_ty,
        id_to_doc_comment: visitor.id_to_doc_comment,
        id_to_def_pos: visitor.id_to_def_pos,
        callees: visitor.callees,
        test_callees: visitor.test_callees,
        id_to_bindings: visitor.id_to_bindings,
    }
}

#[derive(Debug)]
struct LocalBindings {
    blocks: Vec<FxHashMap<SymbolName, (Type, Position)>>,
}

impl LocalBindings {
    fn new(env: &Env) -> Self {
        let placeholder_path = Rc::new(PathBuf::from("__local_scope_placeholder__"));
        let placeholder_vfs_path = VfsPathBuf {
            path: placeholder_path,
            id: VfsId(u32::MAX),
        };

        let mut block_bindings = FxHashMap::default();
        if let Some(stack_top) = env.stack.0.last() {
            for (sym_id, value) in stack_top.bindings.all() {
                let Some(sym_name) = env.id_gen.intern_id_to_name.get(&sym_id) else {
                    continue;
                };
                let ty = Type::from_value(&value);

                block_bindings.insert(
                    sym_name.clone(),
                    (ty, Position::todo(&placeholder_vfs_path)),
                );
            }
        }

        Self {
            blocks: vec![block_bindings],
        }
    }
}

impl LocalBindings {
    fn enter_block(&mut self) {
        self.blocks.push(FxHashMap::default());
    }

    fn exit_block(&mut self) {
        self.blocks.pop();
    }

    /// Replace the block stack with a single empty scope, returning
    /// the previous stack.
    ///
    /// Function, method and test bodies run in a fresh stack frame, so
    /// toplevel `let` variables are not in scope inside them. Functions
    /// and types remain visible because they live in the namespace, not
    /// in local bindings.
    fn enter_toplevel_definition(&mut self) -> Vec<FxHashMap<SymbolName, (Type, Position)>> {
        std::mem::replace(&mut self.blocks, vec![FxHashMap::default()])
    }

    /// Restore the block stack saved by `enter_toplevel_definition`.
    fn exit_toplevel_definition(
        &mut self,
        saved_blocks: Vec<FxHashMap<SymbolName, (Type, Position)>>,
    ) {
        self.blocks = saved_blocks;
    }

    fn get(&self, name: &SymbolName) -> Option<&(Type, Position)> {
        for block in self.blocks.iter().rev() {
            if let Some(ty_and_pos) = block.get(name) {
                return Some(ty_and_pos);
            }
        }

        None
    }

    fn set(&mut self, symbol: &Symbol, ty: Type) {
        let block = self.blocks.last_mut().expect("Should be non-empty");
        block.insert(symbol.name.clone(), (ty, symbol.position.clone()));
    }

    /// Return all bindings currently visible, with innermost scope
    /// taking precedence.
    fn all_bindings(&self) -> Vec<(SymbolName, Type)> {
        let mut seen: FxHashMap<SymbolName, Type> = FxHashMap::default();
        for block in self.blocks.iter().rev() {
            for (name, (ty, _)) in block {
                // Only insert if we haven't seen this name yet (inner scope shadows outer)
                seen.entry(name.clone()).or_insert_with(|| ty.clone());
            }
        }
        seen.into_iter().collect()
    }
}

#[derive(Debug)]
struct TypeCheckVisitor<'a> {
    path: VfsPathBuf,
    env: &'a Env,
    diagnostics: Vec<Diagnostic>,
    bindings: LocalBindings,
    id_to_ty: FxHashMap<SyntaxId, Type>,
    id_to_doc_comment: FxHashMap<SyntaxId, String>,
    id_to_def_pos: FxHashMap<SyntaxId, Position>,
    current_item: Option<ToplevelItemId>,
    in_test: bool,
    callees: FxHashMap<Option<ToplevelItemId>, HashSet<ToplevelItemId>>,
    test_callees: HashSet<ToplevelItemId>,
    id_to_bindings: FxHashMap<SyntaxId, Vec<(SymbolName, Type)>>,
}

impl TypeCheckVisitor<'_> {
    fn visit_toplevel_item(&mut self, item: &ToplevelItem) {
        match &item {
            // Function, method and test bodies run in a fresh stack
            // frame, so toplevel `let` variables are not in scope
            // inside them.
            ToplevelItem::Fun(_, fun_info, _) => {
                let saved_blocks = self.bindings.enter_toplevel_definition();
                self.visit_fun_info(fun_info);
                self.bindings.exit_toplevel_definition(saved_blocks);
            }
            ToplevelItem::Method(method_info, _) => {
                let saved_blocks = self.bindings.enter_toplevel_definition();
                self.visit_method_info(method_info);
                self.bindings.exit_toplevel_definition(saved_blocks);
            }
            ToplevelItem::Test(test_info) => {
                let saved_blocks = self.bindings.enter_toplevel_definition();
                self.visit_test_info(test_info);
                self.bindings.exit_toplevel_definition(saved_blocks);
            }
            ToplevelItem::Enum(enum_info) => self.visit_enum_info(enum_info),
            ToplevelItem::Struct(struct_info) => self.visit_struct_info(struct_info),
            ToplevelItem::Import(info) => {
                let path = if info.path.display().to_string().starts_with("__") {
                    info.path.clone()
                } else {
                    info.pos
                        .path
                        .parent()
                        .unwrap_or(&self.env.working_directory)
                        .join(&info.path)
                        .normalize()
                };
                self.id_to_def_pos.insert(
                    info.id,
                    Position {
                        start_offset: 0,
                        end_offset: 0,
                        line_number: 0,
                        end_line_number: 0,
                        column: 0,
                        end_column: 0,
                        path: Rc::new(path.clone()),
                        vfs_path: VfsPathBuf {
                            path: Rc::new(path),
                            id: VfsId(0), // TODO
                        },
                    },
                );
            }
            ToplevelItem::Expr(toplevel_expr) => self.visit_toplevel_expr(toplevel_expr),
            ToplevelItem::Block(block) => self.visit_block(block),
        }
    }

    fn visit_test_info(&mut self, test_info: &TestInfo) {
        self.in_test = true;
        self.visit_block(&test_info.body);
        self.in_test = false;
    }

    /// Record a call to the function `def_id` from the definition
    /// currently being visited.
    fn record_callee(&mut self, def_id: ToplevelItemId) {
        if self.in_test {
            self.test_callees.insert(def_id);
        } else {
            self.callees
                .entry(self.current_item)
                .or_default()
                .insert(def_id);
        }
    }

    fn visit_method_info(&mut self, method_info: &MethodInfo) {
        self.bindings.enter_block();

        let mut type_bindings = FxHashMap::default();
        if let Some(fun_info) = method_info.fun_info() {
            for type_param in &fun_info.type_params {
                type_bindings.insert(type_param.name.clone(), None);
            }
        }

        let type_hint = &method_info.receiver_hint;
        if type_bindings.contains_key(&type_hint.sym.name) {
            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![],
                severity: Severity::Error,
                message: ErrorMessage(vec![
                    msgtext!("Methods must be defined on specific types, such as "),
                    msgcode!("List"),
                    msgtext!(", not generic types."),
                ]),
                position: type_hint.position.clone(),
            });
        }

        let mut generic_args_seen: FxHashMap<TypeName, Position> = FxHashMap::default();
        for type_arg in &type_hint.args {
            if type_bindings.contains_key(&type_arg.sym.name) {
                match generic_args_seen.get(&type_arg.sym.name) {
                    Some(seen_pos) => {
                        self.diagnostics.push(Diagnostic {
                            notes: vec![(
                                ErrorMessage(vec![msgtext!("First occurrence here.")]),
                                seen_pos.clone(),
                            )],
                            fixes: vec![],
                            severity: Severity::Error,
                            message: ErrorMessage(vec![msgtext!(
                                "Methods cannot repeat generic type parameters."
                            )]),
                            position: type_arg.position.clone(),
                        });
                    }
                    None => {
                        generic_args_seen
                            .insert(type_arg.sym.name.clone(), type_arg.position.clone());
                    }
                }
            } else {
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgtext!(
                            "Methods must be generic in all their type parameters, for example "
                        ),
                        msgcode!("List<T>"),
                        msgtext!(" rather than "),
                        msgcode!("List<Int>"),
                        msgtext!("."),
                    ]),
                    position: type_arg.position.clone(),
                });
            }
        }

        let self_ty = Type::from_hint(&method_info.receiver_hint, &self.env.types, &type_bindings)
            .unwrap_or_err_ty();
        self.bindings.set(&method_info.receiver_sym, self_ty);

        // TODO: generic variables are bound here.

        if let Some(fun_info) = method_info.fun_info() {
            self.visit_fun_info(fun_info);
        }

        self.bindings.exit_block();
    }

    fn visit_fun_info(&mut self, fun_info: &FunInfo) {
        if std::env::var_os("GDN_TRUST_PRELUDE").is_some() {
            // Skip typechecking built-ins and prelude to help print debugging.
            if let Some(n) = &fun_info.name_sym {
                let path = Rc::clone(&n.position.path);
                if path.display().to_string().ends_with("__prelude.gdn") {
                    return;
                }
            }
        }

        let old_def_id = self.current_item;
        if let Some(def_id) = fun_info.item_id {
            self.current_item = Some(def_id);
        }

        if let Some(name_sym) = &fun_info.name_sym {
            self.id_to_def_pos
                .insert(name_sym.id, name_sym.position.clone());
        }

        let mut type_bindings = FxHashMap::default();
        for type_param in &fun_info.type_params {
            type_bindings.insert(type_param.name.clone(), None);
        }

        self.bindings.enter_block();

        for param in &fun_info.params.params {
            let param_ty = match &param.hint {
                Some(hint) => {
                    let hint_ty =
                        Type::from_hint(hint, &self.env.types, &type_bindings).unwrap_or_err_ty();
                    self.save_hint_ty_id(hint, &hint_ty);
                    hint_ty
                }
                None => Type::Any,
            };

            self.set_binding(&param.symbol, param_ty);
        }

        let return_ty = match &fun_info.return_hint {
            Some(hint) => {
                let hint_ty =
                    Type::from_hint(hint, &self.env.types, &type_bindings).unwrap_or_err_ty();
                self.save_hint_ty_id(hint, &hint_ty);

                hint_ty
            }
            None => Type::Any,
        };

        let return_note = fun_info.return_hint.as_ref().map(|hint| {
            (
                ErrorMessage(vec![
                    msgtext!("Expected "),
                    msgcode!("{}", return_ty),
                    msgtext!(" because of this return type."),
                ]),
                hint.position.clone(),
            )
        });
        self.check_block(
            &return_ty,
            &fun_info.body,
            &type_bindings,
            &return_ty,
            return_note.as_ref(),
        );

        self.bindings.exit_block();

        self.current_item = old_def_id;
    }

    fn visit_struct_info(&mut self, struct_info: &StructInfo) {
        self.bindings.enter_block();

        let mut type_bindings = FxHashMap::default();
        for type_param in &struct_info.type_params {
            type_bindings.insert(type_param.name.clone(), None);
        }

        for field in &struct_info.fields {
            let field_ty =
                Type::from_hint(&field.hint, &self.env.types, &type_bindings).unwrap_or_err_ty();
            self.save_hint_ty_id(&field.hint, &field_ty);
        }

        self.bindings.exit_block();
    }

    fn visit_enum_info(&mut self, enum_info: &EnumInfo) {
        self.bindings.enter_block();

        let mut type_bindings = FxHashMap::default();
        for type_param in &enum_info.type_params {
            type_bindings.insert(type_param.name.clone(), None);
        }

        for variant in &enum_info.variants {
            let Some(payload_hint) = &variant.payload_hint else {
                continue;
            };
            let payload_ty =
                Type::from_hint(payload_hint, &self.env.types, &type_bindings).unwrap_or_err_ty();
            self.save_hint_ty_id(payload_hint, &payload_ty);
        }

        self.bindings.exit_block();
    }

    fn visit_block(&mut self, block: &Block) {
        // infer_block recurses, so don't recurse in the visitor.
        self.infer_block(block, &FxHashMap::default(), &Type::Any);
    }

    fn visit_toplevel_expr(&mut self, toplevel_expr: &ToplevelExpression) {
        self.infer_expr(&toplevel_expr.0, &FxHashMap::default(), &Type::Any);
    }

    /// Update `id_to_pos` for this occurrence of an enum variant,
    /// e.g. an instance of the literal `True`.
    fn save_enum_variant_id(&mut self, occurrence_sym: &Symbol, value: Value) {
        let type_name = match value.as_ref() {
            Value_::EnumVariant { type_name, .. } | Value_::EnumConstructor { type_name, .. } => {
                type_name
            }
            _ => return,
        };

        let Some(TypeDef::Enum(enum_info)) = self.env.get_type_def(type_name) else {
            return;
        };

        for variant in &enum_info.variants {
            if variant.name_sym.name == occurrence_sym.name {
                self.id_to_def_pos
                    .insert(occurrence_sym.id, variant.name_sym.position.clone());
                return;
            }
        }

        // We found the enum, but not this variant. Go to the start of
        // the enum definition so we at least give the user a hint.
        self.id_to_def_pos
            .insert(occurrence_sym.id, enum_info.name_sym.position.clone());
    }

    /// Update `id_to_pos` for this type hint.
    fn save_hint_ty_id(&mut self, hint: &TypeHint, hint_ty: &Type) {
        // Recurse on hint arguments.
        let hint_ty_args: Vec<Type> = match hint_ty {
            Type::Tuple(args) => args.clone(),
            Type::Fun {
                params, return_, ..
            } => vec![Type::Tuple(params.clone()), *return_.clone()],
            Type::UserDefined { args, .. } => args.clone(),
            _ => vec![],
        };
        for (hint_ty_arg, hint_arg) in hint_ty_args.iter().zip(&hint.args) {
            self.save_hint_ty_id(hint_arg, hint_ty_arg)
        }

        let ty_name: TypeName = match &hint_ty {
            Type::UserDefined { name: name_sym, .. } => name_sym.clone(),
            Type::Fun { .. } => hint.sym.name.clone(),
            _ => {
                return;
            }
        };

        if let Some(type_def) = self.env.get_type_def(&ty_name) {
            let (def_name_sym, doc_comment) = match type_def {
                TypeDef::BuiltIn(_, Some(struct_info)) => {
                    (&struct_info.name_sym, struct_info.doc_comment.clone())
                }
                TypeDef::BuiltIn(_, None) => {
                    return;
                }
                TypeDef::Enum(enum_info) => (&enum_info.name_sym, enum_info.doc_comment.clone()),
                TypeDef::Struct(struct_info) => {
                    (&struct_info.name_sym, struct_info.doc_comment.clone())
                }
            };

            let hint_id = hint.sym.id;
            self.id_to_def_pos
                .insert(hint_id, def_name_sym.position.clone());

            if let Some(doc_comment) = doc_comment {
                self.id_to_doc_comment.insert(hint_id, doc_comment);
            }
        }
    }

    fn arity_diagnostics(
        &mut self,
        name: Option<&String>,
        expected_args: &[Type],
        // The type of the value, the position of the value, the comma position.
        actual_args: &[(Type, Position, Option<Position>)],
        paren_args: &ParenthesizedArguments,
    ) {
        debug_assert!(expected_args.len() != actual_args.len());

        let formatted_name = match name {
            Some(name) => msgcode!("{}", name),
            None => msgtext!("This function call"),
        };

        for (i, (arg_ty, arg_pos, comma_pos)) in actual_args.iter().enumerate() {
            let Some(expected_ty) = expected_args.get(i) else {
                break;
            };
            if is_subtype(arg_ty, expected_ty) {
                // This argument is fine.
                continue;
            }

            if let Some(next_expected_ty) = expected_args.get(i + 1) {
                // This argument looks like it matches the next parameter, presumably we
                // forgot an argument.
                if is_subtype(arg_ty, next_expected_ty) {
                    let message = if expected_ty.is_no_value() {
                        ErrorMessage(vec![
                            formatted_name,
                            msgtext!(" requires an additional argument here."),
                        ])
                    } else {
                        ErrorMessage(vec![
                            formatted_name,
                            msgtext!(" requires an additional ",),
                            msgcode!("{}", expected_ty),
                            msgtext!(" argument here."),
                        ])
                    };

                    let mut position = paren_args.open_paren.clone();
                    if i > 0 {
                        let (_, _, prev_comma) = &actual_args[i - 1];
                        if let Some(prev_comma) = prev_comma {
                            position = prev_comma.clone();
                        }
                    }
                    self.diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                        message,
                        position,
                    });
                    return;
                }
            };

            let Some((next_arg_ty, _, _)) = actual_args.get(i + 1) else {
                break;
            };

            if is_subtype(next_arg_ty, expected_ty) && actual_args.len() > expected_args.len() {
                let message = ErrorMessage(vec![
                    msgtext!("Unexpected extra argument. ",),
                    formatted_name,
                    msgtext!(
                        " requires {} argument{}.",
                        expected_args.len(),
                        if expected_args.len() == 1 { "" } else { "s" }
                    ),
                ]);

                let mut position = arg_pos.clone();
                if let Some(comma_pos) = comma_pos {
                    position = Position::merge(&position, comma_pos);
                }

                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message,
                    position,
                });
                return;
            }
        }

        if let Some(last_param_ty) = expected_args.last() {
            if paren_args.arguments.len() + 1 == expected_args.len() {
                let message = if last_param_ty.is_no_value() {
                    ErrorMessage(vec![
                        formatted_name,
                        msgtext!(" requires an additional argument."),
                    ])
                } else {
                    ErrorMessage(vec![
                        formatted_name,
                        msgtext!(" requires an additional ",),
                        msgcode!("{}", last_param_ty),
                        msgtext!(" argument."),
                    ])
                };
                let position = if paren_args.arguments.is_empty() {
                    Position::merge(&paren_args.open_paren, &paren_args.close_paren)
                } else {
                    paren_args.close_paren.clone()
                };
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message,
                    position,
                });
                return;
            }
        }

        let message = ErrorMessage(vec![
            formatted_name,
            msgtext!(
                " expects {} argument{}, but got {}.",
                expected_args.len(),
                if expected_args.len() == 1 { "" } else { "s" },
                paren_args.arguments.len()
            ),
        ]);

        if expected_args.len() < paren_args.arguments.len() {
            // Got too many arguments.
            let first_excess_arg = &paren_args.arguments[expected_args.len()];
            let last_arg = paren_args.arguments.last().unwrap();

            let position =
                Position::merge(&first_excess_arg.expr.position, &last_arg.expr.position);

            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![],
                severity: Severity::Error,
                message,
                position,
            });
        } else if expected_args.len() > paren_args.arguments.len() {
            // Got too few arguments.

            let position = if paren_args.arguments.is_empty() {
                // Highlight both parens when we need arguments but got none.
                Position::merge(&paren_args.open_paren, &paren_args.close_paren)
            } else {
                // We had a non-zero number of arguments, but not
                // enough. Just highlight the closing paren.
                paren_args.close_paren.clone()
            };

            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![],
                severity: Severity::Error,
                message,
                position,
            });
        }
    }

    /// Run type inference on this block, and return the type of the
    /// last expression.
    fn infer_block(
        &mut self,
        block: &Block,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        self.bindings.enter_block();

        let mut ty = Type::unit();
        for expr in &block.exprs {
            ty = self.infer_expr(expr, type_bindings, expected_return_ty);
        }

        self.bindings.exit_block();
        ty
    }

    fn check_block(
        &mut self,
        expected_ty: &Type,
        block: &Block,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
        expected_note: Option<&(ErrorMessage, Position)>,
    ) -> Type {
        self.bindings.enter_block();

        let mut ty = Type::unit();
        for (i, expr) in block.exprs.iter().enumerate() {
            if i == block.exprs.len() - 1 {
                ty = self.check_expr(
                    expected_ty,
                    expr,
                    type_bindings,
                    expected_return_ty,
                    expected_note,
                );
            } else {
                self.infer_expr(expr, type_bindings, expected_return_ty);
            }
        }

        if block.exprs.is_empty() && !is_subtype(&ty, expected_ty) {
            let block_pos = Position::merge(&block.open_brace, &block.close_brace);

            self.diagnostics.push(Diagnostic {
                notes: as_notes(expected_note),
                fixes: vec![],
                severity: Severity::Error,
                message: format_type_mismatch(expected_ty, &ty),
                position: block_pos,
            });
        }

        self.bindings.exit_block();
        ty
    }

    fn infer_expr(
        &mut self,
        expr: &Expression,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        let ty = self.infer_expr_(
            &expr.expr_,
            &expr.position,
            expr.id,
            type_bindings,
            expected_return_ty,
        );
        self.id_to_ty.insert(expr.id, ty.clone());

        ty
    }

    fn check_match(
        &mut self,
        expected_ty: &Type,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
        expr_id: SyntaxId,
        match_pos: &Position,
        scrutinee: &Expression,
        cases: &[(Pattern, Block)],
        expected_note: Option<&(ErrorMessage, Position)>,
    ) -> Type {
        let scrutinee_ty = self.infer_expr(scrutinee, type_bindings, expected_return_ty);
        let scrutinee_ty_name = scrutinee_ty.type_name();

        if let Some(scrutinee_ty_name) = &scrutinee_ty_name {
            check_match_exhaustive(
                self.env,
                &scrutinee.position,
                scrutinee_ty_name,
                match_pos,
                cases,
                &mut self.diagnostics,
            );
        }

        let mut case_tys = vec![];

        for (pattern, case_expr) in cases {
            self.bindings.enter_block();

            if let Some(payload_dest) = &pattern.payload {
                let payload_ty = enum_payload_type(self.env, &scrutinee_ty, &pattern.variant_sym);
                self.set_dest_binding(payload_dest, &pattern.variant_sym.position, payload_ty);
            }

            let case_value_pos = match case_expr.exprs.last() {
                Some(last_expr) => last_expr.position.clone(),
                None => Position::merge(&case_expr.open_brace, &case_expr.close_brace),
            };

            match expected_ty {
                Type::Any => {
                    case_tys.push((
                        self.infer_block(case_expr, type_bindings, expected_return_ty),
                        case_value_pos,
                    ));
                }
                _ => {
                    // Even though we're checking against a concrete
                    // expected type, keep the inferred case type so we
                    // can record the more specific type below.
                    case_tys.push((
                        self.check_block(
                            expected_ty,
                            case_expr,
                            type_bindings,
                            expected_return_ty,
                            expected_note,
                        ),
                        case_value_pos,
                    ));
                }
            }

            self.bindings.exit_block();

            // Matching `_` works for any type.
            if pattern.variant_sym.name.is_underscore() {
                continue;
            }

            let Some(value) = self.get_var(&pattern.variant_sym.name) else {
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgtext!("No such type "),
                        msgcode!("{}", pattern.variant_sym.name),
                        msgtext!("."),
                    ]),
                    position: pattern.variant_sym.position.clone(),
                });
                continue;
            };

            let pattern_type_name = match value.as_ref() {
                Value_::EnumVariant { type_name, .. } => type_name,
                Value_::EnumConstructor { type_name, .. } => type_name,
                _ => {
                    self.diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                        message: ErrorMessage(vec![
                            msgtext!("Expected an enum variant here, but got "),
                            msgcode!("{}", value.display(self.env)),
                            msgtext!("."),
                        ]),
                        position: pattern.variant_sym.position.clone(),
                    });
                    continue;
                }
            };

            // A pattern must bind the payload exactly when the
            // variant has one, otherwise the case can never match at
            // runtime.
            let variant_has_payload = matches!(value.as_ref(), Value_::EnumConstructor { .. });
            if pattern.payload.is_some() && !variant_has_payload {
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgcode!("{}", pattern.variant_sym.name),
                        msgtext!(" does not have a payload, so this pattern should be written as "),
                        msgcode!("{}", pattern.variant_sym.name),
                        msgtext!("."),
                    ]),
                    position: pattern.variant_sym.position.clone(),
                });
            } else if pattern.payload.is_none() && variant_has_payload {
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgcode!("{}", pattern.variant_sym.name),
                        msgtext!(" has a payload, so this pattern should be written as "),
                        msgcode!("{}(_)", pattern.variant_sym.name),
                        msgtext!("."),
                    ]),
                    position: pattern.variant_sym.position.clone(),
                });
            }

            let Some(scrutinee_ty_name) = &scrutinee_ty_name else {
                continue;
            };
            if scrutinee_ty_name.is_no_value() {
                continue;
            }
            if pattern_type_name != scrutinee_ty_name {
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgtext!("This match case is for "),
                        msgcode!("{}", pattern_type_name),
                        msgtext!(", but you're matching on a "),
                        msgcode!("{}", scrutinee_ty_name),
                        msgtext!("."),
                    ]),
                    position: pattern.variant_sym.position.clone(),
                });
            }
        }

        let ty = match expected_ty {
            Type::Any => match unify_all(&case_tys) {
                Ok(ty) => ty,
                Err((prev_ty, prev_position, _, position)) => {
                    self.diagnostics.push(Diagnostic {
                        notes: vec![(
                            ErrorMessage(vec![
                                msgtext!("This branch has type "),
                                msgcode!("{}", prev_ty),
                                msgtext!("."),
                            ]),
                            prev_position,
                        )],
                        fixes: vec![],
                        severity: Severity::Error,
                        message: ErrorMessage(vec![
                            msgcode!("match"),
                            msgtext!(" cases have different types."),
                        ]),
                        position,
                    });

                    Type::error("Cases had incompatible types.")
                }
            },
            _ => {
                // Return the inferred type of the cases rather than
                // the widened expected type, so that hover and
                // extract-function report the precise type. Any
                // mismatches have already been reported by
                // check_block above, so fall back to the expected type
                // if the cases don't unify.
                match unify_all(&case_tys) {
                    Ok(ty) if !ty.is_no_value() => ty,
                    _ => expected_ty.clone(),
                }
            }
        };

        self.id_to_ty.insert(expr_id, ty.clone());
        ty
    }

    fn infer_expr_(
        &mut self,
        expr_: &Expression_,
        pos: &Position,
        expr_id: SyntaxId,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        match expr_ {
            Expression_::Match(scrutinee, cases) => self.check_match(
                &Type::Any,
                type_bindings,
                expected_return_ty,
                expr_id,
                pos,
                scrutinee,
                cases,
                None,
            ),
            Expression_::If(cond_expr, then_block, else_block) => self.infer_if(
                cond_expr,
                then_block,
                else_block,
                type_bindings,
                expected_return_ty,
            ),
            Expression_::While(cond_expr, block) => {
                self.check_expr(
                    &Type::bool(),
                    cond_expr,
                    type_bindings,
                    expected_return_ty,
                    None,
                );
                self.infer_block(block, type_bindings, expected_return_ty);
                if while_diverges(cond_expr, block) {
                    Type::no_value()
                } else {
                    Type::unit()
                }
            }
            Expression_::ForIn(dest, expr, body) => {
                let expr_ty = self.check_expr(
                    &Type::list(Type::Any),
                    expr,
                    type_bindings,
                    expected_return_ty,
                    None,
                );

                self.bindings.enter_block();

                let elem_ty = match expr_ty {
                    Type::UserDefined { name, args, .. } if name.as_str() == "List" => {
                        if let Some(arg) = args.first() {
                            arg.clone()
                        } else {
                            Type::error("Bad list arity")
                        }
                    }
                    _ => Type::error("For loop expression that isn't a list"),
                };

                self.set_dest_binding(dest, &expr.position, elem_ty);

                self.infer_block(body, type_bindings, expected_return_ty);
                self.bindings.exit_block();

                Type::unit()
            }
            Expression_::Try(try_body, catch_sym, catch_body) => self.infer_try(
                try_body,
                catch_sym,
                catch_body,
                type_bindings,
                expected_return_ty,
            ),
            Expression_::Break | Expression_::Continue => {
                // As with `return`, these never produce a value, they
                // jump elsewhere. `let x = break` will never assign
                // a value to x.
                Type::no_value()
            }
            Expression_::Assign(sym, expr) => {
                // TODO: also enforce the type of an assignment at runtime.
                let expected_ty = self.get_var_for_assignment(sym);

                self.check_expr(&expected_ty, expr, type_bindings, expected_return_ty, None);
                Type::unit()
            }
            Expression_::AssignUpdate(sym, op, expr) => {
                // TODO: also enforce the type of an assignment at runtime.

                let sym_ty = self.get_var_for_assignment(sym);
                if !is_subtype(&sym_ty, &Type::int()) {
                    let mut message_parts = vec![
                        msgcode!("{}", op.as_src()),
                        msgtext!(" can only be used with "),
                        msgcode!("Int"),
                        msgtext!(" variables, but got "),
                    ];
                    message_parts.extend_from_slice(&sym_ty.as_message_parts());
                    message_parts.push(msgtext!("."));

                    self.diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                        message: ErrorMessage(message_parts),
                        position: sym.position.clone(),
                    });
                }

                self.check_expr(&Type::int(), expr, type_bindings, expected_return_ty, None);
                Type::unit()
            }
            Expression_::Let(dest, hint, expr) => {
                let ty = match hint {
                    Some(hint) => {
                        let hint_ty = Type::from_hint(hint, &self.env.types, type_bindings)
                            .unwrap_or_err_ty();
                        self.save_hint_ty_id(hint, &hint_ty);

                        let hint_note = (
                            ErrorMessage(vec![
                                msgtext!("Expected "),
                                msgcode!("{}", hint_ty),
                                msgtext!(" because of this type hint."),
                            ]),
                            hint.position.clone(),
                        );
                        self.check_expr(
                            &hint_ty,
                            expr,
                            type_bindings,
                            expected_return_ty,
                            Some(&hint_note),
                        );

                        hint_ty
                    }
                    None => self.infer_expr(expr, type_bindings, expected_return_ty),
                };

                self.set_dest_binding(dest, &expr.position, ty);
                Type::unit()
            }
            Expression_::Return(inner_expr) => {
                let expr_ty = expected_return_ty;
                match inner_expr {
                    Some(expr) => {
                        self.check_expr(expr_ty, expr, type_bindings, expected_return_ty, None);
                    }
                    None => {
                        if !is_subtype(&Type::unit(), expr_ty) {
                            let mut message_parts =
                                vec![msgtext!("Expected this function to return ")];
                            message_parts.extend_from_slice(&expr_ty.as_message_parts());
                            message_parts.extend_from_slice(&[
                                msgtext!(" but got "),
                                msgcode!("Unit"),
                                msgtext!("."),
                            ]);

                            self.diagnostics.push(Diagnostic {
                                notes: vec![],
                                fixes: vec![],
                                severity: Severity::Error,
                                message: ErrorMessage(message_parts),
                                position: pos.clone(),
                            });
                        }
                    }
                }
                // `return` terminates the current function, so we can't
                // use this expression. Infer as bottom.
                Type::no_value()
            }
            Expression_::IntLiteral(_) => Type::int(),
            Expression_::FloatLiteral(_) => Type::float(),
            Expression_::StringLiteral(_) => Type::string(),
            Expression_::ListLiteral(items) => {
                let item_tys = items
                    .iter()
                    .map(|item| {
                        (
                            self.infer_expr(&item.expr, type_bindings, expected_return_ty),
                            item.expr.position.clone(),
                        )
                    })
                    .collect::<Vec<_>>();

                let elem_ty = match unify_all(&item_tys) {
                    Ok(ty) => ty,
                    Err((prev_ty, _, ty, position)) => {
                        let mut message_parts =
                            vec![msgtext!("List elements have different types: ")];
                        message_parts.extend_from_slice(&prev_ty.as_message_parts());
                        message_parts.push(msgtext!(" and "));
                        message_parts.extend_from_slice(&ty.as_message_parts());
                        message_parts.push(msgtext!("."));

                        self.diagnostics.push(Diagnostic {
                            notes: vec![],
                            fixes: vec![],
                            severity: Severity::Error,
                            message: ErrorMessage(message_parts),
                            position,
                        });
                        Type::Any
                    }
                };

                Type::list(elem_ty)
            }
            Expression_::DictLiteral(items) => {
                let mut value_tys = vec![];
                for kv in items {
                    self.check_expr(
                        &Type::string(),
                        &kv.key,
                        type_bindings,
                        expected_return_ty,
                        None,
                    );

                    let inferred_value_ty =
                        self.infer_expr(&kv.value, type_bindings, expected_return_ty);
                    value_tys.push((inferred_value_ty, kv.value.position.clone()));
                }

                let value_ty = match unify_all(&value_tys) {
                    Ok(ty) => ty,
                    Err((_, _, _, position)) => {
                        self.diagnostics.push(Diagnostic {
                            notes: vec![],
                            fixes: vec![],
                            severity: Severity::Error,
                            message: ErrorMessage(vec![Text(
                                "Dict values have different types.".to_owned(),
                            )]),
                            position,
                        });
                        Type::Any
                    }
                };

                Type::dict(value_ty)
            }
            Expression_::TupleLiteral(items) => {
                let item_tys: Vec<_> = items
                    .iter()
                    .map(|item| self.infer_expr(item, type_bindings, expected_return_ty))
                    .collect();
                Type::Tuple(item_tys)
            }
            Expression_::StructLiteral(name_sym, fields) => {
                self.infer_struct_literal(name_sym, fields, type_bindings, expected_return_ty)
            }
            Expression_::BinaryOperator(lhs, op, rhs) => {
                self.infer_binary_op(lhs, op, rhs, type_bindings, expected_return_ty)
            }
            Expression_::Variable(sym) => self.infer_var(expr_id, sym),
            Expression_::FunctionCall(recv, paren_args) => {
                self.infer_call(pos, recv, paren_args, type_bindings, expected_return_ty)
            }
            Expression_::MethodCall(recv, sym, paren_args) => {
                self.infer_method_call(recv, sym, paren_args, type_bindings, expected_return_ty)
            }
            Expression_::DotAccess(recv, field_sym) => {
                self.infer_dot_access(recv, field_sym, type_bindings, expected_return_ty)
            }
            Expression_::NamespaceAccess(recv, sym) => {
                self.infer_namespace_access(recv, sym, type_bindings, expected_return_ty)
            }
            Expression_::FunLiteral(fun_info) => {
                // Construct a Fun type and check that this literal has that type.
                //
                // Since check_expr_ may return a more precise (narrower) type, this effectively
                // gives us some inference anyway.
                //
                // `fun(x: String) { x ^ "abc" }` is correctly inferred as a string ->
                // string function.
                let param_tys = fun_info
                    .params
                    .params
                    .iter()
                    .map(|param| match &param.hint {
                        Some(hint) => {
                            Type::from_hint(hint, &self.env.types, type_bindings).unwrap_or_err_ty()
                        }
                        None => Type::Any,
                    })
                    .collect::<Vec<_>>();

                let return_ty = match &fun_info.return_hint {
                    Some(hint) => {
                        Type::from_hint(hint, &self.env.types, type_bindings).unwrap_or_err_ty()
                    }
                    None => Type::Any,
                };

                let expected_ty = Type::Fun {
                    type_params: vec![],
                    params: param_tys,
                    return_: Box::new(return_ty),
                    name_sym: None,
                };
                self.check_expr_(
                    &expected_ty,
                    expr_,
                    pos,
                    expr_id,
                    type_bindings,
                    expected_return_ty,
                    None,
                )
            }
            Expression_::Assert(expr) => {
                self.check_expr(&Type::bool(), expr, type_bindings, expected_return_ty, None);
                Type::unit()
            }
            Expression_::Parentheses(paren) => {
                self.infer_expr(&paren.expr, type_bindings, expected_return_ty)
            }
            Expression_::Invalid => {
                // We've already emitted a parse error, so use the
                // bottom type to prevent later type errors.
                Type::no_value()
            }
        }
    }

    fn infer_dot_access(
        &mut self,
        recv: &Rc<Expression>,
        field_sym: &Symbol,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        let recv_ty = self.infer_expr(recv, type_bindings, expected_return_ty);
        let Some(recv_ty_name) = recv_ty.type_name() else {
            return Type::error("No type name found for this receiver");
        };

        match recv_ty {
            Type::UserDefined {
                kind: TypeDefKind::Struct,
                ref name,
                ..
            } => {
                if let Some(TypeDef::Struct(struct_info)) = self.env.get_type_def(name) {
                    for field in &struct_info.fields {
                        if field.sym.name == field_sym.name {
                            self.id_to_def_pos
                                .insert(field_sym.id, field.sym.position.clone());

                            let field_ty =
                                Type::from_hint(&field.hint, &self.env.types, type_bindings)
                                    .unwrap_or_err_ty();
                            return field_ty;
                        }
                    }

                    let notes = match recv_ty.def_sym_pos(self.env) {
                        Some(pos) => vec![(
                            ErrorMessage(vec![
                                msgcode!("{}", recv_ty_name),
                                msgtext!(" is defined here."),
                            ]),
                            pos,
                        )],
                        None => vec![],
                    };

                    let methods = self
                        .env
                        .types
                        .get(&recv_ty_name)
                        .cloned()
                        .map(|tdm| tdm.methods)
                        .unwrap_or_default();

                    let mut fixes = vec![];
                    let suggest = if methods.contains_key(&field_sym.name) {
                        fixes.push(Autofix {
                            description: format!("Use `{}()` here.", field_sym.name),
                            position: field_sym.position.clone(),
                            new_text: format!("{}()", field_sym.name),
                        });

                        format!(" Did you mean `{}()`?", field_sym.name)
                    } else {
                        "".to_owned()
                    };

                    self.diagnostics.push(Diagnostic {
                        notes,
                        fixes,
                        severity: Severity::Error,
                        message: ErrorMessage(vec![
                            msgtext!("Struct "),
                            msgcode!("{}", recv_ty_name),
                            msgtext!(" has no field "),
                            msgcode!("{}", field_sym.name),
                            msgtext!(".{}", suggest),
                        ]),
                        position: field_sym.position.clone(),
                    });

                    Type::error("No struct field with this name")
                } else {
                    let methods = self
                        .env
                        .types
                        .get(&recv_ty_name)
                        .cloned()
                        .map(|tdm| tdm.methods)
                        .unwrap_or_default();

                    let mut fixes = vec![];
                    let suggest = if methods.contains_key(&field_sym.name) {
                        fixes.push(Autofix {
                            description: format!("Use `{}()` here.", field_sym.name),
                            position: field_sym.position.clone(),
                            new_text: format!("{}()", field_sym.name),
                        });

                        format!(" Did you mean `{}()`?", field_sym.name)
                    } else {
                        "".to_owned()
                    };

                    self.diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes,
                        severity: Severity::Error,
                        message: ErrorMessage(vec![
                            msgcode!("{}", recv_ty_name),
                            msgtext!(" is not a struct.{}", suggest),
                        ]),
                        position: field_sym.position.clone(),
                    });

                    Type::error("No type with this name or type is not a struct")
                }
            }
            _ => {
                let methods = self
                    .env
                    .types
                    .get(&recv_ty_name)
                    .cloned()
                    .map(|tdm| tdm.methods)
                    .unwrap_or_default();

                let mut fixes = vec![];
                let suggest = if methods.contains_key(&field_sym.name) {
                    fixes.push(Autofix {
                        description: format!("Use `{}()` here.", field_sym.name),
                        position: field_sym.position.clone(),
                        new_text: format!("{}()", field_sym.name),
                    });

                    format!(" Did you mean `{}()`?", field_sym.name)
                } else {
                    "".to_owned()
                };

                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes,
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgcode!("{}", recv_ty_name),
                        msgtext!(" is not a struct.{}", suggest),
                    ]),
                    position: field_sym.position.clone(),
                });

                Type::error("This type is not a user-defined type")
            }
        }
    }

    fn infer_method_call(
        &mut self,
        recv: &Rc<Expression>,
        sym: &Symbol,
        paren_args: &ParenthesizedArguments,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        let receiver_ty = self.infer_expr(recv, type_bindings, expected_return_ty);
        if matches!(receiver_ty, Type::Error { .. }) {
            for arg in &paren_args.arguments {
                self.infer_expr(&arg.expr, type_bindings, expected_return_ty);
            }

            // Allow calling methods on error types, to avoid cascading errors.
            return Type::error("Called method on an error type");
        }

        let Some(receiver_ty_name) = receiver_ty.type_name() else {
            for arg in &paren_args.arguments {
                self.infer_expr(&arg.expr, type_bindings, expected_return_ty);
            }

            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![],
                severity: Severity::Error,
                message: ErrorMessage(vec![
                    msgtext!("Expected a type with a "),
                    msgcode!("{}", sym.name),
                    msgtext!(" method, but got "),
                    msgcode!("{}", receiver_ty),
                    msgtext!("."),
                ]),
                position: recv.position.clone(),
            });
            return Type::error("No type name for this method receiver");
        };

        let methods = self
            .env
            .types
            .get(&receiver_ty_name)
            .cloned()
            .map(|tdm| tdm.methods)
            .unwrap_or_default();

        match methods.get(&sym.name) {
            Some(method_info) => {
                self.id_to_def_pos
                    .insert(sym.id, method_info.name_sym.position.clone());

                let Some(fun_info) = method_info.fun_info() else {
                    self.diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                        message: ErrorMessage(vec![msgtext!("Tried to call a method that has no fun_info. This means there's a bug in prelude loading.")]),
                        position: sym.position.clone(),
                    });
                    return Type::error("This method has no fun_info");
                };

                if let Some(def_id) = fun_info.item_id {
                    self.record_callee(def_id);
                }

                let mut ty_var_env = TypeVarEnv::default();
                for type_param in &fun_info.type_params {
                    ty_var_env.insert(type_param.name.clone(), None);
                }

                let param_decl_tys: Vec<Type> = fun_info
                    .params
                    .params
                    .iter()
                    .map(|sym_with_hint| match &sym_with_hint.hint {
                        Some(hint) => {
                            Type::from_hint(hint, &self.env.types, &ty_var_env).unwrap_or_err_ty()
                        }
                        None => Type::Any,
                    })
                    .collect();

                let recv_decl_ty =
                    Type::from_hint(&method_info.receiver_hint, &self.env.types, &ty_var_env)
                        .unwrap_or_err_ty();
                unify_and_solve_ty(&recv_decl_ty, &receiver_ty, &mut ty_var_env);

                let mut arg_tys = vec![];
                for arg in &paren_args.arguments {
                    let arg_ty = self.infer_expr(&arg.expr, type_bindings, expected_return_ty);
                    arg_tys.push((arg_ty, arg.expr.position.clone(), arg.comma.clone()));
                }

                for (param_ty, (arg_ty, _, _)) in param_decl_tys.iter().zip(arg_tys.iter()) {
                    unify_and_solve_ty(param_ty, arg_ty, &mut ty_var_env);
                }

                let params = param_decl_tys
                    .iter()
                    .map(|param_decl_ty| substitute_ty_vars(param_decl_ty, &ty_var_env))
                    .collect::<Vec<_>>();

                if fun_info.params.params.len() == paren_args.arguments.len() {
                    // Only check argument types if we have the right number of
                    // arguments. Otherwise, it's likely that the types are valid,
                    // but there were missing previous arguments.
                    for (i, (param_ty, (arg_ty, arg_pos, _))) in
                        params.iter().zip(&arg_tys).enumerate()
                    {
                        if !is_subtype(arg_ty, param_ty) {
                            let note = fun_info
                                .params
                                .params
                                .get(i)
                                .map(|param| param_declared_note(param, param_ty));
                            let mut notes = as_notes(note.as_ref());
                            if let Some(arg) = paren_args.arguments.get(i) {
                                notes.extend(self.missing_annotation_note(
                                    &arg.expr.expr_,
                                    param_ty,
                                    arg_ty,
                                ));
                            }
                            self.diagnostics.push(Diagnostic {
                                notes,
                                fixes: vec![],
                                severity: Severity::Error,
                                message: format_type_mismatch(param_ty, arg_ty),
                                position: arg_pos.clone(),
                            });
                        }
                    }
                } else {
                    let name = format!("{}::{}", receiver_ty_name, sym.name);
                    self.arity_diagnostics(Some(&name), &params, &arg_tys, paren_args);
                }

                let (more_diagnostics, ret_ty) = subst_type_vars_in_meth_return_ty(
                    self.env,
                    method_info,
                    &recv.position,
                    &receiver_ty,
                    &arg_tys,
                    &mut ty_var_env,
                );
                self.diagnostics.extend(more_diagnostics);

                ret_ty
            }
            None => {
                // No method exists with that name on this type.

                for arg in &paren_args.arguments {
                    self.infer_expr(&arg.expr, type_bindings, expected_return_ty);
                }

                let mut fixes = vec![];

                let available_methods = methods.keys().collect::<Vec<_>>();
                let suggest = if let Some(similar) = most_similar(&available_methods, &sym.name) {
                    let fix = Autofix {
                        description: format!("Use `{}` here.", similar),
                        position: sym.position.clone(),
                        new_text: similar.text.to_string(),
                    };
                    fixes.push(fix);

                    // TODO: consider arity and types when
                    // trying to suggest the best
                    // alternative.
                    format!(" Did you mean `{similar}`?")
                } else {
                    "".to_owned()
                };

                self.diagnostics.push(Diagnostic {
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgcode!("{}", receiver_ty_name),
                        msgtext!(" has no method "),
                        msgcode!("{}", sym.name),
                        msgtext!(".{}", suggest),
                    ]),
                    position: sym.position.clone(),
                    notes: vec![],
                    fixes,
                });
                Type::error("No such method on this type")
            }
        }
    }

    fn infer_call(
        &mut self,
        pos: &Position,
        recv: &Expression,
        paren_args: &ParenthesizedArguments,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        if let Expression_::Variable(s) = &recv.expr_ {
            if s.name.as_str() == "todo" && self.bindings.get(&SymbolName::from("todo")).is_none() {
                self.diagnostics.push(Diagnostic {
                    message: ErrorMessage(vec![Text("Unfinished code.".to_owned())]),
                    position: pos.clone(),
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Warning,
                });
            }
        }

        let recv_ty = self.infer_expr(recv, type_bindings, expected_return_ty);

        match recv_ty {
            Type::Fun {
                type_params,
                params,
                return_,
                name_sym,
            } => {
                let mut ty_var_env = TypeVarEnv::default();
                for type_param in type_params {
                    ty_var_env.insert(type_param.clone(), None);
                }

                let mut arg_tys = vec![];
                for arg in &paren_args.arguments {
                    let arg_ty = self.infer_expr(&arg.expr, type_bindings, expected_return_ty);

                    arg_tys.push((arg_ty, arg.expr.position.clone(), arg.comma.clone()));
                }

                for (param_ty, (arg_ty, _, _)) in params.iter().zip(arg_tys.iter()) {
                    unify_and_solve_ty(param_ty, arg_ty, &mut ty_var_env);
                }

                let params = params
                    .iter()
                    .map(|p| substitute_ty_vars(p, &ty_var_env))
                    .collect::<Vec<_>>();

                if params.len() == arg_tys.len() {
                    // Only check argument types if we have the right number of
                    // arguments. Otherwise, it's likely that the types are valid,
                    // but there were missing previous arguments.
                    for (i, (param_ty, (arg_ty, arg_pos, _))) in
                        params.iter().zip(&arg_tys).enumerate()
                    {
                        if !is_subtype(arg_ty, param_ty) {
                            let note = self.callee_param_note(recv, i, param_ty);
                            let mut notes = as_notes(note.as_ref());
                            if let Some(arg) = paren_args.arguments.get(i) {
                                notes.extend(self.missing_annotation_note(
                                    &arg.expr.expr_,
                                    param_ty,
                                    arg_ty,
                                ));
                            }
                            self.diagnostics.push(Diagnostic {
                                notes,
                                fixes: vec![],
                                severity: Severity::Error,
                                message: format_type_mismatch(param_ty, arg_ty),
                                position: arg_pos.clone(),
                            });
                        }
                    }
                } else {
                    let name = name_sym.map(|sym| sym.name.text.to_string());
                    self.arity_diagnostics(name.as_ref(), &params, &arg_tys, paren_args);
                }

                substitute_ty_vars(&return_, &ty_var_env)
            }
            Type::Error {
                internal_reason,
                inferred_type: _,
            } => {
                for arg in &paren_args.arguments {
                    // We still want to check arguments as far as possible.
                    self.infer_expr(&arg.expr, type_bindings, expected_return_ty);
                }

                // If the receiver is an error, propagate the
                // reason to aid debugging, but not the
                // inferred type (which isn't relevant).
                Type::Error {
                    internal_reason,
                    inferred_type: None,
                }
            }
            _ if recv_ty.is_no_value() => {
                for arg in &paren_args.arguments {
                    // We still want to check arguments as far as possible.
                    self.infer_expr(&arg.expr, type_bindings, expected_return_ty);
                }

                // NoValue is a bottom type, so it's a subtype of any
                // function type. Calling it produces NoValue.
                Type::no_value()
            }
            _ => {
                for arg in &paren_args.arguments {
                    // We still want to check arguments as far as possible.
                    self.infer_expr(&arg.expr, type_bindings, expected_return_ty);
                }

                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message: format_mismatch_text("a function", &recv_ty),
                    position: recv.position.clone(),
                });

                Type::Error {
                    internal_reason: "Calling something that isn't a function".to_owned(),
                    inferred_type: None,
                }
            }
        }
    }

    fn infer_var(&mut self, expr_id: SyntaxId, sym: &Symbol) -> Type {
        // Store visible bindings at this expression for code completion.
        self.id_to_bindings
            .insert(expr_id, self.bindings.all_bindings());

        if let Some((value_ty, position)) = self.bindings.get(&sym.name) {
            self.id_to_def_pos.insert(sym.id, position.clone());
            self.id_to_ty.insert(sym.id, value_ty.clone());
            self.id_to_ty.insert(expr_id, value_ty.clone());
            return value_ty.clone();
        }

        let Some(value) = self.get_var(&sym.name) else {
            let ty = Type::Error {
                internal_reason: "Unbound variable".to_owned(),
                inferred_type: None,
            };
            // Treat this variable as locally bound in the
            // rest of the scope, to prevent cascading
            // errors.
            self.set_binding(sym, ty.clone());

            if sym.name.as_str() != "__BUILT_IN_IMPLEMENTATION" {
                let mut fixes = vec![];

                let ns = self.env.get_namespace(&self.path.path).expect(&format!(
                    "Should have a namespace created for this path: {}",
                    self.path.path.display()
                ));
                let ns_names: Vec<SymbolName> = ns.borrow().values.keys().cloned().collect();
                // Exclude error-typed bindings: these are placeholders for
                // other unbound symbols (added above to prevent cascading
                // errors), not real local variables.
                let local_names: Vec<SymbolName> = self
                    .bindings
                    .all_bindings()
                    .into_iter()
                    .filter(|(_, ty)| !ty.is_error())
                    .map(|(name, _)| name)
                    .collect();
                let available: Vec<&SymbolName> =
                    ns_names.iter().chain(local_names.iter()).collect();

                let suggest = if let Some(similar) = most_similar(&available, &sym.name) {
                    fixes.push(Autofix {
                        description: format!("Use `{}` here.", similar),
                        position: sym.position.clone(),
                        new_text: similar.text.to_string(),
                    });

                    format!(" Did you mean `{similar}`?")
                } else {
                    "".to_owned()
                };

                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes,
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgtext!("Unbound symbol: "),
                        msgcode!("{}", sym.name),
                        msgtext!("{}", suggest),
                    ]),
                    position: sym.position.clone(),
                });
            }

            return ty;
        };

        let fun_info = match value.as_ref() {
            Value_::Fun { fun_info, .. } => Some(fun_info),
            Value_::Closure(_, fun_info, ..) => Some(fun_info),
            Value_::BuiltInFunction(_, fun_info, _) => fun_info.as_ref(),
            _ => None,
        };
        if let Some(fun_info) = fun_info {
            if let Some(def_id) = fun_info.item_id {
                self.record_callee(def_id);
            }

            if let Some(fun_sym) = &fun_info.name_sym {
                self.id_to_def_pos.insert(sym.id, fun_sym.position.clone());
            }

            if let Some(doc_comment) = &fun_info.doc_comment {
                self.id_to_doc_comment.insert(sym.id, doc_comment.clone());
            }
        }

        if matches!(
            value.as_ref(),
            Value_::EnumVariant { .. } | Value_::EnumConstructor { .. }
        ) {
            self.save_enum_variant_id(sym, value.clone());
        }

        Type::from_value(&value)
    }

    fn infer_binary_op(
        &mut self,
        lhs: &Expression,
        op: &BinaryOperatorSymbol,
        rhs: &Expression,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        match op.kind {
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
            | BinaryOperatorKind::GreaterThanOrEqual => {
                self.infer_int_binop(lhs, rhs, op, type_bindings, expected_return_ty)
            }
            BinaryOperatorKind::AddFloat
            | BinaryOperatorKind::SubtractFloat
            | BinaryOperatorKind::MultiplyFloat
            | BinaryOperatorKind::DivideFloat
            | BinaryOperatorKind::LessThanFloat
            | BinaryOperatorKind::LessThanOrEqualFloat
            | BinaryOperatorKind::GreaterThanFloat
            | BinaryOperatorKind::GreaterThanOrEqualFloat => {
                self.infer_float_binop(lhs, rhs, op, type_bindings, expected_return_ty)
            }
            BinaryOperatorKind::Equal | BinaryOperatorKind::NotEqual => {
                let lhs_ty = self.infer_expr(lhs, type_bindings, expected_return_ty);
                let rhs_ty = self.infer_expr(rhs, type_bindings, expected_return_ty);

                if !is_subtype(&lhs_ty, &rhs_ty) && !is_subtype(&rhs_ty, &lhs_ty) {
                    self.diagnostics.push(Diagnostic {
                        notes: vec![
                            (
                                ErrorMessage(vec![
                                    msgtext!("This has type "),
                                    msgcode!("{}", lhs_ty),
                                    msgtext!("."),
                                ]),
                                lhs.position.clone(),
                            ),
                            (
                                ErrorMessage(vec![
                                    msgtext!("This has type "),
                                    msgcode!("{}", rhs_ty),
                                    msgtext!("."),
                                ]),
                                rhs.position.clone(),
                            ),
                        ],
                        fixes: vec![],
                        severity: Severity::Warning,
                        message: ErrorMessage(vec![msgtext!(
                            "You are comparing values of different types."
                        )]),
                        position: op.position.clone(),
                    });
                }

                Type::bool()
            }
            BinaryOperatorKind::And | BinaryOperatorKind::Or => {
                self.check_expr(&Type::bool(), lhs, type_bindings, expected_return_ty, None);
                self.check_expr(&Type::bool(), rhs, type_bindings, expected_return_ty, None);

                Type::bool()
            }
            BinaryOperatorKind::StringConcat => {
                self.check_expr(
                    &Type::string(),
                    lhs,
                    type_bindings,
                    expected_return_ty,
                    None,
                );
                self.check_expr(
                    &Type::string(),
                    rhs,
                    type_bindings,
                    expected_return_ty,
                    None,
                );

                Type::string()
            }
        }
    }

    fn infer_float_binop(
        &mut self,
        lhs: &Expression,
        rhs: &Expression,
        op: &BinaryOperatorSymbol,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        let inferred_lhs_ty = self.infer_expr(lhs, type_bindings, expected_return_ty);
        let inferred_rhs_ty = self.infer_expr(rhs, type_bindings, expected_return_ty);

        // Add a special case for users confusing the int and float operators.
        if is_subtype(&inferred_lhs_ty, &Type::int()) && is_subtype(&inferred_rhs_ty, &Type::int())
        {
            let (int_op, float_op) = match op.kind {
                BinaryOperatorKind::AddFloat => ("+", "+."),
                BinaryOperatorKind::SubtractFloat => ("-", "-."),
                BinaryOperatorKind::MultiplyFloat => ("*", "*."),
                BinaryOperatorKind::DivideFloat => ("/", "/."),
                BinaryOperatorKind::LessThanFloat => ("<", "<."),
                BinaryOperatorKind::LessThanOrEqualFloat => ("<=", "<=."),
                BinaryOperatorKind::GreaterThanFloat => (">", ">."),
                BinaryOperatorKind::GreaterThanOrEqualFloat => (">=", ">=."),
                _ => unreachable!(),
            };

            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![Autofix {
                    description: format!("Replace `{}` with `{}`", float_op, int_op),
                    position: op.position.clone(),
                    new_text: int_op.to_owned(),
                }],
                severity: Severity::Error,
                message: ErrorMessage(vec![
                    msgtext!("You can only use "),
                    msgcode!("{}", float_op),
                    msgtext!(" for "),
                    msgcode!("{}", "Float"),
                    msgtext!(" values. For "),
                    msgcode!("{}", "Int"),
                    msgtext!(" values, use "),
                    msgcode!("{}", int_op),
                    msgtext!(" instead."),
                ]),
                position: op.position.clone(),
            });
        } else {
            for (operand, operand_ty) in [(lhs, &inferred_lhs_ty), (rhs, &inferred_rhs_ty)] {
                if !is_subtype(operand_ty, &Type::float()) {
                    let note =
                        self.missing_annotation_note(&operand.expr_, &Type::float(), operand_ty);
                    self.diagnostics.push(Diagnostic {
                        notes: as_notes(note.as_ref()),
                        fixes: vec![],
                        severity: Severity::Error,
                        message: format_type_mismatch(&Type::float(), operand_ty),
                        position: operand.position.clone(),
                    });
                }
            }
        }

        match op.kind {
            BinaryOperatorKind::LessThanFloat
            | BinaryOperatorKind::LessThanOrEqualFloat
            | BinaryOperatorKind::GreaterThanFloat
            | BinaryOperatorKind::GreaterThanOrEqualFloat => Type::bool(),
            _ => Type::float(),
        }
    }

    fn infer_int_binop(
        &mut self,
        lhs: &Expression,
        rhs: &Expression,
        op: &BinaryOperatorSymbol,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        let op_pairs = match op.kind {
            BinaryOperatorKind::Add => Some(("+", "+.")),
            BinaryOperatorKind::Subtract => Some(("-", "-.")),
            BinaryOperatorKind::Multiply => Some(("*", "*.")),
            BinaryOperatorKind::Divide => Some(("/", "/.")),
            BinaryOperatorKind::LessThan => Some(("<", "<.")),
            BinaryOperatorKind::LessThanOrEqual => Some(("<=", "<=.")),
            BinaryOperatorKind::GreaterThan => Some((">", ">.")),
            BinaryOperatorKind::GreaterThanOrEqual => Some((">=", ">=.")),
            _ => None,
        };

        let inferred_lhs_ty = self.infer_expr(lhs, type_bindings, expected_return_ty);
        let inferred_rhs_ty = self.infer_expr(rhs, type_bindings, expected_return_ty);

        if let Some((int_op, float_op)) = op_pairs {
            // Add a special case for users confusing the int and float operators.
            if is_subtype_not_error(&inferred_lhs_ty, &Type::float())
                && is_subtype_not_error(&inferred_rhs_ty, &Type::float())
            {
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![Autofix {
                        description: format!("Replace `{}` with `{}`", int_op, float_op),
                        position: op.position.clone(),
                        new_text: float_op.to_owned(),
                    }],
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgtext!("You can only use "),
                        msgcode!("{}", int_op),
                        msgtext!(" for "),
                        msgcode!("{}", "Int"),
                        msgtext!(" values. For "),
                        msgcode!("{}", "Float"),
                        msgtext!(" values, use "),
                        msgcode!("{}", float_op),
                        msgtext!(" instead."),
                    ]),
                    position: op.position.clone(),
                });

                return Type::error("Used integer operation on floats");
            }

            // Check if user is trying to concatenate strings with +.
            if op.kind == BinaryOperatorKind::Add
                && is_subtype_not_error(&inferred_lhs_ty, &Type::string())
                && is_subtype_not_error(&inferred_rhs_ty, &Type::string())
            {
                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![Autofix {
                        description: "Replace `+` with `^`".to_owned(),
                        position: op.position.clone(),
                        new_text: "^".to_owned(),
                    }],
                    severity: Severity::Error,
                    message: ErrorMessage(vec![
                        msgtext!("You can only use "),
                        msgcode!("+"),
                        msgtext!(" for "),
                        msgcode!("Int"),
                        msgtext!(" values. For "),
                        msgcode!("String"),
                        msgtext!(" values, use "),
                        msgcode!("^"),
                        msgtext!(" instead."),
                    ]),
                    position: op.position.clone(),
                });

                return Type::error("Used + on strings");
            }
        }

        for (operand, operand_ty) in [(lhs, &inferred_lhs_ty), (rhs, &inferred_rhs_ty)] {
            if !is_subtype(operand_ty, &Type::int()) {
                let note = self.missing_annotation_note(&operand.expr_, &Type::int(), operand_ty);
                self.diagnostics.push(Diagnostic {
                    notes: as_notes(note.as_ref()),
                    fixes: vec![],
                    severity: Severity::Error,
                    message: format_type_mismatch(&Type::int(), operand_ty),
                    position: operand.position.clone(),
                });
            }
        }

        match op.kind {
            BinaryOperatorKind::LessThan
            | BinaryOperatorKind::LessThanOrEqual
            | BinaryOperatorKind::GreaterThan
            | BinaryOperatorKind::GreaterThanOrEqual => Type::bool(),
            _ => Type::int(),
        }
    }

    fn infer_struct_literal(
        &mut self,
        name_sym: &crate::parser::ast::TypeSymbol,
        fields: &[(Symbol, Rc<Expression>)],
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        let field_tys: Vec<(&Symbol, Position, Type)> = fields
            .iter()
            .map(|(sym, expr)| {
                let ty = self.infer_expr(expr, type_bindings, expected_return_ty);
                (sym, expr.position.clone(), ty)
            })
            .collect();

        if let Some(TypeDef::Struct(struct_info)) = self.env.get_type_def(&name_sym.name) {
            self.id_to_def_pos
                .insert(name_sym.id, struct_info.name_sym.position.clone());

            let mut ty_var_env = TypeVarEnv::default();
            for type_param in &struct_info.type_params {
                ty_var_env.insert(type_param.name.clone(), None);
            }

            let mut sym_to_expected_ty: FxHashMap<SymbolName, (Position, Type)> =
                FxHashMap::default();
            for field in &struct_info.fields {
                let ty =
                    Type::from_hint(&field.hint, &self.env.types, &ty_var_env).unwrap_or_err_ty();
                sym_to_expected_ty.insert(field.sym.name.clone(), (field.sym.position.clone(), ty));
            }

            // Solve the struct's type parameters from the field
            // values, e.g. `Box{ value: 1 }` solves `T` to `Int` for
            // `struct Box<T> { value: T }`.
            for (sym, _, ty) in &field_tys {
                if let Some((_, field_decl_ty)) = sym_to_expected_ty.get(&sym.name) {
                    unify_and_solve_ty(field_decl_ty, ty, &mut ty_var_env);
                }
            }

            for (sym, expr_pos, ty) in field_tys {
                let Some((field_pos, field_decl_ty)) = sym_to_expected_ty.get(&sym.name) else {
                    continue;
                };

                self.id_to_def_pos.insert(sym.id, field_pos.clone());

                let field_ty = substitute_ty_vars(field_decl_ty, &ty_var_env);
                if !is_subtype(&ty, &field_ty) {
                    let mut message_parts = vec![msgtext!("Expected ")];
                    message_parts.extend_from_slice(&field_ty.as_message_parts());
                    message_parts.push(msgtext!(" for this field but got "));
                    message_parts.extend_from_slice(&ty.as_message_parts());
                    message_parts.push(msgtext!("."));

                    self.diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                        message: ErrorMessage(message_parts),
                        position: expr_pos,
                    });
                }
            }

            let mut resolved_arguments = vec![];
            for type_param in &struct_info.type_params {
                let mut resolved_argument = Type::error("not found in env after solving");
                if let Some(Some(bound_ty)) = ty_var_env.get(&type_param.name) {
                    resolved_argument = bound_ty.clone();
                }

                resolved_arguments.push(resolved_argument);
            }

            Type::UserDefined {
                kind: TypeDefKind::Struct,
                name: name_sym.name.clone(),
                args: resolved_arguments,
            }
        } else {
            Type::Error {
                internal_reason: "Unbound struct name".to_owned(),
                inferred_type: None,
            }
        }
    }

    fn infer_if(
        &mut self,
        cond_expr: &Expression,
        then_block: &Block,
        else_block: &Option<Block>,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        self.check_expr(
            &Type::bool(),
            cond_expr,
            type_bindings,
            expected_return_ty,
            None,
        );

        match else_block {
            Some(else_block) => {
                let then_ty = self.infer_block(then_block, type_bindings, expected_return_ty);
                let else_ty = self.infer_block(else_block, type_bindings, expected_return_ty);

                match unify(&then_ty, &else_ty) {
                    Some(ty) => ty,
                    None => {
                        let message = ErrorMessage(vec![
                            msgcode!("if"),
                            msgtext!(" and "),
                            msgcode!("else"),
                            msgtext!(" have incompatible types: "),
                            msgcode!("{}", then_ty),
                            msgtext!(" and "),
                            msgcode!("{}", else_ty),
                            msgtext!("."),
                        ]);

                        let then_position = match then_block.exprs.last() {
                            Some(last_expr) => last_expr.position.clone(),
                            None => cond_expr.position.clone(),
                        };
                        let else_position = match else_block.exprs.last() {
                            Some(last_expr) => last_expr.position.clone(),
                            None => cond_expr.position.clone(),
                        };

                        self.diagnostics.push(Diagnostic {
                            notes: vec![(
                                ErrorMessage(vec![
                                    msgtext!("This branch has type "),
                                    msgcode!("{}", then_ty),
                                    msgtext!("."),
                                ]),
                                then_position,
                            )],
                            fixes: vec![],
                            severity: Severity::Error,
                            message,
                            position: else_position,
                        });

                        Type::error("Incompatible if blocks")
                    }
                }
            }
            None => {
                self.infer_block(then_block, type_bindings, expected_return_ty);
                Type::unit()
            }
        }
    }

    fn infer_try(
        &mut self,
        try_body: &Block,
        catch_sym: &Symbol,
        catch_body: &Block,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        let try_ty = self.infer_block(try_body, type_bindings, expected_return_ty);

        self.bindings.enter_block();
        self.set_binding(catch_sym, Type::Any);
        let catch_ty = self.infer_block(catch_body, type_bindings, expected_return_ty);
        self.bindings.exit_block();

        match unify(&try_ty, &catch_ty) {
            Some(ty) => ty,
            None => {
                let message = ErrorMessage(vec![
                    msgcode!("try"),
                    msgtext!(" and "),
                    msgcode!("catch"),
                    msgtext!(" have incompatible types: "),
                    msgcode!("{}", try_ty),
                    msgtext!(" and "),
                    msgcode!("{}", catch_ty),
                    msgtext!("."),
                ]);

                let position = match try_body.exprs.last() {
                    Some(last_expr) => last_expr.position.clone(),
                    None => Position::merge(&try_body.open_brace, &try_body.close_brace),
                };

                self.diagnostics.push(Diagnostic {
                    notes: vec![],
                    fixes: vec![],
                    severity: Severity::Error,
                    message,
                    position,
                });

                Type::error("Incompatible try/catch blocks")
            }
        }
    }

    fn infer_namespace_access(
        &mut self,
        recv: &Expression,
        sym: &Symbol,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
    ) -> Type {
        self.check_expr(
            &Type::namespace(),
            recv,
            type_bindings,
            expected_return_ty,
            None,
        );

        let Expression_::Variable(recv_symbol) = &recv.expr_ else {
            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![],
                severity: Severity::Warning,
                message: ErrorMessage(vec![msgtext!(
                    "Cannot statically determine the namespace here."
                )]),
                position: recv.position.clone(),
            });

            return Type::Any;
        };

        if let Some((ty, binding_pos)) = self.bindings.get(&recv_symbol.name) {
            // The namespace receiver symbol is locally bound, e.g.
            //
            // ```
            // let x = some_ns
            // x::foo()
            // ```
            self.id_to_def_pos
                .insert(recv_symbol.id, binding_pos.clone());

            if ty.is_error() {
                return Type::error("Accessing namespace on error value");
            }

            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![],
                severity: Severity::Warning,
                message: ErrorMessage(vec![msgtext!(
                    "Cannot statically determine the namespace here."
                )]),
                position: recv.position.clone(),
            });

            return Type::Any;
        }

        let Some(value) = self.get_var(&recv_symbol.name) else {
            return Type::error("Unbound symbol (expected a namespace)");
        };

        match value.as_ref() {
            Value_::Namespace {
                ns_info,
                imported_name_sym,
            } => {
                self.id_to_def_pos
                    .insert(recv_symbol.id, imported_name_sym.position.clone());

                let ns_info = ns_info.borrow();
                let values = &ns_info.values;

                match values.get(&sym.name) {
                    Some(value) => {
                        if let Some(fun_info) = value.fun_info() {
                            let pos = match &fun_info.name_sym {
                                Some(name_sym) => name_sym.position.clone(),
                                None => fun_info.pos.clone(),
                            };
                            self.id_to_def_pos.insert(sym.id, pos);
                        }

                        if !ns_info.exported_syms.contains(&sym.name) {
                            let mut name_pos = None;
                            match value.as_ref() {
                                Value_::Fun { fun_info, .. }
                                | Value_::BuiltInFunction(_, Some(fun_info), _) => {
                                    if let Some(name_sym) = &fun_info.name_sym {
                                        name_pos = Some(name_sym.position.clone());
                                    }
                                }
                                _ => {}
                            }

                            let notes = match name_pos {
                                Some(name_pos) => {
                                    vec![(
                                        ErrorMessage(vec![
                                            msgcode!("{}", sym.name),
                                            msgtext!(" is defined here."),
                                        ]),
                                        name_pos,
                                    )]
                                }
                                None => vec![],
                            };

                            self.diagnostics.push(Diagnostic {
                                notes,
                                fixes: vec![],
                                severity: Severity::Error,
                                message: ErrorMessage(vec![
                                    msgcode!("{}", sym.name),
                                    msgtext!(" is not marked as "),
                                    msgcode!("public"),
                                    msgtext!(
                                        " so it cannot be used outside the file that contains it."
                                    ),
                                ]),
                                position: sym.position.clone(),
                            });
                        }

                        Type::from_value(value)
                    }
                    None => {
                        if !values.contains_key(&SymbolName {
                            text: "__PLACEHOLDER_NAMESPACE".into(),
                        }) {
                            // If this is only a placeholder because the
                            // imported file didn't exist, avoid cascading
                            // errors.

                            // TODO: suggest similar names here.
                            self.diagnostics.push(Diagnostic {
                                notes: vec![],
                                fixes: vec![],
                                severity: Severity::Error,
                                message: ErrorMessage(vec![
                                    msgcode!(
                                        "{}",
                                        self.env.relative_to_project(&ns_info.abs_path).display()
                                    ),
                                    msgtext!(" does not contain an item named "),
                                    msgcode!("{}", sym.name),
                                    msgtext!("."),
                                ]),
                                position: sym.position.clone(),
                            });
                        }

                        Type::error("No such symbol in this namespace")
                    }
                }
            }
            _ => Type::error("Expected a namespace for namespace receiver"),
        }
    }

    fn get_var(&self, name: &SymbolName) -> Option<Value> {
        let ns = self.env.get_namespace(&self.path.path).expect(&format!(
            "Should have a namespace created for this path: {}",
            self.path.path.display()
        ));
        if let Some(v) = ns.borrow().values.get(name) {
            return Some(v.clone());
        }

        None
    }

    /// Get the type of `sym` in the current scope (checking both
    /// locals and globals).
    ///
    /// Emit a diagnostic is `sym` is unbound or cannot be reassigned.
    ///
    /// If `sym` is unbound, also insert it in the current scope, to
    /// prevent cascading errors.
    fn get_var_for_assignment(&mut self, sym: &Symbol) -> Type {
        if let Some((sym_ty, position)) = self.bindings.get(&sym.name) {
            self.id_to_def_pos.insert(sym.id, position.clone());
            self.id_to_ty.insert(sym.id, sym_ty.clone());
            return sym_ty.clone();
        }

        if let Some(value) = self.get_var(&sym.name) {
            self.diagnostics.push(Diagnostic {
                notes: vec![],
                fixes: vec![],
                severity: Severity::Error,
                message: ErrorMessage(vec![
                    msgcode!("{}", &sym.name),
                    msgtext!(" is a function definition, which cannot be reassigned."),
                ]),
                position: sym.position.clone(),
            });

            return Type::from_value(&value);
        }

        // No such variable, user probably forgot `let`.
        self.diagnostics.push(Diagnostic {
            notes: vec![],
            fixes: vec![],
            severity: Severity::Error,
            message: ErrorMessage(vec![
                msgtext!("No such variable "),
                msgcode!("{}", &sym.name),
                msgtext!(". If you want to define a new local variable, write "),
                msgcode!("let {} =", sym.name),
                msgtext!("."),
            ]),
            position: sym.position.clone(),
        });

        let ty = Type::error("Unbound variable");
        self.bindings.set(sym, ty.clone());

        ty
    }

    fn set_dest_binding(&mut self, dest: &LetDestination, expr_pos: &Position, ty: Type) {
        match dest {
            LetDestination::Symbol(symbol) => self.set_binding(symbol, ty),
            LetDestination::Destructure(symbols) => match ty {
                Type::Tuple(item_tys) => {
                    if item_tys.len() != symbols.len() {
                        self.diagnostics.push(Diagnostic {
                            notes: vec![],
                            fixes: vec![],
                            severity: Severity::Error,
                            message: ErrorMessage(vec![Text(format!(
                                "Expected a tuple of size {}, but got {}.",
                                symbols.len(),
                                item_tys.len()
                            ))]),
                            position: expr_pos.clone(),
                        });
                    }

                    for (i, symbol) in symbols.iter().enumerate() {
                        let ty = match item_tys.get(i) {
                            Some(ty) => ty.clone(),
                            None => Type::error("Tuple has too many items for the value"),
                        };
                        self.set_binding(symbol, ty);
                    }
                }
                Type::Error { .. } => {
                    for symbol in symbols {
                        self.set_binding(symbol, ty.clone());
                    }
                }
                _ => {
                    self.diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                        message: format_mismatch_text("a tuple", &ty),
                        position: expr_pos.clone(),
                    });

                    let ty = Type::error("Tuple destructuring with non-tuple");
                    for symbol in symbols {
                        self.set_binding(symbol, ty.clone());
                    }
                }
            },
        }
    }

    /// When `actual_ty` is `Any` because of a variable without a type
    /// hint, return a note pointing at that variable's definition.
    fn missing_annotation_note(
        &self,
        expr_: &Expression_,
        expected_ty: &Type,
        actual_ty: &Type,
    ) -> Option<(ErrorMessage, Position)> {
        if !matches!(actual_ty, Type::Any) {
            return None;
        }

        if let Expression_::Variable(sym) = expr_ {
            let (_, binding_pos) = self.bindings.get(&sym.name)?;
            return Some((
                ErrorMessage(vec![
                    msgcode!("{}", sym.name),
                    msgtext!(" has no type annotation, so its type is "),
                    msgcode!("Any"),
                    msgtext!(". Consider adding one, e.g. "),
                    msgcode!("{}: {}", sym.name, expected_ty),
                    msgtext!("."),
                ]),
                binding_pos.clone(),
            ));
        }

        // Otherwise, look for a variable in this expression whose type
        // is `Any`, such as `x` in `[x].first().or_throw()`.
        let mut collector = VariableCollector { symbols: vec![] };
        collector.visit_expr_(expr_);
        collector.symbols.iter().find_map(|sym| {
            let (ty, binding_pos) = self.bindings.get(&sym.name)?;
            if !matches!(ty, Type::Any) {
                return None;
            }

            Some((
                ErrorMessage(vec![
                    msgtext!("This expression has type "),
                    msgcode!("Any"),
                    msgtext!(" because "),
                    msgcode!("{}", sym.name),
                    msgtext!(" has no type annotation. Consider adding one here."),
                ]),
                binding_pos.clone(),
            ))
        })
    }

    /// Check that `expr` has a type that is a subtype of
    /// `expected_ty`. Return the inferred type.
    ///
    /// The inferred type may be a narrower subtype of `expected_ty`.
    /// For example, `[]` has an inferred type of `List<NoValue>`,
    /// which is a subtype of `List<Int>`.
    ///
    /// For some expressions, checking allows us to accept
    /// expressions whose type cannot be inferred. For example,
    /// inference cannot handle `fun(x) { x.foo }` but
    /// checking can when we know the expected lambda type.
    ///
    /// When in doubt, try to add more cases to `infer_expr` when
    /// adding new types or expressions. The more we can infer, the
    /// better.
    ///
    /// However, prefer calling `check_expr` over `infer_expr` when
    /// additional type information is available. This gives us
    /// strictly more information to use in the typechecker (e.g. the
    /// lambda example above).
    fn check_expr(
        &mut self,
        expected_ty: &Type,
        expr: &Expression,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
        expected_note: Option<&(ErrorMessage, Position)>,
    ) -> Type {
        let inferred_ty = self.check_expr_(
            expected_ty,
            &expr.expr_,
            &expr.position,
            expr.id,
            type_bindings,
            expected_return_ty,
            expected_note,
        );

        self.id_to_ty.insert(expr.id, inferred_ty.clone());
        inferred_ty
    }

    fn check_expr_(
        &mut self,
        expected_ty: &Type,
        expr_: &Expression_,
        pos: &Position,
        expr_id: SyntaxId,
        type_bindings: &TypeVarEnv,
        expected_return_ty: &Type,
        expected_note: Option<&(ErrorMessage, Position)>,
    ) -> Type {
        let mut ty = match (expr_, expected_ty) {
            (
                Expression_::FunLiteral(fun_info),
                Type::Fun {
                    name_sym: _,
                    type_params: _,
                    params: expected_params,
                    return_: expected_return_ty,
                },
            ) => {
                self.bindings.enter_block();

                let mut param_tys = vec![];
                for (i, param) in fun_info.params.params.iter().enumerate() {
                    let param_ty = match &param.hint {
                        Some(hint) => {
                            let hint_ty = Type::from_hint(hint, &self.env.types, type_bindings)
                                .unwrap_or_err_ty();
                            self.save_hint_ty_id(hint, &hint_ty);
                            hint_ty
                        }
                        None => expected_params.get(i).cloned().unwrap_or(Type::Any),
                    };

                    self.set_binding(&param.symbol, param_ty.clone());
                    param_tys.push(param_ty);
                }

                let block_ty = self.check_block(
                    expected_return_ty,
                    &fun_info.body,
                    type_bindings,
                    expected_return_ty,
                    None,
                );

                if let Some(hint) = &fun_info.return_hint {
                    let hint_ty =
                        Type::from_hint(hint, &self.env.types, type_bindings).unwrap_or_err_ty();
                    self.save_hint_ty_id(hint, &hint_ty);

                    if !is_subtype(&block_ty, &hint_ty) {
                        self.diagnostics.push(Diagnostic {
                            notes: vec![],
                            fixes: vec![],
                            severity: Severity::Error,
                            message: ErrorMessage(vec![
                                msgtext!("Expected a function with return type "),
                                msgcode!("{}", hint_ty),
                                msgtext!(" but got "),
                                msgcode!("{}", block_ty),
                                msgtext!("."),
                            ]),
                            position: pos.clone(),
                        });
                    }
                }

                self.bindings.exit_block();

                Type::Fun {
                    type_params: vec![],
                    params: param_tys,
                    return_: Box::new(block_ty),
                    name_sym: None,
                }
            }
            (
                Expression_::ListLiteral(items),
                Type::UserDefined {
                    kind: TypeDefKind::Struct,
                    name,
                    args,
                },
            ) if name.as_str() == "List" && args.len() == 1 => {
                let expected_elem_ty = &args[0];

                // Even if we check, we should return the more
                // specific type. E.g. if we're checking List<Any>
                // and we infer List<Int>.

                let mut item_tys = vec![];
                for item in items {
                    let item_ty = self.check_expr(
                        expected_elem_ty,
                        &item.expr,
                        type_bindings,
                        expected_return_ty,
                        None,
                    );
                    item_tys.push((item_ty, item.expr.position.clone()));
                }

                let elem_ty = unify_all(&item_tys).unwrap_or(Type::error("Could not unify list"));
                Type::list(elem_ty)
            }
            (Expression_::Match(scrutinee, cases), _) => self.check_match(
                expected_ty,
                type_bindings,
                expected_return_ty,
                expr_id,
                pos,
                scrutinee,
                cases,
                expected_note,
            ),
            (Expression_::If(cond_expr, then_block, else_block), _) => {
                self.check_expr(
                    &Type::bool(),
                    cond_expr,
                    type_bindings,
                    expected_return_ty,
                    None,
                );

                match else_block {
                    Some(else_block) => {
                        self.check_block(
                            expected_ty,
                            then_block,
                            type_bindings,
                            expected_return_ty,
                            expected_note,
                        );
                        self.check_block(
                            expected_ty,
                            else_block,
                            type_bindings,
                            expected_return_ty,
                            expected_note,
                        );
                        expected_ty.clone()
                    }
                    None => {
                        self.infer_block(then_block, type_bindings, expected_return_ty);
                        Type::unit()
                    }
                }
            }
            (Expression_::Try(try_body, catch_sym, catch_body), _) => {
                self.check_block(
                    expected_ty,
                    try_body,
                    type_bindings,
                    expected_return_ty,
                    expected_note,
                );

                self.bindings.enter_block();
                self.set_binding(catch_sym, Type::Any);
                self.check_block(
                    expected_ty,
                    catch_body,
                    type_bindings,
                    expected_return_ty,
                    expected_note,
                );
                self.bindings.exit_block();

                expected_ty.clone()
            }
            _ => self.infer_expr_(expr_, pos, expr_id, type_bindings, expected_return_ty),
        };

        if !is_subtype(&ty, expected_ty) {
            let mut notes = as_notes(expected_note);
            notes.extend(self.missing_annotation_note(expr_, expected_ty, &ty));

            self.diagnostics.push(Diagnostic {
                notes,
                fixes: vec![],
                severity: Severity::Error,
                message: format_type_mismatch(expected_ty, &ty),
                position: pos.clone(),
            });

            ty = Type::Error {
                internal_reason: "Type mismatch".to_owned(),
                inferred_type: Some(Box::new(ty)),
            };
        }

        ty
    }

    fn set_binding(&mut self, symbol: &Symbol, ty: Type) {
        self.bindings.set(symbol, ty.clone());
        self.id_to_ty.insert(symbol.id, ty);
        self.id_to_def_pos
            .insert(symbol.id, symbol.position.clone());
    }

    /// If `recv` is a direct reference to a function whose declaration
    /// we can see, build a note pointing at the declaration of its
    /// `index`-th parameter. Returns `None` for built-ins and other
    /// callees without a useful position.
    fn callee_param_note(
        &self,
        recv: &Expression,
        index: usize,
        param_ty: &Type,
    ) -> Option<(ErrorMessage, Position)> {
        let Expression_::Variable(sym) = &recv.expr_ else {
            return None;
        };
        let value = self.get_var(&sym.name)?;
        let fun_info = value.fun_info()?;
        let param = fun_info.params.params.get(index)?;
        Some(param_declared_note(param, param_ty))
    }
}

fn enum_payload_type(env: &Env, scrutinee_ty: &Type, variant_sym: &Symbol) -> Type {
    let Some(scrutinee_ty_name) = scrutinee_ty.type_name() else {
        return Type::error(
            "No type name for match scrutinee, we should have errored elsewhere already.",
        );
    };

    let Some(type_def) = env.get_type_def(&scrutinee_ty_name) else {
        return Type::error("No type definition found with this type name.");
    };

    let TypeDef::Enum(enum_info) = type_def else {
        return Type::error("Matching on a type that isn't an enum.");
    };

    let mut relevant_variant = None;
    for variant in &enum_info.variants {
        if variant.name_sym.name == variant_sym.name {
            relevant_variant = Some(variant.clone());
        }
    }

    let Some(variant) = relevant_variant else {
        return Type::error(format!(
            "No variant found in `{}` named `{}`.",
            scrutinee_ty_name, variant_sym.name
        ));
    };

    let Some(payload_hint) = variant.payload_hint else {
        return Type::error("This enum variant does not have a payload.");
    };

    // If this is a variant like `Some(T)`, find the value for this
    // generic parameter.
    let Type::UserDefined { args, .. } = scrutinee_ty else {
        return Type::error("Match scrutinee value is not an enum.");
    };

    // Bind the enum's type parameters to the type arguments of the
    // scrutinee, so a payload hint like `List<T>` resolves to
    // `List<Int>` when matching on a `Wrap<Int>`.
    let mut type_bindings = TypeVarEnv::default();
    for (type_def_param, value_type_param) in type_def.params().iter().zip(args) {
        type_bindings.insert(type_def_param.name.clone(), Some(value_type_param.clone()));
    }

    Type::from_hint(&payload_hint, &env.types, &type_bindings).unwrap_or_err_ty()
}

/// Solve the type variables in this method, and return the resolved
/// type of the return type hint.
fn subst_type_vars_in_meth_return_ty(
    env: &Env,
    method_info: &MethodInfo,
    receiver_pos: &Position,
    receiver_ty: &Type,
    arg_tys: &[(Type, Position, Option<Position>)],
    ty_var_env: &mut TypeVarEnv,
) -> (Vec<Diagnostic>, Type) {
    let mut diagnostics = vec![];
    let Some(fun_info) = method_info.fun_info() else {
        return (diagnostics, Type::error("This method has no fun_info"));
    };

    if let Err(diagnostic) = unify_and_solve_hint(
        env,
        &method_info.receiver_hint,
        receiver_pos,
        receiver_ty,
        ty_var_env,
    ) {
        diagnostics.push(diagnostic);
    }

    subst_type_vars_in_fun_info_return_ty(env, fun_info, arg_tys, ty_var_env)
}

/// Solve the type variables in this function, and return the resolved
/// type of the return type hint.
fn subst_type_vars_in_fun_info_return_ty(
    env: &Env,
    fun_info: &FunInfo,
    arg_tys: &[(Type, Position, Option<Position>)],
    ty_var_env: &mut TypeVarEnv,
) -> (Vec<Diagnostic>, Type) {
    let mut diagnostics = vec![];

    for ((arg_ty, arg_pos, _), param) in arg_tys.iter().zip(&fun_info.params.params) {
        if let Some(param_hint) = &param.hint {
            if let Err(diagnostic) =
                unify_and_solve_hint(env, param_hint, arg_pos, arg_ty, ty_var_env)
            {
                diagnostics.push(diagnostic);
            }
        }
    }

    let ret_ty = match &fun_info.return_hint {
        Some(return_hint) => {
            let hint_name = &return_hint.sym.name;
            if let Some(ty_var_val) = ty_var_env.get(hint_name) {
                match ty_var_val {
                    Some(ty) => ty.clone(),
                    None => {
                        // This type variable was never used, other
                        // than the return position. Solve to bottom.
                        Type::no_value()
                    }
                }
            } else {
                Type::from_hint(return_hint, &env.types, ty_var_env).unwrap_or_err_ty()
            }
        }
        None => Type::Any,
    };

    (diagnostics, ret_ty)
}

/// Substitute type variables in `ty` with the bindings in
/// `ty_var_env`.
///
/// For example, if we originally saw `List<T>` but we know in this
/// context the value of `T` is `Int`, we want `List<Int>`.
fn substitute_ty_vars(ty: &Type, ty_var_env: &TypeVarEnv) -> Type {
    match ty {
        Type::Error { .. } | Type::Any => ty.clone(),
        Type::Tuple(elem_tys) => Type::Tuple(
            elem_tys
                .iter()
                .map(|ty| substitute_ty_vars(ty, ty_var_env))
                .collect(),
        ),
        Type::Fun {
            type_params,
            params,
            return_,
            name_sym,
        } => {
            let params = params
                .iter()
                .map(|p| substitute_ty_vars(p, ty_var_env))
                .collect();
            let return_ = substitute_ty_vars(return_, ty_var_env);

            Type::Fun {
                type_params: type_params.clone(),
                params,
                return_: Box::new(return_),
                name_sym: name_sym.clone(),
            }
        }
        Type::UserDefined { kind, name, args } => Type::UserDefined {
            kind: kind.clone(),
            name: name.clone(),
            args: args
                .iter()
                .map(|arg| substitute_ty_vars(arg, ty_var_env))
                .collect(),
        },
        Type::TypeParameter(name) => {
            match ty_var_env.get(name) {
                Some(ty_var_val) => ty_var_val.as_ref().cloned().unwrap_or(Type::no_value()),
                None => ty.clone(), // TODO: define an error type
            }
        }
    }
}

/// Solve type parameters in `decl_ty` (a type in a declaration
/// position, e.g. `List<T>`) so that the type matches the fully
/// solved type (e.g. `List<Int>`).
fn unify_and_solve_ty(decl_ty: &Type, solved_ty: &Type, ty_var_env: &mut TypeVarEnv) {
    match (decl_ty, solved_ty) {
        (Type::TypeParameter(n), _) => {
            ty_var_env.insert(n.clone(), Some(solved_ty.clone()));
        }
        (
            Type::Fun {
                params: decl_params,
                return_: decl_return,
                ..
            },
            Type::Fun {
                params: solved_params,
                return_: solved_return,
                ..
            },
        ) => {
            unify_and_solve_ty(decl_return, solved_return, ty_var_env);
            for (decl_param, solved_param) in decl_params.iter().zip(solved_params.iter()) {
                unify_and_solve_ty(decl_param, solved_param, ty_var_env);
            }
        }
        (
            Type::UserDefined {
                kind: decl_kind,
                name: decl_name,
                args: decl_args,
            },
            Type::UserDefined {
                kind: solved_kind,
                name: solved_name,
                args: solved_args,
            },
        ) if decl_kind == solved_kind && decl_name.text == solved_name.text => {
            for (decl_arg, solved_arg) in decl_args.iter().zip(solved_args.iter()) {
                unify_and_solve_ty(decl_arg, solved_arg, ty_var_env);
            }
        }
        _ => {}
    }
}

/// If `hint` is `Option<T>` and `ty` is the type representation of
/// `Option<Int>`, insert `T = Int` into `ty_var_env`.
fn unify_and_solve_hint(
    env: &Env,
    hint: &TypeHint,
    position: &Position,
    ty: &Type,
    ty_var_env: &mut TypeVarEnv,
) -> Result<(), Diagnostic> {
    let hint_name = &hint.sym.name;
    if let Some(ty_var_val) = ty_var_env.get(hint_name) {
        // If the type named in this hint is a generic type, we're done.
        match ty_var_val {
            Some(bound_ty) => {
                // We've already solved this type variable. Confirm
                // that this occurrence of the type variable has the
                // same type.
                if !is_subtype(ty, bound_ty) {
                    return Err(Diagnostic {
                        message: ErrorMessage(vec![
                            msgtext!("Expected "),
                            msgcode!("{}", bound_ty),
                            msgtext!(" (because "),
                            msgcode!("{}", hint.as_src()),
                            msgtext!(" is "),
                            msgcode!("{}", bound_ty),
                            msgtext!("), but got "),
                            msgcode!("{}", ty),
                            msgtext!("."),
                        ]),
                        position: position.clone(),
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Warning,
                    });
                }
            }
            None => {
                // First occurrence of this type variable, assume it
                // has the type we're seeing here.
                //
                // TODO: Accumulate constraints and solve later, so we
                // can handle multiple occurrences where some are
                // NoValue.
                ty_var_env.insert(hint_name.clone(), Some(ty.clone()));
                return Ok(());
            }
        }
    }

    if hint_name.as_str() == "Fun" && hint.args.len() == 2 {
        if let Type::Fun {
            params, return_, ..
        } = ty
        {
            // TODO: define a syntax for functions with 0 or >1 arguments.
            // TODO: this stops us typechecking invalid arity on function values passed as arguments.
            if params.len() != 1 {
                return Ok(());
            }

            // Unify the parameter type.
            unify_and_solve_hint(env, &hint.args[0], position, &params[0], ty_var_env)?;
            // Unify the return type.
            unify_and_solve_hint(env, &hint.args[1], position, return_, ty_var_env)?;
        }

        return Ok(());
    }

    let Some(type_def) = env.get_type_def(hint_name) else {
        // This hint isn't defined, and we check that elsewhere, so give up unifying.
        return Ok(());
    };

    if hint.args.len() != type_def.params().len() {
        // The hint has the wrong number of type arguments for this
        // type, which is checked elsewhere, so give up unifying.
        return Ok(());
    }

    match ty {
        Type::UserDefined {
            name: name_sym,
            args,
            ..
        } if name_sym.text == hint_name.text => {
            // TODO: stop assuming that all types are covariant.
            for (hint_arg, arg) in hint.args.iter().zip(args) {
                unify_and_solve_hint(env, hint_arg, position, arg, ty_var_env)?;
            }
        }
        _ => {
            // This value is unrelated to this hint, no solving to do.
        }
    }

    Ok(())
}

/// Unify all the types given, to a single type, if we can find a
/// compatible type.
///
/// If we can't find a compatible type, return the type and position
/// established by the earlier elements, along with the type and
/// position of the first element that didn't unify.
fn unify_all(tys: &[(Type, Position)]) -> Result<Type, (Type, Position, Type, Position)> {
    let mut unified_ty = Type::no_value();
    // The position of the earliest element whose type is still
    // reflected in `unified_ty`. Only updated when unifying actually
    // changes the accumulated type, so e.g. a later diverging (`NoValue`)
    // case doesn't steal credit for a type established earlier.
    let mut established_pos: Option<Position> = None;

    // Unify the types pairwise.
    for (ty, position) in tys {
        let Some(new_unified_ty) = unify(&unified_ty, ty) else {
            // Unifying against the initial `NoValue` accumulator always
            // succeeds, so by the time we can fail, there's at least one
            // earlier element to fall back on.
            let prev_position = established_pos.unwrap_or_else(|| tys[0].1.clone());
            return Err((unified_ty, prev_position, ty.clone(), position.clone()));
        };
        if new_unified_ty != unified_ty {
            established_pos = Some(position.clone());
        }
        unified_ty = new_unified_ty;
    }

    Ok(unified_ty)
}

/// If these two types are compatible, return the most general
/// compatible type.
///
/// ```gdn
/// (Int, NoValue) -> Int
/// (NoValue, Int) -> Int
/// (List<Int>, List<NoValue>) -> List<Int>
/// (String, Top) -> Top
/// (Int, String) -> return None
/// ```
fn unify(ty_1: &Type, ty_2: &Type) -> Option<Type> {
    if matches!(ty_1, Type::Any) || matches!(ty_2, Type::Any) {
        return Some(Type::Any);
    }

    if ty_1.is_no_value() || ty_1.is_error() {
        return Some(ty_2.clone());
    }
    if ty_2.is_no_value() || ty_2.is_error() {
        return Some(ty_1.clone());
    }
    if ty_1 == ty_2 {
        return Some(ty_1.clone());
    }

    match (ty_1, ty_2) {
        (
            Type::UserDefined {
                kind: kind_1,
                name: name_1,
                args: args_1,
            },
            Type::UserDefined {
                kind: kind_2,
                name: name_2,
                args: args_2,
            },
        ) => {
            if kind_1 != kind_2 || name_1.text != name_2.text || args_1.len() != args_2.len() {
                return None;
            }

            let mut unified_args = vec![];
            for (arg_1, arg_2) in args_1.iter().zip(args_2) {
                unified_args.push(unify(arg_1, arg_2)?);
            }

            Some(Type::UserDefined {
                kind: kind_1.clone(),
                name: name_1.clone(),
                args: unified_args,
            })
        }
        _ => {
            // TODO: functions are generic types and should be handled
            // similar to lists.
            None
        }
    }
}

fn check_match_exhaustive(
    env: &Env,
    scrutinee_pos: &Position,
    type_name: &TypeName,
    match_pos: &Position,
    cases: &[(Pattern, Block)],
    diagnostics: &mut Vec<Diagnostic>,
) {
    let Some(type_def) = env.get_type_def(type_name) else {
        return;
    };
    let TypeDef::Enum(enum_info) = type_def else {
        return;
    };

    let mut variants_remaining: FxHashMap<SymbolName, VariantInfo> = FxHashMap::default();
    for variant in &enum_info.variants {
        variants_remaining.insert(variant.name_sym.name.clone(), variant.clone());
    }

    if !enum_info.variants.is_empty() {
        let mut underscore_pos: Option<&Position> = None;
        // The end of the previous case's block, used to delete an
        // unreachable case (including its leading separator).
        let mut prev_case_end: Option<&Position> = None;

        for (pattern, block) in cases {
            // Once a `_` case has been seen, it matches everything, so
            // any later case can never be reached.
            if let Some(underscore_pos) = underscore_pos {
                // Delete from the end of the previous case to the end
                // of this one, removing the unreachable case.
                let fixes = match prev_case_end {
                    Some(prev_end) => vec![Autofix {
                        description: "Remove unreachable case".to_owned(),
                        position: Position {
                            start_offset: prev_end.end_offset,
                            end_offset: block.close_brace.end_offset,
                            line_number: prev_end.end_line_number,
                            end_line_number: block.close_brace.end_line_number,
                            column: prev_end.end_column,
                            end_column: block.close_brace.end_column,
                            path: Rc::clone(&block.close_brace.path),
                            vfs_path: block.close_brace.vfs_path.clone(),
                        },
                        new_text: String::new(),
                    }],
                    None => vec![],
                };

                diagnostics.push(Diagnostic {
                    notes: vec![(
                        ErrorMessage(vec![
                            msgtext!("This "),
                            msgcode!("_"),
                            msgtext!(" case matches everything."),
                        ]),
                        underscore_pos.clone(),
                    )],
                    fixes,
                    severity: Severity::Warning,
                    message: ErrorMessage(vec![
                        msgcode!("match"),
                        msgtext!(" cases after "),
                        msgcode!("_"),
                        msgtext!(" are never executed."),
                    ]),
                    position: pattern.variant_sym.position.clone(),
                });
                prev_case_end = Some(&block.close_brace);
                continue;
            }

            prev_case_end = Some(&block.close_brace);

            if pattern.variant_sym.name.is_underscore() {
                underscore_pos = Some(&pattern.variant_sym.position);
                continue;
            }

            match variants_remaining.remove(&pattern.variant_sym.name) {
                Some(_) => {
                    // First time we've seen this variant.
                }
                None => {
                    diagnostics.push(Diagnostic {
                        notes: vec![],
                        fixes: vec![],
                        severity: Severity::Error,
                        message: ErrorMessage(vec![Text(
                            "Duplicate case in pattern match.".to_owned(),
                        )]),
                        position: pattern.variant_sym.position.clone(),
                    });
                }
            }
        }

        // If any cases are _, this match is exhaustive.
        if underscore_pos.is_some() {
            return;
        }
    }

    let missing_variants: Vec<&VariantInfo> = enum_info
        .variants
        .iter()
        .filter(|v| variants_remaining.contains_key(&v.name_sym.name))
        .collect();

    if missing_variants.is_empty() {
        return;
    }

    // Complain about the first missing variant in source code order,
    // mentioning the count of any others.
    let first_missing = missing_variants[0];
    let others = missing_variants.len() - 1;

    let mut message_parts = vec![
        msgtext!("This match expression does not cover all the cases of ",),
        msgcode!("{}", type_name),
        msgtext!(". It's missing ",),
        msgcode!("{}", first_missing.name_sym.name.text),
    ];
    if others == 1 {
        message_parts.push(msgtext!(" and 1 other."));
    } else if others > 1 {
        message_parts.push(msgtext!(" and {} others.", others));
    } else {
        message_parts.push(msgtext!("."));
    }
    message_parts.push(msgtext!(" See "));
    message_parts.push(msglink!(
        "https://www.garden-lang.org/keyword:match.html",
        "the documentation"
    ));
    message_parts.push(msgtext!("."));

    let fixes = build_missing_cases_autofix(match_pos, cases, &missing_variants);

    diagnostics.push(Diagnostic {
        notes: vec![],
        fixes,
        severity: Severity::Error,
        message: ErrorMessage(message_parts),
        position: scrutinee_pos.clone(),
    });
}

/// Build an autofix that inserts cases for each missing variant just
/// before the closing brace of the match expression.
fn build_missing_cases_autofix(
    match_pos: &Position,
    cases: &[(Pattern, Block)],
    missing_variants: &[&VariantInfo],
) -> Vec<Autofix> {
    // Skip the autofix for single-line matches: the closing `}` is on
    // the same line as content, so a clean insertion is awkward.
    if match_pos.end_line_number == match_pos.line_number {
        return vec![];
    }

    // The closing `}` of the match is on its own line. Insert at the
    // start of that line, leaving the existing indent and `}`
    // untouched.
    if match_pos.end_offset < match_pos.end_column {
        return vec![];
    }
    let insert_offset = match_pos.end_offset - match_pos.end_column;

    // Use the column of the first existing case as our indentation.
    // If there are no cases, fall back to the match expression's
    // column + 4.
    let case_indent = match cases.first() {
        Some((pattern, _)) => pattern.variant_sym.position.column,
        None => match_pos.column + 4,
    };
    let indent_str = " ".repeat(case_indent);

    let mut new_text = String::new();
    for variant in missing_variants {
        let pattern_text = if variant.payload_hint.is_some() {
            format!("{}(_)", variant.name_sym.name.text)
        } else {
            variant.name_sym.name.text.to_string()
        };
        new_text.push_str(&format!("{}{} => {{}}\n", indent_str, pattern_text));
    }

    let insert_pos = Position {
        start_offset: insert_offset,
        end_offset: insert_offset,
        line_number: match_pos.end_line_number,
        end_line_number: match_pos.end_line_number,
        column: 0,
        end_column: 0,
        path: Rc::clone(&match_pos.path),
        vfs_path: match_pos.vfs_path.clone(),
    };

    let description = if missing_variants.len() == 1 {
        format!(
            "Add missing case `{}`",
            missing_variants[0].name_sym.name.text
        )
    } else {
        "Add missing match cases".to_owned()
    };

    vec![Autofix {
        description,
        position: insert_pos,
        new_text,
    }]
}

/// Turn an optional note about where an expected type came from into
/// the note list expected by `Diagnostic`.
fn as_notes(note: Option<&(ErrorMessage, Position)>) -> Vec<(ErrorMessage, Position)> {
    note.cloned().into_iter().collect()
}

/// Build a note pointing at a parameter's declaration, for use when an
/// argument at a call site doesn't match its declared type.
fn param_declared_note(param: &SymbolWithHint, param_ty: &Type) -> (ErrorMessage, Position) {
    let position = match &param.hint {
        Some(hint) => hint.position.clone(),
        None => param.symbol.position.clone(),
    };

    (
        ErrorMessage(vec![
            msgtext!("The parameter "),
            msgcode!("{}", param.symbol.name),
            msgtext!(" is declared with type "),
            msgcode!("{}", param_ty),
            msgtext!(" here."),
        ]),
        position,
    )
}

fn format_mismatch_text(expected_desc: &str, actual_ty: &Type) -> ErrorMessage {
    let mut parts = vec![
        msgtext!("Expected "),
        msgtext!("{}", expected_desc),
        msgtext!(" but got "),
    ];
    parts.extend_from_slice(&actual_ty.as_message_parts());
    parts.push(msgtext!("."));

    ErrorMessage(parts)
}

fn format_type_mismatch(expected_ty: &Type, actual_ty: &Type) -> ErrorMessage {
    let mut parts = vec![msgtext!("Expected ")];

    parts.extend_from_slice(&expected_ty.as_message_parts());
    parts.push(msgtext!(" but got "));
    parts.extend_from_slice(&actual_ty.as_message_parts());
    parts.push(msgtext!("."));

    ErrorMessage(parts)
}

/// Collect the variables used in an expression, excluding those inside
/// nested functions.
struct VariableCollector {
    symbols: Vec<Symbol>,
}

impl Visitor for VariableCollector {
    fn visit_expr_variable(&mut self, symbol: &Symbol) {
        self.symbols.push(symbol.clone());
    }

    fn visit_expr_fun_literal(&mut self, _: &FunInfo) {}
}
