use std::cell::RefCell;
use std::fmt::Display;
use std::path::PathBuf;
use std::rc::Rc;

use rustc_hash::FxHashMap;
use strum_macros::EnumIter;

use crate::env::Env;
use crate::garden_type::{Type, TypeDefKind, TypeVarEnv};
use crate::namespaces::NamespaceInfo;
use crate::parser::ast::{FunInfo, InternedSymbolId, Symbol, SymbolName, TypeName};
use crate::parser::vfs::to_project_relative;
use crate::type_defs::TypeDef;

/// Bindings in a single block. For example, `x` is only bound inside
/// the if block here.
///
/// ```garden
/// if y { let x = 1 }
/// ```
#[derive(Debug, Clone, Default)]
pub(crate) struct BlockBindings {
    /// Values bound in this block, such as local variables or
    /// function parameters.
    pub(crate) values: FxHashMap<InternedSymbolId, Value>,
}

/// Use reference equality for block bindings, so closures have
/// reference equality.
impl PartialEq for BlockBindings {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
    }
}

impl Eq for BlockBindings {}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Value(pub(crate) Rc<Value_>);

impl Value {
    pub(crate) fn as_ref(&self) -> &Value_ {
        self.0.as_ref()
    }

    pub(crate) fn new(v: Value_) -> Self {
        Self(Rc::new(v))
    }

    /// If this value is a function, return its info.
    pub(crate) fn fun_info(&self) -> Option<&FunInfo> {
        match self.as_ref() {
            Value_::Fun { fun_info, .. } => Some(fun_info),
            Value_::Closure(_, fun_info, ..) => Some(fun_info),
            Value_::BuiltInFunction(_, fun_info, _) => fun_info.as_deref(),
            _ => None,
        }
    }

    /// If this value is a function, return its doc comment.
    pub(crate) fn doc_comment(&self) -> Option<String> {
        let fun_info = self.fun_info()?;
        fun_info.doc_comment.clone()
    }
}

#[derive(Debug, Clone)]
pub(crate) enum Value_ {
    /// An integer value.
    Int(i64),
    /// A floating-point value.
    Float(f64),
    /// A reference to a user-defined function, along with its return
    /// type.
    Fun {
        name_sym: Box<Symbol>,
        fun_info: Rc<FunInfo>,
        runtime_type: Type,
    },
    /// A closure value: its captured bindings, definition, type, and
    /// the type parameters in scope where it was created.
    Closure(Vec<BlockBindings>, Rc<FunInfo>, Type, TypeVarEnv),
    /// A reference to a built-in function.
    BuiltInFunction(BuiltInFunctionKind, Option<Rc<FunInfo>>, Option<Type>),
    /// A string value.
    String(String),
    /// A list value, along with the type of its elements.
    List {
        items: rpds::Vector<Value>,
        elem_type: Type,
    },
    /// A tuple value, along with type of each item.
    Tuple {
        items: Vec<Value>,
        item_types: Vec<Type>,
    },
    /// A dictionary, a hash map with string keys.
    Dict {
        items: rpds::HashTrieMap<String, Value>,
        /// The type of the values in this dict, e.g. Int in `Dict["x" => 1]`.
        value_type: Type,
    },
    /// A value in a user-defined enum, such as `True` or `Some(123)`.
    EnumVariant {
        type_name: TypeName,
        runtime_type: Type,
        variant_idx: usize,
        payload: Option<Box<Value>>,
    },
    // A function that takes one argument (the payload of this enum
    // variant), and returns an enum value. For example, `Some`.
    EnumConstructor {
        type_name: TypeName,
        runtime_type: Type,
        variant_idx: usize,
    },
    /// A value with the type of a user-defined struct. Fields are
    /// ordered according to the definition of the type.
    Struct {
        type_name: TypeName,
        fields: Vec<(SymbolName, Value)>,
        runtime_type: Type,
    },
    /// When we import a namespace with `import "./foo.gdn" as f`,
    /// this is the value that is stored in `f`.
    Namespace {
        /// The imported namespace.
        ns_info: Rc<RefCell<NamespaceInfo>>,
        /// The name that this namespace value has in the current
        /// scope (`f` in the above example).
        imported_name_sym: Symbol,
    },
}

impl PartialEq for Value_ {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Value_::Int(i1), Value_::Int(i2)) => i1 == i2,
            (Value_::Float(f1), Value_::Float(f2)) => f1 == f2,
            (
                Value_::Fun { name_sym, .. },
                Value_::Fun {
                    name_sym: other_name_sym,
                    ..
                },
            ) => name_sym == other_name_sym,
            (Value_::Closure(..), Value_::Closure(..)) => {
                // TODO: we should probably use reference equality on
                // closures in Value, instead of always returning
                // false.
                false
            }
            (
                Value_::BuiltInFunction(self_kind, _, _),
                Value_::BuiltInFunction(other_kind, _, _),
            ) => self_kind == other_kind,
            (Value_::String(s1), Value_::String(s2)) => s1 == s2,
            (
                Value_::List {
                    items: self_items,
                    elem_type: _,
                },
                Value_::List {
                    items: other_items,
                    elem_type: _,
                },
            ) => {
                // We don't consider list type when comparing list
                // values. This ensures that [] == [] regardless of
                // how the lists were constructed (a source of runtime
                // bugs previously).
                self_items == other_items
            }
            (
                Value_::Tuple {
                    items: self_items,
                    item_types: _,
                },
                Value_::Tuple {
                    items: other_items,
                    item_types: _,
                },
            ) => {
                // We don't consider type when comparing tuple
                // values.
                self_items == other_items
            }
            (
                Value_::EnumVariant {
                    runtime_type: self_runtime_type,
                    variant_idx: self_variant_idx,
                    payload: self_payload,
                    ..
                },
                Value_::EnumVariant {
                    runtime_type: other_runtime_type,
                    variant_idx: other_variant_idx,
                    payload: other_payload,
                    ..
                },
            ) => {
                self_runtime_type == other_runtime_type
                    && self_variant_idx == other_variant_idx
                    && self_payload == other_payload
            }
            (
                Value_::EnumConstructor {
                    runtime_type: self_runtime_type,
                    variant_idx: self_variant_idx,
                    ..
                },
                Value_::EnumConstructor {
                    runtime_type: other_runtime_type,
                    variant_idx: other_variant_idx,
                    ..
                },
            ) => self_runtime_type == other_runtime_type && self_variant_idx == other_variant_idx,
            (
                Value_::Struct {
                    fields: self_fields,
                    runtime_type: self_runtime_type,
                    ..
                },
                Value_::Struct {
                    fields: other_fields,
                    runtime_type: other_runtime_type,
                    ..
                },
            ) => self_runtime_type == other_runtime_type && self_fields == other_fields,
            _ => false,
        }
    }
}

impl Eq for Value_ {}

impl Value {
    /// A helper for creating a unit value.
    pub(crate) fn unit() -> Self {
        thread_local! {
            // We can assume that Unit is always defined because it's in the
            // prelude.
            static UNIT: Value = Value::new(Value_::EnumVariant {
                type_name: TypeName {
                    text: "Unit".into(),
                },
                runtime_type: Type::unit(),
                variant_idx: 0,
                payload: None,
            });
        }

        UNIT.with(|v| v.clone())
    }

    pub(crate) fn bool(b: bool) -> Self {
        thread_local! {
            // We can assume that Bool is always defined because it's in the
            // prelude.
            static TRUE: Value = Value::new(Value_::EnumVariant {
                type_name: TypeName {
                    text: "Bool".into(),
                },
                runtime_type: Type::bool(),
                variant_idx: 0,
                payload: None,
            });
            static FALSE: Value = Value::new(Value_::EnumVariant {
                type_name: TypeName {
                    text: "Bool".into(),
                },
                runtime_type: Type::bool(),
                variant_idx: 1,
                payload: None,
            });
        }

        if b {
            TRUE.with(|v| v.clone())
        } else {
            FALSE.with(|v| v.clone())
        }
    }

    pub(crate) fn as_rust_bool(&self) -> Option<bool> {
        match self.as_ref() {
            Value_::EnumVariant {
                runtime_type,
                variant_idx,
                ..
            } if runtime_type.is_bool() => Some(*variant_idx == 0),
            _ => None,
        }
    }

    pub(crate) fn some(v: Value) -> Self {
        let value_type = Type::from_value(&v);

        // We can assume that Option is always defined because it's in the
        // prelude.
        Self::new(Value_::EnumVariant {
            type_name: TypeName {
                text: "Option".into(),
            },
            variant_idx: 0,
            payload: Some(Box::new(v)),
            runtime_type: Type::UserDefined {
                kind: TypeDefKind::Enum,
                name: TypeName {
                    text: "Option".into(),
                },
                args: vec![value_type],
            },
        })
    }

    pub(crate) fn none() -> Self {
        // We can assume that Option is always defined because it's in the
        // prelude.
        Self::new(Value_::EnumVariant {
            type_name: TypeName {
                text: "Option".into(),
            },
            variant_idx: 1,
            payload: None,
            runtime_type: Type::UserDefined {
                kind: TypeDefKind::Enum,
                name: TypeName {
                    text: "Option".into(),
                },
                args: vec![Type::no_value()],
            },
        })
    }

    pub(crate) fn ok(v: Value) -> Self {
        let value_type = Type::from_value(&v);

        // We can assume that Result is always defined because it's in the
        // prelude.
        Self::new(Value_::EnumVariant {
            type_name: TypeName {
                text: "Result".into(),
            },
            variant_idx: 0,
            payload: Some(Box::new(v)),
            runtime_type: Type::UserDefined {
                kind: TypeDefKind::Enum,
                name: TypeName {
                    text: "Result".into(),
                },
                args: vec![value_type, Type::no_value()],
            },
        })
    }

    pub(crate) fn err(v: Value) -> Self {
        let value_type = Type::from_value(&v);

        // We can assume that Result is always defined because it's in the
        // prelude.
        Self::new(Value_::EnumVariant {
            type_name: TypeName {
                text: "Result".into(),
            },
            runtime_type: Type::UserDefined {
                kind: TypeDefKind::Enum,
                name: TypeName {
                    text: "Result".into(),
                },
                args: vec![Type::no_value(), value_type],
            },
            variant_idx: 1,
            payload: Some(Box::new(v)),
        })
    }

    pub(crate) fn path(inner: String) -> Self {
        Self::new(Value_::Struct {
            type_name: TypeName {
                text: "Path".into(),
            },
            fields: vec![(SymbolName::from("p"), Value::new(Value_::String(inner)))],
            runtime_type: Type::path(),
        })
    }
}

/// The name of type associated with this value. We will use this type
/// name to look up available methods.
pub(crate) fn type_representation(value: &Value) -> TypeName {
    TypeName {
        text: match value.as_ref() {
            Value_::Int(_) => "Int",
            Value_::Float(_) => "Float",
            Value_::Fun { .. } => "Fun",
            Value_::Closure(..) => "Fun",
            Value_::BuiltInFunction(_, _, _) => "Fun",
            Value_::String(_) => "String",
            Value_::List { .. } => "List",
            Value_::Tuple { .. } => "Tuple",
            Value_::Dict { .. } => "Dict",
            Value_::EnumVariant { type_name, .. } | Value_::EnumConstructor { type_name, .. } => {
                &type_name.text
            }
            Value_::Struct { type_name, .. } => &type_name.text,
            Value_::Namespace { .. } => "Namespace",
        }
        .into(),
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, EnumIter)]
pub(crate) enum BuiltInFunctionKind {
    PreludeDbg,
    PreludeEprint,
    PreludeEprintln,
    PreludePrint,
    PreludePrintln,
    PreludeReadLine,
    PreludeShellArguments,
    PreludeStringRepr,
    PreludeThrow,

    ShellGetEnv,
    ShellIsTty,
    ShellRun,

    FsCopyFile,
    FsCreateDir,
    FsListDirectory,
    FsReadFile,
    FsReadFileBytes,
    FsRemoveDir,
    FsRemoveFile,
    FsSetWorkingDirectory,
    FsWorkingDirectory,
    FsWriteBytes,
    FsWriteFile,
    RandomRandomInt,
    ReflectBuiltInFiles,
    ReflectCheckSnippet,
    ReflectDocComment,
    ReflectDocCommentForMethod,
    ReflectDocCommentForType,
    ReflectKeywords,
    ReflectLex,
    ReflectMethodsForType,
    ReflectNamespaceFunctions,
    ReflectPreludeTypes,
    ReflectSourceFile,
    ReflectSourceForFun,
    ReflectSourceForMethod,
    ReflectSourceForType,
    StringsDecode,
    StringsEncode,
    StringsFromCodepoint,
    TimeUnixtime,
}

impl BuiltInFunctionKind {
    pub(crate) fn namespace_path(&self) -> PathBuf {
        match self {
            BuiltInFunctionKind::PreludeThrow
            | BuiltInFunctionKind::PreludeStringRepr
            | BuiltInFunctionKind::PreludeDbg
            | BuiltInFunctionKind::PreludePrint
            | BuiltInFunctionKind::PreludePrintln
            | BuiltInFunctionKind::PreludeEprint
            | BuiltInFunctionKind::PreludeEprintln
            | BuiltInFunctionKind::PreludeReadLine
            | BuiltInFunctionKind::PreludeShellArguments => PathBuf::from("__prelude.gdn"),
            BuiltInFunctionKind::ShellRun
            | BuiltInFunctionKind::ShellGetEnv
            | BuiltInFunctionKind::ShellIsTty => PathBuf::from("__shell.gdn"),
            BuiltInFunctionKind::FsWriteFile
            | BuiltInFunctionKind::FsWriteBytes
            | BuiltInFunctionKind::FsListDirectory
            | BuiltInFunctionKind::FsWorkingDirectory
            | BuiltInFunctionKind::FsSetWorkingDirectory
            | BuiltInFunctionKind::FsCreateDir
            | BuiltInFunctionKind::FsRemoveDir
            | BuiltInFunctionKind::FsCopyFile
            | BuiltInFunctionKind::FsReadFile
            | BuiltInFunctionKind::FsReadFileBytes
            | BuiltInFunctionKind::FsRemoveFile => PathBuf::from("__fs.gdn"),
            BuiltInFunctionKind::ReflectSourceFile
            | BuiltInFunctionKind::ReflectSourceForFun
            | BuiltInFunctionKind::ReflectSourceForMethod
            | BuiltInFunctionKind::ReflectSourceForType
            | BuiltInFunctionKind::ReflectPreludeTypes
            | BuiltInFunctionKind::ReflectLex
            | BuiltInFunctionKind::ReflectDocComment
            | BuiltInFunctionKind::ReflectDocCommentForType
            | BuiltInFunctionKind::ReflectDocCommentForMethod
            | BuiltInFunctionKind::ReflectCheckSnippet
            | BuiltInFunctionKind::ReflectMethodsForType
            | BuiltInFunctionKind::ReflectNamespaceFunctions
            | BuiltInFunctionKind::ReflectKeywords
            | BuiltInFunctionKind::ReflectBuiltInFiles => PathBuf::from("__reflect.gdn"),
            BuiltInFunctionKind::RandomRandomInt => PathBuf::from("__random.gdn"),
            BuiltInFunctionKind::StringsDecode
            | BuiltInFunctionKind::StringsEncode
            | BuiltInFunctionKind::StringsFromCodepoint => PathBuf::from("__strings.gdn"),
            BuiltInFunctionKind::TimeUnixtime => PathBuf::from("__time.gdn"),
        }
    }
}

impl Display for BuiltInFunctionKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let name = match self {
            BuiltInFunctionKind::PreludeThrow => "throw",
            BuiltInFunctionKind::FsListDirectory => "list_directory",
            BuiltInFunctionKind::ShellRun => "run",
            BuiltInFunctionKind::PreludeStringRepr => "string_repr",
            BuiltInFunctionKind::PreludeDbg => "dbg",
            BuiltInFunctionKind::PreludePrint => "print",
            BuiltInFunctionKind::PreludePrintln => "println",
            BuiltInFunctionKind::PreludeEprint => "eprint",
            BuiltInFunctionKind::PreludeEprintln => "eprintln",
            BuiltInFunctionKind::PreludeReadLine => "read_line",
            BuiltInFunctionKind::PreludeShellArguments => "shell_arguments",
            BuiltInFunctionKind::FsSetWorkingDirectory => "set_working_directory",
            BuiltInFunctionKind::FsWorkingDirectory => "working_directory",
            BuiltInFunctionKind::FsWriteFile => "write_file",
            BuiltInFunctionKind::FsWriteBytes => "write_bytes",
            BuiltInFunctionKind::ReflectCheckSnippet => "check_snippet",
            BuiltInFunctionKind::ReflectLex => "lex",
            BuiltInFunctionKind::ReflectDocComment => "doc_comment",
            BuiltInFunctionKind::ReflectDocCommentForType => "doc_comment_for_type",
            BuiltInFunctionKind::ReflectDocCommentForMethod => "doc_comment_for_method",
            BuiltInFunctionKind::ReflectSourceFile => "source_file",
            BuiltInFunctionKind::ReflectSourceForFun => "source_for_fun",
            BuiltInFunctionKind::ReflectSourceForMethod => "source_for_method",
            BuiltInFunctionKind::ReflectSourceForType => "source_for_type",
            BuiltInFunctionKind::ReflectPreludeTypes => "prelude_types",
            BuiltInFunctionKind::ReflectNamespaceFunctions => "namespace_functions",
            BuiltInFunctionKind::ReflectMethodsForType => "methods_for_type",
            BuiltInFunctionKind::ShellGetEnv => "get_env",
            BuiltInFunctionKind::ShellIsTty => "is_tty",
            BuiltInFunctionKind::ReflectKeywords => "keywords",
            BuiltInFunctionKind::RandomRandomInt => "int",
            BuiltInFunctionKind::FsCreateDir => "create_dir",
            BuiltInFunctionKind::FsRemoveDir => "remove_dir",
            BuiltInFunctionKind::FsCopyFile => "copy_file",
            BuiltInFunctionKind::FsReadFile => "read_file",
            BuiltInFunctionKind::FsReadFileBytes => "read_file_bytes",
            BuiltInFunctionKind::FsRemoveFile => "remove_file",
            BuiltInFunctionKind::StringsDecode => "decode",
            BuiltInFunctionKind::StringsEncode => "encode",
            BuiltInFunctionKind::StringsFromCodepoint => "from_codepoint",
            BuiltInFunctionKind::TimeUnixtime => "unixtime",
            BuiltInFunctionKind::ReflectBuiltInFiles => "built_in_files",
        };
        write!(f, "{name}")
    }
}

impl Value {
    /// Pretty-print `self` in a human friendly way. Output must be a
    /// legal Garden literal for values that have literal syntax.
    pub(crate) fn display(&self, env: &Env) -> String {
        match self.as_ref() {
            Value_::Int(i) => format!("{i}"),
            Value_::Float(f) => {
                // Ensure that the value `1.0` prints as `1.0`, not `1`.
                //
                // There are faster libraries that do this, namely
                // dtoa and zmij, but this is sufficient for
                // roundtripping correctly.
                if f.is_infinite() {
                    return if f.is_sign_positive() { "Inf" } else { "-Inf" }.to_owned();
                }

                let mut s = format!("{f}");
                if !f.is_nan() && !s.contains(".") {
                    s.push_str(".0");
                }

                s
            }
            Value_::Fun {
                name_sym, fun_info, ..
            } => {
                let pos_path = fun_info.pos.path.to_path_buf();
                let file_name: String = match pos_path.file_name() {
                    Some(file_name) => file_name.to_string_lossy().to_string(),
                    None => format!("{}", pos_path.display()),
                };

                format!(
                    "<fun {} {}:{}>",
                    name_sym.name,
                    file_name,
                    fun_info.pos.line_number + 1
                )
            }
            Value_::Closure(_, info, ..) => {
                let pos_path = info.pos.path.to_path_buf();
                let file_name: String = match pos_path.file_name() {
                    Some(file_name) => file_name.to_string_lossy().to_string(),
                    None => format!("{}", pos_path.display()),
                };

                format!("<closure {}:{}>", file_name, info.pos.line_number + 1)
            }
            Value_::BuiltInFunction(kind, info, _) => match info {
                Some(info) => {
                    let pos_path = info.pos.path.to_path_buf();
                    let file_name: String = match pos_path.file_name() {
                        Some(file_name) => file_name.to_string_lossy().to_string(),
                        None => format!("{}", pos_path.display()),
                    };

                    format!("<fun {} {}:{}>", kind, file_name, info.pos.line_number + 1)
                }
                None => format!("{kind}"),
            },
            Value_::String(s) => escape_string_literal(s),
            Value_::List { items, .. } => {
                let mut s = String::new();

                s.push('[');

                for (i, item) in items.iter().enumerate() {
                    if i != 0 {
                        s.push_str(", ");
                    }

                    s.push_str(&item.display(env));
                }

                s.push(']');

                s
            }
            Value_::Tuple { items, .. } => {
                let mut s = String::new();

                s.push('(');

                for (i, item) in items.iter().enumerate() {
                    if i != 0 {
                        s.push_str(", ");
                    }

                    s.push_str(&item.display(env));
                }
                if items.len() == 1 {
                    s.push(',');
                }

                s.push(')');

                s
            }
            Value_::Dict { items, .. } => {
                let mut s = String::new();
                s.push_str("Dict[");

                let mut keys_and_values = items.iter().collect::<Vec<_>>();
                keys_and_values.sort_by_key(|(k, _v)| *k);

                for (i, (key, value)) in keys_and_values.iter().enumerate() {
                    if i != 0 {
                        s.push_str(", ");
                    }

                    s.push_str(&format!(
                        "{} => {}",
                        escape_string_literal(key),
                        value.display(env)
                    ));
                }

                s.push(']');
                s
            }
            Value_::EnumVariant {
                type_name,
                variant_idx,
                payload,
                ..
            } => {
                let type_ = match env.get_type_def(type_name) {
                    Some(type_) => type_,
                    None => {
                        return format!("{type_name}__OLD_DEFINITION::{variant_idx}");
                    }
                };

                let variant_name = match type_ {
                    TypeDef::BuiltIn(_, _) => {
                        unreachable!("Enum type names should never map to built-in types")
                    }
                    TypeDef::Enum(enum_info) => match enum_info.variants.get(*variant_idx) {
                        Some(variant_sym) => {
                            format!("{}", variant_sym.name_sym.name)
                        }
                        None => format!("{type_name}::__OLD_VARIANT_{variant_idx}"),
                    },
                    TypeDef::Struct(struct_info) => {
                        format!("{}__OLD_DEFINITION", struct_info.name_sym)
                    }
                };

                match payload {
                    Some(value) => format!("{variant_name}({})", value.display(env)),
                    None => variant_name,
                }
            }
            Value_::EnumConstructor {
                type_name,
                variant_idx,
                ..
            } => {
                let type_ = match env.get_type_def(type_name) {
                    Some(type_) => type_,
                    None => {
                        return format!("{type_name}__OLD_DEFINITION::{variant_idx} (constructor)");
                    }
                };

                match type_ {
                    TypeDef::BuiltIn(_, _) => {
                        unreachable!("Enum type names should never map to built-in types")
                    }
                    TypeDef::Enum(enum_info) => match enum_info.variants.get(*variant_idx) {
                        Some(variant_sym) => {
                            format!("{} (constructor)", variant_sym.name_sym.name)
                        }
                        None => {
                            format!("{type_name}::__OLD_VARIANT_{variant_idx} (constructor)")
                        }
                    },
                    TypeDef::Struct(struct_info) => {
                        format!("{}__OLD_DEFINITION (constructor)", struct_info.name_sym)
                    }
                }
            }
            Value_::Struct {
                type_name, fields, ..
            } => {
                let mut s = format!("{type_name}{{ ");

                for (i, (field_name, value)) in fields.iter().enumerate() {
                    if i != 0 {
                        s.push_str(", ");
                    }

                    s.push_str(&format!("{}: {}", field_name, value.display(env)));
                }

                s.push_str(" }");

                s
            }
            Value_::Namespace { ns_info, .. } => {
                let ns_info = ns_info.borrow();

                let mut names = ns_info
                    .exported_syms
                    .iter()
                    .map(|sym| format!("  ::{}", sym.text))
                    .collect::<Vec<_>>();
                names.sort();

                let names_str = names.join("\n");

                format!(
                    "namespace:{}{}{}",
                    to_project_relative(&ns_info.abs_path, &env.project_root).display(),
                    if names_str.is_empty() { "" } else { "\n" },
                    names_str
                )
            }
        }
    }

    pub(crate) fn display_unless_unit(&self, env: &Env) -> Option<String> {
        match self.as_ref() {
            Value_::EnumVariant {
                type_name,
                variant_idx,
                ..
            } if type_name.as_str() == "Unit" && *variant_idx == 0 => None,
            _ => Some(self.display(env)),
        }
    }
}

/// Convert "foo" to "\"foo\"", a representation that we can print as
/// a valid Garden string literal.
pub(crate) fn escape_string_literal(s: &str) -> String {
    let mut res = String::new();
    res.push('"');

    // Escape inner double quotes and backslashes.
    for c in s.chars() {
        match c {
            '"' => res.push_str("\\\""),
            '\n' => res.push_str("\\n"),
            '\r' => res.push_str("\\r"),
            '\t' => res.push_str("\\t"),
            '\\' => res.push_str("\\\\"),
            _ => res.push(c),
        }
    }

    res.push('"');
    res
}

#[cfg(test)]
mod tests {
    use crate::parser::ast::IdGenerator;
    use crate::Vfs;

    use super::*;

    #[test]
    fn test_display_value_for_string_with_doublequote() {
        let id_gen = IdGenerator::default();
        let vfs = Vfs::default();
        let env = Env::new(id_gen, vfs);

        let value = Value::new(Value_::String("foo \\ \" \n bar".into()));
        assert_eq!(value.display(&env), "\"foo \\\\ \\\" \\n bar\"");
    }
}
