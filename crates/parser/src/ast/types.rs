use crate::{
    AlphaRenamable, IdentifiersUsed, ParserError, Span, UstrAlphaRenameState,
    ast::{
        ObjectType,
        ffi::ParserFfiInnerType,
        idents::ParserText,
        nodes::{
            AstNode, AstNodeType,
            functions::CallArg,
            lists::AstList,
            literals::{AstChar, AstFloat, AstRange, AstString, AstStruct, AstTuple},
        },
    },
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::{fmt::Display, hash::Hash, ops::Deref, str::FromStr};

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ParserDataType {
    pub data_type: ParserInnerType,
    pub span: Span,
}

impl AlphaRenamable for ParserDataType {
    fn rename(&mut self, state: &mut UstrAlphaRenameState) {
        self.data_type.rename(state);
    }
}

impl PartialEq for ParserDataType {
    fn eq(&self, other: &Self) -> bool {
        self.data_type == other.data_type
    }
}

impl Eq for ParserDataType {}

impl Hash for ParserDataType {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.data_type.hash(state);
    }
}

impl From<ParserInnerType> for ParserDataType {
    fn from(value: ParserInnerType) -> Self {
        Self {
            data_type: value,
            span: Span::default(),
        }
    }
}

impl<'a> From<&'a ParserDataType> for &'a ParserInnerType {
    fn from(value: &'a ParserDataType) -> Self {
        &value.data_type
    }
}

impl ParserDataType {
    pub fn new(span: Span, data_type: ParserInnerType) -> Self {
        Self { data_type, span }
    }

    pub fn key(&self) -> ParserInnerType {
        self.data_type.key()
    }

    pub fn canonical_args_key(args: &[ParserDataType]) -> String {
        args.iter()
            .map(|x| x.to_string())
            .collect::<Vec<_>>()
            .join(", ")
    }

    pub fn has_inferred_error(&self) -> bool {
        matches!(
            self.data_type.unwrap_all_muts(),
            ParserInnerType::Result { err, .. }
                if matches!(
                    err.data_type.unwrap_all_muts(),
                    ParserInnerType::InferredError
                )
        )
    }

    pub fn impl_name(&self) -> String {
        self.data_type.impl_name()
    }

    pub fn is_result(&self) -> bool {
        self.data_type.is_result()
    }

    pub fn is_gen(&self) -> bool {
        self.data_type.is_gen()
    }

    pub fn get_int(&self) -> Option<usize> {
        match &self.data_type {
            ParserInnerType::ConstInt(v) => usize::try_from(*v).ok(),
            _ => None,
        }
    }

    pub fn substitute(self, subst: &FxHashMap<String, ParserDataType>) -> ParserDataType {
        let span = self.span;
        let data_type = match self.data_type {
            ParserInnerType::Struct(s) if subst.contains_key(&s) => subst
                .get(&s)
                .map(|dt| dt.data_type.clone())
                .unwrap_or_else(|| ParserInnerType::Struct(s)),
            ParserInnerType::Tuple(xs) => {
                ParserInnerType::Tuple(xs.into_iter().map(|x| x.substitute(subst)).collect())
            }
            ParserInnerType::List(x) => ParserInnerType::List(Box::new(x.substitute(subst))),
            ParserInnerType::Array {
                element,
                dimensions,
            } => ParserInnerType::Array {
                element: Box::new(element.substitute(subst)),
                dimensions: dimensions
                    .into_iter()
                    .map(|x| x.substitute(subst))
                    .collect(),
            },
            ParserInnerType::ConstInt(v) => ParserInnerType::ConstInt(v),
            ParserInnerType::Paren(x) => ParserInnerType::Paren(Box::new(x.substitute(subst))),
            ParserInnerType::Ptr(x) => ParserInnerType::Ptr(Box::new(x.substitute(subst))),
            ParserInnerType::Option(x) => ParserInnerType::Option(Box::new(x.substitute(subst))),
            ParserInnerType::Result { ok, err } => ParserInnerType::Result {
                ok: Box::new(ok.substitute(subst)),
                err: Box::new(err.substitute(subst)),
            },
            ParserInnerType::Function {
                return_type,
                parameters,
            } => ParserInnerType::Function {
                return_type: Box::new(return_type.substitute(subst)),
                parameters: parameters
                    .into_iter()
                    .map(|p| p.substitute(subst))
                    .collect(),
            },
            ParserInnerType::Mut(x) => ParserInnerType::Mut(Box::new(x.substitute(subst))),
            ParserInnerType::StructWithGenerics {
                identifier,
                generic_types,
            } => {
                let generic_types = generic_types
                    .into_iter()
                    .map(|g| g.substitute(subst))
                    .collect::<Vec<_>>();

                if let Some(element) = subst.get(&identifier)
                    && !generic_types.is_empty()
                    && generic_types
                        .iter()
                        .all(|g| matches!(g.data_type, ParserInnerType::ConstInt(_)))
                {
                    ParserInnerType::Array {
                        element: Box::new(element.clone()),
                        dimensions: generic_types,
                    }
                } else {
                    ParserInnerType::StructWithGenerics {
                        identifier,
                        generic_types,
                    }
                }
            }
            x => x,
        };

        ParserDataType { data_type, span }
    }
}

impl IdentifiersUsed for ParserDataType {
    fn identifiers_used(&self) -> Vec<&String> {
        let mut types = Vec::new();
        match &self.data_type {
            ParserInnerType::Struct(name) => {
                types.push(name);
            }
            ParserInnerType::StructWithGenerics { identifier, .. } => {
                types.push(identifier);
            }
            ParserInnerType::Function {
                return_type,
                parameters,
            } => {
                types.extend(return_type.identifiers_used());
                for param in parameters {
                    types.extend(param.identifiers_used());
                }
            }
            ParserInnerType::Option(inner) => {
                types.extend(inner.identifiers_used());
            }
            ParserInnerType::Array {
                element,
                dimensions,
            } => {
                types.extend(element.identifiers_used());

                for x in dimensions {
                    types.extend(x.identifiers_used());
                }
            }
            ParserInnerType::ConstInt(_) => {}
            ParserInnerType::Result { ok, err } => {
                types.extend(ok.identifiers_used());
                types.extend(err.identifiers_used());
            }
            _ => {}
        }
        types
    }
}

impl Deref for ParserDataType {
    type Target = ParserInnerType;
    fn deref(&self) -> &Self::Target {
        &self.data_type
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, Default)]
pub enum ParserInnerType {
    Float,
    UInt,
    Byte,
    Int,
    Big,
    #[default]
    Null,
    Bool,
    Str,
    Char,
    Host,
    Dynamic,
    Never,
    Tuple(Vec<ParserDataType>),
    Paren(Box<ParserDataType>),
    List(Box<ParserDataType>),
    Array {
        element: Box<ParserDataType>,
        dimensions: Vec<ParserDataType>,
    },
    ConstInt(isize),
    Scope(Vec<ParserDataType>),
    Auto(Option<u16>),
    Range,
    DollarIdentifier(String),
    Option(Box<ParserDataType>),
    Result {
        ok: Box<ParserDataType>,
        err: Box<ParserDataType>,
    },
    InferredError,
    Function {
        return_type: Box<ParserDataType>,
        parameters: Vec<ParserDataType>,
    },
    Mut(Box<ParserDataType>),
    Struct(String),
    StructWithGenerics {
        identifier: String,
        generic_types: Vec<ParserDataType>,
    },
    FfiType(ParserFfiInnerType),
    NativeFunction {
        return_type: Box<ParserDataType>,
        parameters: Vec<ParserDataType>,
    },
    Ptr(Box<ParserDataType>),
}

impl AlphaRenamable for ParserInnerType {
    fn rename(&mut self, state: &mut UstrAlphaRenameState) {
        match self {
            ParserInnerType::Auto(_)
            | ParserInnerType::Never
            | ParserInnerType::Big
            | ParserInnerType::Byte
            | ParserInnerType::Bool
            | ParserInnerType::Char
            | ParserInnerType::DollarIdentifier(_)
            | ParserInnerType::FfiType(_)
            | ParserInnerType::Float
            | ParserInnerType::Host
            | ParserInnerType::Int
            | ParserInnerType::InferredError
            | ParserInnerType::Null
            | ParserInnerType::Range
            | ParserInnerType::UInt
            | ParserInnerType::Str
            | ParserInnerType::Dynamic => {}
            ParserInnerType::Struct(x) => {
                *x = state.mapped_str_or_original(x);
            }
            ParserInnerType::StructWithGenerics {
                identifier,
                generic_types,
            } => {
                *identifier = state.mapped_str_or_original(identifier);
                for g in generic_types {
                    g.rename(state);
                }
            }
            ParserInnerType::Paren(x)
            | ParserInnerType::Ptr(x)
            | ParserInnerType::List(x)
            | ParserInnerType::Option(x) => x.rename(state),
            ParserInnerType::Array { element, .. } => element.rename(state),
            ParserInnerType::ConstInt(_) => {}
            ParserInnerType::Result { ok, err } => {
                ok.rename(state);
                err.rename(state);
            }

            ParserInnerType::NativeFunction {
                return_type,
                parameters,
            } => {
                return_type.rename(state);
                for p in parameters {
                    p.rename(state);
                }
            }
            ParserInnerType::Function {
                return_type,
                parameters,
            } => {
                return_type.rename(state);
                for p in parameters {
                    p.rename(state);
                }
            }
            ParserInnerType::Tuple(x) => {
                for item in x {
                    item.rename(state);
                }
            }
            ParserInnerType::Mut(x) => x.rename(state),
            // TODO Implement
            ParserInnerType::Scope(_) => {}
        }
    }
}

impl ParserDataType {
    pub fn null(span: Span) -> Self {
        ParserDataType {
            data_type: ParserInnerType::Null,
            span,
        }
    }

    pub fn auto(span: Span) -> Self {
        ParserDataType {
            data_type: ParserInnerType::Auto(None),
            span,
        }
    }

    pub fn object(span: Span, identifier: impl ToString) -> Self {
        ParserDataType {
            data_type: ParserInnerType::Struct(identifier.to_string()),
            span,
        }
    }

    pub fn mutable(span: Span, inner: ParserDataType) -> ParserDataType {
        ParserDataType::new(span, ParserInnerType::Mut(Box::new(inner)))
    }

    pub fn function(
        span: Span,
        parameters: Vec<ParserDataType>,
        return_type: ParserDataType,
    ) -> ParserDataType {
        ParserDataType::new(
            span,
            ParserInnerType::Function {
                return_type: Box::new(return_type),
                parameters,
            },
        )
    }

    pub fn ok(self) -> ParserDataType {
        ParserDataType::new(
            self.span,
            ParserInnerType::Result {
                err: Box::new(ParserDataType::new(self.span, ParserInnerType::Dynamic)),
                ok: Box::new(self),
            },
        )
    }

    pub fn unwrap_all_muts(self) -> Self {
        Self {
            data_type: self.data_type.unwrap_all_muts().clone(),
            span: self.span,
        }
    }

    pub fn unwrap_one_result(&self) -> Option<&Self> {
        self.data_type.unwrap_one_result()
    }

    pub fn get_gen(self) -> Option<ParserDataType> {
        match self.unwrap_all_muts().data_type {
            ParserInnerType::StructWithGenerics {
                identifier,
                generic_types,
            } if identifier == "gen" => generic_types.first().cloned(),
            _ => None,
        }
    }

    pub fn is_int(self) -> bool {
        matches!(
            self.unwrap_all_muts().data_type,
            ParserInnerType::Int
                | ParserInnerType::UInt
                | ParserInnerType::Byte
                | ParserInnerType::FfiType(_)
        )
    }

    pub fn is_native(self) -> bool {
        !matches!(
            self.unwrap_all_muts().data_type,
            ParserInnerType::Struct(_) | ParserInnerType::StructWithGenerics { .. }
        )
    }

    pub fn default_node(&self) -> Option<AstNode> {
        match &self.data_type {
            ParserInnerType::Int => Some(AstNode::int(self.span, 0)),
            ParserInnerType::UInt => Some(AstNode::int(self.span, "0u")),
            ParserInnerType::Byte => Some(AstNode::int(self.span, "0b")),
            ParserInnerType::Str => Some(AstNode::new(
                self.span,
                AstNodeType::StringLiteral(AstString {
                    value: ParserText::new(self.span, ""),
                }),
            )),
            ParserInnerType::Char => Some(AstNode::new(
                self.span,
                AstNodeType::CharLiteral(AstChar { value: '\0' }),
            )),
            ParserInnerType::Float => Some(AstNode::new(
                self.span,
                AstNodeType::FloatLiteral(AstFloat {
                    value: 0.0,
                    format: None,
                }),
            )),
            ParserInnerType::Auto(_) => Some(AstNode::new(self.span, AstNodeType::Null)),
            ParserInnerType::Dynamic => Some(AstNode::new(self.span, AstNodeType::Null)),
            ParserInnerType::Null => Some(AstNode::new(self.span, AstNodeType::Null)),
            ParserInnerType::List(t) => Some(AstNode::new(
                self.span,
                AstNodeType::ListLiteral(AstList {
                    data_type: *t.clone(),
                    values: Vec::new(),
                }),
            )),
            ParserInnerType::Array {
                element,
                dimensions,
            } => {
                fn build(
                    element: &ParserDataType,
                    dims: &[ParserDataType],
                    span: Span,
                ) -> Option<AstNode> {
                    match dims.split_first() {
                        Some((n, rest)) => {
                            let n = n.get_int()?;
                            let item = build(element, rest, span)?;
                            let mut values = Vec::with_capacity(n);

                            for _ in 0..n {
                                values.push(item.clone());
                            }

                            // TODO Make it fully typed without any context
                            Some(AstNode::new(
                                span,
                                AstNodeType::StructLiteral(AstStruct {
                                    identifier: None,
                                    value: ObjectType::Tuple(values),
                                    update: None,
                                }),
                            ))
                        }
                        None => element.default_node(),
                    }
                }

                build(element, dimensions, self.span)
            }
            ParserInnerType::ConstInt(v) => Some(AstNode::int(self.span, *v)),
            ParserInnerType::Range => Some(AstNode::new(
                self.span,
                AstNodeType::RangeDeclaration(AstRange {
                    from: Some(Box::new(AstNode::int(self.span, 0))),
                    to: Some(Box::new(AstNode::int(self.span, 0))),
                    inclusive: true,
                }),
            )),
            ParserInnerType::Bool => Some(AstNode::bool(self.span, false)),
            ParserInnerType::Tuple(values) => Some(AstNode::new(
                self.span,
                AstNodeType::TupleLiteral(AstTuple {
                    values: values.iter().filter_map(|x| x.default_node()).collect(),
                }),
            )),
            ParserInnerType::Option(_) => Some(AstNode::none(self.span)),
            ParserInnerType::Result { ok, .. } => Some(AstNode::call(
                self.span,
                AstNode::identifier(self.span, "ok"),
                vec![CallArg::Value(ok.default_node()?)],
            )),
            _ => None,
        }
    }
}

impl FromStr for ParserInnerType {
    type Err = ParserError;
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Ok(match s {
            "int" => Self::Int,
            "big" => Self::Big,
            "uint" => Self::UInt,
            "byte" => Self::Byte,
            "float" => Self::Float,
            "bool" => Self::Bool,
            "range" => Self::Range,
            "str" => Self::Str,
            "char" => Self::Char,
            "dyn" => Self::Dynamic,
            "never" => Self::Never,
            "option" => Self::Option(Box::new(ParserDataType::auto(Span::default()))),
            "result" => Self::Result {
                ok: Box::new(ParserDataType::auto(Span::default())),
                err: Box::new(ParserDataType::auto(Span::default())),
            },
            "ptr" => Self::Ptr(Box::new(ParserDataType::auto(Span::default()))),
            "list" => Self::List(Box::new(ParserDataType::auto(Span::default()))),
            "host" => Self::Host,
            "null" => Self::Null,
            "auto" => Self::Auto(None),
            _ => Self::Struct(s.to_string()),
        })
    }
}

impl ParserInnerType {
    pub fn unwrap_all_muts(&self) -> &Self {
        match self {
            Self::Mut(x) => x.data_type.unwrap_all_muts(),
            _ => self,
        }
    }

    pub fn unwrap_one_result(&self) -> Option<&ParserDataType> {
        match self {
            ParserInnerType::Result { ok, err: _ } => Some(ok),
            _ => None,
        }
    }

    pub fn is_callable(&self) -> bool {
        matches!(
            self.unwrap_all_muts(),
            ParserInnerType::Function { .. } | ParserInnerType::NativeFunction { .. }
        )
    }

    pub fn key(&self) -> ParserInnerType {
        match self.unwrap_all_muts().clone() {
            ParserInnerType::StructWithGenerics {
                identifier,
                generic_types: _,
            } => ParserInnerType::Struct(identifier),
            ParserInnerType::List(_) => ParserInnerType::Struct(String::from("list")),
            ParserInnerType::Ptr(_) => ParserInnerType::Struct(String::from("ptr")),
            ParserInnerType::Option(_) => ParserInnerType::Struct(String::from("option")),
            ParserInnerType::Result { .. } => ParserInnerType::Struct(String::from("result")),
            x => x,
        }
    }

    pub fn impl_name(&self) -> String {
        match self.key() {
            ParserInnerType::StructWithGenerics { identifier, .. }
            | ParserInnerType::Struct(identifier) => identifier,
            other => other.to_string(),
        }
    }

    pub fn is_auto(&self) -> bool {
        matches!(self, Self::Auto(_))
    }

    pub fn is_dyn(&self) -> bool {
        matches!(self, Self::Dynamic) || matches!(self, Self::Struct(x) if x.contains("dyn"))
    }

    pub fn is_result(&self) -> bool {
        matches!(self, Self::Result { .. })
    }

    pub fn is_option(&self) -> bool {
        matches!(self, Self::Option(_))
    }

    pub fn is_mut(&self) -> bool {
        matches!(self, Self::Mut(_))
    }

    pub fn is_never(&self) -> bool {
        matches!(self, Self::Never)
    }

    pub fn is_bool(&self) -> bool {
        matches!(self, Self::Bool)
    }

    pub fn is_null(&self) -> bool {
        matches!(self, Self::Null)
    }

    pub fn is_host(&self) -> bool {
        matches!(self, Self::Host)
    }

    pub fn is_list(&self) -> bool {
        matches!(self, Self::List(_))
    }

    pub fn is_array(&self) -> bool {
        matches!(self, Self::Array { .. })
    }

    pub fn is_gen(&self) -> bool {
        matches!(self, Self::Struct(identifier) | Self::StructWithGenerics { identifier, .. } if identifier == "gen")
    }

    pub fn is_dyn_list(&self) -> bool {
        matches!(self, Self::List(x) if x.is_dyn() || x.is_dyn_list())
    }

    pub fn is_tuple(&self) -> bool {
        matches!(self, Self::Tuple(_))
    }

    #[inline]
    pub fn apply_callable(&self) -> Option<ParserDataType> {
        match self {
            ParserInnerType::Function { return_type, .. }
            | ParserInnerType::NativeFunction { return_type, .. } => Some(*return_type.clone()),
            _ => None,
        }
    }
}

impl Display for ParserDataType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.data_type)
    }
}

impl Display for ParserInnerType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Never => write!(f, "never"),
            Self::Float => write!(f, "float"),
            Self::Int => write!(f, "int"),
            Self::Big => write!(f, "big"),
            Self::UInt => write!(f, "uint"),
            Self::Byte => write!(f, "byte"),
            Self::Null => write!(f, "null"),
            Self::Host => write!(f, "host"),
            Self::Dynamic => write!(f, "dyn"),
            Self::Bool => write!(f, "bool"),
            Self::Str => write!(f, "str"),
            Self::Char => write!(f, "char"),
            Self::Range => write!(f, "range"),
            Self::Auto(_) => write!(f, "auto"),
            Self::DollarIdentifier(x) => write!(f, "${}", x),
            Self::Mut(x) => {
                write!(f, "{}.mut", x)
            }
            Self::Result { err, ok } => {
                if matches!(&err.data_type, Self::InferredError) {
                    write!(f, "!{}", ok)
                } else {
                    write!(f, "{}!{}", err, ok)
                }
            }
            Self::InferredError => write!(f, "!"),
            Self::Paren(x) => write!(f, "<{}>", x),
            Self::Option(x) => write!(f, "{}?", x),
            Self::Ptr(x) => write!(f, "ptr:<{}>", x),
            Self::Struct(x) => write!(f, "{}", x),
            Self::StructWithGenerics {
                identifier,
                generic_types,
            } => {
                if generic_types.is_empty() {
                    write!(f, "{}", identifier)
                } else {
                    write!(
                        f,
                        "{}:<{}>",
                        identifier,
                        generic_types
                            .iter()
                            .map(|x| x.to_string())
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                }
            }
            Self::FfiType(x) => write!(f, "{}", x),
            Self::List(x) => write!(f, "list:<{}>", x),
            Self::Array {
                element,
                dimensions,
            } => write!(
                f,
                "{}:<{}>",
                element,
                dimensions
                    .iter()
                    .map(|x| x.to_string())
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Self::ConstInt(v) => write!(f, "{}", v),
            Self::Tuple(types) => {
                write!(
                    f,
                    "<{}>",
                    types
                        .iter()
                        .map(|x| x.to_string())
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }
            Self::Scope(values) => {
                write!(
                    f,
                    "{}",
                    values
                        .iter()
                        .map(|x| x.to_string())
                        .collect::<Vec<_>>()
                        .join("::")
                )
            }
            Self::NativeFunction {
                return_type,
                parameters,
            }
            | Self::Function {
                return_type,
                parameters,
            } => {
                if parameters.len() == 1 {
                    let mut types = vec![parameters[0].to_string()];
                    let mut return_type = return_type.as_ref();

                    while let ParserInnerType::Function {
                        return_type: nested_return,
                        parameters: nested_parameters,
                    } = &return_type.data_type
                    {
                        if nested_parameters.len() != 1 {
                            break;
                        }

                        types.push(nested_parameters[0].to_string());
                        return_type = nested_return.as_ref();
                    }

                    if types.len() > 1 {
                        types.push(return_type.to_string());
                        return write!(f, "curry {}", types.join(" -> "));
                    }
                }

                let mut txt = String::from("fn");

                if !parameters.is_empty() {
                    txt.push_str(&format!(
                        "({})",
                        parameters
                            .iter()
                            .map(|x| x.to_string())
                            .collect::<Vec<_>>()
                            .join(", ")
                    ))
                }

                if return_type.data_type != ParserInnerType::Null {
                    txt.push_str(&format!(" -> {}", return_type));
                }

                write!(f, "{}", txt)
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Default, Serialize, Deserialize)]
pub struct GenericTypes(pub Vec<String>);

impl GenericTypes {
    pub fn substitute(mut self, subst: &FxHashMap<String, ParserDataType>) -> Self {
        self.0.retain(|x| !subst.contains_key(x));
        self
    }
}
