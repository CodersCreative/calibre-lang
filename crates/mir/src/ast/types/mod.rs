use crate::scoping::Scoping;
use crate::symbols::TypeKey;
use crate::typing::{MiddleTypeDefType, Typing};
use crate::{MirRenamable, MirRenameState, MirTypeKeysUsed, scoping::FullyQualifiedPath};
use calibre_parser::ast::idents::{PotentialDollarIdentifier, PotentialGenericTypeIdentifier};
use calibre_parser::ast::nodes::access::AstIdentifier;
use calibre_parser::ast::nodes::literals::{AstBig, AstFloat};
use calibre_parser::ast::nodes::memory::AstMut;
use calibre_parser::{
    Span,
    ast::{
        ObjectType,
        ffi::ParserFfiInnerType,
        idents::ParserText,
        nodes::{
            AstNode, AstNodeType,
            functions::CallArg,
            lists::AstList,
            literals::{AstChar, AstRange, AstString, AstStruct, AstTuple},
        },
        types::{ParserDataType, ParserInnerType},
    },
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::{fmt::Display, sync::Arc};
use ustr::{Ustr, UstrSet};

pub mod unify;

impl MirDataType {
    pub fn canonical_args_key(args: &[MirDataType]) -> String {
        args.iter()
            .map(|x| x.to_string())
            .collect::<Vec<_>>()
            .join(", ")
    }

    pub fn substitute(&self, subst: &FxHashMap<String, MirDataType>) -> MirDataType {
        match self {
            MirDataType::Struct {
                identifier,
                generic_types,
            } => {
                if let Some(name) = identifier.fully_qualified_path.name.as_ref()
                    && subst.contains_key(name.as_str())
                {
                    return subst
                        .get(name.as_str())
                        .cloned()
                        .unwrap_or_else(|| self.clone());
                }

                MirDataType::Struct {
                    identifier: identifier.clone(),
                    generic_types: generic_types.iter().map(|g| g.substitute(subst)).collect(),
                }
            }
            MirDataType::Tuple(xs) => {
                MirDataType::Tuple(xs.iter().map(|x| x.substitute(subst)).collect())
            }
            MirDataType::List(x) => MirDataType::List(Box::new(x.substitute(subst))),
            MirDataType::Array {
                element,
                dimensions,
            } => MirDataType::Array {
                element: Box::new(element.substitute(subst)),
                dimensions: dimensions.iter().map(|d| d.substitute(subst)).collect(),
            },
            MirDataType::ConstInt(v) => MirDataType::ConstInt(*v),
            MirDataType::Ptr(x) => MirDataType::Ptr(Box::new(x.substitute(subst))),
            MirDataType::Option(x) => MirDataType::Option(Box::new(x.substitute(subst))),
            MirDataType::Result { ok, err } => MirDataType::Result {
                ok: Box::new(ok.substitute(subst)),
                err: Box::new(err.substitute(subst)),
            },
            MirDataType::Function {
                return_type,
                parameters,
            } => MirDataType::Function {
                return_type: Box::new(return_type.substitute(subst)),
                parameters: parameters.iter().map(|p| p.substitute(subst)).collect(),
            },
            MirDataType::Mut(x) => MirDataType::Mut(Box::new(x.substitute(subst))),
            MirDataType::NativeFunction {
                return_type,
                parameters,
            } => MirDataType::NativeFunction {
                return_type: Box::new(return_type.substitute(subst)),
                parameters: parameters.iter().map(|p| p.substitute(subst)).collect(),
            },
            _ => self.clone(),
        }
    }
}

impl MirTypeKeysUsed for MirDataType {
    fn identifiers_used(&self) -> Vec<&TypeKey> {
        let mut types = Vec::new();
        match self {
            MirDataType::Struct { identifier, .. } => {
                types.push(identifier);
            }
            MirDataType::Function {
                return_type,
                parameters,
            } => {
                types.extend(return_type.identifiers_used());
                for param in parameters {
                    types.extend(param.identifiers_used());
                }
            }
            MirDataType::Option(inner) => {
                types.extend(inner.identifiers_used());
            }
            MirDataType::Array {
                element,
                dimensions,
            } => {
                types.extend(element.identifiers_used());

                for x in dimensions {
                    types.extend(x.identifiers_used());
                }
            }
            MirDataType::ConstInt(_) => {}
            MirDataType::Result { ok, err } => {
                types.extend(ok.identifiers_used());
                types.extend(err.identifiers_used());
            }
            _ => {}
        }
        types
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, Default)]
pub enum MirDataType {
    Never,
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
    Tuple(Vec<MirDataType>),
    List(Box<MirDataType>),
    Array {
        element: Box<MirDataType>,
        dimensions: Vec<MirDataType>,
    },
    ConstInt(isize),
    FfiType(ParserFfiInnerType),
    Range,
    Option(Box<MirDataType>),
    Result {
        ok: Box<MirDataType>,
        err: Box<MirDataType>,
    },
    Function {
        return_type: Box<MirDataType>,
        parameters: Vec<MirDataType>,
    },
    Mut(Box<MirDataType>),
    Struct {
        identifier: TypeKey,
        generic_types: Vec<MirDataType>,
    },
    NativeFunction {
        return_type: Box<MirDataType>,
        parameters: Vec<MirDataType>,
    },
    Ptr(Box<MirDataType>),
}

impl From<&ParserFfiInnerType> for MirDataType {
    fn from(val: &ParserFfiInnerType) -> MirDataType {
        match val {
            ParserFfiInnerType::F32 | ParserFfiInnerType::F64 | ParserFfiInnerType::LongDouble => {
                MirDataType::Float
            }
            ParserFfiInnerType::SChar | ParserFfiInnerType::UChar => MirDataType::Char,
            ParserFfiInnerType::U8 => MirDataType::Byte,
            ParserFfiInnerType::U16
            | ParserFfiInnerType::U32
            | ParserFfiInnerType::U64
            | ParserFfiInnerType::USize
            | ParserFfiInnerType::UInt
            | ParserFfiInnerType::UShort
            | ParserFfiInnerType::ULong
            | ParserFfiInnerType::ULongLong => MirDataType::UInt,
            _ => MirDataType::Int,
        }
    }
}

impl From<MirDataType> for ParserDataType {
    fn from(value: MirDataType) -> Self {
        ParserDataType {
            data_type: value.into(),
            span: Span::default(),
        }
    }
}

impl From<MirDataType> for ParserInnerType {
    fn from(value: MirDataType) -> Self {
        match value {
            MirDataType::Never => ParserInnerType::Never,
            MirDataType::Big => ParserInnerType::Big,
            MirDataType::Bool => ParserInnerType::Bool,
            MirDataType::Byte => ParserInnerType::Byte,
            MirDataType::Char => ParserInnerType::Char,
            MirDataType::Dynamic => ParserInnerType::Dynamic,
            MirDataType::Float => ParserInnerType::Float,
            MirDataType::Int => ParserInnerType::Int,
            MirDataType::Host => ParserInnerType::Host,
            MirDataType::Str => ParserInnerType::Str,
            MirDataType::Range => ParserInnerType::Range,
            MirDataType::Null => ParserInnerType::Null,
            MirDataType::UInt => ParserInnerType::UInt,
            MirDataType::FfiType(x) => ParserInnerType::FfiType(x),
            MirDataType::Function {
                return_type,
                parameters,
            } => ParserInnerType::Function {
                return_type: Box::new((*return_type).into()),
                parameters: parameters.into_iter().map(ParserDataType::from).collect(),
            },
            MirDataType::NativeFunction {
                return_type,
                parameters,
            } => ParserInnerType::NativeFunction {
                return_type: Box::new((*return_type).into()),
                parameters: parameters.into_iter().map(ParserDataType::from).collect(),
            },
            MirDataType::List(x) => ParserInnerType::List(Box::new((*x).into())),
            MirDataType::Array {
                element,
                dimensions,
            } => ParserInnerType::Array {
                element: Box::new(ParserDataType::from(*element)),
                dimensions: dimensions
                    .iter()
                    .map(|d| ParserDataType::from(d.clone()))
                    .collect(),
            },
            MirDataType::ConstInt(v) => ParserInnerType::ConstInt(v),
            MirDataType::Option(x) => ParserInnerType::Option(Box::new((*x).into())),
            MirDataType::Ptr(x) => ParserInnerType::Ptr(Box::new((*x).into())),
            MirDataType::Mut(x) => ParserInnerType::Mut(Box::new((*x).into())),
            MirDataType::Result { ok, err } => ParserInnerType::Result {
                ok: Box::new((*ok).into()),
                err: Box::new((*err).into()),
            },
            MirDataType::Tuple(values) => {
                ParserInnerType::Tuple(values.into_iter().map(ParserDataType::from).collect())
            }
            MirDataType::Struct {
                identifier,
                generic_types,
            } if generic_types.is_empty() => ParserInnerType::Struct(
                identifier
                    .fully_qualified_path
                    .name
                    .unwrap_or_default()
                    .to_string(),
            ),
            MirDataType::Struct {
                identifier,
                generic_types,
            } => ParserInnerType::StructWithGenerics {
                identifier: identifier
                    .fully_qualified_path
                    .name
                    .unwrap_or_default()
                    .to_string(),
                generic_types: generic_types
                    .into_iter()
                    .map(ParserDataType::from)
                    .collect(),
            },
        }
    }
}

impl From<ParserDataType> for MirDataType {
    fn from(value: ParserDataType) -> Self {
        value.data_type.into()
    }
}

impl From<&ParserDataType> for MirDataType {
    fn from(value: &ParserDataType) -> Self {
        (&value.data_type).into()
    }
}

impl From<ParserInnerType> for MirDataType {
    fn from(value: ParserInnerType) -> Self {
        match value {
            ParserInnerType::Float => MirDataType::Float,
            ParserInnerType::UInt => MirDataType::UInt,
            ParserInnerType::Byte => MirDataType::Byte,
            ParserInnerType::Int => MirDataType::Int,
            ParserInnerType::Big => MirDataType::Big,
            ParserInnerType::Null => MirDataType::Null,
            ParserInnerType::Bool => MirDataType::Bool,
            ParserInnerType::Str => MirDataType::Str,
            ParserInnerType::Char => MirDataType::Char,
            ParserInnerType::Host => MirDataType::Host,
            ParserInnerType::Dynamic => MirDataType::Dynamic,
            ParserInnerType::Range => MirDataType::Range,
            ParserInnerType::Tuple(xs) => {
                MirDataType::Tuple(xs.into_iter().map(MirDataType::from).collect())
            }
            ParserInnerType::List(x) => MirDataType::List(Box::new((*x).into())),
            ParserInnerType::Array {
                element,
                dimensions,
            } => MirDataType::Array {
                element: Box::new((*element).into()),
                dimensions: dimensions.iter().map(|d| d.clone().into()).collect(),
            },
            ParserInnerType::ConstInt(v) => MirDataType::ConstInt(v),
            ParserInnerType::Option(x) => MirDataType::Option(Box::new((*x).into())),
            ParserInnerType::Result { ok, err } => MirDataType::Result {
                ok: Box::new((*ok).into()),
                err: Box::new((*err).into()),
            },
            ParserInnerType::Function {
                return_type,
                parameters,
            } => MirDataType::Function {
                return_type: Box::new((*return_type).into()),
                parameters: parameters.into_iter().map(MirDataType::from).collect(),
            },
            ParserInnerType::Mut(x) => MirDataType::Mut(Box::new((*x).into())),
            ParserInnerType::Ptr(x) => MirDataType::Ptr(Box::new((*x).into())),
            ParserInnerType::Struct(name) => MirDataType::Struct {
                identifier: TypeKey {
                    fully_qualified_path: Arc::new(FullyQualifiedPath {
                        name: Some(Ustr::from(&name)),
                        parent: None,
                    }),
                },
                generic_types: Vec::new(),
            },
            ParserInnerType::StructWithGenerics {
                identifier,
                generic_types,
            } => {
                if identifier == "ptr" && generic_types.len() == 1 {
                    MirDataType::Ptr(Box::new(generic_types[0].clone().into()))
                } else if identifier == "list" && generic_types.len() == 1 {
                    MirDataType::List(Box::new(generic_types[0].clone().into()))
                } else {
                    MirDataType::Struct {
                        identifier: TypeKey {
                            fully_qualified_path: Arc::new(FullyQualifiedPath {
                                name: Some(Ustr::from(&identifier)),
                                parent: None,
                            }),
                        },
                        generic_types: generic_types.into_iter().map(MirDataType::from).collect(),
                    }
                }
            }
            ParserInnerType::Scope(types) => types
                .into_iter()
                .next()
                .map_or(MirDataType::Null, |t| t.into()),
            ParserInnerType::FfiType(x) => MirDataType::FfiType(x),
            ParserInnerType::InferredError => MirDataType::Dynamic,
            _ => MirDataType::Null,
        }
    }
}

impl MirRenamable for MirDataType {
    fn rename(&mut self, state: &mut MirRenameState) {
        match self {
            MirDataType::Big
            | MirDataType::Byte
            | MirDataType::Bool
            | MirDataType::Char
            | MirDataType::Float
            | MirDataType::Host
            | MirDataType::Int
            | MirDataType::Null
            | MirDataType::Range
            | MirDataType::Never
            | MirDataType::UInt
            | MirDataType::Str
            | MirDataType::FfiType(_)
            | MirDataType::Dynamic => {}
            MirDataType::Struct {
                identifier,
                generic_types,
            } => {
                *identifier = state.mapped_type_or_original(identifier.clone());
                for g in generic_types {
                    g.rename(state);
                }
            }
            MirDataType::List(x) => x.rename(state),
            MirDataType::Array {
                element,
                dimensions,
            } => {
                element.rename(state);

                for x in dimensions {
                    x.rename(state);
                }
            }
            MirDataType::ConstInt(_) => {}
            MirDataType::Option(x) => x.rename(state),
            MirDataType::Result { ok, err } => {
                ok.rename(state);
                err.rename(state);
            }
            MirDataType::Ptr(x) => x.rename(state),
            MirDataType::NativeFunction {
                return_type,
                parameters,
            } => {
                return_type.rename(state);
                for p in parameters {
                    p.rename(state);
                }
            }
            MirDataType::Function {
                return_type,
                parameters,
            } => {
                return_type.rename(state);
                for p in parameters {
                    p.rename(state);
                }
            }
            MirDataType::Tuple(x) => {
                for item in x {
                    item.rename(state);
                }
            }
            MirDataType::Mut(x) => x.rename(state),
        }
    }
}

impl From<&ParserInnerType> for MirDataType {
    fn from(value: &ParserInnerType) -> Self {
        value.clone().into()
    }
}

impl MirDataType {
    pub fn object(identifier: TypeKey) -> Self {
        MirDataType::Struct {
            identifier,
            generic_types: Vec::new(),
        }
    }

    pub fn option(inner: Self) -> Self {
        MirDataType::Option(Box::new(inner))
    }

    pub fn list(inner: Self) -> Self {
        MirDataType::List(Box::new(inner))
    }

    pub fn result(ok: Self, err: Self) -> Self {
        MirDataType::Result {
            ok: Box::new(ok),
            err: Box::new(err),
        }
    }

    pub fn mutable(inner: Self) -> Self {
        MirDataType::Mut(Box::new(inner))
    }

    pub fn function(parameters: Vec<MirDataType>, return_type: MirDataType) -> MirDataType {
        MirDataType::Function {
            return_type: Box::new(return_type),
            parameters,
        }
    }

    pub fn signature(&self) -> (Vec<MirDataType>, MirDataType) {
        match self.unwrap_all_muts() {
            MirDataType::Function {
                parameters,
                return_type,
            } => (parameters.clone(), (**return_type).clone()),
            _ => (Vec::new(), MirDataType::Null),
        }
    }

    pub fn get_int(&self) -> Option<usize> {
        match self {
            MirDataType::ConstInt(v) => usize::try_from(*v).ok(),
            _ => None,
        }
    }

    pub fn is_boxed(&self) -> bool {
        !matches!(
            self,
            Self::FfiType(_)
                | Self::Bool
                | Self::Byte
                | Self::Char
                | Self::Float
                | Self::Int
                | Self::Null
                | Self::Range
                | Self::UInt
        )
    }

    pub(crate) fn get_if_empty_struct(&self, typing: &Typing) -> Option<TypeKey> {
        let MirDataType::Struct {
            identifier,
            generic_types,
        } = self.unwrap_all_muts()
        else {
            return None;
        };

        if !generic_types.is_empty() {
            return None;
        }

        match typing.objects.get(identifier).map(|obj| &obj.object_type) {
            Some(MiddleTypeDefType::Struct(fields)) if fields.0.is_empty() => {
                Some(identifier.clone())
            }
            _ => None,
        }
    }

    pub fn set_return_type(&mut self, return_type: MirDataType) {
        match self {
            MirDataType::Function {
                return_type: ty, ..
            }
            | MirDataType::NativeFunction {
                return_type: ty, ..
            } => {
                **ty = return_type;
            }
            _ => {}
        }
    }

    pub fn array_slice_type(
        element: &MirDataType,
        dimensions: &[MirDataType],
        len: usize,
    ) -> MirDataType {
        let mut dims = Vec::with_capacity(dimensions.len().max(1));
        dims.push(MirDataType::ConstInt(len as isize));
        dims.extend_from_slice(dimensions.get(1..).unwrap_or(&[]));

        MirDataType::Array {
            element: Box::new(element.clone()),
            dimensions: dims,
        }
    }

    pub fn array_index_type(element: &MirDataType, remaining: &[MirDataType]) -> MirDataType {
        if remaining.is_empty() {
            element.clone()
        } else {
            MirDataType::Array {
                element: Box::new(element.clone()),
                dimensions: remaining.to_vec(),
            }
        }
    }

    pub fn replace_dyn_from(&self, ty: &MirDataType) -> MirDataType {
        match ty {
            MirDataType::Dynamic => self.clone(),
            MirDataType::Option(inner) => {
                if let MirDataType::Option(x) = self {
                    MirDataType::Option(Box::new(x.replace_dyn_from(inner)))
                } else {
                    ty.clone()
                }
            }
            MirDataType::Result { ok, err } => {
                if let MirDataType::Result {
                    ok: expected_ok,
                    err: expected_err,
                } = self
                {
                    MirDataType::Result {
                        ok: Box::new(expected_ok.replace_dyn_from(ok)),
                        err: Box::new(expected_err.replace_dyn_from(err)),
                    }
                } else {
                    ty.clone()
                }
            }
            MirDataType::List(inner) => {
                if let MirDataType::List(x) = self {
                    MirDataType::List(Box::new(x.replace_dyn_from(inner)))
                } else {
                    ty.clone()
                }
            }
            MirDataType::Array {
                element,
                dimensions,
            } => {
                if let MirDataType::Array {
                    element: inner_element,
                    dimensions: inner_dimensions,
                } = self
                    && inner_dimensions.len() == dimensions.len()
                    && inner_dimensions
                        .iter()
                        .zip(dimensions.iter())
                        .all(|(a, b)| a == b)
                {
                    MirDataType::Array {
                        element: Box::new(inner_element.replace_dyn_from(element)),
                        dimensions: dimensions.clone(),
                    }
                } else {
                    ty.clone()
                }
            }
            MirDataType::Tuple(items) => {
                if let MirDataType::Tuple(expected_items) = self
                    && items.len() == expected_items.len()
                {
                    MirDataType::Tuple(
                        items
                            .iter()
                            .zip(expected_items.iter())
                            .map(|(a, b)| b.replace_dyn_from(a))
                            .collect(),
                    )
                } else {
                    ty.clone()
                }
            }
            MirDataType::Mut(_) => ty.clone(),
            MirDataType::Ptr(inner) => {
                if let MirDataType::Ptr(exp_inner) = self {
                    MirDataType::Ptr(Box::new(exp_inner.replace_dyn_from(inner)))
                } else {
                    ty.clone()
                }
            }
            MirDataType::Struct {
                identifier,
                generic_types,
            } => {
                if let MirDataType::Struct {
                    identifier: expected_id,
                    generic_types: generics,
                } = self
                    && identifier == expected_id
                    && generic_types.len() == generics.len()
                {
                    MirDataType::Struct {
                        identifier: identifier.clone(),
                        generic_types: generic_types
                            .iter()
                            .zip(generics.iter())
                            .map(|(a, b)| b.replace_dyn_from(a))
                            .collect(),
                    }
                } else {
                    ty.clone()
                }
            }
            MirDataType::Function {
                return_type,
                parameters,
            }
            | MirDataType::NativeFunction {
                return_type,
                parameters,
            } => {
                if let MirDataType::Function {
                    return_type: expected_return,
                    parameters: expected_params,
                }
                | MirDataType::NativeFunction {
                    return_type: expected_return,
                    parameters: expected_params,
                } = self
                    && parameters.len() == expected_params.len()
                {
                    let is_native = matches!(ty, MirDataType::NativeFunction { .. });
                    let return_type = expected_return.replace_dyn_from(return_type);

                    let params = parameters
                        .iter()
                        .zip(expected_params.iter())
                        .map(|(a, b)| b.replace_dyn_from(a))
                        .collect();

                    if is_native {
                        MirDataType::NativeFunction {
                            return_type: Box::new(return_type),
                            parameters: params,
                        }
                    } else {
                        MirDataType::Function {
                            return_type: Box::new(return_type),
                            parameters: params,
                        }
                    }
                } else {
                    ty.clone()
                }
            }
            _ => ty.clone(),
        }
    }

    // Only for cranelift
    pub fn descriptor(self) -> String {
        match self.unwrap_ffi() {
            MirDataType::Null => "null".to_string(),
            MirDataType::Bool => "bool".to_string(),
            MirDataType::Int => "int".to_string(),
            MirDataType::UInt => "uint".to_string(),
            MirDataType::Byte => "byte".to_string(),
            MirDataType::Float => "float".to_string(),
            MirDataType::Big => "big".to_string(),
            MirDataType::Str => "str".to_string(),
            MirDataType::Char => "char".to_string(),
            MirDataType::Range => "range".to_string(),
            MirDataType::Dynamic => "dyn".to_string(),
            MirDataType::Host => "host".to_string(),
            MirDataType::Struct { identifier, .. } => identifier.name().to_string(),
            MirDataType::ConstInt(_) => "int".to_string(),
            MirDataType::List(inner) => format!("(list {})", inner.descriptor()),
            MirDataType::Array {
                element,
                dimensions,
            } => format!(
                "(array {} {})",
                element.descriptor(),
                dimensions
                    .into_iter()
                    .map(|d| match d {
                        MirDataType::ConstInt(n) => n.to_string(),
                        _ => "dyn".to_string(),
                    })
                    .collect::<Vec<_>>()
                    .join(" ")
            ),
            MirDataType::Option(inner) => format!("(option {})", inner.descriptor()),
            MirDataType::Result { ok, err } => {
                format!("(result {} {})", ok.descriptor(), err.descriptor())
            }
            MirDataType::Ptr(inner) => format!("(ptr {})", inner.descriptor()),
            MirDataType::Tuple(values) => format!(
                "(tuple {})",
                values
                    .into_iter()
                    .map(Self::descriptor)
                    .collect::<Vec<_>>()
                    .join(" ")
            ),
            _ => "unsupported".to_string(),
        }
    }

    // Only for cranelift
    pub fn type_tag<'a>(&self, mut enums: impl Iterator<Item = &'a TypeKey>) -> usize {
        match self {
            MirDataType::Null => 0,
            MirDataType::Bool => 1,
            MirDataType::Int
            | MirDataType::FfiType(ParserFfiInnerType::I8)
            | MirDataType::FfiType(ParserFfiInnerType::I16)
            | MirDataType::FfiType(ParserFfiInnerType::I32)
            | MirDataType::FfiType(ParserFfiInnerType::I64)
            | MirDataType::FfiType(ParserFfiInnerType::SChar)
            | MirDataType::FfiType(ParserFfiInnerType::Long)
            | MirDataType::FfiType(ParserFfiInnerType::LongLong)
            | MirDataType::FfiType(ParserFfiInnerType::Short)
            | MirDataType::FfiType(ParserFfiInnerType::ISize)
            | MirDataType::FfiType(ParserFfiInnerType::Int) => 2,
            MirDataType::UInt
            | MirDataType::FfiType(ParserFfiInnerType::U16)
            | MirDataType::FfiType(ParserFfiInnerType::U32)
            | MirDataType::FfiType(ParserFfiInnerType::U64)
            | MirDataType::FfiType(ParserFfiInnerType::ULong)
            | MirDataType::FfiType(ParserFfiInnerType::ULongLong)
            | MirDataType::FfiType(ParserFfiInnerType::UShort)
            | MirDataType::FfiType(ParserFfiInnerType::USize)
            | MirDataType::FfiType(ParserFfiInnerType::UInt) => 3,
            MirDataType::Byte
            | MirDataType::FfiType(ParserFfiInnerType::U8)
            | MirDataType::FfiType(ParserFfiInnerType::UChar) => 4,
            MirDataType::Float
            | MirDataType::FfiType(ParserFfiInnerType::F32)
            | MirDataType::FfiType(ParserFfiInnerType::F64) => 5,
            MirDataType::Big => 6,
            MirDataType::Str => 7,
            MirDataType::Char => 8,
            MirDataType::Struct { identifier, .. } if !enums.any(|x| x == identifier) => 9,
            MirDataType::Struct {
                identifier,
                generic_types,
            } if identifier.name() == "gen"
                && generic_types
                    .first()
                    .is_some_and(|x| x == &MirDataType::Str) =>
            {
                17
            }
            MirDataType::Tuple(_) => 10,
            MirDataType::Struct { .. } => 11,
            MirDataType::Result { .. } => 12,
            MirDataType::Option(_) => 13,
            MirDataType::ConstInt(_) => 1,
            MirDataType::List(_) | MirDataType::Array { .. } => 14,
            MirDataType::Range => 15,
            MirDataType::Host => 16,
            MirDataType::Function { .. } => 18,
            MirDataType::Dynamic => 19,
            _ => 20,
        }
    }

    pub fn get_gen(&self) -> Option<MirDataType> {
        match self.unwrap_all_muts() {
            MirDataType::Struct {
                identifier,
                generic_types,
            } if identifier.name() == "gen" => generic_types.first().cloned(),
            _ => None,
        }
    }

    pub fn is_ffi(&self) -> bool {
        matches!(self.unwrap_all_muts(), MirDataType::FfiType(_))
    }

    pub fn unwrap_ffi(self) -> Self {
        match self {
            MirDataType::FfiType(ParserFfiInnerType::I8)
            | MirDataType::FfiType(ParserFfiInnerType::I16)
            | MirDataType::FfiType(ParserFfiInnerType::I32)
            | MirDataType::FfiType(ParserFfiInnerType::I64)
            | MirDataType::FfiType(ParserFfiInnerType::SChar)
            | MirDataType::FfiType(ParserFfiInnerType::Long)
            | MirDataType::FfiType(ParserFfiInnerType::LongLong)
            | MirDataType::FfiType(ParserFfiInnerType::Short)
            | MirDataType::FfiType(ParserFfiInnerType::ISize)
            | MirDataType::FfiType(ParserFfiInnerType::Int) => MirDataType::Int,
            MirDataType::FfiType(ParserFfiInnerType::U16)
            | MirDataType::FfiType(ParserFfiInnerType::U32)
            | MirDataType::FfiType(ParserFfiInnerType::U64)
            | MirDataType::FfiType(ParserFfiInnerType::ULong)
            | MirDataType::FfiType(ParserFfiInnerType::ULongLong)
            | MirDataType::FfiType(ParserFfiInnerType::UShort)
            | MirDataType::FfiType(ParserFfiInnerType::USize)
            | MirDataType::FfiType(ParserFfiInnerType::UInt) => MirDataType::UInt,
            MirDataType::FfiType(ParserFfiInnerType::U8)
            | MirDataType::FfiType(ParserFfiInnerType::UChar) => MirDataType::Byte,
            MirDataType::FfiType(ParserFfiInnerType::F32)
            | MirDataType::FfiType(ParserFfiInnerType::F64) => MirDataType::Float,
            MirDataType::List(x) => MirDataType::List(Box::new(x.unwrap_ffi())),
            MirDataType::Array {
                element,
                dimensions,
            } => MirDataType::Array {
                element: Box::new(element.unwrap_ffi()),
                dimensions: dimensions.iter().map(|d| d.clone().unwrap_ffi()).collect(),
            },
            MirDataType::ConstInt(v) => MirDataType::ConstInt(v),
            MirDataType::Ptr(x) => MirDataType::Ptr(Box::new(x.unwrap_ffi())),
            MirDataType::Option(x) => MirDataType::Option(Box::new(x.unwrap_ffi())),
            MirDataType::Mut(x) => MirDataType::Mut(Box::new(x.unwrap_ffi())),
            MirDataType::Result { ok, err } => MirDataType::Result {
                ok: Box::new(ok.unwrap_ffi()),
                err: Box::new(err.unwrap_ffi()),
            },
            MirDataType::Struct {
                identifier,
                generic_types,
            } => MirDataType::Struct {
                identifier,
                generic_types: generic_types.into_iter().map(Self::unwrap_ffi).collect(),
            },
            MirDataType::Tuple(x) => {
                MirDataType::Tuple(x.into_iter().map(Self::unwrap_ffi).collect())
            }
            MirDataType::Function {
                return_type,
                parameters,
            } => MirDataType::Function {
                return_type: Box::new(return_type.unwrap_ffi()),
                parameters: parameters.into_iter().map(Self::unwrap_ffi).collect(),
            },
            x => x,
        }
    }

    pub fn is_int(&self) -> bool {
        matches!(
            self.unwrap_all_muts(),
            MirDataType::Int | MirDataType::UInt | MirDataType::Byte | MirDataType::FfiType(_)
        )
    }

    pub fn is_int_or_bool(&self) -> bool {
        matches!(
            self.unwrap_all_muts(),
            MirDataType::Int
                | MirDataType::UInt
                | MirDataType::Byte
                | MirDataType::FfiType(_)
                | MirDataType::Bool
        )
    }

    pub fn is_unsigned(&self) -> bool {
        matches!(
            self.unwrap_all_muts(),
            MirDataType::UInt | MirDataType::Byte | MirDataType::Bool
        )
    }

    pub fn is_native(&self) -> bool {
        !matches!(self.unwrap_all_muts(), MirDataType::Struct { .. })
    }

    pub fn is_infinite(&self) -> bool {
        matches!(
            self.unwrap_all_muts(),
            MirDataType::Int
                | MirDataType::Str
                | MirDataType::Float
                | MirDataType::List(_)
                | MirDataType::Dynamic
        )
    }

    pub fn default_node(self, span: Span) -> Option<AstNode> {
        match self.unwrap_ffi() {
            MirDataType::ConstInt(x) => Some(AstNode::int(span, x)),
            MirDataType::Int => Some(AstNode::int(span, 0)),
            MirDataType::UInt => Some(AstNode::int(span, "0u")),
            MirDataType::Byte => Some(AstNode::int(span, "0b")),
            MirDataType::Never => Some(AstNode::call(
                span,
                AstNode::identifier(span, "panic"),
                vec![CallArg::Value(AstNode::new(
                    span,
                    AstNodeType::StringLiteral(AstString {
                        value: ParserText::new(
                            span,
                            "a default value (panic) was created for a never type.",
                        ),
                    }),
                ))],
            )),
            MirDataType::Mut(x) => Some(AstNode::new(
                span,
                AstNodeType::Mut(AstMut {
                    value: Box::new(x.default_node(span)?),
                }),
            )),
            MirDataType::Big => Some(AstNode::new(
                span,
                AstNodeType::BigLiteral(AstBig {
                    value: ParserText::new(span, "0"),
                    format: None,
                }),
            )),
            MirDataType::Float => Some(AstNode::new(
                span,
                AstNodeType::FloatLiteral(AstFloat {
                    value: 0.0,
                    format: None,
                }),
            )),
            MirDataType::Str => Some(AstNode::new(
                span,
                AstNodeType::StringLiteral(AstString {
                    value: ParserText::new(span, ""),
                }),
            )),
            MirDataType::Char => Some(AstNode::new(
                span,
                AstNodeType::CharLiteral(AstChar { value: '\0' }),
            )),
            MirDataType::Dynamic => Some(AstNode::new(span, AstNodeType::Null)),
            MirDataType::Null => Some(AstNode::new(span, AstNodeType::Null)),
            MirDataType::List(t) => Some(AstNode::new(
                span,
                AstNodeType::ListLiteral(AstList {
                    data_type: (*t.clone()).into(),
                    values: Vec::new(),
                }),
            )),
            MirDataType::Range => Some(AstNode::new(
                span,
                AstNodeType::RangeDeclaration(AstRange {
                    from: Some(Box::new(AstNode::int(span, 0))),
                    to: Some(Box::new(AstNode::int(span, 0))),
                    inclusive: true,
                }),
            )),
            MirDataType::Bool => Some(AstNode::bool(span, false)),
            MirDataType::Tuple(values) => Some(AstNode::new(
                span,
                AstNodeType::TupleLiteral(AstTuple {
                    values: values
                        .iter()
                        .filter_map(|x| x.clone().default_node(span))
                        .collect(),
                }),
            )),
            MirDataType::Option(_) => Some(AstNode::none(span)),
            MirDataType::Result { ok, .. } => Some(AstNode::call(
                span,
                AstNode::identifier(span, "ok"),
                vec![CallArg::Value(ok.default_node(span)?)],
            )),
            MirDataType::Struct {
                identifier,
                generic_types,
            } => Some(AstNode::member(
                span,
                AstNode::new(
                    span,
                    AstNodeType::Identifier(AstIdentifier {
                        value: if generic_types.is_empty() {
                            PotentialGenericTypeIdentifier::new(span, identifier.name())
                        } else {
                            PotentialGenericTypeIdentifier::Generic {
                                identifier: PotentialDollarIdentifier::new(span, identifier.name()),
                                generic_types: generic_types
                                    .iter()
                                    .map(|x| x.clone().into())
                                    .collect(),
                            }
                        },
                    }),
                ),
                AstNode::call(span, AstNode::identifier(span, "default"), Vec::new()),
            )),

            MirDataType::Array {
                element,
                dimensions,
            } => {
                let len = dimensions.first()?.get_int()?;
                let sub_type =
                    MirDataType::array_index_type(&element, dimensions.get(1..).unwrap_or(&[]));
                let value = sub_type.default_node(span)?;

                Some(AstNode::new(
                    span,
                    AstNodeType::StructLiteral(AstStruct {
                        update: None,
                        identifier: None,
                        value: ObjectType::Tuple((0..len).map(|_| value.clone()).collect()),
                    }),
                ))
            }
            MirDataType::Host
            | MirDataType::Function { .. }
            | MirDataType::NativeFunction { .. }
            | MirDataType::Ptr(_)
            | MirDataType::FfiType(_) => None,
        }
    }

    pub fn unwrap_all_muts(&self) -> &Self {
        match self {
            Self::Mut(x) => x.unwrap_all_muts(),
            _ => self,
        }
    }

    pub fn unwrap_one_result(&self) -> Option<&MirDataType> {
        match self {
            MirDataType::Result { ok, err: _ } => Some(ok),
            _ => None,
        }
    }

    pub fn unwrap_one_option(self) -> MirDataType {
        match self {
            MirDataType::Option(x) => *x,
            x => x,
        }
    }

    pub fn is_callable(&self) -> bool {
        matches!(
            self.unwrap_all_muts(),
            MirDataType::Function { .. } | MirDataType::NativeFunction { .. }
        )
    }

    pub fn key(&self) -> MirDataType {
        match self.unwrap_all_muts() {
            MirDataType::Struct { identifier, .. } => MirDataType::Struct {
                identifier: identifier.clone(),
                generic_types: Vec::new(),
            },
            x => x.clone(),
        }
    }

    // TODO Try and replace all instances of :
    // #[deprecated(note = "If an impl is required use TypeImplKey::from")]
    pub fn impl_name(&self) -> String {
        match self.key() {
            MirDataType::Struct { identifier, .. } => identifier.name().to_string(),
            other => other.to_string(),
        }
    }

    pub fn is_dyn(&self) -> bool {
        matches!(self, Self::Dynamic)
    }

    pub fn is_result(&self) -> bool {
        matches!(self, Self::Result { .. })
    }

    pub fn is_range(&self) -> bool {
        matches!(self, Self::Range { .. })
    }

    pub fn is_option(&self) -> bool {
        matches!(self, Self::Option(_))
    }

    pub fn is_mut(&self) -> bool {
        matches!(self, Self::Mut(_))
    }

    pub fn mut_depth(&self) -> usize {
        let mut depth = 0;
        let mut current = self;

        while let MirDataType::Mut(inner) = current {
            depth += 1;
            current = inner;
        }

        depth
    }

    pub fn contains_mut(&self) -> bool {
        match self {
            Self::Mut(_) => true,
            Self::Option(x) | Self::List(x) | Self::Ptr(x) => x.contains_mut(),
            Self::Tuple(xs) => xs.iter().any(Self::contains_mut),
            Self::Array {
                element,
                dimensions,
            } => element.contains_mut() || dimensions.iter().any(Self::contains_mut),
            Self::Result { ok, err } => ok.contains_mut() || err.contains_mut(),
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => return_type.contains_mut() || parameters.iter().any(Self::contains_mut),
            Self::Struct { generic_types, .. } => generic_types.iter().any(Self::contains_mut),
            _ => false,
        }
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

    pub fn is_dyn_list(&self) -> bool {
        matches!(self, Self::List(x) if x.is_dyn() || x.is_dyn_list())
    }

    pub fn is_tuple(&self) -> bool {
        matches!(self, Self::Tuple(_))
    }

    #[inline]
    pub fn is_gen(&self) -> bool {
        matches!(self.key(), Self::Struct { identifier, .. } if identifier.name() == "gen")
    }

    pub fn contains_active_generic_parameter(&self, scoping: &Scoping) -> bool {
        match self {
            MirDataType::Struct {
                identifier,
                generic_types,
            } => {
                identifier
                    .fully_qualified_path
                    .name
                    .is_some_and(|name| scoping.is_generic_param(&name))
                    || generic_types
                        .iter()
                        .any(|data_type| data_type.contains_active_generic_parameter(scoping))
            }
            MirDataType::Tuple(items) => items
                .iter()
                .any(|data_type| data_type.contains_active_generic_parameter(scoping)),
            MirDataType::List(data_type)
            | MirDataType::Ptr(data_type)
            | MirDataType::Option(data_type)
            | MirDataType::Mut(data_type) => data_type.contains_active_generic_parameter(scoping),
            MirDataType::Array { element, .. } => {
                element.contains_active_generic_parameter(scoping)
            }
            MirDataType::Result { ok, err } => {
                ok.contains_active_generic_parameter(scoping)
                    || err.contains_active_generic_parameter(scoping)
            }
            MirDataType::Function {
                return_type,
                parameters,
            }
            | MirDataType::NativeFunction {
                return_type,
                parameters,
            } => {
                return_type.contains_active_generic_parameter(scoping)
                    || parameters
                        .iter()
                        .any(|data_type| data_type.contains_active_generic_parameter(scoping))
            }
            _ => false,
        }
    }

    pub fn loose_eq(&self, other: &Self) -> bool {
        self.loose_eq_with_generics(other, &UstrSet::default())
    }

    pub fn loose_eq_with_generics(&self, other: &Self, generics: &UstrSet) -> bool {
        const USUAL_GENERICS: [&str; 3] = ["K", "V", "T"];

        let result = other.is_host()
            || other.is_dyn()
            || other.is_dyn_list()
            || self.is_host()
            || self.is_dyn()
            || self.is_dyn_list()
            || other == self;

        if result {
            return true;
        }

        match (self, other) {
            (
                MirDataType::Struct { identifier: x, .. },
                MirDataType::Struct { identifier: y, .. },
            ) => {
                // God I need to remove this eventually
                let xn = x.name();
                let yn = y.name();

                xn == yn
                    || xn.as_str().starts_with(&format!("{}_", yn.as_str()))
                    || yn.as_str().starts_with(&format!("{}_", xn.as_str()))
                    || USUAL_GENERICS.contains(&xn.as_str())
                    || USUAL_GENERICS.contains(&yn.as_str())
                    || generics.contains(&Ustr::from(xn.as_str()))
                    || generics.contains(&Ustr::from(yn.as_str()))
            }
            (MirDataType::Mut(a), MirDataType::Mut(b)) => a.loose_eq_with_generics(b, generics),
            (MirDataType::Mut(a), b) => a.loose_eq_with_generics(b, generics),
            (a, MirDataType::Mut(b)) => a.loose_eq_with_generics(b, generics),
            (MirDataType::Struct { identifier: x, .. }, _) => {
                USUAL_GENERICS.contains(&x.name().as_str())
                    || generics.contains(&Ustr::from(x.name().as_str()))
            }
            (_, MirDataType::Struct { identifier: x, .. }) => {
                USUAL_GENERICS.contains(&x.name().as_str())
                    || generics.contains(&Ustr::from(x.name().as_str()))
            }
            (MirDataType::List(a), MirDataType::List(b)) => a.loose_eq_with_generics(b, generics),
            (
                MirDataType::Array {
                    element: ae,
                    dimensions: ad,
                },
                MirDataType::Array {
                    element: be,
                    dimensions: bd,
                },
            ) => {
                ad.len() == bd.len()
                    && ad
                        .iter()
                        .zip(bd.iter())
                        .all(|(a, b)| a.loose_eq_with_generics(b, generics))
                    && ae.loose_eq_with_generics(be, generics)
            }
            (MirDataType::ConstInt(a), MirDataType::ConstInt(b)) => a == b,
            (MirDataType::Option(a), MirDataType::Option(b)) => {
                a.loose_eq_with_generics(b, generics)
            }
            (MirDataType::Result { ok: ao, err: ae }, MirDataType::Result { ok: bo, err: be }) => {
                ao.loose_eq_with_generics(bo, generics) && ae.loose_eq_with_generics(be, generics)
            }
            (MirDataType::Ptr(a), MirDataType::Ptr(b)) => a.loose_eq_with_generics(b, generics),
            (MirDataType::FfiType(a), b) => {
                MirDataType::from(a).loose_eq_with_generics(b, generics)
            }
            (a, MirDataType::FfiType(b)) => {
                a.loose_eq_with_generics(&MirDataType::from(b), generics)
            }
            (MirDataType::Tuple(a), MirDataType::Tuple(b)) => {
                if a.len() != b.len() {
                    return false;
                }
                a.iter()
                    .zip(b.iter())
                    .all(|(x, y)| x.loose_eq_with_generics(y, generics))
            }
            (
                MirDataType::Function {
                    return_type: rx,
                    parameters: px,
                }
                | MirDataType::NativeFunction {
                    return_type: rx,
                    parameters: px,
                },
                MirDataType::Function {
                    return_type: ry,
                    parameters: py,
                }
                | MirDataType::NativeFunction {
                    return_type: ry,
                    parameters: py,
                },
            ) => {
                rx.loose_eq_with_generics(ry, generics)
                    && px.len() == py.len()
                    && px
                        .iter()
                        .zip(py.iter())
                        .all(|(x, y)| x.loose_eq_with_generics(y, generics))
            }
            _ => false,
        }
    }

    pub fn matches(&self, other: &Self, generic_params: &[&str]) -> bool {
        if let MirDataType::Struct {
            identifier,
            generic_types,
        } = self
            && generic_types.is_empty()
            && let Some(name) = identifier.fully_qualified_path.name
            && generic_params.contains(&name.as_str())
        {
            return true;
        }

        if let MirDataType::Struct {
            identifier,
            generic_types,
        } = other
            && generic_types.is_empty()
            && let Some(name) = identifier.fully_qualified_path.name
            && generic_params.contains(&name.as_str())
        {
            return true;
        }

        match (self, other) {
            (MirDataType::Never, _) | (_, MirDataType::Never) => true,
            (
                MirDataType::Struct {
                    identifier: a,
                    generic_types: ag,
                },
                MirDataType::Struct {
                    identifier: b,
                    generic_types: bg,
                },
            ) => {
                if a != b || ag.len() != bg.len() {
                    return false;
                }
                ag.iter()
                    .zip(bg.iter())
                    .all(|(x, y)| x.matches(y, generic_params))
            }
            (
                MirDataType::Struct {
                    identifier,
                    generic_types,
                },
                MirDataType::Option(c),
            ) if identifier.name() == "option" && generic_types.len() == 1 => {
                generic_types[0].matches(c, generic_params)
            }
            (
                MirDataType::Option(p),
                MirDataType::Struct {
                    identifier,
                    generic_types,
                },
            ) if identifier.name() == "option" && generic_types.len() == 1 => {
                p.matches(&generic_types[0], generic_params)
            }
            (
                MirDataType::Struct {
                    identifier,
                    generic_types,
                },
                MirDataType::Result {
                    ok: ok_c,
                    err: err_c,
                },
            ) if identifier.name() == "result" && generic_types.len() == 2 => {
                generic_types[1].matches(ok_c, generic_params)
                    && generic_types[0].matches(err_c, generic_params)
            }
            (
                MirDataType::Result {
                    ok: ok_p,
                    err: err_p,
                },
                MirDataType::Struct {
                    identifier,
                    generic_types,
                },
            ) if identifier.name() == "result" && generic_types.len() == 2 => {
                ok_p.matches(&generic_types[1], generic_params)
                    && err_p.matches(&generic_types[0], generic_params)
            }
            (MirDataType::List(a), MirDataType::List(b)) => a.matches(b, generic_params),
            (
                MirDataType::Array {
                    element: ae,
                    dimensions: ad,
                },
                MirDataType::Array {
                    element: be,
                    dimensions: bd,
                },
            ) => {
                ad.len() == bd.len()
                    && ad
                        .iter()
                        .zip(bd.iter())
                        .all(|(a, b)| a.matches(b, generic_params))
                    && ae.matches(be, generic_params)
            }
            (MirDataType::ConstInt(a), MirDataType::ConstInt(b)) => a == b,
            (MirDataType::Option(a), MirDataType::Option(b)) => a.matches(b, generic_params),
            (MirDataType::Result { ok: ao, err: ae }, MirDataType::Result { ok: bo, err: be }) => {
                ao.matches(bo, generic_params) && ae.matches(be, generic_params)
            }
            (MirDataType::Ptr(a), MirDataType::Ptr(b)) => a.matches(b, generic_params),
            (MirDataType::Mut(a), MirDataType::Mut(b)) => a.matches(b, generic_params),
            (MirDataType::Mut(a), b) => a.matches(b, generic_params),
            (MirDataType::FfiType(a), b) => MirDataType::from(a).matches(b, generic_params),
            (a, MirDataType::FfiType(b)) => a.matches(&MirDataType::from(b), generic_params),
            (a, MirDataType::Mut(b)) => a.matches(b, generic_params),
            (
                MirDataType::Function {
                    return_type: ret_a,
                    parameters: param_a,
                },
                MirDataType::Function {
                    return_type: ret_b,
                    parameters: param_b,
                },
            )
            | (
                MirDataType::NativeFunction {
                    return_type: ret_a,
                    parameters: param_a,
                },
                MirDataType::NativeFunction {
                    return_type: ret_b,
                    parameters: param_b,
                },
            ) => {
                ret_a.matches(ret_b, generic_params)
                    && param_a.len() == param_b.len()
                    && param_a
                        .iter()
                        .zip(param_b)
                        .all(|(x, y)| x.matches(y, generic_params))
            }
            (MirDataType::Tuple(a), MirDataType::Tuple(b)) => {
                if a.len() != b.len() {
                    return false;
                }
                a.iter()
                    .zip(b.iter())
                    .all(|(x, y)| x.matches(y, generic_params))
            }
            (x, y) => x == y,
        }
    }

    #[inline]
    pub fn apply_callable(&self) -> Option<MirDataType> {
        match self {
            MirDataType::Function { return_type, .. }
            | MirDataType::NativeFunction { return_type, .. } => Some(*return_type.clone()),
            _ => None,
        }
    }

    pub fn is_definite_type(&self, generics: &UstrSet) -> bool {
        if self.is_dyn() || self.is_host() {
            return false;
        }

        if let MirDataType::Struct {
            identifier,
            generic_types,
        } = self
            && generic_types.is_empty()
            && identifier
                .fully_qualified_path
                .name
                .is_some_and(|name| generics.contains(&name))
        {
            return false;
        }

        match self {
            MirDataType::List(inner)
            | MirDataType::Ptr(inner)
            | MirDataType::Option(inner)
            | MirDataType::Mut(inner) => inner.is_definite_type(generics),
            MirDataType::Array {
                element,
                dimensions,
            } => {
                element.is_definite_type(generics)
                    && dimensions.iter().all(|d| d.is_definite_type(generics))
            }
            MirDataType::ConstInt(_) => true,
            MirDataType::Result { ok, err } => {
                ok.is_definite_type(generics) && err.is_definite_type(generics)
            }
            MirDataType::Tuple(items) => items.iter().all(|x| x.is_definite_type(generics)),
            MirDataType::Struct { generic_types, .. } => {
                generic_types.iter().all(|x| x.is_definite_type(generics))
            }
            MirDataType::Function {
                return_type,
                parameters,
            }
            | MirDataType::NativeFunction {
                return_type,
                parameters,
            } => {
                return_type.is_definite_type(generics)
                    && parameters.iter().all(|x| x.is_definite_type(generics))
            }
            _ => true,
        }
    }
}

impl Display for MirDataType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", ParserInnerType::from(self.clone()))
    }
}
