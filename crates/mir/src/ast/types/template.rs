use crate::scoping::Scoping;
use crate::symbols::TypeKey;
use crate::{MirRenamable, MirRenameState, MirTypeKeysUsed, ast::types::MirDataType};
use calibre_parser::ast::{ffi::ParserFfiInnerType, types::ParserInnerType};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::fmt::Display;
use ustr::{Ustr, UstrSet};

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum TemplateType {
    Never,
    Float,
    UInt,
    Byte,
    Int,
    Big,
    Null,
    Bool,
    Str,
    Char,
    Host,
    Dynamic,
    Tuple(Vec<TemplateType>),
    List(Box<TemplateType>),
    Array {
        element: Box<TemplateType>,
        dimensions: Vec<TemplateType>,
    },
    ConstInt(isize),
    FfiType(ParserFfiInnerType),
    Range,
    Option(Box<TemplateType>),
    Result {
        ok: Box<TemplateType>,
        err: Box<TemplateType>,
    },
    Function {
        return_type: Box<TemplateType>,
        parameters: Vec<TemplateType>,
    },
    Mut(Box<TemplateType>),
    Struct {
        identifier: TypeKey,
        generic_types: Vec<TemplateType>,
    },
    NativeFunction {
        return_type: Box<TemplateType>,
        parameters: Vec<TemplateType>,
    },
    Ptr(Box<TemplateType>),
}

impl From<&MirDataType> for TemplateType {
    fn from(value: &MirDataType) -> Self {
        match value {
            MirDataType::Never => Self::Never,
            MirDataType::Float => Self::Float,
            MirDataType::UInt => Self::UInt,
            MirDataType::Byte => Self::Byte,
            MirDataType::Int => Self::Int,
            MirDataType::Big => Self::Big,
            MirDataType::Null => Self::Null,
            MirDataType::Bool => Self::Bool,
            MirDataType::Str => Self::Str,
            MirDataType::Char => Self::Char,
            MirDataType::Host => Self::Host,
            MirDataType::Dynamic => Self::Dynamic,
            MirDataType::Tuple(items) => Self::Tuple(items.iter().map(Self::from).collect()),
            MirDataType::List(inner) => Self::List(Box::new(Self::from(inner.as_ref()))),
            MirDataType::Array {
                element,
                dimensions,
            } => Self::Array {
                element: Box::new(Self::from(element.as_ref())),
                dimensions: dimensions.iter().map(Self::from).collect(),
            },
            MirDataType::ConstInt(v) => Self::ConstInt(*v),
            MirDataType::FfiType(x) => Self::FfiType(x.clone()),
            MirDataType::Range => Self::Range,
            MirDataType::Option(inner) => Self::Option(Box::new(Self::from(inner.as_ref()))),
            MirDataType::Result { ok, err } => Self::Result {
                ok: Box::new(Self::from(ok.as_ref())),
                err: Box::new(Self::from(err.as_ref())),
            },
            MirDataType::Function {
                return_type,
                parameters,
            } => Self::Function {
                return_type: Box::new(Self::from(return_type.as_ref())),
                parameters: parameters.iter().map(Self::from).collect(),
            },
            MirDataType::Mut(inner) => Self::Mut(Box::new(Self::from(inner.as_ref()))),
            MirDataType::Template(inner) => inner.as_ref().clone(),
            MirDataType::Struct { identifier } => Self::Struct {
                identifier: identifier.clone(),
                generic_types: Vec::new(),
            },
            MirDataType::NativeFunction {
                return_type,
                parameters,
            } => Self::NativeFunction {
                return_type: Box::new(Self::from(return_type.as_ref())),
                parameters: parameters.iter().map(Self::from).collect(),
            },
            MirDataType::Ptr(inner) => Self::Ptr(Box::new(Self::from(inner.as_ref()))),
        }
    }
}

impl From<&TemplateType> for MirDataType {
    fn from(value: &TemplateType) -> Self {
        match value {
            TemplateType::Never => MirDataType::Never,
            TemplateType::Float => MirDataType::Float,
            TemplateType::UInt => MirDataType::UInt,
            TemplateType::Byte => MirDataType::Byte,
            TemplateType::Int => MirDataType::Int,
            TemplateType::Big => MirDataType::Big,
            TemplateType::Null => MirDataType::Null,
            TemplateType::Bool => MirDataType::Bool,
            TemplateType::Str => MirDataType::Str,
            TemplateType::Char => MirDataType::Char,
            TemplateType::Host => MirDataType::Host,
            TemplateType::Dynamic => MirDataType::Dynamic,
            TemplateType::Tuple(items) => {
                MirDataType::Tuple(items.iter().map(MirDataType::from).collect())
            }
            TemplateType::List(inner) => MirDataType::List(Box::new(MirDataType::from(&**inner))),
            TemplateType::Array {
                element,
                dimensions,
            } => MirDataType::Array {
                element: Box::new(MirDataType::from(&**element)),
                dimensions: dimensions.iter().map(MirDataType::from).collect(),
            },
            TemplateType::ConstInt(v) => MirDataType::ConstInt(*v),
            TemplateType::FfiType(x) => MirDataType::FfiType(x.clone()),
            TemplateType::Range => MirDataType::Range,
            TemplateType::Option(inner) => {
                MirDataType::Option(Box::new(MirDataType::from(&**inner)))
            }
            TemplateType::Result { ok, err } => MirDataType::Result {
                ok: Box::new(MirDataType::from(&**ok)),
                err: Box::new(MirDataType::from(&**err)),
            },
            TemplateType::Function {
                return_type,
                parameters,
            } => MirDataType::Function {
                return_type: Box::new(MirDataType::from(&**return_type)),
                parameters: parameters.iter().map(MirDataType::from).collect(),
            },
            TemplateType::Mut(inner) => MirDataType::Mut(Box::new(MirDataType::from(&**inner))),
            TemplateType::Struct {
                identifier,
                generic_types,
            } => {
                if generic_types.is_empty() {
                    MirDataType::Struct {
                        identifier: identifier.clone(),
                    }
                } else {
                    MirDataType::Template(Box::new(value.clone()))
                }
            }
            TemplateType::NativeFunction {
                return_type,
                parameters,
            } => MirDataType::NativeFunction {
                return_type: Box::new(MirDataType::from(&**return_type)),
                parameters: parameters.iter().map(MirDataType::from).collect(),
            },
            TemplateType::Ptr(inner) => MirDataType::Ptr(Box::new(MirDataType::from(&**inner))),
        }
    }
}
impl TemplateType {
    pub fn substitute(&self, subst: &FxHashMap<String, MirDataType>) -> Self {
        match self {
            Self::Struct {
                identifier,
                generic_types,
            } => {
                if generic_types.is_empty()
                    && let Some(name) = identifier.fully_qualified_path.name.as_ref()
                    && let Some(value) = subst.get(name.as_str())
                {
                    return Self::from(value);
                }

                Self::Struct {
                    identifier: identifier.clone(),
                    generic_types: generic_types.iter().map(|x| x.substitute(subst)).collect(),
                }
            }
            Self::Tuple(items) => Self::Tuple(items.iter().map(|x| x.substitute(subst)).collect()),
            Self::List(inner) => Self::List(Box::new(inner.substitute(subst))),
            Self::Array {
                element,
                dimensions,
            } => Self::Array {
                element: Box::new(element.substitute(subst)),
                dimensions: dimensions.iter().map(|x| x.substitute(subst)).collect(),
            },
            Self::ConstInt(v) => Self::ConstInt(*v),
            Self::Ptr(inner) => Self::Ptr(Box::new(inner.substitute(subst))),
            Self::Option(inner) => Self::Option(Box::new(inner.substitute(subst))),
            Self::Result { ok, err } => Self::Result {
                ok: Box::new(ok.substitute(subst)),
                err: Box::new(err.substitute(subst)),
            },
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => {
                let return_type = Box::new(return_type.substitute(subst));
                let parameters = parameters.iter().map(|x| x.substitute(subst)).collect();

                if matches!(self, Self::NativeFunction { .. }) {
                    Self::NativeFunction {
                        return_type,
                        parameters,
                    }
                } else {
                    Self::Function {
                        return_type,
                        parameters,
                    }
                }
            }
            Self::Mut(inner) => Self::Mut(Box::new(inner.substitute(subst))),
            other => other.clone(),
        }
    }

    pub fn unwrap_all_muts(&self) -> &Self {
        match self {
            Self::Mut(x) => x.unwrap_all_muts(),
            _ => self,
        }
    }

    pub fn unwrap_one_result(&self) -> Option<&Self> {
        match self {
            Self::Result { ok, err: _ } => Some(ok),
            _ => None,
        }
    }

    pub fn is_mut(&self) -> bool {
        matches!(self, Self::Mut(_))
    }

    pub fn is_gen(&self) -> bool {
        matches!(
            self.unwrap_all_muts(),
            Self::Struct { identifier, .. } if identifier.name() == "gen"
        )
    }

    pub fn can_unify(
        &self,
        other: &Self,
        generic_params: &[Ustr],
        bindings: &mut FxHashMap<String, MirDataType>,
    ) -> bool {
        if let Self::Struct {
            identifier,
            generic_types,
        } = self
            && generic_types.is_empty()
            && let Some(name) = identifier.fully_qualified_path.name
            && generic_params.contains(&name)
        {
            let other = MirDataType::from(other);

            if let Some(existing) = bindings.get(name.as_str()) {
                return existing == &other;
            } else {
                bindings.insert(name.to_string(), other);
                return true;
            }
        }

        match (self, other) {
            (Self::Never, Self::Never)
            | (Self::Int, Self::Int)
            | (Self::UInt, Self::UInt)
            | (Self::Byte, Self::Byte)
            | (Self::Float, Self::Float)
            | (Self::Big, Self::Big)
            | (Self::Bool, Self::Bool)
            | (Self::Str, Self::Str)
            | (Self::Char, Self::Char)
            | (Self::Null, Self::Null)
            | (Self::Dynamic, Self::Dynamic)
            | (Self::Range, Self::Range)
            | (Self::Host, Self::Host) => true,
            (Self::List(p), Self::List(c)) => p.can_unify(c, generic_params, bindings),
            (
                Self::Array {
                    element: pe,
                    dimensions: pd,
                },
                Self::Array {
                    element: ce,
                    dimensions: cd,
                },
            ) => {
                pd.len() == cd.len()
                    && pd
                        .iter()
                        .zip(cd.iter())
                        .all(|(p, c)| p.can_unify(c, generic_params, bindings))
                    && pe.can_unify(ce, generic_params, bindings)
            }
            (Self::ConstInt(a), Self::ConstInt(b)) => a == b,
            (Self::Ptr(p), Self::Ptr(c)) => p.can_unify(c, generic_params, bindings),
            (Self::Option(p), Self::Option(c)) => p.can_unify(c, generic_params, bindings),
            (
                Self::Struct {
                    identifier,
                    generic_types,
                },
                Self::Option(c),
            ) if identifier.name() == "option" && generic_types.len() == 1 => {
                generic_types[0].can_unify(c, generic_params, bindings)
            }
            (
                Self::Option(p),
                Self::Struct {
                    identifier,
                    generic_types,
                },
            ) if identifier.name() == "option" && generic_types.len() == 1 => {
                p.can_unify(&generic_types[0], generic_params, bindings)
            }
            (
                Self::Result {
                    ok: ok_p,
                    err: err_p,
                },
                Self::Result {
                    ok: ok_c,
                    err: err_c,
                },
            ) => {
                ok_p.can_unify(ok_c, generic_params, bindings)
                    && err_p.can_unify(err_c, generic_params, bindings)
            }
            (
                Self::Struct {
                    identifier,
                    generic_types,
                },
                Self::Result {
                    ok: ok_c,
                    err: err_c,
                },
            ) if identifier.name() == "result" && generic_types.len() == 2 => {
                generic_types[1].can_unify(ok_c, generic_params, bindings)
                    && generic_types[0].can_unify(err_c, generic_params, bindings)
            }
            (
                Self::Result {
                    ok: ok_p,
                    err: err_p,
                },
                Self::Struct {
                    identifier,
                    generic_types,
                },
            ) if identifier.name() == "result" && generic_types.len() == 2 => {
                ok_p.can_unify(&generic_types[1], generic_params, bindings)
                    && err_p.can_unify(&generic_types[0], generic_params, bindings)
            }
            (Self::Tuple(ps), Self::Tuple(cs)) => {
                ps.len() == cs.len()
                    && ps
                        .iter()
                        .zip(cs)
                        .all(|(p, c)| p.can_unify(c, generic_params, bindings))
            }
            (Self::Mut(p), Self::Mut(c)) => p.can_unify(c, generic_params, bindings),
            (Self::Mut(p), c) => p.can_unify(c, generic_params, bindings),
            (p, Self::Mut(c)) => p.can_unify(c, generic_params, bindings),
            (
                Self::Struct {
                    identifier: id_p,
                    generic_types: g_p,
                },
                Self::Struct {
                    identifier: id_c,
                    generic_types: g_c,
                },
            ) => {
                id_p == id_c
                    && g_p.len() == g_c.len()
                    && g_p
                        .iter()
                        .zip(g_c)
                        .all(|(p, c)| p.can_unify(c, generic_params, bindings))
            }
            (
                Self::Function {
                    return_type: ret_p,
                    parameters: param_p,
                },
                Self::Function {
                    return_type: ret_c,
                    parameters: param_c,
                },
            )
            | (
                Self::NativeFunction {
                    return_type: ret_p,
                    parameters: param_p,
                },
                Self::NativeFunction {
                    return_type: ret_c,
                    parameters: param_c,
                },
            ) => {
                ret_p.can_unify(ret_c, generic_params, bindings)
                    && param_p.len() == param_c.len()
                    && param_p
                        .iter()
                        .zip(param_c)
                        .all(|(p, c)| p.can_unify(c, generic_params, bindings))
            }
            (Self::FfiType(a), b) => {
                Self::from(&MirDataType::from(a)).can_unify(b, generic_params, bindings)
            }
            (a, Self::FfiType(b)) => {
                a.can_unify(&Self::from(&MirDataType::from(b)), generic_params, bindings)
            }
            _ => false,
        }
    }

    pub fn specificity(&self, generic_params: &[Ustr]) -> usize {
        if let Self::Struct {
            identifier,
            generic_types,
        } = self
            && generic_types.is_empty()
            && let Some(name) = identifier.fully_qualified_path.name
            && generic_params.contains(&name)
        {
            return 1;
        }

        match self {
            Self::Never
            | Self::Int
            | Self::UInt
            | Self::Byte
            | Self::Float
            | Self::Big
            | Self::Bool
            | Self::Str
            | Self::Char
            | Self::Null
            | Self::Dynamic
            | Self::Range
            | Self::ConstInt(_)
            | Self::FfiType(_)
            | Self::Host => 10,
            Self::List(inner) | Self::Ptr(inner) | Self::Option(inner) | Self::Mut(inner) => {
                10 + inner.specificity(generic_params)
            }
            Self::Array { element, .. } => 10 + element.specificity(generic_params),
            Self::Result { ok, err } => {
                10 + ok.specificity(generic_params) + err.specificity(generic_params)
            }
            Self::Tuple(items) => {
                10 + items
                    .iter()
                    .map(|item| item.specificity(generic_params))
                    .sum::<usize>()
            }
            Self::Struct { generic_types, .. } => {
                10 + generic_types
                    .iter()
                    .map(|item| item.specificity(generic_params))
                    .sum::<usize>()
            }
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => {
                10 + return_type.specificity(generic_params)
                    + parameters
                        .iter()
                        .map(|item| item.specificity(generic_params))
                        .sum::<usize>()
            }
        }
    }

    pub fn matches(&self, other: &Self, generic_params: &[&str]) -> bool {
        if let Self::Struct {
            identifier,
            generic_types,
        } = self
            && generic_types.is_empty()
            && let Some(name) = identifier.fully_qualified_path.name
            && generic_params.contains(&name.as_str())
        {
            return true;
        }

        if let Self::Struct {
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
            (Self::Never, _) | (_, Self::Never) => true,
            (
                Self::Struct {
                    identifier: a,
                    generic_types: ag,
                },
                Self::Struct {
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
                Self::Struct {
                    identifier,
                    generic_types,
                },
                Self::Option(c),
            ) if identifier.name() == "option" && generic_types.len() == 1 => {
                generic_types[0].matches(c, generic_params)
            }
            (
                Self::Option(p),
                Self::Struct {
                    identifier,
                    generic_types,
                },
            ) if identifier.name() == "option" && generic_types.len() == 1 => {
                p.matches(&generic_types[0], generic_params)
            }
            (
                Self::Struct {
                    identifier,
                    generic_types,
                },
                Self::Result {
                    ok: ok_c,
                    err: err_c,
                },
            ) if identifier.name() == "result" && generic_types.len() == 2 => {
                generic_types[1].matches(ok_c, generic_params)
                    && generic_types[0].matches(err_c, generic_params)
            }
            (
                Self::Result {
                    ok: ok_p,
                    err: err_p,
                },
                Self::Struct {
                    identifier,
                    generic_types,
                },
            ) if identifier.name() == "result" && generic_types.len() == 2 => {
                ok_p.matches(&generic_types[1], generic_params)
                    && err_p.matches(&generic_types[0], generic_params)
            }
            (Self::List(a), Self::List(b)) => a.matches(b, generic_params),
            (
                Self::Array {
                    element: ae,
                    dimensions: ad,
                },
                Self::Array {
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
            (Self::ConstInt(a), Self::ConstInt(b)) => a == b,
            (Self::Option(a), Self::Option(b)) => a.matches(b, generic_params),
            (Self::Result { ok: ao, err: ae }, Self::Result { ok: bo, err: be }) => {
                ao.matches(bo, generic_params) && ae.matches(be, generic_params)
            }
            (Self::Ptr(a), Self::Ptr(b)) => a.matches(b, generic_params),
            (Self::Mut(a), Self::Mut(b)) => a.matches(b, generic_params),
            (Self::Mut(a), b) => a.matches(b, generic_params),
            (Self::FfiType(a), b) => Self::from(&MirDataType::from(a)).matches(b, generic_params),
            (a, Self::FfiType(b)) => a.matches(&Self::from(&MirDataType::from(b)), generic_params),
            (a, Self::Mut(b)) => a.matches(b, generic_params),
            (
                Self::Function {
                    return_type: ret_a,
                    parameters: param_a,
                },
                Self::Function {
                    return_type: ret_b,
                    parameters: param_b,
                },
            )
            | (
                Self::NativeFunction {
                    return_type: ret_a,
                    parameters: param_a,
                },
                Self::NativeFunction {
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
            (Self::Tuple(a), Self::Tuple(b)) => {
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

    pub fn unify(
        &self,
        concrete: &Self,
        generic_params: &[Ustr],
        subst: &mut FxHashMap<String, MirDataType>,
    ) -> Result<(), String> {
        if matches!(self, Self::Dynamic) || matches!(concrete, Self::Dynamic) {
            return Ok(());
        }

        let mismatch = |found: &Self| {
            format!(
                "type mismatch: expected {}, found {}",
                MirDataType::from(self),
                MirDataType::from(found)
            )
        };

        match self {
            Self::Struct {
                identifier,
                generic_types,
            } => {
                let name = identifier.fully_qualified_path.name.unwrap_or_default();

                if generic_types.is_empty() && generic_params.contains(&name) {
                    let value = MirDataType::from(concrete);
                    if let Some(existing) = subst.get(name.as_str()) {
                        if existing != &value {
                            return Err(format!(
                                "Type parameter {} has conflicting types: {} and {}",
                                name, existing, value
                            ));
                        }
                    } else {
                        subst.insert(name.to_string(), value);
                    }
                    return Ok(());
                }

                let Self::Struct {
                    identifier: concrete_id,
                    generic_types: concrete_gens,
                } = concrete
                else {
                    return Err(mismatch(concrete));
                };

                if identifier != concrete_id || generic_types.len() != concrete_gens.len() {
                    return Err(mismatch(concrete));
                }

                for (g1, g2) in generic_types.iter().zip(concrete_gens.iter()) {
                    g1.unify(g2, generic_params, subst)?;
                }
            }
            Self::List(inner) => {
                let Self::List(concrete_inner) = concrete else {
                    return Err(mismatch(concrete));
                };

                inner.unify(concrete_inner, generic_params, subst)?;
            }
            Self::Tuple(items) => {
                let Self::Tuple(concrete_items) = concrete else {
                    return Err(mismatch(concrete));
                };

                if items.len() != concrete_items.len() {
                    return Err(mismatch(concrete));
                }

                for (i1, i2) in items.iter().zip(concrete_items.iter()) {
                    i1.unify(i2, generic_params, subst)?;
                }
            }
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => {
                let (concrete_ret, concrete_params) = match concrete {
                    Self::Function {
                        return_type: concrete_ret,
                        parameters: concrete_params,
                    }
                    | Self::NativeFunction {
                        return_type: concrete_ret,
                        parameters: concrete_params,
                    } => (concrete_ret, concrete_params),
                    _ => return Err(mismatch(concrete)),
                };

                if parameters.len() != concrete_params.len() {
                    return Err(mismatch(concrete));
                }

                return_type.unify(concrete_ret, generic_params, subst)?;

                for (p1, p2) in parameters.iter().zip(concrete_params.iter()) {
                    p1.unify(p2, generic_params, subst)?;
                }
            }
            Self::Option(inner) => {
                let Self::Option(concrete_inner) = concrete else {
                    return Err(mismatch(concrete));
                };
                inner.unify(concrete_inner, generic_params, subst)?;
            }
            Self::Result { ok, err } => {
                let Self::Result {
                    ok: concrete_ok,
                    err: concrete_err,
                } = concrete
                else {
                    return Err(mismatch(concrete));
                };

                ok.unify(concrete_ok, generic_params, subst)?;
                err.unify(concrete_err, generic_params, subst)?;
            }
            Self::Mut(inner) => {
                let Self::Mut(concrete_inner) = concrete else {
                    return Err(mismatch(concrete));
                };

                inner.unify(concrete_inner, generic_params, subst)?;
            }
            Self::Array {
                element,
                dimensions,
            } => {
                let Self::Array {
                    element: concrete_element,
                    dimensions: concrete_dimensions,
                } = concrete
                else {
                    return Err(mismatch(concrete));
                };

                element.unify(concrete_element, generic_params, subst)?;

                if dimensions.len() != concrete_dimensions.len() {
                    return Err(mismatch(concrete));
                }

                for (d1, d2) in dimensions.iter().zip(concrete_dimensions.iter()) {
                    d1.unify(d2, generic_params, subst)?;
                }
            }
            Self::ConstInt(a) => {
                if concrete != &Self::ConstInt(*a) {
                    return Err(format!(
                        "Array dimension mismatch: expected {}, found {}",
                        a,
                        MirDataType::from(concrete)
                    ));
                }
            }
            Self::Ptr(inner) => {
                let Self::Ptr(concrete_inner) = concrete else {
                    return Err(mismatch(concrete));
                };

                inner.unify(concrete_inner, generic_params, subst)?;
            }
            _ => {
                if self != concrete {
                    return Err(mismatch(concrete));
                }
            }
        }

        Ok(())
    }
}

impl TemplateType {
    pub fn get_struct(&self) -> Option<(&TypeKey, &[TemplateType])> {
        match self {
            Self::Struct {
                identifier,
                generic_types,
            } => Some((identifier, generic_types)),
            _ => None,
        }
    }

    pub fn nominal_base(&self) -> MirDataType {
        match self {
            Self::Struct { identifier, .. } => MirDataType::Struct {
                identifier: identifier.clone(),
            },
            other => MirDataType::from(other),
        }
    }

    pub fn contains_generic(&self, scoping: &Scoping) -> bool {
        match self {
            Self::Struct {
                identifier,
                generic_types,
            } => {
                identifier
                    .fully_qualified_path
                    .name
                    .is_some_and(|name| scoping.is_generic_param(&name))
                    || generic_types
                        .iter()
                        .any(|data_type| data_type.contains_generic(scoping))
            }
            Self::Tuple(items) => items
                .iter()
                .any(|data_type| data_type.contains_generic(scoping)),
            Self::List(data_type)
            | Self::Ptr(data_type)
            | Self::Option(data_type)
            | Self::Mut(data_type) => data_type.contains_generic(scoping),
            Self::Array {
                element,
                dimensions,
            } => {
                element.contains_generic(scoping)
                    || dimensions
                        .iter()
                        .any(|data_type| data_type.contains_generic(scoping))
            }
            Self::Result { ok, err } => {
                ok.contains_generic(scoping) || err.contains_generic(scoping)
            }
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => {
                return_type.contains_generic(scoping)
                    || parameters
                        .iter()
                        .any(|data_type| data_type.contains_generic(scoping))
            }
            _ => false,
        }
    }

    pub fn is_definite_type(&self, generics: &UstrSet) -> bool {
        if matches!(self.unwrap_all_muts(), Self::Dynamic | Self::Host) {
            return false;
        }

        if let Self::Struct {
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
            Self::List(inner) | Self::Ptr(inner) | Self::Option(inner) | Self::Mut(inner) => {
                inner.is_definite_type(generics)
            }
            Self::Array {
                element,
                dimensions,
            } => {
                element.is_definite_type(generics)
                    && dimensions.iter().all(|d| d.is_definite_type(generics))
            }
            Self::ConstInt(_) => true,
            Self::Result { ok, err } => {
                ok.is_definite_type(generics) && err.is_definite_type(generics)
            }
            Self::Tuple(items) => items.iter().all(|x| x.is_definite_type(generics)),
            Self::Struct { generic_types, .. } => {
                generic_types.iter().all(|x| x.is_definite_type(generics))
            }
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => {
                return_type.is_definite_type(generics)
                    && parameters.iter().all(|x| x.is_definite_type(generics))
            }
            _ => true,
        }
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

    pub fn unwrap_ffi(&self) -> Self {
        match self {
            Self::FfiType(ParserFfiInnerType::I8)
            | Self::FfiType(ParserFfiInnerType::I16)
            | Self::FfiType(ParserFfiInnerType::I32)
            | Self::FfiType(ParserFfiInnerType::I64)
            | Self::FfiType(ParserFfiInnerType::SChar)
            | Self::FfiType(ParserFfiInnerType::Long)
            | Self::FfiType(ParserFfiInnerType::LongLong)
            | Self::FfiType(ParserFfiInnerType::Short)
            | Self::FfiType(ParserFfiInnerType::ISize)
            | Self::FfiType(ParserFfiInnerType::Int) => Self::Int,
            Self::FfiType(ParserFfiInnerType::U16)
            | Self::FfiType(ParserFfiInnerType::U32)
            | Self::FfiType(ParserFfiInnerType::U64)
            | Self::FfiType(ParserFfiInnerType::ULong)
            | Self::FfiType(ParserFfiInnerType::ULongLong)
            | Self::FfiType(ParserFfiInnerType::UShort)
            | Self::FfiType(ParserFfiInnerType::USize)
            | Self::FfiType(ParserFfiInnerType::UInt) => Self::UInt,
            Self::FfiType(ParserFfiInnerType::U8) | Self::FfiType(ParserFfiInnerType::UChar) => {
                Self::Byte
            }
            Self::FfiType(ParserFfiInnerType::F32) | Self::FfiType(ParserFfiInnerType::F64) => {
                Self::Float
            }
            Self::List(x) => Self::List(Box::new(x.unwrap_ffi())),
            Self::Array {
                element,
                dimensions,
            } => Self::Array {
                element: Box::new(element.unwrap_ffi()),
                dimensions: dimensions.iter().map(|d| d.unwrap_ffi()).collect(),
            },
            Self::ConstInt(v) => Self::ConstInt(*v),
            Self::Ptr(x) => Self::Ptr(Box::new(x.unwrap_ffi())),
            Self::Option(x) => Self::Option(Box::new(x.unwrap_ffi())),
            Self::Mut(x) => Self::Mut(Box::new(x.unwrap_ffi())),
            Self::Result { ok, err } => Self::Result {
                ok: Box::new(ok.unwrap_ffi()),
                err: Box::new(err.unwrap_ffi()),
            },
            Self::Struct {
                identifier,
                generic_types,
            } => Self::Struct {
                identifier: identifier.clone(),
                generic_types: generic_types.iter().map(|x| x.unwrap_ffi()).collect(),
            },
            Self::Tuple(x) => Self::Tuple(x.iter().map(|x| x.unwrap_ffi()).collect()),
            Self::Function {
                return_type,
                parameters,
            } => Self::Function {
                return_type: Box::new(return_type.unwrap_ffi()),
                parameters: parameters.iter().map(|x| x.unwrap_ffi()).collect(),
            },
            x => x.clone(),
        }
    }

    pub fn replace_dyn_from(&self, ty: &Self) -> Self {
        match ty {
            Self::Dynamic => self.clone(),
            Self::Option(inner) => {
                if let Self::Option(x) = self {
                    Self::Option(Box::new(x.replace_dyn_from(inner)))
                } else {
                    ty.clone()
                }
            }
            Self::Result { ok, err } => {
                if let Self::Result {
                    ok: expected_ok,
                    err: expected_err,
                } = self
                {
                    Self::Result {
                        ok: Box::new(expected_ok.replace_dyn_from(ok)),
                        err: Box::new(expected_err.replace_dyn_from(err)),
                    }
                } else {
                    ty.clone()
                }
            }
            Self::List(inner) => {
                if let Self::List(x) = self {
                    Self::List(Box::new(x.replace_dyn_from(inner)))
                } else {
                    ty.clone()
                }
            }
            Self::Array {
                element,
                dimensions,
            } => {
                if let Self::Array {
                    element: inner_element,
                    dimensions: inner_dimensions,
                } = self
                    && inner_dimensions.len() == dimensions.len()
                    && inner_dimensions
                        .iter()
                        .zip(dimensions.iter())
                        .all(|(a, b)| a == b)
                {
                    Self::Array {
                        element: Box::new(inner_element.replace_dyn_from(element)),
                        dimensions: dimensions.clone(),
                    }
                } else {
                    ty.clone()
                }
            }
            Self::Tuple(items) => {
                if let Self::Tuple(expected_items) = self
                    && items.len() == expected_items.len()
                {
                    Self::Tuple(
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
            Self::Mut(_) => ty.clone(),
            Self::Ptr(inner) => {
                if let Self::Ptr(exp_inner) = self {
                    Self::Ptr(Box::new(exp_inner.replace_dyn_from(inner)))
                } else {
                    ty.clone()
                }
            }
            Self::Struct {
                identifier,
                generic_types,
            } => {
                if let Self::Struct {
                    identifier: expected_id,
                    generic_types: generics,
                } = self
                    && identifier == expected_id
                    && generic_types.len() == generics.len()
                {
                    Self::Struct {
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
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => {
                if let Self::Function {
                    return_type: expected_return,
                    parameters: expected_params,
                }
                | Self::NativeFunction {
                    return_type: expected_return,
                    parameters: expected_params,
                } = self
                    && parameters.len() == expected_params.len()
                {
                    let is_native = matches!(ty, Self::NativeFunction { .. });
                    let return_type = expected_return.replace_dyn_from(return_type);

                    let params = parameters
                        .iter()
                        .zip(expected_params.iter())
                        .map(|(a, b)| b.replace_dyn_from(a))
                        .collect();

                    if is_native {
                        Self::NativeFunction {
                            return_type: Box::new(return_type),
                            parameters: params,
                        }
                    } else {
                        Self::Function {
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
}

impl MirTypeKeysUsed for TemplateType {
    fn identifiers_used(&self) -> Vec<&TypeKey> {
        let mut types = Vec::new();
        match self {
            Self::Struct { identifier, .. } => {
                types.push(identifier);
            }
            Self::Function {
                return_type,
                parameters,
            } => {
                types.extend(return_type.identifiers_used());
                for param in parameters {
                    types.extend(param.identifiers_used());
                }
            }
            Self::Option(inner) => {
                types.extend(inner.identifiers_used());
            }
            Self::Array {
                element,
                dimensions,
            } => {
                types.extend(element.identifiers_used());

                for x in dimensions {
                    types.extend(x.identifiers_used());
                }
            }
            Self::ConstInt(_) => {}
            Self::Result { ok, err } => {
                types.extend(ok.identifiers_used());
                types.extend(err.identifiers_used());
            }
            _ => {}
        }
        types
    }
}

impl MirRenamable for TemplateType {
    fn rename(&mut self, state: &mut MirRenameState) {
        match self {
            Self::Never
            | Self::Float
            | Self::UInt
            | Self::Byte
            | Self::Int
            | Self::Big
            | Self::Null
            | Self::Bool
            | Self::Str
            | Self::Char
            | Self::Host
            | Self::Dynamic
            | Self::ConstInt(_)
            | Self::FfiType(_)
            | Self::Range => {}
            Self::Tuple(items) => {
                for item in items {
                    item.rename(state);
                }
            }
            Self::List(inner) | Self::Ptr(inner) | Self::Option(inner) | Self::Mut(inner) => {
                inner.rename(state);
            }
            Self::Array {
                element,
                dimensions,
            } => {
                element.rename(state);
                for dimension in dimensions {
                    dimension.rename(state);
                }
            }
            Self::Result { ok, err } => {
                ok.rename(state);
                err.rename(state);
            }
            Self::Struct {
                identifier,
                generic_types,
            } => {
                *identifier = state.mapped_type_or_original(identifier.clone());
                for generic in generic_types {
                    generic.rename(state);
                }
            }
            Self::Function {
                return_type,
                parameters,
            }
            | Self::NativeFunction {
                return_type,
                parameters,
            } => {
                return_type.rename(state);
                for parameter in parameters {
                    parameter.rename(state);
                }
            }
        }
    }
}

impl Display for TemplateType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", ParserInnerType::from(MirDataType::from(self)))
    }
}
