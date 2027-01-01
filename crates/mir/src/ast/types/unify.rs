use crate::ast::types::{MirDataType, TemplateType};
use crate::symbols::TypeKey;
use serde::{Deserialize, Serialize};
use ustr::Ustr;

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum TypeImplKey {
    Nominal(TypeKey),
    Primitive(Ustr),
    List,
    Array,
    Tuple,
    Option,
    Result,
    Ptr,
    Function,
    Dynamic,
}

impl TypeImplKey {
    pub fn name(&self) -> String {
        match self {
            Self::Dynamic => String::from("dynamic"),
            Self::List => String::from("list"),
            Self::Array => String::from("array"),
            Self::Tuple => String::from("tuple"),
            Self::Option => String::from("option"),
            Self::Result => String::from("result"),
            Self::Ptr => String::from("ptr"),
            Self::Nominal(x) => x.name().to_string(),
            Self::Primitive(x) => x.to_string(),
            Self::Function => String::from("fn"),
        }
    }
}

impl From<TypeKey> for TypeImplKey {
    fn from(value: TypeKey) -> Self {
        TypeImplKey::Nominal(value)
    }
}

impl From<&MirDataType> for TypeImplKey {
    fn from(value: &MirDataType) -> Self {
        match value.unwrap_all_muts() {
            MirDataType::Struct { identifier } if identifier.name() == "option" => {
                TypeImplKey::Option
            }
            MirDataType::Struct { identifier } if identifier.name() == "result" => {
                TypeImplKey::Result
            }
            MirDataType::Struct { identifier } => TypeImplKey::Nominal(identifier.clone()),
            MirDataType::Template(template) => TypeImplKey::from(&template.nominal_base()),
            MirDataType::List(_) => TypeImplKey::List,
            MirDataType::Array { .. } => TypeImplKey::Array,
            MirDataType::Tuple(_) => TypeImplKey::Tuple,
            MirDataType::Option(_) => TypeImplKey::Option,
            MirDataType::Result { .. } => TypeImplKey::Result,
            MirDataType::Ptr(_) => TypeImplKey::Ptr,
            MirDataType::Function { .. } | MirDataType::NativeFunction { .. } => {
                TypeImplKey::Function
            }
            MirDataType::Dynamic => TypeImplKey::Dynamic,
            MirDataType::FfiType(x) => TypeImplKey::from(&MirDataType::from(x)),
            other => TypeImplKey::Primitive(Ustr::from(&other.to_string())),
        }
    }
}

impl From<&TemplateType> for TypeImplKey {
    fn from(value: &TemplateType) -> Self {
        match value.unwrap_all_muts() {
            TemplateType::Struct { identifier, .. } if identifier.name() == "option" => {
                TypeImplKey::Option
            }
            TemplateType::Struct { identifier, .. } if identifier.name() == "result" => {
                TypeImplKey::Result
            }
            TemplateType::Struct { identifier, .. } => TypeImplKey::Nominal(identifier.clone()),
            TemplateType::List(_) => TypeImplKey::List,
            TemplateType::Array { .. } => TypeImplKey::Array,
            TemplateType::Tuple(_) => TypeImplKey::Tuple,
            TemplateType::Option(_) => TypeImplKey::Option,
            TemplateType::Result { .. } => TypeImplKey::Result,
            TemplateType::Ptr(_) => TypeImplKey::Ptr,
            TemplateType::Function { .. } | TemplateType::NativeFunction { .. } => {
                TypeImplKey::Function
            }
            TemplateType::Dynamic => TypeImplKey::Dynamic,
            TemplateType::FfiType(x) => TypeImplKey::from(&MirDataType::from(x)),
            other => TypeImplKey::Primitive(Ustr::from(&other.to_string())),
        }
    }
}
