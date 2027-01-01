pub mod ast;
pub mod dead_code;
pub mod environment;
pub mod generator;
pub mod translate;

pub use calibre_mir::{
    ast::types::{MirDataType, TemplateType, unify::TypeImplKey},
    scoping::FullyQualifiedPath,
    symbols::{TypeKey, VariableKey, resolve::Key},
    typing::MirFieldTag,
};
