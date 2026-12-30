use crate::ast::{
    Substitutable,
    idents::PotentialDollarIdentifier,
    nodes::{AstNode, IdentifierOrDestructure},
    types::ParserDataType,
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum LoopType {
    While(AstNode),
    For(IdentifierOrDestructure, AstNode),
    Loop,
}

impl Substitutable for LoopType {
    fn substitute(self, subst: &FxHashMap<String, ParserDataType>) -> Self {
        match self {
            Self::For(x, y) => Self::For(x, y.substitute(subst)),
            Self::While(x) => Self::While(x.substitute(subst)),
            x => x,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstLoop {
    pub loop_type: Box<LoopType>,
    pub body: Box<AstNode>,
    pub until: Option<Box<AstNode>>,
    pub label: Option<PotentialDollarIdentifier>,
    pub else_body: Option<Box<AstNode>>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstIter {
    pub data_type: ParserDataType,
    pub map: Box<AstNode>,
    pub spawned: bool,
    pub auto_wait: bool,
    pub loop_type: Box<LoopType>,
    pub conditionals: Vec<AstNode>,
    pub until: Option<Box<AstNode>>,
}
