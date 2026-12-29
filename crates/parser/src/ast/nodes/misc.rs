use crate::ast::{
    idents::{ParserText, PotentialDollarIdentifier},
    nodes::AstNode,
};
use serde::{Deserialize, Serialize};
use std::fmt::Display;

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstParen {
    pub value: Box<AstNode>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstTest {
    pub identifier: ParserText,
    pub body: Box<AstNode>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstImportValue {
    pub name: PotentialDollarIdentifier,
    pub alias: Option<PotentialDollarIdentifier>,
}

impl Display for AstImportValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.alias {
            Some(alias) => write!(f, "{} as {}", self.name, alias),
            None => write!(f, "{}", self.name),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstImport {
    pub module: Vec<PotentialDollarIdentifier>,
    pub alias: Option<PotentialDollarIdentifier>,
    pub values: Vec<AstImportValue>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct StandaloneTag {
    pub tag: ParserText,
    pub arguments: Vec<AstNode>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstTag {
    pub nodes: Vec<AstNode>,
    pub tag: ParserText,
    pub arguments: Vec<AstNode>,
}
