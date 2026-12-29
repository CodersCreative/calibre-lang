use crate::ast::{
    ObjectType,
    idents::{
        IntLiteralType, ParsedIntLiteral, ParserText, PotentialDollarIdentifier,
        PotentialGenericTypeIdentifier,
    },
    nodes::AstNode,
    types::ParserDataType,
};
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstStruct {
    pub identifier: Option<PotentialGenericTypeIdentifier>,
    pub value: ObjectType<AstNode>,
    pub update: Option<Box<AstNode>>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstEnum {
    pub identifier: Option<PotentialGenericTypeIdentifier>,
    pub value: PotentialDollarIdentifier,
    pub data: Option<Box<AstNode>>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstTuple {
    pub values: Vec<AstNode>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstRange {
    pub from: Option<Box<AstNode>>,
    pub to: Option<Box<AstNode>>,
    pub inclusive: bool,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstString {
    pub value: ParserText,
    pub suffix: Option<IntLiteralType>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstChar {
    pub value: char,
    pub suffix: Option<IntLiteralType>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstFloat {
    pub value: f64,
    pub format: Option<ParserText>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstInt {
    pub value: ParsedIntLiteral,
    pub format: Option<ParserText>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstBig {
    pub value: ParserText,
    pub format: Option<ParserText>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AstDataType {
    pub data_type: ParserDataType,
}
