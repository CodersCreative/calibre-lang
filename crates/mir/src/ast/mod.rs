use calibre_parser::{
    Span,
    ast::{
        ObjectMap, ObjectType,
        binary::BinaryOperator,
        comparison::{BooleanOperator, ComparisonOperator},
        idents::{
            IntLiteralType, ParsedIntLiteral, ParserText, PotentialDollarIdentifier,
            PotentialGenericTypeIdentifier,
        },
        nodes::{
            AstNode, AstNodeType, VarType,
            access::{AstField, AstIdentifier, AstIndex},
            assignment::AstAssignment,
            binary::{AsFailureMode, AstAs, AstBinary, AstBoolean, AstComparison, AstIs, IsType},
            conditionals::{AstIf, IfComparisonType},
            declaration::AstDeclaration,
            flow::{AstBreak, AstContinue, AstEmit, AstReturn},
            functions::{AstCall, AstExtern, AstFunction, CallArg, FunctionHeader, FunctionParam},
            lists::AstList,
            literals::{
                AstBig, AstChar, AstEnum, AstFloat, AstInt, AstRange, AstString, AstStruct,
            },
            loops::{AstLoop, LoopType},
            memory::{AstClone, AstDrop, AstMove, AstMut},
            scopes::{AstScopeDef, NamedScope},
            spawn::AstSpawn,
            unary::AstNot,
        },
        types::{GenericTypes, ParserDataType},
    },
};
use derive_builder::Builder;
use rustc_hash::FxHashMap;
use std::fmt::Display;
use tracing::instrument;
use ustr::Ustr;

use crate::{
    ast::types::MirDataType,
    scoping::ScopeId,
    symbols::{TypeKey, VariableKey},
};

pub mod identifiers;
pub mod renaming;
pub mod types;
pub mod typing;

#[derive(Debug, Clone, PartialEq)]
pub struct MiddleNode {
    pub node_type: MiddleNodeType,
    pub span: Span,
}

impl MiddleNode {
    #[inline(always)]
    pub fn new(node_type: MiddleNodeType, span: Span) -> Self {
        Self { node_type, span }
    }

    #[inline(always)]
    pub fn identifier(span: Span, identifier: VariableKey) -> Self {
        Self::new(
            MiddleNodeType::Identifier(MirIdentifier { identifier }),
            span,
        )
    }

    #[inline(always)]
    pub fn empty_struct(span: Span, identifier: TypeKey) -> Self {
        MiddleNode {
            node_type: MiddleNodeType::AggregateExpression(MirAggregate {
                identifier: Some(identifier),
                value: ObjectMap(Vec::new()),
            }),
            span,
        }
    }

    pub fn string(span: Span, text: &str, suffix: Option<IntLiteralType>) -> MiddleNode {
        let int_element = |value: isize, int_type: IntLiteralType| MiddleNode {
            node_type: MiddleNodeType::IntLiteral(MirInt {
                value: ParsedIntLiteral { value, int_type },
            }),
            span,
        };

        let (data_type, values): (MirDataType, Vec<MiddleNode>) = match suffix {
            Some(IntLiteralType::Byte) => (
                MirDataType::Byte,
                text.bytes()
                    .map(|b| int_element(b as isize, IntLiteralType::Byte))
                    .collect(),
            ),
            Some(IntLiteralType::Int | IntLiteralType::UInt) => {
                let (data_type, int_type) = if suffix.is_some_and(|x| x == IntLiteralType::Int) {
                    (MirDataType::Int, IntLiteralType::Int)
                } else {
                    (MirDataType::UInt, IntLiteralType::UInt)
                };

                (
                    data_type,
                    text.chars()
                        .map(|c| int_element(c as isize, int_type))
                        .collect(),
                )
            }
            Some(IntLiteralType::Char) => (
                MirDataType::Char,
                text.chars()
                    .map(|c| MiddleNode {
                        node_type: MiddleNodeType::CharLiteral(MirChar { value: c }),
                        span,
                    })
                    .collect(),
            ),
            None => {
                return MiddleNode::new(
                    MiddleNodeType::StringLiteral(MirString {
                        value: Ustr::from(text),
                    }),
                    span,
                );
            }
        };

        MiddleNode {
            node_type: MiddleNodeType::ListLiteral(MirList {
                data_type,
                values: values.into_boxed_slice(),
                dimensions: vec![],
            }),
            span,
        }
    }

    pub fn is_function(&self) -> bool {
        matches!(self.node_type, MiddleNodeType::FunctionDeclaration(_))
    }

    pub fn nodes(self) -> Box<[Self]> {
        match self.node_type {
            MiddleNodeType::ScopeDeclaration(MirScopeDecl { body: items, .. }) => items,
            _ => Box::new([self]),
        }
    }

    pub fn nodes_ref(&self) -> Box<[&Self]> {
        match &self.node_type {
            MiddleNodeType::ScopeDeclaration(MirScopeDecl { body: items, .. }) => {
                items.iter().collect()
            }
            _ => Box::new([self]),
        }
    }

    pub fn nodes_if_isnt_temp(self) -> Box<[Self]> {
        match self.node_type {
            MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                body: items,
                is_temp: false,
                ..
            }) => items,
            _ => Box::new([self]),
        }
    }

    pub fn nodes_if_no_new_scope(self) -> Box<[Self]> {
        match self.node_type {
            MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                body: items,
                create_new_scope: false,
                ..
            }) => items,
            _ => Box::new([self]),
        }
    }

    pub fn len(&self) -> usize {
        let mut count = 1;
        match &self.node_type {
            MiddleNodeType::AssignmentExpression(MirAssignment {
                identifier, value, ..
            }) => {
                count += identifier.len();
                count += value.len();
            }
            MiddleNodeType::CallExpression(MirCall { caller, args, .. }) => {
                count += caller.len();
                for a in args {
                    count += a.len();
                }
            }
            MiddleNodeType::BinaryExpression(MirBinary { left, right, .. })
            | MiddleNodeType::ComparisonExpression(MirComparison { left, right, .. })
            | MiddleNodeType::BooleanExpression(MirBoolean { left, right, .. })
            | MiddleNodeType::IndexAccess(MirIndex {
                base: left,
                index: right,
                panic: _,
            })
            | MiddleNodeType::RangeDeclaration(MirRange {
                from: left,
                to: right,
                ..
            }) => {
                count += left.len();
                count += right.len();
            }
            MiddleNodeType::AsExpression(MirAs { value, .. })
            | MiddleNodeType::Emit(MirEmit { value, .. })
            | MiddleNodeType::FieldAccess(MirField { base: value, .. })
            | MiddleNodeType::IsExpression(MirIs { value, .. })
            | MiddleNodeType::NegExpression(MirNeg { value, .. })
            | MiddleNodeType::Mut(MirMut { value, .. })
            | MiddleNodeType::Return(MirReturn { value: Some(value) })
            | MiddleNodeType::EnumExpression(MirEnum {
                data: Some(value), ..
            })
            | MiddleNodeType::VariableDeclaration(MirVarDecl { value, .. }) => count += value.len(),
            MiddleNodeType::ListLiteral(MirList {
                data_type: _,
                values,
                ..
            })
            | MiddleNodeType::ScopeDeclaration(MirScopeDecl { body: values, .. }) => {
                for v in values {
                    count += v.len();
                }
            }
            MiddleNodeType::LoopDeclaration(MirLoop { body, .. }) => {
                count += body.len();
            }
            _ => {}
        }
        count
    }

    pub fn children(&self) -> Vec<&MiddleNode> {
        let mut out = Vec::new();

        match &self.node_type {
            MiddleNodeType::Emit(x) => out.push(&*x.value),
            MiddleNodeType::Spawn(x) => out.push(&*x.value),
            MiddleNodeType::Clone(x) => out.push(&*x.value),
            MiddleNodeType::Mut(x) => out.push(&*x.value),
            MiddleNodeType::Discriminant(x) => out.push(&*x.value),
            MiddleNodeType::NegExpression(x) => out.push(&*x.value),
            MiddleNodeType::AsExpression(x) => out.push(&*x.value),
            MiddleNodeType::IsExpression(x) => out.push(&*x.value),
            MiddleNodeType::Return(x) => {
                if let Some(value) = &x.value {
                    out.push(&**value);
                }
            }
            MiddleNodeType::EnumExpression(x) => {
                if let Some(data) = &x.data {
                    out.push(&**data);
                }
            }
            MiddleNodeType::VariableDeclaration(x) => out.push(&*x.value),
            MiddleNodeType::ScopeDeclaration(x) => out.extend(x.body.iter()),
            MiddleNodeType::ListLiteral(x) => out.extend(x.values.iter()),
            MiddleNodeType::LoopDeclaration(x) => out.push(&*x.body),
            MiddleNodeType::FunctionDeclaration(x) => {
                for param in x.parameters.iter() {
                    if let Some(default) = &param.default {
                        out.push(&**default);
                    }
                }
                out.push(&*x.body);
            }
            MiddleNodeType::Conditional(x) => {
                out.push(&*x.comparison);
                out.push(&*x.then);
                if let Some(otherwise) = &x.otherwise {
                    out.push(&**otherwise);
                }
            }
            MiddleNodeType::BinaryExpression(x) => {
                out.push(&*x.left);
                out.push(&*x.right);
            }
            MiddleNodeType::ComparisonExpression(x) => {
                out.push(&*x.left);
                out.push(&*x.right);
            }
            MiddleNodeType::BooleanExpression(x) => {
                out.push(&*x.left);
                out.push(&*x.right);
            }
            MiddleNodeType::RangeDeclaration(x) => {
                out.push(&*x.from);
                out.push(&*x.to);
            }
            MiddleNodeType::CallExpression(x) => {
                out.push(&*x.caller);
                out.extend(x.args.iter());
            }
            MiddleNodeType::AssignmentExpression(x) => {
                out.push(&*x.identifier);
                out.push(&*x.value);
            }
            MiddleNodeType::AggregateExpression(x) => {
                out.extend(x.value.0.iter().map(|(_, value)| value));
            }
            MiddleNodeType::FieldAccess(x) => out.push(&*x.base),
            MiddleNodeType::IndexAccess(x) => {
                out.push(&*x.base);
                out.push(&*x.index);
            }
            _ => {}
        }

        out
    }

    pub fn children_mut(&mut self) -> Vec<&mut MiddleNode> {
        let mut out = Vec::new();

        match &mut self.node_type {
            MiddleNodeType::Emit(x) => out.push(&mut *x.value),
            MiddleNodeType::Spawn(x) => out.push(&mut *x.value),
            MiddleNodeType::Clone(x) => out.push(&mut *x.value),
            MiddleNodeType::Mut(x) => out.push(&mut *x.value),
            MiddleNodeType::Discriminant(x) => out.push(&mut *x.value),
            MiddleNodeType::NegExpression(x) => out.push(&mut *x.value),
            MiddleNodeType::AsExpression(x) => out.push(&mut *x.value),
            MiddleNodeType::IsExpression(x) => out.push(&mut *x.value),
            MiddleNodeType::Return(x) => {
                if let Some(value) = x.value.as_mut() {
                    out.push(&mut **value);
                }
            }
            MiddleNodeType::EnumExpression(x) => {
                if let Some(data) = x.data.as_mut() {
                    out.push(&mut **data);
                }
            }
            MiddleNodeType::VariableDeclaration(x) => out.push(&mut *x.value),
            MiddleNodeType::ScopeDeclaration(x) => out.extend(x.body.iter_mut()),
            MiddleNodeType::ListLiteral(x) => out.extend(x.values.iter_mut()),
            MiddleNodeType::LoopDeclaration(x) => out.push(&mut *x.body),
            MiddleNodeType::FunctionDeclaration(x) => {
                for param in x.parameters.iter_mut() {
                    if let Some(default) = param.default.as_mut() {
                        out.push(&mut **default);
                    }
                }
                out.push(&mut *x.body);
            }
            MiddleNodeType::Conditional(x) => {
                out.push(&mut *x.comparison);
                out.push(&mut *x.then);
                if let Some(otherwise) = x.otherwise.as_mut() {
                    out.push(&mut **otherwise);
                }
            }
            MiddleNodeType::BinaryExpression(x) => {
                out.push(&mut *x.left);
                out.push(&mut *x.right);
            }
            MiddleNodeType::ComparisonExpression(x) => {
                out.push(&mut *x.left);
                out.push(&mut *x.right);
            }
            MiddleNodeType::BooleanExpression(x) => {
                out.push(&mut *x.left);
                out.push(&mut *x.right);
            }
            MiddleNodeType::RangeDeclaration(x) => {
                out.push(&mut *x.from);
                out.push(&mut *x.to);
            }
            MiddleNodeType::CallExpression(x) => {
                out.push(&mut *x.caller);
                out.extend(x.args.iter_mut());
            }
            MiddleNodeType::AssignmentExpression(x) => {
                out.push(&mut *x.identifier);
                out.push(&mut *x.value);
            }
            MiddleNodeType::AggregateExpression(x) => {
                out.extend(x.value.0.iter_mut().map(|(_, value)| value));
            }
            MiddleNodeType::FieldAccess(x) => out.push(&mut *x.base),
            MiddleNodeType::IndexAccess(x) => {
                out.push(&mut *x.base);
                out.push(&mut *x.index);
            }
            _ => {}
        }

        out
    }

    pub fn count_returns(&self) -> usize {
        usize::from(matches!(self.node_type, MiddleNodeType::Return(_)))
            + self
                .children()
                .iter()
                .map(|child| child.count_returns())
                .sum::<usize>()
    }

    pub fn contains(&self, pred: fn(&MiddleNode) -> bool) -> bool {
        pred(self) || self.children().iter().any(|child| child.contains(pred))
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    fn range_len(&self) -> Option<usize> {
        let MiddleNodeType::RangeDeclaration(MirRange {
            from,
            to,
            inclusive,
        }) = &self.node_type
        else {
            return None;
        };

        fn int_value(node: &MiddleNode) -> Option<isize> {
            if let MiddleNodeType::IntLiteral(MirInt { value }) = &node.node_type {
                Some(value.value)
            } else {
                None
            }
        }

        let from = int_value(from)?;
        let to = int_value(to)?;

        if from < 0 || to < 0 {
            return None;
        }

        usize::try_from(to - from + isize::from(*inclusive)).ok()
    }

    #[instrument(skip_all)]
    pub fn substitute(&mut self, repl: &FxHashMap<VariableKey, MiddleNode>) {
        match &mut self.node_type {
            MiddleNodeType::Identifier(MirIdentifier { identifier }) => {
                if let Some(replacement) = repl.get(identifier) {
                    *self = replacement.clone();
                }
            }
            MiddleNodeType::FunctionDeclaration(_) => {}
            MiddleNodeType::ScopeDeclaration(MirScopeDecl { body, .. }) => {
                for stmt in body {
                    stmt.substitute(repl);
                }
            }
            MiddleNodeType::AssignmentExpression(MirAssignment {
                identifier, value, ..
            }) => {
                identifier.substitute(repl);
                value.substitute(repl);
            }
            MiddleNodeType::CallExpression(MirCall { caller, args, .. }) => {
                caller.substitute(repl);
                for a in args.iter_mut() {
                    a.substitute(repl);
                }
            }
            MiddleNodeType::Return(MirReturn { value }) => {
                if let Some(v) = value.as_mut() {
                    v.substitute(repl);
                }
            }
            MiddleNodeType::BinaryExpression(MirBinary { left, right, .. })
            | MiddleNodeType::ComparisonExpression(MirComparison { left, right, .. })
            | MiddleNodeType::BooleanExpression(MirBoolean { left, right, .. })
            | MiddleNodeType::RangeDeclaration(MirRange {
                from: left,
                to: right,
                ..
            }) => {
                left.substitute(repl);
                right.substitute(repl);
            }
            MiddleNodeType::AsExpression(MirAs { value, .. })
            | MiddleNodeType::Emit(MirEmit { value, .. })
            | MiddleNodeType::IsExpression(MirIs { value, .. })
            | MiddleNodeType::NegExpression(MirNeg { value, .. })
            | MiddleNodeType::Mut(MirMut { value, .. })
            | MiddleNodeType::Discriminant(MirDiscriminant { value, .. })
            | MiddleNodeType::Spawn(MirSpawn { value, .. })
            | MiddleNodeType::Clone(MirClone { value, .. })
            | MiddleNodeType::VariableDeclaration(MirVarDecl { value, .. }) => {
                value.substitute(repl)
            }
            MiddleNodeType::Conditional(MirConditional {
                comparison,
                then,
                otherwise,
                ..
            }) => {
                comparison.substitute(repl);
                then.substitute(repl);
                if let Some(otherwise) = otherwise {
                    otherwise.substitute(repl);
                }
            }
            MiddleNodeType::AggregateExpression(MirAggregate { value, .. }) => {
                for (_, field) in value.iter_mut() {
                    field.substitute(repl);
                }
            }
            MiddleNodeType::ListLiteral(MirList {
                data_type: _,
                values,
                ..
            }) => {
                for v in values {
                    v.substitute(repl);
                }
            }
            MiddleNodeType::LoopDeclaration(MirLoop { body, .. }) => {
                body.substitute(repl);
            }
            MiddleNodeType::FieldAccess(MirField { base, .. }) => base.substitute(repl),
            MiddleNodeType::IndexAccess(MirIndex {
                base,
                index,
                panic: _,
            }) => {
                base.substitute(repl);
                index.substitute(repl);
            }
            MiddleNodeType::EnumExpression(MirEnum { data, .. }) => {
                if let Some(d) = data.as_mut() {
                    d.substitute(repl);
                }
            }
            _ => {}
        }
    }

    pub fn calls_self(&self, name: &VariableKey) -> bool {
        match &self.node_type {
            MiddleNodeType::Identifier(MirIdentifier { identifier }) => identifier == name,
            MiddleNodeType::CallExpression(MirCall { caller, args, .. }) => {
                if caller.calls_self(name) {
                    return true;
                }
                args.iter().any(|a| a.calls_self(name))
            }
            MiddleNodeType::FunctionDeclaration(_) => false,
            MiddleNodeType::ScopeDeclaration(MirScopeDecl { body, .. }) => {
                body.iter().any(|n| n.calls_self(name))
            }
            MiddleNodeType::Return(MirReturn { value }) => {
                value.as_ref().is_some_and(|v| v.calls_self(name))
            }
            MiddleNodeType::AssignmentExpression(MirAssignment {
                identifier, value, ..
            }) => identifier.calls_self(name) || value.calls_self(name),
            MiddleNodeType::BinaryExpression(MirBinary { left, right, .. })
            | MiddleNodeType::ComparisonExpression(MirComparison { left, right, .. })
            | MiddleNodeType::BooleanExpression(MirBoolean { left, right, .. })
            | MiddleNodeType::RangeDeclaration(MirRange {
                from: left,
                to: right,
                ..
            }) => left.calls_self(name) || right.calls_self(name),
            MiddleNodeType::AsExpression(MirAs { value, .. })
            | MiddleNodeType::Emit(MirEmit { value, .. })
            | MiddleNodeType::IsExpression(MirIs { value, .. })
            | MiddleNodeType::NegExpression(MirNeg { value, .. })
            | MiddleNodeType::Mut(MirMut { value, .. })
            | MiddleNodeType::Discriminant(MirDiscriminant { value, .. })
            | MiddleNodeType::Spawn(MirSpawn { value, .. })
            | MiddleNodeType::Clone(MirClone { value, .. })
            | MiddleNodeType::VariableDeclaration(MirVarDecl { value, .. }) => {
                value.calls_self(name)
            }
            MiddleNodeType::Conditional(MirConditional {
                comparison,
                then,
                otherwise,
                ..
            }) => {
                comparison.calls_self(name)
                    || then.calls_self(name)
                    || otherwise.as_ref().is_some_and(|o| o.calls_self(name))
            }
            MiddleNodeType::AggregateExpression(MirAggregate { value, .. }) => {
                value.iter().any(|(_, field)| field.calls_self(name))
            }
            MiddleNodeType::ListLiteral(MirList {
                data_type: _,
                values,
                ..
            }) => values.iter().any(|v| v.calls_self(name)),
            MiddleNodeType::LoopDeclaration(MirLoop { body, .. }) => body.calls_self(name),
            MiddleNodeType::FieldAccess(MirField { base, .. }) => base.calls_self(name),
            MiddleNodeType::IndexAccess(MirIndex {
                base,
                index,
                panic: _,
            }) => base.calls_self(name) || index.calls_self(name),
            MiddleNodeType::EnumExpression(MirEnum { data, .. }) => {
                data.as_ref().is_some_and(|d| d.calls_self(name))
            }
            _ => false,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirBreak {
    pub to_loop: bool,
    pub label: Option<Ustr>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirContinue {
    pub label: Option<Ustr>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirMut {
    pub value: Box<MiddleNode>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirDrop {
    pub identifier: VariableKey,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirMove {
    pub identifier: VariableKey,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirClone {
    pub value: Box<MiddleNode>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirSpawn {
    pub value: Box<MiddleNode>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirIdentifier {
    pub identifier: VariableKey,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirString {
    pub value: Ustr,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirList {
    pub data_type: MirDataType,
    pub values: Box<[MiddleNode]>,
    #[builder(default)]
    pub dimensions: Vec<MirDataType>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirChar {
    pub value: char,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirFloat {
    pub value: f64,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirInt {
    pub value: ParsedIntLiteral,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirBig {
    pub value: Ustr,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirBinary {
    pub left: Box<MiddleNode>,
    pub right: Box<MiddleNode>,
    pub operator: BinaryOperator,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirComparison {
    pub left: Box<MiddleNode>,
    pub right: Box<MiddleNode>,
    pub operator: ComparisonOperator,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirBoolean {
    pub left: Box<MiddleNode>,
    pub right: Box<MiddleNode>,
    pub operator: BooleanOperator,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirNeg {
    pub value: Box<MiddleNode>,
    pub data_type: MirDataType,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirAs {
    pub value: Box<MiddleNode>,
    pub data_type: MirDataType,
    pub failure_mode: AsFailureMode,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirIs {
    pub value: Box<MiddleNode>,
    pub data_type: MirDataType,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirConditional {
    pub comparison: Box<MiddleNode>,
    pub then: Box<MiddleNode>,
    pub otherwise: Option<Box<MiddleNode>>,
    pub data_type: Option<MirDataType>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirRange {
    pub from: Box<MiddleNode>,
    pub to: Box<MiddleNode>,
    pub inclusive: bool,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirLoop {
    pub body: Box<MiddleNode>,
    pub scope_id: ScopeId,
    pub label: Option<Ustr>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirReturn {
    pub value: Option<Box<MiddleNode>>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirEmit {
    pub value: Box<MiddleNode>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirDiscriminant {
    pub value: Box<MiddleNode>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirField {
    pub base: Box<MiddleNode>,
    pub field: Ustr,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirIndex {
    pub base: Box<MiddleNode>,
    pub index: Box<MiddleNode>,
    pub panic: bool,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
pub enum InlineMode {
    #[default]
    Auto,
    Always,
    Never,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirCall {
    pub caller: Box<MiddleNode>,
    pub args: Box<[MiddleNode]>,
    pub inline: InlineMode,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirAssignment {
    pub identifier: Box<MiddleNode>,
    pub value: Box<MiddleNode>,
    pub data_type: MirDataType,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirAggregate {
    pub identifier: Option<TypeKey>,
    pub value: ObjectMap<MiddleNode>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirEnum {
    pub identifier: Option<TypeKey>,
    pub value: Ustr,
    pub data: Option<Box<MiddleNode>>,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirVarDecl {
    pub var_type: VarType,
    pub identifier: VariableKey,
    pub value: Box<MiddleNode>,
    pub data_type: MirDataType,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirScopeDecl {
    pub label: Option<Ustr>,
    pub body: Box<[MiddleNode]>,
    pub scope_id: ScopeId,
    pub create_new_scope: bool,
    pub is_temp: bool,
    pub function_body: bool,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirFunctionParam {
    pub var_type: VarType,
    pub identifier: VariableKey,
    pub data_type: MirDataType,
    pub default: Option<Box<MiddleNode>>,
}

impl From<MirFunctionParam> for FunctionParam {
    fn from(value: MirFunctionParam) -> Self {
        Self {
            var_type: value.var_type,
            identifier: value.identifier.into(),
            data_type: Some(value.data_type.into()),
            default: value.default.map(|x| Box::new((*x).into())),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirFunction {
    #[allow(clippy::complexity)]
    pub parameters: Box<[MirFunctionParam]>,
    pub body: Box<MiddleNode>,
    pub return_type: MirDataType,
    pub scope_id: ScopeId,
    pub default_args_id: Option<usize>,
    pub memo_params: Box<[Ustr]>,
    pub memo: bool,
    pub pure: bool,
    pub inline: InlineMode,
}

#[derive(Clone, Debug, PartialEq, Builder)]
pub struct MirExtern {
    pub abi: Ustr,
    pub library: Ustr,
    pub symbol: Ustr,
    pub parameters: Box<[MirDataType]>,
    pub return_type: MirDataType,
    pub memo_params: Box<[Ustr]>,
    pub memo: bool,
    pub pure: bool,
}

#[repr(u8)]
#[derive(Clone, Debug, PartialEq)]
pub enum MiddleNodeType {
    EmptyLine,
    Null,

    Break(MirBreak),
    Continue(MirContinue),
    Conditional(MirConditional),
    RangeDeclaration(MirRange),
    LoopDeclaration(MirLoop),
    Return(MirReturn),
    Emit(MirEmit),

    Mut(MirMut),
    Drop(MirDrop),
    Move(MirMove),
    Clone(MirClone),
    Spawn(MirSpawn),

    Identifier(MirIdentifier),
    StringLiteral(MirString),
    ListLiteral(MirList),
    CharLiteral(MirChar),
    FloatLiteral(MirFloat),
    IntLiteral(MirInt),
    BigLiteral(MirBig),

    BinaryExpression(MirBinary),
    ComparisonExpression(MirComparison),
    BooleanExpression(MirBoolean),
    NegExpression(MirNeg),
    AsExpression(MirAs),
    IsExpression(MirIs),

    Discriminant(MirDiscriminant),
    FieldAccess(MirField),
    IndexAccess(MirIndex),
    CallExpression(MirCall),

    AssignmentExpression(MirAssignment),
    AggregateExpression(MirAggregate),
    EnumExpression(MirEnum),

    VariableDeclaration(MirVarDecl),
    ScopeDeclaration(MirScopeDecl),
    FunctionDeclaration(MirFunction),
    ExternFunction(MirExtern),
}

impl Display for MiddleNode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.node_type)
    }
}

impl Display for MiddleNodeType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let converted: AstNodeType = self.clone().into();
        write!(f, "{}", converted)
    }
}

impl From<MiddleNode> for AstNode {
    fn from(val: MiddleNode) -> AstNode {
        AstNode {
            node_type: val.node_type.into(),
            span: val.span,
        }
    }
}

impl From<MiddleNodeType> for AstNodeType {
    fn from(val: MiddleNodeType) -> Self {
        match val {
            MiddleNodeType::Emit(value) => AstNodeType::Emit(AstEmit::Scope {
                value: Box::new((*value.value).into()),
                label: None,
            }),
            MiddleNodeType::Spawn(value) => AstNodeType::Spawn(AstSpawn {
                items: vec![(*value.value).into()],
                auto_wait: false,
            }),
            MiddleNodeType::Drop(value) => AstNodeType::Drop(AstDrop {
                value: value.identifier.into(),
            }),
            MiddleNodeType::Move(value) => AstNodeType::MoveExpression(AstMove {
                value: Box::new(AstNode::new(
                    Span::default(),
                    AstNodeType::Identifier(AstIdentifier {
                        value: value.identifier.into(),
                    }),
                )),
            }),
            MiddleNodeType::Clone(value) => AstNodeType::CloneExpression(AstClone {
                value: Box::new((*value.value).into()),
            }),
            MiddleNodeType::Break(value) => AstNodeType::Break(AstBreak {
                label: value.label.map(Into::into),
                value: None,
            }),
            MiddleNodeType::Continue(value) => AstNodeType::Continue(AstContinue {
                label: value.label.map(Into::into),
            }),
            MiddleNodeType::EmptyLine => AstNodeType::EmptyLine,
            MiddleNodeType::Null => AstNodeType::Null,
            MiddleNodeType::Mut(value) => AstNodeType::Mut(AstMut {
                value: Box::new((*value.value).into()),
            }),
            MiddleNodeType::VariableDeclaration(value) => {
                AstNodeType::VariableDeclaration(AstDeclaration {
                    var_type: value.var_type,
                    identifier: value.identifier.into(),
                    value: Box::new((*value.value).into()),
                    data_type: value.data_type.into(),
                    declared: false,
                })
            }
            MiddleNodeType::EnumExpression(value) => AstNodeType::EnumExpression(AstEnum {
                identifier: value.identifier.map(|ident| {
                    PotentialGenericTypeIdentifier::new(Span::default(), ident.name())
                }),
                value: value.value.into(),
                data: value.data.map(|data| Box::new((*data).into())),
            }),
            MiddleNodeType::ScopeDeclaration(value) => AstNodeType::ScopeDeclaration(AstScopeDef {
                body: {
                    let mut lst = Vec::new();

                    for node in value.body {
                        lst.push(node.into());
                    }

                    lst
                },
                named: value.label.map(|x| NamedScope {
                    name: PotentialDollarIdentifier::new(Span::default(), x),
                    used_by_loop: false,
                    args: Vec::new(),
                }),
                is_temp: value.is_temp,
                create_new_scope: value.create_new_scope,
                define: false,
                is_function_body: false,
            }),
            MiddleNodeType::FunctionDeclaration(value) => {
                AstNodeType::FunctionDeclaration(AstFunction {
                    header: FunctionHeader {
                        generics: GenericTypes::default(),
                        parameters: {
                            let mut lst = Vec::new();

                            for param in value.parameters {
                                lst.push(param.into());
                            }

                            lst
                        },
                        return_type: value.return_type.into(),
                        param_destructures: Vec::new(),
                    },
                    body: Box::new((*value.body).into()),
                })
            }
            MiddleNodeType::ExternFunction(value) => {
                AstNodeType::ExternFunctionDeclaration(AstExtern {
                    abi: value.abi.to_string(),
                    identifier: ParserText::from(value.symbol).into(),
                    parameters: value
                        .parameters
                        .into_iter()
                        .map(ParserDataType::from)
                        .collect(),
                    return_type: value.return_type.into(),
                    library: value.library.to_string(),
                    symbol: None,
                    declared: false,
                })
            }
            MiddleNodeType::AssignmentExpression(value) => {
                AstNodeType::AssignmentExpression(AstAssignment {
                    identifier: Box::new((*value.identifier).into()),
                    value: Box::new((*value.value).into()),
                })
            }
            MiddleNodeType::NegExpression(value) => AstNodeType::NotExpression(AstNot {
                value: Box::new((*value.value).into()),
            }),
            MiddleNodeType::AsExpression(value) => AstNodeType::AsExpression(AstAs {
                value: Box::new((*value.value).into()),
                data_type: value.data_type.into(),
                failure_mode: value.failure_mode,
            }),
            MiddleNodeType::IsExpression(value) => AstNodeType::IsExpression(AstIs {
                value: Box::new((*value.value).into()),
                right: IsType::DataType(value.data_type.into()),
            }),
            MiddleNodeType::Conditional(value) => AstNodeType::IfStatement(AstIf {
                comparison: Box::new(IfComparisonType::If((*value.comparison).into())),
                then: Box::new((*value.then).into()),
                otherwise: value
                    .otherwise
                    .map(|otherwise| Box::new((*otherwise).into())),
            }),
            MiddleNodeType::RangeDeclaration(value) => AstNodeType::RangeDeclaration(AstRange {
                from: Some(Box::new((*value.from).into())),
                to: Some(Box::new((*value.to).into())),
                inclusive: value.inclusive,
            }),
            MiddleNodeType::LoopDeclaration(value) => AstNodeType::LoopDeclaration(AstLoop {
                loop_type: Box::new(LoopType::Loop),
                body: Box::new((*value.body).into()),
                until: None,
                label: value.label.map(Into::into),
                else_body: None,
            }),
            MiddleNodeType::Return(value) => AstNodeType::Return(AstReturn {
                value: value.value.map(|x| Box::new((*x).into())),
            }),
            MiddleNodeType::Identifier(value) => AstNodeType::Identifier(AstIdentifier {
                value: value.identifier.into(),
            }),
            MiddleNodeType::StringLiteral(value) => AstNodeType::StringLiteral(AstString {
                value: ParserText::from(value.value),
                suffix: None,
            }),
            MiddleNodeType::ListLiteral(value) => AstNodeType::ListLiteral(AstList {
                data_type: value.data_type.into(),
                values: {
                    let mut lst = Vec::new();

                    for node in value.values {
                        lst.push(node.into());
                    }

                    lst
                },
            }),
            MiddleNodeType::CharLiteral(value) => AstNodeType::CharLiteral(AstChar {
                value: value.value,
                suffix: None,
            }),
            MiddleNodeType::FloatLiteral(value) => AstNodeType::FloatLiteral(AstFloat {
                value: value.value,
                format: None,
            }),
            MiddleNodeType::BigLiteral(value) => AstNodeType::BigLiteral(AstBig {
                value: ParserText::from(value.value),
                format: None,
            }),
            MiddleNodeType::IntLiteral(value) => AstNodeType::IntLiteral(AstInt {
                value: value.value,
                format: None,
            }),
            MiddleNodeType::FieldAccess(value) => AstNodeType::FieldAccess(AstField {
                base: Box::new((*value.base).into()),
                field: value.field.into(),
            }),
            MiddleNodeType::IndexAccess(value) => AstNodeType::IndexAccess(AstIndex {
                base: Box::new((*value.base).into()),
                index: Box::new((*value.index).into()),
                panic: value.panic,
            }),
            MiddleNodeType::Discriminant(MirDiscriminant { value }) => {
                AstNodeType::CallExpression(AstCall {
                    string_fn: None,
                    caller: Box::new(AstNode::identifier(Span::default(), "discriminant")),
                    generic_types: Vec::new(),
                    args: vec![CallArg::Value((*value).into())],
                    reverse_args: Vec::new(),
                })
            }
            MiddleNodeType::CallExpression(value) => AstNodeType::CallExpression(AstCall {
                string_fn: None,
                generic_types: Vec::new(),
                caller: Box::new((*value.caller).into()),
                args: value
                    .args
                    .into_iter()
                    .map(|arg| CallArg::Value(arg.into()))
                    .collect(),
                reverse_args: Vec::new(),
            }),
            MiddleNodeType::BinaryExpression(value) => AstNodeType::BinaryExpression(AstBinary {
                left: Box::new((*value.left).into()),
                right: Box::new((*value.right).into()),
                operator: value.operator,
            }),
            MiddleNodeType::ComparisonExpression(value) => {
                AstNodeType::ComparisonExpression(AstComparison {
                    left: Box::new((*value.left).into()),
                    right: Box::new((*value.right).into()),
                    operator: value.operator,
                })
            }
            MiddleNodeType::BooleanExpression(value) => {
                AstNodeType::BooleanExpression(AstBoolean {
                    left: Box::new((*value.left).into()),
                    right: Box::new((*value.right).into()),
                    operator: value.operator,
                })
            }
            MiddleNodeType::AggregateExpression(value) => {
                let is_tuple = if value.value.is_empty() {
                    true
                } else {
                    value.value.contains_key("0")
                };

                if is_tuple {
                    let caller_span = Span::default();

                    // TODO Fix invalid conversion of FQP Ident to str
                    AstNodeType::CallExpression(AstCall {
                        string_fn: None,
                        generic_types: Vec::new(),
                        caller: Box::new(AstNode::identifier(
                            caller_span,
                            if let Some(identifier) = value.identifier {
                                identifier.name().to_string()
                            } else {
                                String::from("tuple")
                            },
                        )),
                        args: {
                            let mut lst = Vec::new();
                            let mut value: Vec<(Ustr, MiddleNode)> =
                                value.value.0.into_iter().collect();
                            value.sort_by_key(|a| {
                                a.0.as_str().parse::<usize>().unwrap_or(usize::MAX)
                            });

                            for arg in value {
                                lst.push(CallArg::Value(arg.1.into()));
                            }

                            lst
                        },
                        reverse_args: Vec::new(),
                    })
                } else {
                    // TODO Fix invalid conversion of FQP Ident to str
                    AstNodeType::StructLiteral(AstStruct {
                        update: None,
                        identifier: Some(PotentialGenericTypeIdentifier::new(
                            Span::default(),
                            value
                                .identifier
                                .map(|x| x.name().to_string())
                                .unwrap_or_else(|| "map".to_string()),
                        )),
                        value: ObjectType::Map(
                            value
                                .value
                                .0
                                .into_iter()
                                .map(|x| (x.0, x.1.into()))
                                .collect(),
                        ),
                    })
                }
            }
        }
    }
}
