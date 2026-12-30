use crate::{
    IdentifiersUsed, Span,
    ast::{
        ObjectType, Substitutable,
        binary::BinaryOperator,
        comparison::ComparisonOperator,
        idents::{
            ParsedIntLiteral, ParserText, PotentialDollarIdentifier, PotentialGenericTypeIdentifier,
        },
        nodes::{
            access::{AstField, AstIdentifier, AstIndex, AstScope},
            assignment::{AstAssignDestructure, AstAssignment},
            binary::{AstAs, AstBinary, AstBoolean, AstComparison, AstIn, AstIs},
            conditionals::{AstIf, AstLet, AstTernary},
            declaration::{AstDeclaration, AstDeclareDestructure},
            flow::{
                AstBreak, AstContinue, AstDefer, AstEmit, AstPipe, AstReturn, AstTry, TryCatch,
                TryType,
            },
            functions::{AstCall, AstCurry, AstExtern, AstFunction, CallArg},
            generator::AstGenerator,
            lists::AstList,
            literals::{
                AstBig, AstChar, AstDataType, AstEnum, AstFloat, AstInt, AstRange, AstString,
                AstStruct, AstTuple,
            },
            loops::{AstIter, AstLoop, LoopType},
            matching::{AstFnMatch, AstMatch},
            memory::{AstClone, AstDrop, AstMove, AstMut},
            misc::{AstImport, AstParen, AstTag, AstTest},
            scopes::AstScopeDef,
            spawn::{AstSelect, AstSpawn},
            types::{AstImpl, AstType},
            unary::{AstNeg, AstNot},
        },
        types::{ParserDataType, ParserInnerType},
    },
    formatter::{AstFormatting, Formatter},
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::{fmt::Display, matches, ops::Range};
use ustr::Ustr;

pub mod access;
pub mod assignment;
pub mod binary;
pub mod conditionals;
pub mod declaration;
pub mod flow;
pub mod functions;
pub mod generator;
pub mod lists;
pub mod literals;
pub mod loops;
pub mod matching;
pub mod memory;
pub mod misc;
pub mod scopes;
pub mod spawn;
pub mod types;
pub mod unary;

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum IdentifierOrDestructure {
    Identifier {
        var_type: VarType,
        identifier: PotentialDollarIdentifier,
    },
    Destructure(DestructurePattern),
}

impl IdentifierOrDestructure {
    pub fn text(&self) -> Option<&String> {
        match self {
            Self::Identifier {
                var_type: _,
                identifier,
            } => Some(identifier.text()),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum DestructurePattern {
    Tuple(Vec<Option<(VarType, PotentialDollarIdentifier)>>),
    Struct(Vec<(String, VarType, PotentialDollarIdentifier)>),
}

#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub enum VarType {
    Mutable,
    Immutable,
    Constant,
}

impl VarType {
    pub fn print_only_ends(&self) -> String {
        match self {
            Self::Mutable => "mut",
            Self::Immutable => "let",
            Self::Constant => "const",
        }
        .to_string()
    }
}

impl Display for VarType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Mutable => write!(f, "let mut"),
            Self::Immutable => write!(f, "let"),
            Self::Constant => write!(f, "const"),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AstNode {
    pub node_type: AstNodeType,
    pub span: Span,
}

impl PartialEq for AstNode {
    fn eq(&self, other: &Self) -> bool {
        self.node_type.eq(&other.node_type)
    }
}

impl AstNode {
    pub fn new(span: Span, node_type: AstNodeType) -> Self {
        Self { node_type, span }
    }

    pub fn none(span: Span) -> Self {
        AstNode::identifier(span, "none")
    }

    pub fn int(span: Span, value: impl ToString) -> Self {
        AstNode::new(
            span,
            AstNodeType::IntLiteral(AstInt {
                value: ParsedIntLiteral::parse(value).unwrap_or_default(),
                format: None,
            }),
        )
    }

    pub fn range(span: Span, value: Range<usize>) -> Self {
        AstNode::new(
            span,
            AstNodeType::RangeDeclaration(AstRange {
                from: Some(Box::new(AstNode::int(span, value.start))),
                to: Some(Box::new(AstNode::int(span, value.end))),
                inclusive: false,
            }),
        )
    }

    pub fn contains_let_expression(&self) -> bool {
        match &self.node_type {
            AstNodeType::LetExpression(_) => true,
            AstNodeType::BooleanExpression(AstBoolean { left, right, .. }) => {
                left.contains_let_expression() || right.contains_let_expression()
            }
            _ => false,
        }
    }

    pub fn nodes(self) -> Vec<AstNode> {
        match self.node_type {
            AstNodeType::ScopeDeclaration(AstScopeDef { body, .. }) => body,
            _ => vec![self],
        }
    }

    pub fn scope_access_path(&self, path: &mut Vec<Ustr>) -> bool {
        match &self.node_type {
            AstNodeType::Identifier(identifier) => {
                path.push(Ustr::from(identifier.value.get_ident().text()));
                true
            }
            AstNodeType::ScopeAccess(AstScope { base, field }) => {
                if !base.scope_access_path(path) {
                    return false;
                }
                path.push(Ustr::from(field.text()));
                true
            }
            _ => false,
        }
    }

    pub fn new_temp_scope(body: Vec<AstNode>) -> AstNode {
        Self::new_temp_scope_with_create(body, true)
    }

    pub fn new_temp_scope_with_create(body: Vec<AstNode>, create_new_scope: bool) -> Self {
        Self::new(
            if let Some(first) = body.first()
                && let Some(last) = body.last()
            {
                Span::new_from_spans(first.span, last.span)
            } else {
                Span::default()
            },
            AstNodeType::ScopeDeclaration(AstScopeDef {
                body,
                named: None,
                is_temp: true,
                create_new_scope,
                is_function_body: false,
                define: false,
            }),
        )
    }

    pub fn ret(self) -> Self {
        Self::new(
            self.span,
            AstNodeType::Return(AstReturn {
                value: Some(Box::new(self)),
            }),
        )
    }

    pub fn binary(span: Span, left: AstNode, right: AstNode, op: BinaryOperator) -> AstNode {
        AstNode::new(
            span,
            AstNodeType::BinaryExpression(AstBinary {
                left: Box::new(left),
                right: Box::new(right),
                operator: op,
            }),
        )
    }

    pub fn assign(span: Span, identifier: AstNode, value: AstNode) -> AstNode {
        AstNode::new(
            span,
            AstNodeType::AssignmentExpression(AstAssignment {
                identifier: Box::new(identifier),
                value: Box::new(value),
            }),
        )
    }

    pub fn var_decl(
        span: Span,
        identifier: PotentialDollarIdentifier,
        var_type: VarType,
        value: AstNode,
        data_type: ParserDataType,
    ) -> Self {
        AstNode::new(
            span,
            AstNodeType::VariableDeclaration(AstDeclaration {
                identifier,
                var_type,
                value: Box::new(value),
                data_type,
                declared: false,
            }),
        )
    }

    pub fn emit(self) -> Self {
        Self::new(
            self.span,
            AstNodeType::Emit(AstEmit::Scope {
                label: None,
                value: Box::new(self),
            }),
        )
    }

    pub fn null(span: Span) -> Self {
        AstNode::new(span, AstNodeType::Null)
    }

    pub fn bool(span: Span, value: bool) -> Self {
        Self::identifier(span, if value { "true" } else { "false" })
    }

    pub fn ok(self) -> AstNode {
        AstNode::call(
            self.span,
            AstNode::identifier(self.span, "ok"),
            vec![CallArg::Value(self)],
        )
    }

    pub fn err(self) -> AstNode {
        AstNode::call(
            self.span,
            AstNode::identifier(self.span, "err"),
            vec![CallArg::Value(self)],
        )
    }

    pub fn discriminant_eq(self, index: usize) -> AstNode {
        AstNode::new(
            self.span,
            AstNodeType::ComparisonExpression(AstComparison {
                right: Box::new(AstNode::int(self.span, format!("{index}u"))),
                left: Box::new(self.discriminant()),
                operator: ComparisonOperator::Equal,
            }),
        )
    }

    pub fn discriminant(self) -> AstNode {
        AstNode::call(
            self.span,
            AstNode::identifier(self.span, "discriminant"),
            vec![CallArg::Value(self)],
        )
    }

    pub fn string(span: Span, value: impl ToString) -> AstNode {
        AstNode::new(
            span,
            AstNodeType::StringLiteral(AstString {
                value: ParserText::new(span, value.to_string()),
                suffix: None,
            }),
        )
    }

    pub fn struct_map(span: Span, name: &str, fields: Vec<(Ustr, AstNode)>) -> AstNode {
        AstNode::new(
            span,
            AstNodeType::StructLiteral(AstStruct {
                update: None,
                identifier: Some(PotentialGenericTypeIdentifier::new(span, name)),
                value: ObjectType::Map(fields),
            }),
        )
    }

    pub fn bytes(span: Span, data: &[u8]) -> AstNode {
        AstNode::new(
            span,
            AstNodeType::ListLiteral(AstList {
                data_type: ParserDataType::new(span, ParserInnerType::Byte),
                values: data
                    .iter()
                    .map(|b| AstNode::int(span, format!("{b}b")))
                    .collect(),
            }),
        )
    }

    pub fn is_identifier(&self, name: &str) -> bool {
        matches!(
            &self.node_type,
            AstNodeType::Identifier(id) if id.value.get_ident().text() == name
        )
    }

    pub fn is_named_call(&self, name: &str) -> bool {
        matches!(
            &self.node_type,
            AstNodeType::CallExpression(call) if call.caller.is_identifier(name)
        )
    }

    pub fn is_callable(&self) -> bool {
        match &self.node_type {
            AstNodeType::FunctionDeclaration(_)
            | AstNodeType::FnMatchDeclaration(_)
            | AstNodeType::ExternFunctionDeclaration(_) => true,
            AstNodeType::Tag(tag) if tag.nodes.len() == 1 => tag.nodes[0].is_callable(),
            _ => false,
        }
    }

    #[inline]
    pub fn is_raw_option_value(&self) -> bool {
        match &self.node_type {
            AstNodeType::CallExpression(AstCall { caller, .. }) => matches!(
                &caller.node_type,
                AstNodeType::Identifier(x) if x.value.get_ident().text() == "some"
            ),
            AstNodeType::Identifier(x) => x.value.get_ident().text() == "none",
            _ => false,
        }
    }

    pub fn identifier(span: Span, text: impl ToString) -> Self {
        Self::new(
            span,
            AstNodeType::Identifier(AstIdentifier {
                value: PotentialGenericTypeIdentifier::Identifier(
                    ParserText::from(text.to_string()).into(),
                ),
            }),
        )
    }

    pub fn self_identifier(span: Span) -> Self {
        Self::identifier(span, "self")
    }

    pub fn member(span: Span, base: Self, member: impl ToString) -> Self {
        Self::new(
            span,
            AstNodeType::FieldAccess(AstField {
                base: Box::new(base),
                field: PotentialDollarIdentifier::new(span, member),
            }),
        )
    }

    pub fn call(span: Span, caller: AstNode, args: Vec<CallArg>) -> Self {
        Self::call_with_generics(span, caller, Vec::new(), args)
    }

    pub fn call_with_generics(
        span: Span,
        caller: AstNode,
        generic_types: Vec<ParserDataType>,
        args: Vec<CallArg>,
    ) -> Self {
        Self::new(
            span,
            AstNodeType::CallExpression(AstCall {
                string_fn: None,
                caller: Box::new(caller),
                generic_types,
                args,
                reverse_args: Vec::new(),
            }),
        )
    }

    pub fn len(self) -> Self {
        Self::call(
            self.span,
            Self::identifier(self.span, "len"),
            vec![CallArg::Value(self)],
        )
    }

    pub fn is_none(&self) -> bool {
        matches!(
            &self.node_type,
            AstNodeType::Identifier(id) if id.value.get_ident().text() == "none"
        )
    }

    pub fn is_emit(&self) -> bool {
        matches!(&self.node_type, AstNodeType::Emit(_))
    }

    #[inline]
    pub fn unwrap_or(span: Span, value: AstNode, default: AstNode) -> AstNode {
        AstNode {
            node_type: AstNodeType::Try(AstTry {
                value: Box::new(value),
                catch: Some(TryCatch {
                    name: None,
                    body: Box::new(default),
                }),
                try_type: TryType::Normal,
            }),
            span,
        }
    }

    #[inline]
    pub fn unwrap_or_panic(span: Span, value: AstNode) -> AstNode {
        AstNode {
            node_type: AstNodeType::Try(AstTry {
                value: Box::new(value),
                catch: None,
                try_type: TryType::Panic,
            }),
            span,
        }
    }

    #[inline]
    pub fn as_or_panic(span: Span, value: AstNode, data_type: ParserDataType) -> AstNode {
        AstNode {
            node_type: AstNodeType::AsExpression(AstAs {
                value: Box::new(value),
                data_type,
                failure_mode: binary::AsFailureMode::Panic,
            }),
            span,
        }
    }

    pub fn unwrap_bit_ors(self) -> Vec<Self> {
        match self.node_type {
            AstNodeType::BinaryExpression(AstBinary {
                left,
                right,
                operator: BinaryOperator::BitOr,
            }) => {
                let mut left = left.unwrap_bit_ors();
                left.append(&mut right.unwrap_bit_ors());
                left
            }
            _ => vec![self],
        }
    }

    pub fn rewrite_main_emits_to_returns(self) -> Self {
        match self.node_type {
            AstNodeType::ScopeDeclaration(AstScopeDef {
                body,
                create_new_scope,
                is_temp,
                named,
                define,
                is_function_body,
            }) => AstNode {
                node_type: AstNodeType::ScopeDeclaration(AstScopeDef {
                    body: body
                        .into_iter()
                        .map(|x| match x.node_type {
                            AstNodeType::Emit(AstEmit::Scope { value, label: None }) => value.ret(),
                            _ => x,
                        })
                        .collect(),

                    create_new_scope,
                    is_temp,
                    named,
                    define,
                    is_function_body,
                }),
                span: self.span,
            },
            AstNodeType::Emit(AstEmit::Scope { value, label: None }) => value.ret(),
            _ => self,
        }
    }
}

impl Substitutable for AstNode {
    fn substitute(self, subst: &FxHashMap<String, ParserDataType>) -> Self {
        Self {
            node_type: self.node_type.substitute(subst),
            span: self.span,
        }
    }
}

impl IdentifiersUsed for AstNode {
    fn identifiers_used(&self) -> Vec<&String> {
        let mut names = Vec::new();
        match &self.node_type {
            AstNodeType::Identifier(AstIdentifier { value }) => {
                names.push(value.get_ident().text());
            }
            AstNodeType::FieldAccess(AstField { base, .. }) => {
                names.extend(base.identifiers_used());
            }
            AstNodeType::ScopeAccess(AstScope { base, .. }) => {
                names.extend(base.identifiers_used());
            }
            AstNodeType::IndexAccess(AstIndex { base, index, .. }) => {
                names.extend(base.identifiers_used());
                names.extend(index.identifiers_used());
            }
            AstNodeType::CallExpression(AstCall { args, .. }) => {
                for arg in args {
                    match arg {
                        CallArg::Value(node) => {
                            names.extend(node.identifiers_used());
                        }
                        CallArg::Named(_, node) => {
                            names.extend(node.identifiers_used());
                        }
                    }
                }
            }
            AstNodeType::ScopeDeclaration(AstScopeDef { body, .. }) => {
                for stmt in body {
                    names.extend(stmt.identifiers_used());
                }
            }
            _ => {}
        }
        names
    }
}

// Flow

#[repr(u8)]
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum AstNodeType {
    EmptyLine,
    Null,

    // Flow
    Emit(AstEmit),
    Break(AstBreak),
    Continue(AstContinue),
    Try(AstTry),
    Return(AstReturn),
    Defer(AstDefer),
    PipeExpression(AstPipe),

    // Literals
    StructLiteral(AstStruct),
    EnumExpression(AstEnum),
    TupleLiteral(AstTuple),
    RangeDeclaration(AstRange),
    StringLiteral(AstString),
    CharLiteral(AstChar),
    FloatLiteral(AstFloat),
    IntLiteral(AstInt),
    BigLiteral(AstBig),
    DataType(AstDataType),

    // Lists
    ListLiteral(AstList),

    // Conditionals
    IfStatement(AstIf),
    Ternary(AstTernary),
    LetExpression(AstLet),

    // Functions
    FunctionDeclaration(AstFunction),
    ExternFunctionDeclaration(AstExtern),
    CallExpression(AstCall),
    CurryExpression(AstCurry),

    // Matching
    FnMatchDeclaration(AstFnMatch),
    MatchStatement(AstMatch),

    // Unary
    NotExpression(AstNot),
    NegExpression(AstNeg),

    // Binary
    BinaryExpression(AstBinary),
    ComparisonExpression(AstComparison),
    BooleanExpression(AstBoolean),
    AsExpression(AstAs),
    IsExpression(AstIs),
    InDeclaration(AstIn),

    // Memory
    Mut(AstMut),
    Drop(AstDrop),
    MoveExpression(AstMove),
    CloneExpression(AstClone),

    // Access
    Identifier(AstIdentifier),
    FieldAccess(AstField),
    ScopeAccess(AstScope),
    IndexAccess(AstIndex),

    // Spawn
    Spawn(AstSpawn),
    SelectStatement(AstSelect),

    // Declaration
    VariableDeclaration(AstDeclaration),
    DestructureDeclaration(AstDeclareDestructure),

    // Assignment
    AssignmentExpression(AstAssignment),
    DestructureAssignment(AstAssignDestructure),

    // Types
    ImplDeclaration(AstImpl),
    TypeDeclaration(AstType),

    // Loops
    LoopDeclaration(AstLoop),
    IterExpression(AstIter),

    // Scopes
    ScopeDeclaration(AstScopeDef),

    // Generator
    InlineGenerator(AstGenerator),

    // Misc
    ParenExpression(AstParen),
    TestDeclaration(AstTest),
    ImportStatement(AstImport),
    Tag(AstTag),
}

impl AstNodeType {
    pub fn unwrap(self) -> AstNodeType {
        self
    }

    pub fn is_call(&self) -> bool {
        match self {
            Self::CallExpression { .. } => true,
            Self::Mut(AstMut { value, .. }) => value.node_type.is_call(),
            _ => false,
        }
    }
}

impl Substitutable for AstNodeType {
    fn substitute(self, subst: &FxHashMap<String, ParserDataType>) -> Self {
        // TODO
        match self {
            Self::AsExpression(AstAs {
                value,
                data_type,
                failure_mode,
            }) => Self::AsExpression(AstAs {
                value: Box::new(value.substitute(subst)),
                data_type: data_type.substitute(subst),
                failure_mode,
            }),
            Self::AssignmentExpression(AstAssignment { identifier, value }) => {
                Self::AssignmentExpression(AstAssignment {
                    identifier: Box::new(identifier.substitute(subst)),
                    value: Box::new(value.substitute(subst)),
                })
            }
            Self::BinaryExpression(AstBinary {
                left,
                right,
                operator,
            }) => Self::BinaryExpression(AstBinary {
                left: Box::new(left.substitute(subst)),
                right: Box::new(right.substitute(subst)),
                operator,
            }),
            Self::BooleanExpression(AstBoolean {
                left,
                right,
                operator,
            }) => Self::BooleanExpression(AstBoolean {
                left: Box::new(left.substitute(subst)),
                right: Box::new(right.substitute(subst)),
                operator,
            }),
            Self::ComparisonExpression(AstComparison {
                left,
                right,
                operator,
            }) => Self::ComparisonExpression(AstComparison {
                left: Box::new(left.substitute(subst)),
                right: Box::new(right.substitute(subst)),
                operator,
            }),
            Self::Break(AstBreak {
                label,
                value: Some(value),
            }) => Self::Break(AstBreak {
                label,
                value: Some(Box::new(value.substitute(subst))),
            }),
            Self::CallExpression(AstCall {
                string_fn,
                caller,
                generic_types,
                args,
                reverse_args,
            }) => Self::CallExpression(AstCall {
                string_fn,
                caller: Box::new(caller.substitute(subst)),
                generic_types: generic_types
                    .into_iter()
                    .map(|x| x.substitute(subst))
                    .collect(),
                args: args.into_iter().map(|x| x.substitute(subst)).collect(),
                reverse_args: reverse_args
                    .into_iter()
                    .map(|x| x.substitute(subst))
                    .collect(),
            }),
            Self::DataType(AstDataType { data_type }) => Self::DataType(AstDataType {
                data_type: data_type.substitute(subst),
            }),
            Self::CurryExpression(AstCurry { value }) => Self::CurryExpression(AstCurry {
                value: Box::new(value.substitute(subst)),
            }),
            Self::Defer(AstDefer { value, function }) => Self::Defer(AstDefer {
                value: Box::new(value.substitute(subst)),
                function,
            }),
            Self::DestructureAssignment(AstAssignDestructure { pattern, value }) => {
                Self::DestructureAssignment(AstAssignDestructure {
                    pattern,
                    value: Box::new(value.substitute(subst)),
                })
            }
            Self::DestructureDeclaration(AstDeclareDestructure { pattern, value }) => {
                Self::DestructureDeclaration(AstDeclareDestructure {
                    pattern,
                    value: Box::new(value.substitute(subst)),
                })
            }
            Self::Emit(AstEmit::Channel {
                left,
                right,
                left_channel,
            }) => Self::Emit(AstEmit::Channel {
                left: Box::new(left.substitute(subst)),
                right: Box::new(right.substitute(subst)),
                left_channel,
            }),
            Self::Emit(AstEmit::Scope { value, label }) => Self::Emit(AstEmit::Scope {
                label,
                value: Box::new(value.substitute(subst)),
            }),
            Self::EnumExpression(AstEnum {
                identifier,
                value,
                data,
            }) => Self::EnumExpression(AstEnum {
                identifier: identifier.map(|x| x.substitute(subst)),
                value,
                data: data.map(|x| Box::new(x.substitute(subst))),
            }),
            Self::ExternFunctionDeclaration(AstExtern {
                abi,
                identifier,
                parameters,
                return_type,
                library,
                symbol,
                declared,
            }) => Self::ExternFunctionDeclaration(AstExtern {
                abi,
                identifier,
                parameters: parameters
                    .into_iter()
                    .map(|x| x.substitute(subst))
                    .collect(),
                return_type: return_type.substitute(subst),
                library,
                symbol,
                declared,
            }),
            Self::FnMatchDeclaration(AstFnMatch { header, body }) => {
                Self::FnMatchDeclaration(AstFnMatch {
                    header: header.substitute(subst),
                    body: body.substitute(subst),
                })
            }
            Self::FunctionDeclaration(AstFunction { header, body }) => {
                Self::FunctionDeclaration(AstFunction {
                    header: header.substitute(subst),
                    body: Box::new(body.substitute(subst)),
                })
            }
            Self::IfStatement(AstIf {
                comparison,
                then,
                otherwise,
            }) => Self::IfStatement(AstIf {
                comparison: Box::new(comparison.substitute(subst)),
                then: Box::new(then.substitute(subst)),
                otherwise: otherwise.map(|x| Box::new(x.substitute(subst))),
            }),
            Self::ImplDeclaration(AstImpl {
                generics,
                target,
                variables,
            }) => Self::ImplDeclaration(AstImpl {
                generics: generics.substitute(subst),
                target: target.substitute(subst),
                variables: variables.into_iter().map(|x| x.substitute(subst)).collect(),
            }),
            Self::InDeclaration(AstIn { identifier, value }) => Self::InDeclaration(AstIn {
                identifier: Box::new(identifier.substitute(subst)),
                value: Box::new(value.substitute(subst)),
            }),
            Self::IndexAccess(AstIndex { base, index, panic }) => Self::IndexAccess(AstIndex {
                base: Box::new(base.substitute(subst)),
                index: Box::new(index.substitute(subst)),
                panic,
            }),
            Self::InlineGenerator(AstGenerator {
                map,
                data_type,
                loop_type,
                conditionals,
                until,
            }) => Self::InlineGenerator(AstGenerator {
                map: Box::new(map.substitute(subst)),
                data_type: data_type.map(|x| x.substitute(subst)),
                loop_type: Box::new(loop_type.substitute(subst)),
                conditionals: conditionals
                    .into_iter()
                    .map(|x| x.substitute(subst))
                    .collect(),
                until: until.map(|x| Box::new(x.substitute(subst))),
            }),
            Self::IsExpression(AstIs {
                value,
                right: data_type,
            }) => Self::IsExpression(AstIs {
                value: Box::new(value.substitute(subst)),
                right: data_type.substitute(subst),
            }),
            Self::IterExpression(AstIter {
                data_type,
                map,
                spawned,
                auto_wait,
                loop_type,
                conditionals,
                until,
            }) => Self::IterExpression(AstIter {
                data_type: data_type.substitute(subst),
                map: Box::new(map.substitute(subst)),
                spawned,
                auto_wait,
                loop_type: Box::new(loop_type.substitute(subst)),
                conditionals: conditionals
                    .into_iter()
                    .map(|x| x.substitute(subst))
                    .collect(),
                until: until.map(|x| Box::new(x.substitute(subst))),
            }),
            Self::ListLiteral(AstList { data_type, values }) => Self::ListLiteral(AstList {
                data_type: data_type.substitute(subst),
                values: values.into_iter().map(|x| x.substitute(subst)).collect(),
            }),
            Self::LoopDeclaration(AstLoop {
                loop_type,
                body,
                until,
                label,
                else_body,
            }) => Self::LoopDeclaration(AstLoop {
                loop_type: Box::new(loop_type.substitute(subst)),
                body: Box::new(body.substitute(subst)),
                until: until.map(|x| Box::new(x.substitute(subst))),
                label,
                else_body: else_body.map(|x| Box::new(x.substitute(subst))),
            }),
            Self::MatchStatement(AstMatch { value, body }) => Self::MatchStatement(AstMatch {
                value: value.map(|x| Box::new(x.substitute(subst))),
                body: body.substitute(subst),
            }),
            Self::NegExpression(AstNeg { value }) => Self::NegExpression(AstNeg {
                value: Box::new(value.substitute(subst)),
            }),
            Self::NotExpression(AstNot { value }) => Self::NotExpression(AstNot {
                value: Box::new(value.substitute(subst)),
            }),
            Self::ParenExpression(AstParen { value }) => Self::ParenExpression(AstParen {
                value: Box::new(value.substitute(subst)),
            }),
            Self::PipeExpression(AstPipe { values }) => Self::PipeExpression(AstPipe {
                values: values.into_iter().map(|x| x.substitute(subst)).collect(),
            }),
            Self::RangeDeclaration(AstRange {
                from,
                to,
                inclusive,
            }) => Self::RangeDeclaration(AstRange {
                from: from.map(|x| Box::new(x.substitute(subst))),
                to: to.map(|x| Box::new(x.substitute(subst))),
                inclusive,
            }),
            Self::Mut(AstMut { value }) => Self::Mut(AstMut {
                value: Box::new(value.substitute(subst)),
            }),
            Self::Return(AstReturn { value }) => Self::Return(AstReturn {
                value: value.map(|x| Box::new(x.substitute(subst))),
            }),
            Self::ScopeAccess(AstScope { base, field }) => Self::ScopeAccess(AstScope {
                base: Box::new(base.substitute(subst)),
                field,
            }),
            Self::ScopeDeclaration(AstScopeDef {
                body,
                named,
                is_temp,
                create_new_scope,
                define,
                is_function_body,
            }) => Self::ScopeDeclaration(AstScopeDef {
                body: body.into_iter().map(|x| x.substitute(subst)).collect(),
                named: named.map(|x| x.substitute(subst)),
                is_temp,
                create_new_scope,
                define,
                is_function_body,
            }),
            Self::SelectStatement(AstSelect { arms }) => Self::SelectStatement(AstSelect {
                arms: arms.into_iter().map(|x| x.substitute(subst)).collect(),
            }),
            Self::Spawn(AstSpawn { items, auto_wait }) => Self::Spawn(AstSpawn {
                items: items.into_iter().map(|x| x.substitute(subst)).collect(),
                auto_wait,
            }),
            Self::StructLiteral(AstStruct {
                identifier,
                value,
                update,
            }) => Self::StructLiteral(AstStruct {
                identifier: identifier.map(|x| x.substitute(subst)),
                value: value.substitute(subst),
                update: update.map(|x| Box::new(x.substitute(subst))),
            }),
            Self::Tag(AstTag {
                nodes,
                tag,
                arguments,
            }) => Self::Tag(AstTag {
                nodes: nodes.into_iter().map(|x| x.substitute(subst)).collect(),
                tag,
                arguments: arguments.into_iter().map(|x| x.substitute(subst)).collect(),
            }),
            Self::LetExpression(AstLet { value, pattern }) => Self::LetExpression(AstLet {
                value: Box::new(value.substitute(subst)),
                pattern: (
                    pattern.0.into_iter().map(|x| x.substitute(subst)).collect(),
                    pattern.1.into_iter().map(|x| x.substitute(subst)).collect(),
                ),
            }),
            Self::Ternary(AstTernary {
                comparison,
                then,
                otherwise,
                ternary_type,
            }) => Self::Ternary(AstTernary {
                comparison: Box::new(comparison.substitute(subst)),
                then: Box::new(then.substitute(subst)),
                otherwise: otherwise.map(|x| Box::new(x.substitute(subst))),
                ternary_type,
            }),
            Self::TestDeclaration(AstTest { identifier, body }) => Self::TestDeclaration(AstTest {
                identifier,
                body: Box::new(body.substitute(subst)),
            }),
            Self::Try(AstTry {
                value,
                catch,
                try_type,
            }) => Self::Try(AstTry {
                value: Box::new(value.substitute(subst)),
                catch: catch.map(|x| x.substitute(subst)),
                try_type,
            }),
            Self::TupleLiteral(AstTuple { values }) => Self::TupleLiteral(AstTuple {
                values: values.into_iter().map(|x| x.substitute(subst)).collect(),
            }),
            Self::TypeDeclaration(AstType { identifier, object }) => {
                Self::TypeDeclaration(AstType {
                    identifier,
                    object: object.substitute(subst),
                })
            }
            Self::VariableDeclaration(AstDeclaration {
                var_type,
                identifier,
                value,
                data_type,
                declared,
            }) => Self::VariableDeclaration(AstDeclaration {
                var_type,
                identifier,
                value: Box::new(value.substitute(subst)),
                data_type: data_type.substitute(subst),
                declared,
            }),

            x => x,
        }
    }
}

impl Display for AstNodeType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut formatter = Formatter::default();

        let fake_node = AstNode {
            node_type: self.clone(),
            span: Span::default(),
        };

        write!(f, "{}", fake_node.format(&mut formatter))
    }
}

impl Display for AstNode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut formatter = Formatter::default();
        write!(f, "{}", self.format(&mut formatter))
    }
}

impl Display for LoopType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut formatter = Formatter::default();
        write!(f, "{}", self.format(&mut formatter))
    }
}
