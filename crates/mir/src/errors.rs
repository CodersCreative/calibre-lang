use calibre_parser::{
    ParserError, Span,
    ast::{
        binary::BinaryOperator,
        comparison::{BooleanOperator, ComparisonOperator},
        nodes::AstNodeType,
        types::ParserDataType,
    },
};
use std::path::PathBuf;
use thiserror::Error;

use crate::ast::types::MirDataType;

#[derive(Error, Debug, Clone, PartialEq)]
pub enum MiddleErr {
    #[error("{1}")]
    At(Span, Box<MiddleErr>),
    #[error("Expected {0} operation.")]
    ExpectedOperation(String),
    #[error("Invalid tag : {0}.")]
    InvalidTag(String),
    #[error("@task_local only accepts variable declarations")]
    InvalidTaskLocal,
    #[error("Expected only functions.")]
    ExpectedFunctions,
    #[error("Index out of bounds for list, {0}.")]
    InvalidIndex(i64),
    #[error("Invalid Member.")]
    InvalidMember,
    #[error("Default value name not identifier.")]
    InvalidDefaultFuncArg,
    #[error("No associated enum item : {1:?} in enum {0:?}")]
    UnexpectedEnumItem(String, String),
    #[error("Setters can only have one argument, {0:?}")]
    SetterArgs(Vec<(AstNodeType, Option<AstNodeType>)>),
    #[error("Property not found, {0:?}")]
    PropertyNotFound(String),
    #[error("Unable to import {0:?}")]
    CantImport(String),
    #[error("Unable to find scope : {0:?}")]
    Scope(String),
    #[error("Scope {0:?} has not been imported")]
    ScopeNotImported(String),
    #[error("Unable to find variable : {0:?}")]
    Variable(String),
    #[error("Variable has been moved or dropped : {0:?}")]
    VariableMoved(String),
    #[error("Unable to resolve field : {0}.{1}")]
    FieldAccess(String, String),
    #[error("Invalid Mutation : {0}")]
    InvalidMutation(String),
    #[error("Variable shadowing is not allowed at global scope: {0}")]
    VariableShadowing(String),
    #[error("Unable to find macro arg : ${0}")]
    MacroArg(String),
    #[error("Unexpected macro arg type from : ${0}")]
    UnexpectedMacroArgType(String),
    #[error("Function marked as @pure but has no return type.")]
    PureFunctionNoReturnType,
    #[error("Cannot spawn : {0:?}")]
    InvalidSpawn(String),
    #[error("Overload Invalid : {0:?}")]
    Overload(String),
    #[error("Unable to find object : {0:?}")]
    Object(String),
    #[error("Enum Variant does not exist : {0:?}")]
    EnumVariant(String),
    #[error("`return` attempted out of a function scope")]
    ReturnOutOfFunction,
    #[error("Attempted to use a value of type : {found}. Expected : {expected}")]
    InvalidType {
        expected: Box<MirDataType>,
        found: Box<MirDataType>,
    },
    #[error("Array index {index} is out of bounds for dimension of size {len}")]
    ArrayIndexOutOfBounds { index: usize, len: usize },
    #[error("Array literal has {found} elements but {expected} were expected")]
    InvalidArrayLength { expected: usize, found: usize },
    #[error("Attempted to define struct field : {0:?} multiple times")]
    StructFieldMultiple(String),
    #[error("Struct field : {field:?} doesnt exist in type : {data_type:?}")]
    InvalidStructField {
        field: String,
        available: Vec<String>,
        data_type: String,
    },
    #[error("Missing struct field : {0:?}")]
    MissingStructField(String),
    #[error(
        "Attempted to return a value of type : {found} from a function with return type : {expected}"
    )]
    InvalidReturnType {
        expected: Box<MirDataType>,
        found: Box<MirDataType>,
    },
    #[error("Invalid binary operation: {operator} between types : {left} and {right}")]
    InvalidBinaryOperation {
        operator: BinaryOperator,
        left: Box<MirDataType>,
        right: Box<MirDataType>,
    },
    #[error("Invalid boolean operation: {operator} between types : {left} and {right}")]
    InvalidBooleanOperation {
        operator: BooleanOperator,
        left: Box<MirDataType>,
        right: Box<MirDataType>,
    },
    #[error("Invalid comparison operation: {operator} between types : {left} and {right}")]
    InvalidComparisonOperation {
        operator: ComparisonOperator,
        left: Box<MirDataType>,
        right: Box<MirDataType>,
    },
    #[error("Cannot perform enum style pattern matching on type : {0}")]
    CantMatch(Box<ParserDataType>),
    #[error("Parser error in {path:?}")]
    ParserErrors {
        path: PathBuf,
        contents: String,
        errors: Vec<ParserError>,
    },
    #[error("Error in {path:?}")]
    InFile {
        path: PathBuf,
        contents: String,
        error: Box<MiddleErr>,
    },
    #[error("Error at")]
    AtWithFile {
        path: PathBuf,
        contents: String,
        span: Span,
        error: Box<MiddleErr>,
    },
    #[error("Multiple middle errors")]
    Multiple(Vec<MiddleErr>),
    // Type inference failures (codes 210-229)
    #[error("Cannot infer variable type: {0}")]
    CannotInferVariableType(String),
    #[error("Cannot infer return type for function: {0}")]
    CannotInferReturnType(String),
    #[error("Cannot infer parameter type for {0} in function: {1}")]
    CannotInferParameterType(String, String),
    #[error("Cannot infer struct field type: {0} in struct: {1}")]
    CannotInferStructFieldType(String, String),
    #[error("Cannot infer enum variant type: {0} in enum: {1}")]
    CannotInferEnumVariantType(String, String),
    #[error("Cannot infer generic type: {0}")]
    CannotInferGenericType(String),
    #[error("Cannot infer type from expression: {0}")]
    CannotInferFromExpression(String),
    #[error("Cannot infer loop iterator type")]
    CannotInferLoopIteratorType,
    #[error("`let` expressions are only allowed in `if` and `for` conditions")]
    LetExpressionOutsideCondition,
    #[error("Cannot infer closure capture type: {0}")]
    CannotInferClosureCaptureType(String),
    #[error("Cannot infer curry target type")]
    CannotInferCurryTargetType,
    #[error("Cannot infer default parameter type: {0}")]
    CannotInferDefaultParameterType(String),
    #[error("Cannot infer impl method type: {1} in impl: {0}")]
    CannotInferImplMethodType(String, String),
    #[error("Cannot infer trait method type: {1} in trait: {0}")]
    CannotInferTraitMethodType(String, String),
    #[error("Cannot infer match arm type: {0}")]
    CannotInferMatchArmType(String),
    #[error("Cannot infer binary operation result type: {0}")]
    CannotInferBinaryOpResultType(String),
    #[error("Cannot infer unary operation result type: {0}")]
    CannotInferUnaryOpResultType(String),
    #[error("Cannot infer index access type")]
    CannotInferIndexAccessType,
    #[error("Cannot infer member access type: {0}")]
    CannotInferMemberAccessType(String),
    #[error("Cannot infer call return type: {0}")]
    CannotInferCallReturnType(String),
    #[error("Cannot infer generic type parameter: {0}")]
    CannotInferGenericTypeParameter(String),
    #[error("Non-exhaustive patterns: missing patterns {missing_patterns:?}")]
    NonExhaustiveMatch { missing_patterns: Vec<String> },
    #[error("Unreachable match arm at index {arm_index}")]
    UnreachableMatchArm { arm_index: usize },
    #[error("Invalid @init or @fin signature: {0}")]
    InitFinInvalidSignature(String),
    #[error("Native function `{name}` expects {expected} type arguments, found {found}")]
    NativeGenericSignature {
        name: String,
        expected: usize,
        found: usize,
    },
    #[error("Cannot implement methods on type alias `{0}` - impl the underlying type instead")]
    ImplOnTypeAlias(String),
    #[error(
        "empty `{kind}` type definition - declare types with no members as `struct` without braces"
    )]
    EmptyTypeDef { kind: &'static str },
    // Internal errors (codes 230-259)
    #[error("Internal error: missing function {0}")]
    InternalMissingFunction(String),
    #[error("Internal error: missing impl {0}")]
    InternalMissingImpl(String),
    #[error("Internal error: missing type {0}")]
    InternalMissingType(String),
    #[error("Internal error: invalid scope hierarchy: parent {0}, child {1}")]
    InternalInvalidScopeHierarchy(String, String),
    #[error("Internal error: invalid variable state: {0} - {1}")]
    InternalInvalidVariableState(String, String),
    #[error("Internal error: invalid function state: {0} - {1}")]
    InternalInvalidFunctionState(String, String),
    #[error("Internal error: invalid type state: {0} - {1}")]
    InternalInvalidTypeState(String, String),
    #[error("Internal error: loop result missing")]
    InternalLoopResultMissing,
    #[error("Internal error: loop broke missing")]
    InternalLoopBrokeMissing,
    #[error("Internal error: invalid default variant index")]
    InternalInvalidDefaultVariantIndex,
    #[error("Internal error: missing default variant")]
    InternalMissingDefaultVariant,
    #[error("invalid integer literal {0}")]
    InvalidIntegerLiteral(String),
    #[error("invalid list repeat count")]
    InvalidListRepeatCount,
    #[error("Internal error: expected variable declaration in impl")]
    InternalExpectedVariableInImpl,
    #[error("Internal error: impl body did not lower to variable declaration, instead found {0}")]
    InternalImplBodyNotVariableDeclaration(Box<AstNodeType>),
    #[error("Internal error: no dollar resolution allowed but dollar ident provided")]
    InternalNoDollarResolutionAllowed,
    #[error("Internal error: @builder can only be used on structs")]
    InternalBuilderOnlyForStructs,
    #[error("Internal error: cannot generate Default impl for this type")]
    InternalCannotGenerateDefaultImpl,
    #[error("failed to read {path:?}: {error}")]
    FileReadFailed { path: PathBuf, error: String },
    #[error("Internal error: missing parent filename for scope {0}")]
    InternalInvalidParentFilename(String),
    #[error("Internal error: missing parent directory for scope {0}")]
    InternalInvalidParentDirectory(String),
    #[error("Internal error: unexpected state in {context}: {state}")]
    InternalUnexpectedState { context: String, state: String },
    #[error("Invalid @embed usage: {0}")]
    InvalidEmbed(String),
    // Fallbacks for truly unexpected cases
    #[error("Unable to infer type.")]
    InferImpossible,
    #[error("Internal error: {0}")]
    Internal(String),
}

impl calibre_parser::CalibreError for MiddleErr {
    fn code(&self) -> &'static str {
        match self {
            Self::At(_, inner) => inner.code(),
            Self::AtWithFile { error, .. } => error.code(),
            Self::ExpectedOperation(_) => "M001",
            Self::InvalidTag(_) => "M002",
            Self::ExpectedFunctions => "M003",
            Self::InvalidIndex(_) => "M004",
            Self::InvalidDefaultFuncArg => "M005",
            Self::UnexpectedEnumItem(_, _) => "M006",
            Self::SetterArgs(_) => "M007",
            Self::PropertyNotFound(_) => "M008",
            Self::CantImport(_) => "M009",
            Self::Scope(_) => "M010",
            Self::ScopeNotImported(_) => "M074",
            Self::Variable(_) => "M011",
            Self::Overload(_) => "M012",
            Self::Object(_) => "M013",
            Self::EnumVariant(_) => "M014",
            Self::ReturnOutOfFunction => "M015",
            Self::InvalidType { .. } => "M016",
            Self::InvalidReturnType { .. } => "M017",
            Self::InvalidBinaryOperation { .. } => "M018",
            Self::InvalidBooleanOperation { .. } => "M019",
            Self::InvalidComparisonOperation { .. } => "M020",
            Self::CantMatch(_) => "M021",
            Self::ParserErrors { .. } => "M022",
            Self::InFile { .. } => "M023",
            Self::Multiple(_) => "M024",
            Self::MacroArg(_) => "M025",
            Self::InvalidMember => "M026",
            Self::UnexpectedMacroArgType(_) => "M027",
            Self::PureFunctionNoReturnType => "M028",
            Self::VariableShadowing(_) => "M029",
            Self::FieldAccess(_, _) => "M030",
            Self::StructFieldMultiple { .. } => "M031",
            Self::InvalidStructField { .. } => "M032",
            Self::MissingStructField { .. } => "M033",
            Self::InvalidMutation { .. } => "M034",
            Self::VariableMoved { .. } => "M035",
            Self::InvalidSpawn(_) => "M036",
            // Type inference failures (codes M050-M099)
            Self::CannotInferVariableType(_) => "M050",
            Self::CannotInferReturnType(_) => "M051",
            Self::CannotInferParameterType(_, _) => "M052",
            Self::CannotInferStructFieldType(_, _) => "M053",
            Self::CannotInferEnumVariantType(_, _) => "M054",
            Self::CannotInferGenericType(_) => "M055",
            Self::CannotInferFromExpression(_) => "M056",
            Self::CannotInferLoopIteratorType => "M057",
            Self::LetExpressionOutsideCondition => "M077",
            Self::CannotInferClosureCaptureType(_) => "M058",
            Self::CannotInferCurryTargetType => "M059",
            Self::CannotInferDefaultParameterType(_) => "M060",
            Self::CannotInferImplMethodType(_, _) => "M061",
            Self::CannotInferTraitMethodType(_, _) => "M062",
            Self::CannotInferMatchArmType(_) => "M063",
            Self::CannotInferBinaryOpResultType(_) => "M064",
            Self::CannotInferUnaryOpResultType(_) => "M065",
            Self::CannotInferIndexAccessType => "M066",
            Self::CannotInferMemberAccessType(_) => "M067",
            Self::CannotInferCallReturnType(_) => "M068",
            Self::CannotInferGenericTypeParameter(_) => "M069",
            Self::NonExhaustiveMatch { .. } => "M070",
            Self::UnreachableMatchArm { .. } => "M071",
            Self::InitFinInvalidSignature(_) => "M072",
            Self::NativeGenericSignature { .. } => "M073",
            Self::ImplOnTypeAlias(_) => "M075",
            Self::EmptyTypeDef { .. } => "M076",
            // Internal errors (codes M0100-M149)
            Self::InternalMissingFunction(_) => "M100",
            Self::InternalMissingImpl(_) => "M101",
            Self::InternalMissingType(_) => "M102",
            Self::InternalInvalidScopeHierarchy(_, _) => "M103",
            Self::InternalInvalidVariableState(_, _) => "M104",
            Self::InternalInvalidFunctionState(_, _) => "M105",
            Self::InternalInvalidTypeState(_, _) => "M106",
            Self::InternalLoopResultMissing => "M107",
            Self::InternalLoopBrokeMissing => "M108",
            Self::InternalInvalidDefaultVariantIndex => "M109",
            Self::InternalMissingDefaultVariant => "M110",
            Self::InvalidIntegerLiteral(_) => "M112",
            Self::InvalidListRepeatCount => "M113",
            Self::InternalExpectedVariableInImpl => "M114",
            Self::InternalImplBodyNotVariableDeclaration(_) => "M115",
            Self::InternalNoDollarResolutionAllowed => "M116",
            Self::InternalBuilderOnlyForStructs => "M117",
            Self::InternalCannotGenerateDefaultImpl => "M118",
            Self::FileReadFailed { .. } => "M119",
            Self::InternalInvalidParentFilename(_) => "M120",
            Self::InternalInvalidParentDirectory(_) => "M121",
            Self::InternalUnexpectedState { .. } => "M122",
            // Fallbacks
            Self::InferImpossible => "M150",
            Self::Internal(_) => "M151",
            Self::ArrayIndexOutOfBounds { .. } => "M152",
            Self::InvalidArrayLength { .. } => "M153",
            Self::InvalidEmbed(_) => "M154",
            Self::InvalidTaskLocal => "M155",
        }
    }

    fn hint(&self) -> Option<String> {
        match self {
            Self::At(_, inner) => inner.hint(),
            Self::AtWithFile { error, .. } => error.hint(),
            Self::InvalidDefaultFuncArg => {
                Some("default value name must be an identifier".to_string())
            }
            Self::ExpectedOperation(op) => Some(format!(
                "ensure the operation `{op}` is valid in this context"
            )),
            Self::InvalidTag(tag) => Some(format!("use a valid tag instead of `{tag}`")),
            Self::InvalidTaskLocal => {
                Some("@task_local only accepts variable declarations".to_string())
            }
            Self::ExpectedFunctions => {
                Some("only function declarations are valid in this section".to_string())
            }
            Self::StructFieldMultiple(field) => Some(format!(
                "field `{field}` defined multiple times - check spelling or scope"
            )),
            Self::MissingStructField(field) => {
                Some(format!("add `{field} : <value>` to your struct literal"))
            }
            Self::InvalidStructField {
                field, available, ..
            } => Some(format!(
                "field `{field}` not found - available fields are : {}",
                available.join(", ")
            )),
            Self::InvalidIndex(idx) => {
                Some(format!("index {idx} is out of bounds - check list length"))
            }
            Self::UnexpectedEnumItem(item, enum_name) => Some(format!(
                "`{item}` is not a valid variant of enum `{enum_name}`"
            )),
            Self::SetterArgs(args) => Some(format!(
                "setters must have exactly one argument, found {}",
                args.len()
            )),
            Self::PropertyNotFound(prop) => {
                Some(format!("property `{prop}` does not exist on this type"))
            }
            Self::CantImport(path) => Some(format!("cannot import from `{path}` - check the path")),
            Self::Scope(scope) => Some(format!("scope `{scope}` not found - check module path")),
            Self::ScopeNotImported(scope) => Some(format!(
                "scope `{scope}` has not been imported - add `import {scope};` first"
            )),
            Self::ImplOnTypeAlias(alias) => Some(format!(
                "`{alias}` is a type alias - impl on the underlying type instead"
            )),
            Self::EmptyTypeDef { .. } => Some(String::from(
                "remove the braces or parentheses so the declaration reads `type X := struct;`",
            )),
            Self::Variable(var) => Some(format!(
                "variable `{var}` not found - check spelling or scope"
            )),
            Self::VariableMoved(var) => Some(format!(
                "variable `{var}` has been moved or dropped - remove the `move` keyword to clone instead or remove the `drop`"
            )),
            Self::FieldAccess(var, _) => Some(format!(
                "unable to resolve `{var}` to a variable or object - check spelling or scope"
            )),
            Self::InvalidMutation(var) => Some(format!(
                "tried to mutate `{var}` but it was last defined as an immutable variable"
            )),
            Self::Overload(msg) => Some(format!("overload error: {msg}")),
            Self::Object(obj) => Some(format!(
                "object `{obj}` not found - check spelling or imports"
            )),
            Self::MacroArg(x) => Some(format!(
                "macro arg `{x}` not found - check spelling or imports"
            )),
            Self::VariableShadowing(_) => Some(String::from(
                "variables outside of a block must be unique in a particular module",
            )),
            Self::UnexpectedMacroArgType(x) => {
                Some(format!("macro arg `{x}` needs to be an identifier"))
            }
            Self::PureFunctionNoReturnType => Some(String::from(
                "Add a return type to the function signature or remove @pure because a pure function with no return type would be optimized out at compile time",
            )),
            Self::InitFinInvalidSignature(_) => Some(String::from(
                "@init or @fin functions take no arguments and must return null, never, int, uint, byte, result, or option",
            )),
            Self::NativeGenericSignature { expected, .. } => Some(format!(
                "provide exactly {expected} type arguments, e.g. `name:<T1, T2>(...)`"
            )),
            Self::EnumVariant(variant) => Some(format!("enum variant `{variant}` does not exist")),
            Self::InvalidType { expected, found } => {
                Some(format!("expected type `{expected}` but found `{found}`"))
            }
            Self::ArrayIndexOutOfBounds { index, len } => Some(format!(
                "index `{index}` is out of bounds for array dimension of size `{len}`"
            )),
            Self::InvalidArrayLength { expected, found } => Some(format!(
                "array literal has `{found}` elements but `{expected}` were expected"
            )),
            Self::InvalidEmbed(_) => Some(String::from(
                "use `@embed file(\"path\")` or `@embed dir(\"path\")` with a string literal path",
            )),
            Self::InvalidReturnType { expected, found } => Some(format!(
                "function return type is `{expected}` but found `{found}`"
            )),
            Self::InvalidBinaryOperation {
                operator,
                left,
                right,
            } => Some(format!(
                "binary operation `{operator}` is not valid between types `{left}` and `{right}` - use @ignore_invalid_binary to bypass this check"
            )),
            Self::InvalidBooleanOperation {
                operator,
                left,
                right,
            } => Some(format!(
                "boolean operation `{operator}` is not valid between types `{left}` and `{right}` - use @ignore_invalid_boolean to bypass this check"
            )),
            Self::InvalidComparisonOperation {
                operator,
                left,
                right,
            } => Some(format!(
                "comparison operation `{operator}` is not valid between types `{left}` and `{right}` - use @ignore_invalid_comparison to bypass this check"
            )),
            Self::CantMatch(ty) => Some(format!(
                "cannot perform enum pattern matching on type `{ty}`"
            )),
            Self::NonExhaustiveMatch { missing_patterns } => Some(format!(
                "add {} patterns or add a `_` pattern",
                missing_patterns.join(", ")
            )),
            Self::UnreachableMatchArm { arm_index } => Some(format!(
                "remove the unreachable pattern at index {} or reorder patterns",
                arm_index
            )),
            Self::ParserErrors { .. } => None,
            Self::InFile { .. } => None,
            Self::Multiple(_) => None,
            Self::InvalidMember => Some("member does not exist on this type".to_string()),
            Self::ReturnOutOfFunction => {
                Some("`return` can only be used inside a function body".to_string())
            }
            // Type inference failures
            Self::CannotInferVariableType(name) => Some(format!(
                "add explicit type annotation for variable `{name}`"
            )),
            Self::CannotInferReturnType(name) => Some(format!(
                "add explicit return type annotation for function `{name}`"
            )),
            Self::CannotInferParameterType(param, func) => Some(format!(
                "add explicit type annotation for parameter `{param}` in function `{func}`"
            )),
            Self::CannotInferStructFieldType(field, struct_name) => Some(format!(
                "add explicit type annotation for field `{field}` in struct `{struct_name}`"
            )),
            Self::CannotInferEnumVariantType(variant, enum_name) => Some(format!(
                "add explicit type annotation for variant `{variant}` in enum `{enum_name}`"
            )),
            Self::CannotInferGenericType(name) => Some(format!(
                "add explicit type parameters for generic type `{name}`"
            )),
            Self::CannotInferFromExpression(expr) => Some(format!(
                "add explicit type annotation for expression: {expr}"
            )),
            Self::CannotInferLoopIteratorType => {
                Some("add explicit type annotation for the loop iterator".to_string())
            }
            Self::CannotInferClosureCaptureType(capture) => Some(format!(
                "add explicit type annotation for closure capture `{capture}`"
            )),
            Self::CannotInferCurryTargetType => {
                Some("add explicit type annotation for the curry target".to_string())
            }
            Self::CannotInferDefaultParameterType(param) => Some(format!(
                "add explicit type annotation for default parameter `{param}`"
            )),
            Self::CannotInferImplMethodType(impl_name, method) => Some(format!(
                "add explicit type annotation for method `{method}` in impl `{impl_name}`"
            )),
            Self::CannotInferTraitMethodType(trait_name, method) => Some(format!(
                "add explicit type annotation for method `{method}` in trait `{trait_name}`"
            )),
            Self::CannotInferMatchArmType(arm) => Some(format!(
                "add explicit type annotation for match arm `{arm}`"
            )),
            Self::CannotInferBinaryOpResultType(op) => Some(format!(
                "add explicit type annotation for the result of binary operation `{op}`"
            )),
            Self::CannotInferUnaryOpResultType(op) => Some(format!(
                "add explicit type annotation for the result of unary operation `{op}`"
            )),
            Self::CannotInferIndexAccessType => {
                Some("add explicit type annotation for the index access result".to_string())
            }
            Self::CannotInferMemberAccessType(member) => Some(format!(
                "add explicit type annotation for member access `{member}`"
            )),
            Self::CannotInferCallReturnType(callee) => Some(format!(
                "add explicit type annotation for the return type of call to `{callee}`"
            )),
            Self::CannotInferGenericTypeParameter(param) => Some(format!(
                "add explicit type annotation for generic parameter `{param}`"
            )),
            // Fallbacks
            Self::InferImpossible => {
                Some("add explicit type annotations to help type inference".to_string())
            }
            Self::Internal(msg) => Some(format!("internal error: {msg} - please report this bug")),
            // Internal errors
            x => Some(format!(
                "'{}' - this is a compiler bug - please report it",
                x
            )),
        }
    }

    fn step(&self) -> &'static str {
        "MIR"
    }

    fn span(&self) -> Span {
        match self {
            Self::At(span, _) => *span,
            _ => Span::default(),
        }
    }
}

impl MiddleErr {
    pub fn unwrap(self) -> (Span, MiddleErr) {
        match self {
            Self::At(span, inner) => (span, *inner),
            Self::AtWithFile { span, error, .. } => (span, *error),
            other => (Span::default(), other),
        }
    }
}
