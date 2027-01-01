use crate::{
    ast::{
        MiddleNode, MiddleNodeType, MirAs, MirBinary, MirBoolean, MirComparison, MirIs,
        types::{MirDataType, TemplateType},
        typing::MirTypable,
    },
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::resolve::{Key, ResolutionOptions},
    tags::TagInfo,
    translate::MirLowering,
    typing::MiddleTypeDefType,
};
use calibre_parser::{
    Span,
    ast::{
        Operator,
        binary::BinaryOperator,
        comparison::{BooleanOperator, ComparisonOperator},
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType, VarType,
            access::AstIdentifier,
            binary::{
                AsFailureMode, AstAs, AstBinary, AstBoolean, AstComparison, AstIn, AstIs, IsType,
            },
            conditionals::{AstIf, IfComparisonType},
            declaration::AstDeclaration,
            flow::{AstTry, TryType},
            functions::CallArg,
            lists::AstList,
            literals::{AstEnum, AstRange},
        },
        types::{ParserDataType, ParserInnerType},
    },
};
use std::sync::LazyLock;
use tracing::instrument;
use ustr::Ustr;

pub static VALID_BINARY_GENERAL: LazyLock<[(MirDataType, MirDataType); 21]> = LazyLock::new(|| {
    [
        (MirDataType::Int, MirDataType::Int),
        (MirDataType::Int, MirDataType::Float),
        (MirDataType::Int, MirDataType::UInt),
        (MirDataType::Int, MirDataType::Byte),
        (MirDataType::Float, MirDataType::Float),
        (MirDataType::Float, MirDataType::Int),
        (MirDataType::Float, MirDataType::UInt),
        (MirDataType::Float, MirDataType::Byte),
        (MirDataType::UInt, MirDataType::UInt),
        (MirDataType::UInt, MirDataType::Int),
        (MirDataType::UInt, MirDataType::Float),
        (MirDataType::UInt, MirDataType::Byte),
        (MirDataType::Byte, MirDataType::Byte),
        (MirDataType::Byte, MirDataType::Int),
        (MirDataType::Byte, MirDataType::Float),
        (MirDataType::Byte, MirDataType::UInt),
        (MirDataType::Big, MirDataType::Big),
        (MirDataType::Range, MirDataType::Range),
        (MirDataType::Range, MirDataType::Int),
        (MirDataType::Range, MirDataType::UInt),
        (MirDataType::Range, MirDataType::Byte),
    ]
});

pub static VALID_BINARY: LazyLock<[(MirDataType, BinaryOperator, MirDataType); 10]> =
    LazyLock::new(|| {
        [
            (MirDataType::Int, BinaryOperator::Pow, MirDataType::Float),
            (MirDataType::UInt, BinaryOperator::Pow, MirDataType::Float),
            (MirDataType::Byte, BinaryOperator::Pow, MirDataType::Float),
            (MirDataType::Str, BinaryOperator::BitAnd, MirDataType::Str),
            (MirDataType::Char, BinaryOperator::BitAnd, MirDataType::Char),
            (MirDataType::Char, BinaryOperator::BitAnd, MirDataType::Str),
            (MirDataType::Str, BinaryOperator::BitAnd, MirDataType::Char),
            (
                MirDataType::List(Box::new(MirDataType::Dynamic)),
                BinaryOperator::Shl,
                MirDataType::Dynamic,
            ),
            (
                MirDataType::List(Box::new(MirDataType::Dynamic)),
                BinaryOperator::Shr,
                MirDataType::Dynamic,
            ),
            (
                MirDataType::Dynamic,
                BinaryOperator::Shr,
                MirDataType::List(Box::new(MirDataType::Dynamic)),
            ),
        ]
    });

impl MirLowering for AstBinary {
    #[instrument(skip_all)]
    fn lower(
        mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(x) = env.handle_operator_overloads(
            scope,
            span,
            *self.left.clone(),
            *self.right.clone(),
            data_type.as_ref(),
            Operator::Binary(self.operator),
        )? {
            return Ok(x);
        }

        let mut left_type = self
            .left
            .type_of(env, scope, span)
            .or(data_type.clone())
            .unwrap_or(MirDataType::Dynamic);

        let mut right_type = self
            .right
            .type_of(env, scope, span)
            .or(data_type.clone())
            .unwrap_or(MirDataType::Dynamic);

        #[allow(clippy::single_match)]
        match &self.operator {
            BinaryOperator::BitAnd => {
                let is_string_concat = left_type.loose_eq(&MirDataType::Str)
                    || right_type.loose_eq(&MirDataType::Str)
                    || left_type.loose_eq(&MirDataType::Char)
                    || right_type.loose_eq(&MirDataType::Char);

                if is_string_concat && !env.loose_eq(&left_type, &right_type) {
                    left_type = MirDataType::Str;
                    right_type = MirDataType::Str;

                    *self.left = AstNode::new(
                        span,
                        AstNodeType::AsExpression(AstAs {
                            value: self.left.clone(),
                            data_type: ParserDataType::new(span, ParserInnerType::Str),
                            failure_mode: AsFailureMode::Panic,
                        }),
                    );
                    *self.right = AstNode::new(
                        span,
                        AstNodeType::AsExpression(AstAs {
                            value: self.right.clone(),
                            data_type: ParserDataType::new(span, ParserInnerType::Str),
                            failure_mode: AsFailureMode::Panic,
                        }),
                    );
                }
            }
            _ => {}
        }

        if !env.tagging.tag_info.contains(&TagInfo::IgnoreInvalidBinary)
            && !(left_type.contains_generic(&env.scoping)
                || right_type.contains_generic(&env.scoping)
                || VALID_BINARY_GENERAL
                    .iter()
                    .find(|x| {
                        x.0.loose_eq(&left_type) && x.1.loose_eq(&right_type)
                            || x.0.loose_eq(&right_type) && x.1.loose_eq(&left_type)
                    })
                    .is_some()
                || VALID_BINARY
                    .iter()
                    .find(|x| {
                        x.0.loose_eq(&left_type)
                            && x.1 == self.operator
                            && x.2.loose_eq(&right_type)
                    })
                    .is_some())
        {
            return Err(env.context.err_at_span(
                span,
                MiddleErr::InvalidBinaryOperation {
                    operator: self.operator,
                    left: Box::new(left_type),
                    right: Box::new(right_type),
                },
            ));
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::BinaryExpression(MirBinary {
                left: Box::new(self.left.lower_or_empty(env, scope, span, Some(left_type))),
                right: Box::new(
                    self.right
                        .lower_or_empty(env, scope, span, Some(right_type)),
                ),
                operator: self.operator,
            }),
            span,
        })
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        if let Some(x) = env.get_operator_overload(
            scope,
            &self.left,
            &self.right,
            None,
            &Operator::Binary(self.operator),
        ) {
            Some(MirDataType::from(&x.return_type))
        } else {
            let left = self.left.type_of(env, scope, span);
            let right = self.right.type_of(env, scope, span);

            #[allow(clippy::single_match)]
            match &self.operator {
                BinaryOperator::BitAnd
                    if left.as_ref().is_some_and(|x| x.loose_eq(&MirDataType::Str))
                        || right
                            .as_ref()
                            .is_some_and(|x| x.loose_eq(&MirDataType::Str))
                        || left
                            .as_ref()
                            .is_some_and(|x| x.loose_eq(&MirDataType::Char))
                        || right
                            .as_ref()
                            .is_some_and(|x| x.loose_eq(&MirDataType::Char)) =>
                {
                    Some(MirDataType::Str)
                }

                _ => left.or(right),
            }
        }
    }
}

impl MirLowering for AstBoolean {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(x) = env.handle_operator_overloads(
            scope,
            span,
            *self.left.clone(),
            *self.right.clone(),
            data_type.as_ref(),
            Operator::Boolean(self.operator),
        )? {
            return Ok(x);
        }

        if !env
            .tagging
            .tag_info
            .contains(&TagInfo::IgnoreInvalidBoolean)
        {
            let left_type = self.left.type_of(env, scope, span);
            let right_type = self.right.type_of(env, scope, span);

            let data_type = env
                .compare_types(
                    left_type.clone(),
                    right_type.clone(),
                    Some(&TagInfo::IgnoreInvalidBoolean),
                    span,
                )
                .map_err(|_| {
                    env.context.err_at_span(
                        span,
                        MiddleErr::InvalidBooleanOperation {
                            operator: self.operator,
                            left: Box::new(left_type.clone().unwrap_or_default()),
                            right: Box::new(right_type.clone().unwrap_or_default()),
                        },
                    )
                })?;

            if !data_type.loose_eq(&MirDataType::Bool) {
                return Err(env.context.err_at_span(
                    span,
                    MiddleErr::InvalidBooleanOperation {
                        operator: self.operator,
                        left: Box::new(left_type.unwrap_or_default()),
                        right: Box::new(right_type.unwrap_or_default()),
                    },
                ));
            }
        }

        let left = self
            .left
            .lower_or_empty(env, scope, span, Some(MirDataType::Bool));

        let right = self
            .right
            .lower_or_empty(env, scope, span, Some(MirDataType::Bool));

        if let MiddleNodeType::Identifier(x) = &left.node_type
            && x.identifier.name() == "true"
            && self.operator == BooleanOperator::And
        {
            return Ok(right);
        }

        if let MiddleNodeType::Identifier(x) = &right.node_type
            && x.identifier.name() == "true"
            && self.operator == BooleanOperator::And
        {
            return Ok(left);
        }

        if let MiddleNodeType::Identifier(x) = &left.node_type
            && x.identifier.name() == "true"
            && self.operator == BooleanOperator::Or
        {
            return Ok(left);
        }

        if let MiddleNodeType::Identifier(x) = &left.node_type
            && x.identifier.name() == "false"
            && self.operator == BooleanOperator::And
        {
            return Ok(left);
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::BooleanExpression(MirBoolean {
                left: Box::new(left),
                right: Box::new(right),
                operator: self.operator,
            }),
            span,
        })
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        env.resolve_operator_or_bool(
            scope,
            &self.left,
            &self.right,
            None,
            Operator::Boolean(self.operator),
        )
    }
}

fn lower_via_spaceship(
    comparison: AstComparison,
    env: &mut MiddleEnvironment,
    scope: ScopeId,
    span: Span,
    data_type: Option<MirDataType>,
) -> Result<Option<MiddleNode>, MiddleErr> {
    let spaceship = Operator::Comparison(ComparisonOperator::Spaceship);

    let direct = env
        .get_operator_overload(
            scope,
            comparison.left.as_ref(),
            comparison.right.as_ref(),
            None,
            &spaceship,
        )
        .cloned();

    let swapped = if direct.is_none() {
        env.get_operator_overload(
            scope,
            comparison.right.as_ref(),
            comparison.left.as_ref(),
            None,
            &spaceship,
        )
        .cloned()
    } else {
        None
    };

    let (overload, swapped_args) = match (direct, swapped) {
        (Some(overload), _) => (overload, false),
        (None, Some(overload)) => (overload, true),
        (None, None) => {
            if comparison.operator == ComparisonOperator::Spaceship
                && let Some(node) = builtin_spaceship(&comparison, env, scope, span, data_type)?
            {
                return Ok(Some(node));
            }
            return Ok(None);
        }
    };

    let left_ty = env
        .resolve_type_from_node(scope, &comparison.left)
        .unwrap_or(MirDataType::Dynamic);

    let right_ty = env
        .resolve_type_from_node(scope, &comparison.right)
        .unwrap_or(MirDataType::Dynamic);

    let arg_types = if swapped_args {
        vec![right_ty, left_ty]
    } else {
        vec![left_ty, right_ty]
    };

    let func = if overload.generic_params.is_empty() {
        overload.func.clone()
    } else {
        env.monomorphize_overload(scope, &overload, arg_types, data_type.as_ref())?
    };

    let caller = AstNode::new(
        span,
        AstNodeType::Identifier(AstIdentifier { value: func.into() }),
    );

    let (left, right) = if swapped_args {
        ((*comparison.right).clone(), (*comparison.left).clone())
    } else {
        ((*comparison.left).clone(), (*comparison.right).clone())
    };

    let mut call = AstNode::call(
        span,
        caller,
        vec![CallArg::Value(left), CallArg::Value(right)],
    );

    if comparison.operator == ComparisonOperator::Spaceship {
        if swapped_args {
            call = AstNode::call(span, AstNode::member(span, call, "reverse"), vec![]);
        }

        return call.lower(env, scope, span, data_type).map(Some);
    }

    let operator = if swapped_args {
        comparison.operator.reverse()
    } else {
        comparison.operator
    };

    let discriminants: &[usize] = match operator {
        ComparisonOperator::Lesser => &[0],
        ComparisonOperator::Equal => &[1],
        ComparisonOperator::NotEqual => &[0, 2, 3],
        ComparisonOperator::LesserEqual => &[0, 1],
        ComparisonOperator::Greater => &[2],
        ComparisonOperator::GreaterEqual => &[1, 2],
        ComparisonOperator::Spaceship => unreachable!(),
    };

    let mut expr: Option<AstNode> = None;
    for &discriminant in discriminants {
        let cmp = call.clone().discriminant_eq(discriminant);

        expr = Some(match expr {
            None => cmp,
            Some(left) => AstNode::new(
                span,
                AstNodeType::BooleanExpression(AstBoolean {
                    left: Box::new(left),
                    right: Box::new(cmp),
                    operator: BooleanOperator::Or,
                }),
            ),
        });
    }

    expr.expect("comparison must have at least one discriminant")
        .lower(env, scope, span, data_type)
        .map(Some)
}

fn builtin_spaceship(
    comparison: &AstComparison,
    env: &mut MiddleEnvironment,
    scope: ScopeId,
    span: Span,
    data_type: Option<MirDataType>,
) -> Result<Option<MiddleNode>, MiddleErr> {
    let left_ty = env
        .resolve_type_from_node(scope, &comparison.left)
        .unwrap_or(MirDataType::Dynamic);

    let right_ty = env
        .resolve_type_from_node(scope, &comparison.right)
        .unwrap_or(MirDataType::Dynamic);

    let comparable = left_ty.contains_generic(&env.scoping)
        || right_ty.contains_generic(&env.scoping)
        || VALID_BINARY_GENERAL.iter().any(|x| {
            x.0.loose_eq(&left_ty) && x.1.loose_eq(&right_ty)
                || x.0.loose_eq(&right_ty) && x.1.loose_eq(&left_ty)
        })
        || [MirDataType::Str, MirDataType::Char, MirDataType::Bool]
            .iter()
            .any(|t| left_ty.loose_eq(t) && right_ty.loose_eq(t));

    if !comparable {
        return Ok(None);
    }

    let ordering = |variant: &str| {
        AstNode::new(
            span,
            AstNodeType::EnumExpression(AstEnum {
                identifier: Some(Ustr::from("Ordering").into()),
                value: PotentialDollarIdentifier::new(span, variant),
                data: None,
            }),
        )
    };

    let comparison = |operator: ComparisonOperator| {
        AstNode::new(
            span,
            AstNodeType::ComparisonExpression(AstComparison {
                left: Box::new((*comparison.left).clone()),
                right: Box::new((*comparison.right).clone()),
                operator,
            }),
        )
    };

    let mut node = AstNode::new(
        span,
        AstNodeType::IfStatement(AstIf {
            comparison: Box::new(IfComparisonType::If(comparison(ComparisonOperator::Equal))),
            then: Box::new(ordering("Equal")),
            otherwise: Some(Box::new(ordering("Unordered"))),
        }),
    );

    for (operator, variant) in [
        (ComparisonOperator::Greater, "Greater"),
        (ComparisonOperator::Lesser, "Less"),
    ] {
        node = AstNode::new(
            span,
            AstNodeType::IfStatement(AstIf {
                comparison: Box::new(IfComparisonType::If(comparison(operator))),
                then: Box::new(ordering(variant)),
                otherwise: Some(Box::new(node)),
            }),
        );
    }

    node.lower(env, scope, span, data_type).map(Some)
}

impl MirLowering for AstComparison {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(x) = lower_via_spaceship(self.clone(), env, scope, span, data_type.clone())? {
            return Ok(x);
        }

        let mut left_type = self
            .left
            .type_of(env, scope, span)
            .unwrap_or(MirDataType::Dynamic);

        let mut right_type = self
            .right
            .type_of(env, scope, span)
            .unwrap_or(MirDataType::Dynamic);

        if !env
            .tagging
            .tag_info
            .contains(&TagInfo::IgnoreInvalidComparison)
            && !(left_type.contains_generic(&env.scoping)
                || right_type.contains_generic(&env.scoping)
                || VALID_BINARY_GENERAL
                    .iter()
                    .find(|x| {
                        x.0.loose_eq(&left_type) && x.1.loose_eq(&right_type)
                            || x.0.loose_eq(&right_type) && x.1.loose_eq(&left_type)
                    })
                    .is_some())
        {
            let data_type = env
                .compare_types(
                    Some(left_type.clone()),
                    Some(right_type.clone()),
                    Some(&TagInfo::IgnoreInvalidComparison),
                    span,
                )
                .map_err(|_| {
                    env.context.err_at_span(
                        span,
                        MiddleErr::InvalidComparisonOperation {
                            operator: self.operator,
                            left: Box::new(left_type),
                            right: Box::new(right_type),
                        },
                    )
                })?;

            left_type = data_type.clone();
            right_type = data_type;
        }

        if self.operator == ComparisonOperator::Spaceship {
            return Err(env.context.err_at_span(
                span,
                MiddleErr::InvalidComparisonOperation {
                    operator: self.operator,
                    left: Box::new(left_type),
                    right: Box::new(right_type),
                },
            ));
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::ComparisonExpression(MirComparison {
                left: Box::new(self.left.lower_or_empty(env, scope, span, Some(left_type))),
                right: Box::new(
                    self.right
                        .lower_or_empty(env, scope, span, Some(right_type)),
                ),
                operator: self.operator,
            }),
            span,
        })
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        if self.operator == ComparisonOperator::Spaceship {
            let spaceship = Operator::Comparison(ComparisonOperator::Spaceship);

            for (left, right) in [
                (self.left.as_ref(), self.right.as_ref()),
                (self.right.as_ref(), self.left.as_ref()),
            ] {
                if let Some(overload) =
                    env.get_operator_overload(scope, left, right, None, &spaceship)
                {
                    return Some(MirDataType::from(&overload.return_type));
                }
            }

            return env
                .resolve_data_type(
                    scope,
                    &ParserInnerType::Struct("Ordering".to_string()),
                    ResolutionOptions::typing(),
                )
                .ok();
        }

        env.resolve_operator_or_bool(
            scope,
            &self.left,
            &self.right,
            None,
            Operator::Comparison(self.operator),
        )
    }
}

impl MirLowering for AstAs {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let target = env.resolve_data_type(scope, &self.data_type, ResolutionOptions::typing())?;
        let mut is_gen = false;

        let target_is_gen = match &target {
            MirDataType::Struct { identifier } => identifier.name() == "gen",
            MirDataType::Template(template) => matches!(
                template.as_ref(),
                TemplateType::Struct { identifier, .. } if identifier.name() == "gen"
            ),
            _ => false,
        };

        if target_is_gen {
            is_gen = true;
            if self.failure_mode != AsFailureMode::Panic {
                return Err(MiddleErr::At(
                    span,
                    Box::new(MiddleErr::Overload(
                        "gen:<T> conversions must use `as!`, not `as` or `as?`".to_string(),
                    )),
                ));
            }
        }

        if env
            .handle_as_overload_exists(scope, *self.value.clone(), &target)
            .unwrap_or_default()
        {
            match &self.failure_mode {
                AsFailureMode::Option => {
                    return AstNode {
                        node_type: AstNodeType::Try(AstTry {
                            value: Box::new(AstNode {
                                node_type: AstNodeType::AsExpression(AstAs {
                                    value: self.value,
                                    data_type: self.data_type,
                                    failure_mode: AsFailureMode::Result,
                                }),
                                span,
                            }),
                            catch: None,
                            try_type: TryType::Option,
                        }),
                        span,
                    }
                    .lower(env, scope, span, data_type);
                }
                AsFailureMode::Panic if !is_gen => {
                    return AstNode {
                        node_type: AstNodeType::Try(AstTry {
                            value: Box::new(AstNode {
                                node_type: AstNodeType::AsExpression(AstAs {
                                    value: self.value,
                                    data_type: self.data_type,
                                    failure_mode: AsFailureMode::Result,
                                }),
                                span,
                            }),
                            catch: None,
                            try_type: TryType::Panic,
                        }),
                        span,
                    }
                    .lower(env, scope, span, data_type);
                }
                AsFailureMode::Result | AsFailureMode::Panic => {}
            }
        }

        if let Some(x) = env.handle_as_overload(scope, span, *self.value.clone(), &target)? {
            return Ok(x);
        }

        let value_ty = self.value.type_of(env, scope, span);

        let can_elide = if target.is_definite_type(&env.scoping.all_time_generics) {
            value_ty.as_ref().is_some_and(|x| {
                env.loose_eq(x, &target) && x.is_definite_type(&env.scoping.all_time_generics)
            })
        } else {
            value_ty.is_some_and(|x| env.loose_eq(&x, &target))
        };

        if can_elide && self.failure_mode == AsFailureMode::Panic {
            return self.value.lower(env, scope, span, None);
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::AsExpression(MirAs {
                value: Box::new(self.value.lower(env, scope, span, None)?),
                data_type: target,
                failure_mode: self.failure_mode,
            }),
            span,
        })
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        let ok = env
            .resolve_data_type(scope, &self.data_type, ResolutionOptions::typing())
            .ok()?;

        match &self.failure_mode {
            AsFailureMode::Panic => Some(ok),
            AsFailureMode::Option => Some(MirDataType::Option(Box::new(ok))),
            AsFailureMode::Result => Some(MirDataType::Result {
                ok: Box::new(ok),
                err: Box::new(MirDataType::Dynamic),
            }),
        }
    }
}

impl MirLowering for AstIs {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        match self.right {
            IsType::DataType(data_type) => {
                let data_type =
                    env.resolve_data_type(scope, &data_type, ResolutionOptions::typing())?;

                let value_data_type = if let AstNodeType::Identifier(x) = &self.value.node_type {
                    env.resolve(scope, &x.value, ResolutionOptions::idents())
                        .ok()
                        .and_then(|key| match key {
                            Key::VariableKey(key) => {
                                env.symbols.narrowed_variables.get(&key).cloned()
                            }
                            Key::TypeKey(_) => None,
                        })
                } else {
                    None
                };

                let value = self.value.lower(env, scope, span, None)?;
                let value_data_type =
                    value_data_type.or_else(|| value.mir_type_of(env, scope, span));

                match value_data_type {
                    Some(x) if !x.is_dyn() && !data_type.is_host() => {
                        AstNode::bool(span, x.loose_eq(&data_type)).lower(env, scope, span, None)
                    }
                    _ => Ok(MiddleNode {
                        node_type: MiddleNodeType::IsExpression(MirIs {
                            value: Box::new(value),
                            data_type,
                        }),
                        span,
                    }),
                }
            }
            IsType::Enum { base, variant } => {
                let data_type = if let Some(base) = base {
                    env.resolve_data_type(scope, &base, ResolutionOptions::typing())?
                } else {
                    self.value
                        .type_of(env, scope, span)
                        .ok_or_else(|| env.context.err_at_span(span, MiddleErr::InferImpossible))?
                };

                let variant = env
                    .resolve(scope, &variant, ResolutionOptions::default().with_dollar())?
                    .unwrap_dollar();

                let variant = match (&data_type, variant.trim()) {
                    (MirDataType::Option(_), "Some") | (MirDataType::Result { .. }, "Ok") => 0,
                    (MirDataType::Option(_), "None") | (MirDataType::Result { .. }, "Err") => 1,
                    (MirDataType::Struct { identifier }, variant) => env
                        .typing
                        .find_object_from_type_key(identifier)
                        .and_then(|obj| match &obj.object_type {
                            MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. } => {
                                obj.object_type.find_variant(variant).map(|x| x.0)
                            }
                            _ => None,
                        })
                        .ok_or_else(|| env.context.err_at_span(span, MiddleErr::InferImpossible))?,
                    _ => return Err(env.context.err_at_span(span, MiddleErr::InferImpossible)),
                };

                let value_ident = env.context.get_temp("is_value");

                let value_decl = AstNode::new(
                    span,
                    AstNodeType::VariableDeclaration(AstDeclaration {
                        var_type: VarType::Immutable,
                        identifier: PotentialDollarIdentifier::new(span, &value_ident),
                        data_type: ParserDataType::auto(span),
                        value: self.value,
                        declared: false,
                    }),
                );

                let discriminant_check =
                    AstNode::identifier(span, &value_ident).discriminant_eq(variant);

                let type_check = AstNode::new(
                    span,
                    AstNodeType::IsExpression(AstIs {
                        value: Box::new(AstNode::identifier(span, value_ident)),
                        right: IsType::DataType(ParserDataType::from(data_type)),
                    }),
                );

                let check = AstNode::new(
                    span,
                    AstNodeType::BooleanExpression(AstBoolean {
                        left: Box::new(type_check),
                        right: Box::new(discriminant_check),
                        operator: BooleanOperator::And,
                    }),
                );

                AstNode::new_temp_scope(vec![value_decl, check]).lower(env, scope, span, _data_type)
            }
        }
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(MirDataType::Bool)
    }
}

impl MirLowering for AstIn {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(x) = env.handle_operator_overloads(
            scope,
            span,
            *self.identifier.clone(),
            *self.value.clone(),
            data_type.as_ref(),
            Operator::In,
        )? {
            return Ok(x);
        }

        if let AstNodeType::RangeDeclaration(AstRange {
            from: Some(from),
            to: Some(to),
            inclusive,
        }) = self.value.node_type.clone()
        {
            let ascending = match (
                env.resolve_int(scope, from.as_ref(), 0),
                env.resolve_int(scope, to.as_ref(), 0),
            ) {
                (Some(from), Some(to)) => from < to || (inclusive && from == to),
                _ => false,
            };

            if ascending {
                let lower = AstNode::new(
                    span,
                    AstNodeType::ComparisonExpression(AstComparison {
                        left: Box::new(*self.identifier.clone()),
                        right: from,
                        operator: ComparisonOperator::GreaterEqual,
                    }),
                );

                let upper = AstNode::new(
                    span,
                    AstNodeType::ComparisonExpression(AstComparison {
                        left: Box::new(*self.identifier.clone()),
                        right: to,
                        operator: if inclusive {
                            ComparisonOperator::LesserEqual
                        } else {
                            ComparisonOperator::Lesser
                        },
                    }),
                );

                return AstNode::new(
                    span,
                    AstNodeType::BooleanExpression(AstBoolean {
                        left: Box::new(lower),
                        right: Box::new(upper),
                        operator: BooleanOperator::And,
                    }),
                )
                .lower(env, scope, span, Some(MirDataType::Bool));
            }
        }

        if let AstNodeType::ListLiteral(AstList { values, .. }) = self.value.node_type.clone() {
            let mut comparisons = values.into_iter().map(|item| {
                AstNode::new(
                    span,
                    AstNodeType::ComparisonExpression(AstComparison {
                        left: Box::new(*self.identifier.clone()),
                        right: Box::new(item),
                        operator: ComparisonOperator::Equal,
                    }),
                )
            });

            if let Some(first) = comparisons.next() {
                return comparisons
                    .fold(first, |acc, cmp| {
                        AstNode::new(
                            span,
                            AstNodeType::BooleanExpression(AstBoolean {
                                left: Box::new(acc),
                                right: Box::new(cmp),
                                operator: BooleanOperator::Or,
                            }),
                        )
                    })
                    .lower(env, scope, span, Some(MirDataType::Bool));
            }
        }

        let left_type = self.identifier.type_of(env, scope, span);
        let right_type = self.value.type_of(env, scope, span);

        let member = AstNode::member(
            span,
            *self.value.clone(),
            if left_type
                .as_ref()
                .is_some_and(|x| x.unwrap_all_muts().is_range())
                && right_type
                    .as_ref()
                    .is_some_and(|x| x.unwrap_all_muts().is_range())
            {
                "is_superset"
            } else {
                "contains"
            },
        );

        AstNode::call(span, member, vec![CallArg::Value(*self.identifier)]).lower(
            env,
            scope,
            span,
            Some(MirDataType::Bool),
        )
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        env.resolve_operator_or_bool(scope, &self.identifier, &self.value, None, Operator::In)
    }
}
