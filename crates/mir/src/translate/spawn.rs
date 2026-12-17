use crate::{
    ast::{MiddleNode, MiddleNodeType, MirAggregate, MirSpawn, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::resolve::ResolutionOptions,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        ObjectMap,
        comparison::{BooleanOperator, ComparisonOperator},
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType, VarType,
            binary::{AstBoolean, AstComparison},
            conditionals::{AstIf, IfComparisonType},
            flow::AstBreak,
            functions::{AstFunction, CallArg, FunctionHeader},
            loops::{AstLoop, LoopType},
            memory::AstMut,
            scopes::AstScopeDef,
            spawn::{AstSelect, AstSpawn, SelectArmKind},
            unary::AstNot,
        },
        types::{GenericTypes, ParserDataType, ParserInnerType},
    },
};
use tracing::instrument;
use ustr::Ustr;

impl MirLowering for AstSelect {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let done_ident = PotentialDollarIdentifier::new(span, env.context.get_temp("select_done"));

        let done_decl = AstNode::var_decl(
            span,
            done_ident.clone(),
            VarType::Mutable,
            AstNode::bool(span, false),
            ParserDataType::new(span, ParserInnerType::Bool),
        );

        let mut loop_body = Vec::new();
        let mut has_default = false;

        let done_ident_node = || AstNode::identifier(span, done_ident.clone());

        let break_node = || {
            AstNode::new(
                span,
                AstNodeType::Break(AstBreak {
                    label: None,
                    value: None,
                }),
            )
        };

        let set_done_node = || AstNode::assign(span, done_ident_node(), AstNode::bool(span, true));

        let fold_guards = |initial: AstNode, guards: &[AstNode]| -> AstNode {
            let mut cond = initial;
            for guard in guards {
                cond = AstNode::new(
                    span,
                    AstNodeType::BooleanExpression(AstBoolean {
                        left: Box::new(cond),
                        right: Box::new(guard.clone()),
                        operator: BooleanOperator::And,
                    }),
                );
            }
            cond
        };

        for arm in self.arms {
            for (kind, left, right) in arm.patterns.iter() {
                match kind {
                    SelectArmKind::Recv => {
                        let Some(left) = left.clone() else { continue };
                        let Some(right) = right.clone() else { continue };
                        let tmp_ident = PotentialDollarIdentifier::new(
                            span,
                            env.context.get_temp("select_ident"),
                        );

                        let get_call = AstNode::call(
                            span,
                            AstNode::member(span, right, "get_ms"),
                            vec![CallArg::Value(AstNode::int(span, "10u"))],
                        );

                        loop_body.push(AstNode::var_decl(
                            span,
                            tmp_ident.clone(),
                            VarType::Immutable,
                            get_call,
                            ParserDataType::auto(span),
                        ));

                        let cond = AstNode::new(
                            span,
                            AstNodeType::ComparisonExpression(AstComparison {
                                left: Box::new(AstNode::new(
                                    span,
                                    AstNodeType::Identifier(tmp_ident.clone().into()),
                                )),
                                right: Box::new(AstNode::none(span)),
                                operator: ComparisonOperator::NotEqual,
                            }),
                        );

                        let extracted = AstNode::member(
                            span,
                            AstNode::new(span, AstNodeType::Identifier(tmp_ident.clone().into())),
                            "Some",
                        );

                        let bind_node = match left.node_type {
                            AstNodeType::Identifier(ident) => AstNode::var_decl(
                                span,
                                ident.value.into(),
                                VarType::Immutable,
                                extracted,
                                ParserDataType::auto(span),
                            ),
                            _ => AstNode::assign(span, left, extracted),
                        };

                        let mut body_items = vec![bind_node];

                        let done_and_arm = AstNode::new_temp_scope(vec![
                            set_done_node(),
                            arm.body.clone(),
                            break_node(),
                        ]);

                        if arm.conditionals.is_empty() {
                            body_items.push(done_and_arm);
                        } else {
                            let mut guard_cond = arm.conditionals[0].clone();
                            for guard in arm.conditionals.iter().skip(1) {
                                guard_cond = AstNode::new(
                                    span,
                                    AstNodeType::BooleanExpression(AstBoolean {
                                        left: Box::new(guard_cond),
                                        right: Box::new(guard.clone()),
                                        operator: BooleanOperator::And,
                                    }),
                                );
                            }
                            body_items.push(AstNode::new(
                                span,
                                AstNodeType::IfStatement(AstIf {
                                    comparison: Box::new(IfComparisonType::If(guard_cond)),
                                    then: Box::new(done_and_arm),
                                    otherwise: None,
                                }),
                            ));
                        }

                        let body = AstNode::new_temp_scope(body_items);

                        loop_body.push(AstNode::new(
                            span,
                            AstNodeType::IfStatement(AstIf {
                                comparison: Box::new(IfComparisonType::If(cond)),
                                then: Box::new(body),
                                otherwise: None,
                            }),
                        ));
                    }
                    SelectArmKind::Send => {
                        let Some(left) = left.clone() else { continue };
                        let Some(right) = right.clone() else { continue };

                        let cond = fold_guards(
                            AstNode::call(
                                span,
                                AstNode::member(span, left, "send"),
                                vec![CallArg::Value(right)],
                            ),
                            &arm.conditionals,
                        );

                        let body = AstNode::new_temp_scope(vec![
                            set_done_node(),
                            arm.body.clone(),
                            break_node(),
                        ]);

                        loop_body.push(AstNode::new(
                            span,
                            AstNodeType::IfStatement(AstIf {
                                comparison: Box::new(IfComparisonType::If(cond)),
                                then: Box::new(body),
                                otherwise: None,
                            }),
                        ));
                    }
                    SelectArmKind::Default => {
                        has_default = true;

                        let mut body_items = vec![AstNode::assign(
                            span,
                            done_ident_node(),
                            AstNode::bool(span, true),
                        )];

                        body_items.push(arm.body.clone());
                        body_items.push(break_node());

                        let default_body = AstNode::new_temp_scope(body_items);

                        let cond = fold_guards(
                            AstNode::new(
                                span,
                                AstNodeType::NotExpression(AstNot {
                                    value: Box::new(done_ident_node()),
                                }),
                            ),
                            &arm.conditionals,
                        );

                        loop_body.push(AstNode::new(
                            span,
                            AstNodeType::IfStatement(AstIf {
                                comparison: Box::new(IfComparisonType::If(cond)),
                                then: Box::new(default_body),
                                otherwise: None,
                            }),
                        ));
                    }
                }
            }
        }

        loop_body.push(AstNode::new(
            span,
            AstNodeType::IfStatement(AstIf {
                comparison: Box::new(IfComparisonType::If(done_ident_node())),
                then: Box::new(break_node()),
                otherwise: None,
            }),
        ));

        if !has_default {
            loop_body.push(AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(AstNode::new(
                        span,
                        AstNodeType::NotExpression(AstNot {
                            value: Box::new(done_ident_node()),
                        }),
                    ))),
                    then: Box::new(AstNode::call(
                        span,
                        AstNode::identifier(span, "wait"),
                        vec![CallArg::Value(AstNode::int(span, "1u"))],
                    )),
                    otherwise: None,
                }),
            ));
        }

        let loop_body = AstNode::new_temp_scope(loop_body);

        let select_loop = AstNode::new(
            span,
            AstNodeType::LoopDeclaration(AstLoop {
                loop_type: Box::new(LoopType::Loop),
                body: Box::new(loop_body),
                until: None,
                label: None,
                else_body: None,
            }),
        );

        AstScopeDef {
            body: vec![done_decl, select_loop],
            named: None,
            is_temp: true,
            create_new_scope: false,
            define: false,
            is_function_body: false,
        }
        .lower(env, scope, span, None)
    }
}

impl MirLowering for AstSpawn {
    #[instrument(skip_all)]
    fn lower(
        mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if self.auto_wait {
            let ident = PotentialDollarIdentifier::new(span, env.context.get_temp("spawn_wg"));

            AstNode::new_temp_scope_with_create(
                vec![
                    AstNode::var_decl(
                        span,
                        ident.clone(),
                        VarType::Immutable,
                        AstNode::new(
                            span,
                            AstNodeType::Spawn(AstSpawn {
                                items: self.items,
                                auto_wait: false,
                            }),
                        ),
                        ParserDataType::object(span, "WaitGroup"),
                    ),
                    AstNode::call(
                        span,
                        AstNode::member(span, AstNode::identifier(span, ident), "wait"),
                        Vec::new(),
                    ),
                ],
                false,
            )
            .lower(env, scope, span, None)
        } else if self.items.len() == 1 {
            let value: AstNode = self.items.remove(0);

            let inner = match value.node_type {
                AstNodeType::ScopeDeclaration { .. } => AstNode::new(
                    span,
                    AstNodeType::FunctionDeclaration(AstFunction {
                        header: FunctionHeader {
                            generics: GenericTypes::default(),
                            parameters: Vec::new(),
                            return_type: ParserDataType::auto(span),
                            param_destructures: Vec::new(),
                        },
                        body: Box::new(value),
                    }),
                ),
                AstNodeType::CallExpression { .. } => AstNode::new(
                    span,
                    AstNodeType::FunctionDeclaration(AstFunction {
                        header: FunctionHeader {
                            generics: GenericTypes::default(),
                            parameters: Vec::new(),
                            return_type: ParserDataType::auto(span),
                            param_destructures: Vec::new(),
                        },
                        body: Box::new(AstNode::new_temp_scope(vec![value])),
                    }),
                ),
                AstNodeType::LoopDeclaration(AstLoop {
                    loop_type,
                    body,
                    until,
                    label,
                    else_body,
                }) => {
                    let ident =
                        PotentialDollarIdentifier::new(span, env.context.get_temp("spawn_wg"));

                    let decl = AstNode::var_decl(
                        span,
                        ident.clone(),
                        VarType::Mutable,
                        AstNode::call(
                            span,
                            AstNode::member(span, AstNode::identifier(span, "WaitGroup"), "new"),
                            Vec::new(),
                        ),
                        ParserDataType::auto(span),
                    );

                    let join_call = AstNode::call(
                        span,
                        AstNode::member(span, AstNode::identifier(span, ident.clone()), "join"),
                        vec![CallArg::Value(AstNode::new(
                            span,
                            AstNodeType::Spawn(AstSpawn {
                                items: vec![*body],
                                auto_wait: false,
                            }),
                        ))],
                    );

                    let loop_node = AstNode::new(
                        span,
                        AstNodeType::LoopDeclaration(AstLoop {
                            loop_type,
                            body: Box::new(AstNode::new_temp_scope_with_create(
                                vec![join_call],
                                false,
                            )),
                            until,
                            label,
                            else_body,
                        }),
                    );

                    return AstNode::new_temp_scope(vec![
                        decl,
                        loop_node,
                        AstNode::identifier(span, ident).emit(),
                    ])
                    .lower(env, scope, span, None);
                }
                AstNodeType::FunctionDeclaration { .. } => value,
                x => {
                    return Err(env
                        .context
                        .err_at_span(span, MiddleErr::InvalidSpawn(x.to_string())));
                }
            };

            Ok(MiddleNode::new(
                MiddleNodeType::AggregateExpression(MirAggregate {
                    identifier: Some(
                        env.resolve(scope, &"WaitGroup", ResolutionOptions::typing())?
                            .unwrap_typing(),
                    ),
                    value: ObjectMap(vec![(
                        Ustr::from("inner"),
                        MiddleNode::new(
                            MiddleNodeType::Spawn(MirSpawn {
                                value: Box::new(inner.lower(env, scope, span, None)?),
                            }),
                            span,
                        ),
                    )]),
                }),
                span,
            ))
        } else {
            let ident = PotentialDollarIdentifier::new(span, env.context.get_temp("spawn_wg"));

            let mut body = vec![AstNode::var_decl(
                span,
                ident.clone(),
                VarType::Mutable,
                AstNode::call(
                    span,
                    AstNode::member(span, AstNode::identifier(span, "WaitGroup"), "new"),
                    Vec::new(),
                ),
                ParserDataType::object(span, "WaitGroup"),
            )];

            for item in self.items {
                let item = match item.node_type {
                    AstNodeType::Spawn { .. } => item,
                    other => AstNode::new(
                        item.span,
                        AstNodeType::Spawn(AstSpawn {
                            items: vec![AstNode::new(item.span, other)],
                            auto_wait: false,
                        }),
                    ),
                };

                let join_call = AstNode::call(
                    span,
                    AstNode::member(span, AstNode::identifier(span, "WaitGroup"), "join"),
                    vec![
                        CallArg::Value(AstNode::new(
                            span,
                            AstNodeType::Mut(AstMut {
                                value: Box::new(AstNode::identifier(span, &ident)),
                            }),
                        )),
                        CallArg::Value(item),
                    ],
                );
                body.push(join_call);
            }

            body.push(AstNode::identifier(span, ident).emit());

            AstScopeDef {
                body,
                named: None,
                is_temp: true,
                create_new_scope: false,
                define: false,
                is_function_body: false,
            }
            .lower(env, scope, span, None)
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(if self.auto_wait {
            MirDataType::Null
        } else {
            MirDataType::Struct {
                identifier: env
                    .resolve(scope, &"WaitGroup", ResolutionOptions::typing())
                    .ok()?
                    .unwrap_typing(),
                generic_types: Vec::new(),
            }
        })
    }
}
