use crate::{
    ast::{
        MiddleNode, MiddleNodeType, MirAggregate, MirSpawn,
        types::{MirDataType, TemplateType},
    },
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
            lists::AstList,
            loops::{AstLoop, LoopType},
            memory::AstMut,
            scopes::AstScopeDef,
            spawn::{AstSelect, AstSpawn, SelectArm, SelectArmKind},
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
        let idx_ident = PotentialDollarIdentifier::new(span, env.context.get_temp("select_idx"));
        let sel_ident = PotentialDollarIdentifier::new(span, env.context.get_temp("select_sel"));
        let cases_ident =
            PotentialDollarIdentifier::new(span, env.context.get_temp("select_cases"));

        let break_node = || {
            AstNode::new(
                span,
                AstNodeType::Break(AstBreak {
                    label: None,
                    value: None,
                }),
            )
        };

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

        let guards_first = |send_call: AstNode, guards: &[AstNode]| -> AstNode {
            let mut cond = send_call;
            for guard in guards.iter().rev() {
                cond = AstNode::new(
                    span,
                    AstNodeType::BooleanExpression(AstBoolean {
                        left: Box::new(guard.clone()),
                        right: Box::new(cond),
                        operator: BooleanOperator::And,
                    }),
                );
            }
            cond
        };

        let eq_idx = |value: i64| {
            AstNode::new(
                span,
                AstNodeType::ComparisonExpression(AstComparison {
                    left: Box::new(AstNode::identifier(span, idx_ident.clone())),
                    right: Box::new(AstNode::int(span, value.to_string())),
                    operator: ComparisonOperator::Equal,
                }),
            )
        };

        let eq_sel = |value: i64| {
            AstNode::new(
                span,
                AstNodeType::ComparisonExpression(AstComparison {
                    left: Box::new(AstNode::identifier(span, sel_ident.clone())),
                    right: Box::new(AstNode::int(span, value.to_string())),
                    operator: ComparisonOperator::Equal,
                }),
            )
        };

        let mut case_triples: Vec<(i64, AstNode, AstNode)> = Vec::new();
        let mut verify_nodes: Vec<AstNode> = Vec::new();

        let mut recv_dispatch: Vec<(i64, AstNode, AstNode)> = Vec::new();
        let mut send_dispatch: Vec<(i64, AstNode)> = Vec::new();
        let mut tmp_decls: Vec<(PotentialDollarIdentifier, ParserDataType)> = Vec::new();
        let mut default_arms: Vec<&SelectArm> = Vec::new();
        let mut has_default = false;

        for arm in &self.arms {
            for (kind, left, right) in arm.patterns.iter() {
                match kind {
                    SelectArmKind::Recv => {
                        let (Some(left), Some(right)) = (left.clone(), right.clone()) else {
                            continue;
                        };

                        let index = case_triples.len() as i64;

                        case_triples.push((
                            0,
                            AstNode::member(span, right.clone(), "inner"),
                            fold_guards(AstNode::bool(span, true), &arm.conditionals),
                        ));

                        let tmp_ident = PotentialDollarIdentifier::new(
                            span,
                            env.context.get_temp("select_ident"),
                        );

                        let get_call = AstNode::call(
                            span,
                            AstNode::member(span, right.clone(), "get_ms"),
                            vec![CallArg::Value(AstNode::int(span, "0u"))],
                        );

                        let tmp_data_type = right
                            .type_of(env, scope, span)
                            .map(|ty| match ty {
                                MirDataType::Mut(inner) => *inner,
                                t => t,
                            })
                            .and_then(|ty| match ty {
                                MirDataType::Template(template) => match template.as_ref() {
                                    TemplateType::Struct { generic_types, .. } => {
                                        generic_types.first().map(MirDataType::from)
                                    }
                                    _ => None,
                                },
                                _ => None,
                            })
                            .map(|elem| ParserDataType::from(MirDataType::Option(Box::new(elem))))
                            .unwrap_or_else(|| ParserDataType::auto(span));

                        tmp_decls.push((tmp_ident.clone(), tmp_data_type));

                        let tmp_node = AstNode::identifier(span, tmp_ident.clone());
                        let extracted = AstNode::member(span, tmp_node.clone(), "Some");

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

                        recv_dispatch.push((index, bind_node, arm.body.clone()));

                        let ready_cond = AstNode::new(
                            span,
                            AstNodeType::ComparisonExpression(AstComparison {
                                left: Box::new(tmp_node.clone()),
                                right: Box::new(AstNode::none(span)),
                                operator: ComparisonOperator::NotEqual,
                            }),
                        );

                        let select_idx_assign = AstNode::assign(
                            span,
                            AstNode::identifier(span, sel_ident.clone()),
                            AstNode::identifier(span, idx_ident.clone()),
                        );

                        let attempt = AstNode::new(
                            span,
                            AstNodeType::IfStatement(AstIf {
                                comparison: Box::new(IfComparisonType::If(eq_idx(index))),
                                then: Box::new(AstNode::new_temp_scope(vec![
                                    AstNode::assign(span, tmp_node, get_call),
                                    AstNode::new(
                                        span,
                                        AstNodeType::IfStatement(AstIf {
                                            comparison: Box::new(IfComparisonType::If(ready_cond)),
                                            then: Box::new(AstNode::new_temp_scope(vec![
                                                select_idx_assign,
                                                break_node(),
                                            ])),
                                            otherwise: None,
                                        }),
                                    ),
                                ])),
                                otherwise: None,
                            }),
                        );

                        verify_nodes.push(attempt);
                    }
                    SelectArmKind::Send => {
                        let (Some(left), Some(right)) = (left.clone(), right.clone()) else {
                            continue;
                        };

                        let index = case_triples.len() as i64;

                        case_triples.push((
                            1,
                            AstNode::member(span, left.clone(), "inner"),
                            fold_guards(AstNode::bool(span, true), &arm.conditionals),
                        ));

                        send_dispatch.push((index, arm.body.clone()));

                        let send_cond = guards_first(
                            AstNode::call(
                                span,
                                AstNode::member(span, left, "send"),
                                vec![CallArg::Value(right)],
                            ),
                            &arm.conditionals,
                        );

                        verify_nodes.push(AstNode::new(
                            span,
                            AstNodeType::IfStatement(AstIf {
                                comparison: Box::new(IfComparisonType::If(eq_idx(index))),
                                then: Box::new(AstNode::new_temp_scope(vec![AstNode::new(
                                    span,
                                    AstNodeType::IfStatement(AstIf {
                                        comparison: Box::new(IfComparisonType::If(send_cond)),
                                        then: Box::new(AstNode::new_temp_scope(vec![
                                            AstNode::assign(
                                                span,
                                                AstNode::identifier(span, sel_ident.clone()),
                                                AstNode::identifier(span, idx_ident.clone()),
                                            ),
                                            break_node(),
                                        ])),
                                        otherwise: None,
                                    }),
                                )])),
                                otherwise: None,
                            }),
                        ));
                    }
                    SelectArmKind::Default => {
                        has_default = true;
                        default_arms.push(arm);
                    }
                }
            }
        }

        let idx_negative = AstNode::new(
            span,
            AstNodeType::ComparisonExpression(AstComparison {
                left: Box::new(AstNode::identifier(span, idx_ident.clone())),
                right: Box::new(AstNode::int(span, "0")),
                operator: ComparisonOperator::Lesser,
            }),
        );

        let negative_branch = if has_default {
            AstNode::new_temp_scope(vec![
                AstNode::assign(
                    span,
                    AstNode::identifier(span, sel_ident.clone()),
                    AstNode::identifier(span, idx_ident.clone()),
                ),
                break_node(),
            ])
        } else {
            AstNode::new_temp_scope(vec![AstNode::call(
                span,
                AstNode::identifier(span, "wait"),
                vec![CallArg::Value(AstNode::int(span, "1u"))],
            )])
        };

        let mut loop_body = vec![
            AstNode::var_decl(
                span,
                cases_ident.clone(),
                VarType::Immutable,
                AstNode::new(
                    span,
                    AstNodeType::ListLiteral(AstList {
                        data_type: ParserDataType::new(
                            span,
                            ParserInnerType::List(Box::new(ParserDataType::new(
                                span,
                                ParserInnerType::Dynamic,
                            ))),
                        ),
                        values: {
                            let mut values = Vec::new();

                            for (kind, channel, enabled) in case_triples {
                                values.push(AstNode::int(span, kind.to_string()));
                                values.push(channel);
                                values.push(enabled);
                            }

                            values
                        },
                    }),
                ),
                ParserDataType::auto(span),
            ),
            AstNode::var_decl(
                span,
                idx_ident.clone(),
                VarType::Immutable,
                AstNode::call(
                    span,
                    AstNode::identifier(span, "select_wait"),
                    vec![
                        CallArg::Value(AstNode::identifier(span, cases_ident.clone())),
                        CallArg::Value(AstNode::bool(span, has_default)),
                    ],
                ),
                ParserDataType::auto(span),
            ),
            AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(idx_negative)),
                    then: Box::new(negative_branch),
                    otherwise: None,
                }),
            ),
        ];

        loop_body.extend(verify_nodes);

        let select_loop = AstNode::new(
            span,
            AstNodeType::LoopDeclaration(AstLoop {
                loop_type: Box::new(LoopType::Loop),
                body: Box::new(AstNode::new_temp_scope(loop_body)),
                until: None,
                label: None,
                else_body: None,
            }),
        );

        let mut after_loop: Vec<AstNode> = Vec::new();

        if has_default {
            let mut default_body = Vec::new();

            for arm in default_arms {
                let cond = fold_guards(AstNode::bool(span, true), &arm.conditionals);

                default_body.push(AstNode::new(
                    span,
                    AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::If(cond)),
                        then: Box::new(arm.body.clone()),
                        otherwise: None,
                    }),
                ));
            }

            let sel_negative = AstNode::new(
                span,
                AstNodeType::ComparisonExpression(AstComparison {
                    left: Box::new(AstNode::identifier(span, sel_ident.clone())),
                    right: Box::new(AstNode::int(span, "0")),
                    operator: ComparisonOperator::Lesser,
                }),
            );

            after_loop.push(AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(sel_negative)),
                    then: Box::new(AstNode::new_temp_scope(default_body)),
                    otherwise: None,
                }),
            ));
        }

        for (index, bind_node, body) in recv_dispatch {
            after_loop.push(AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(eq_sel(index))),
                    then: Box::new(AstNode::new_temp_scope(vec![bind_node, body])),
                    otherwise: None,
                }),
            ));
        }

        for (index, body) in send_dispatch {
            after_loop.push(AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(eq_sel(index))),
                    then: Box::new(body),
                    otherwise: None,
                }),
            ));
        }

        let mut body = Vec::new();

        for (tmp_ident, tmp_data_type) in tmp_decls {
            body.push(AstNode::var_decl(
                span,
                tmp_ident,
                VarType::Mutable,
                AstNode::none(span),
                tmp_data_type,
            ));
        }

        body.push(AstNode::var_decl(
            span,
            sel_ident.clone(),
            VarType::Mutable,
            AstNode::int(span, "0"),
            ParserDataType::auto(span),
        ));

        body.push(select_loop);
        body.extend(after_loop);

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

fn spawn_value_type(
    node: &AstNode,
    env: &mut MiddleEnvironment,
    scope: ScopeId,
    span: Span,
) -> MirDataType {
    node.type_of(env, scope, span)
        .map(|t| match t {
            MirDataType::Function { return_type, .. } => *return_type,
            other => other,
        })
        .unwrap_or(MirDataType::Dynamic)
}

fn task_type(
    env: &mut MiddleEnvironment,
    scope: ScopeId,
    elem_ty: MirDataType,
) -> Option<MirDataType> {
    let task_key = env
        .resolve(scope, &"Task", ResolutionOptions::typing())
        .ok()?
        .unwrap_typing();

    let generic_task_type = |ty: MirDataType| {
        MirDataType::Template(Box::new(TemplateType::Struct {
            identifier: task_key.clone(),
            generic_types: vec![TemplateType::from(&ty)],
        }))
    };

    if elem_ty.contains_generic(&env.scoping) {
        return Some(generic_task_type(elem_ty));
    }

    let template = MirDataType::Struct {
        identifier: task_key.clone(),
    };

    match env.monomorphize_type(scope, template, vec![elem_ty.clone()]) {
        Ok(ty) => Some(ty),
        Err(_) => Some(generic_task_type(elem_ty)),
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

            self.auto_wait = false;

            let mut stmts = vec![AstNode::var_decl(
                span,
                ident.clone(),
                VarType::Immutable,
                AstNode::new(span, AstNodeType::Spawn(self)),
                ParserDataType::auto(span),
            )];

            stmts.push(AstNode::call(
                span,
                AstNode::member(span, AstNode::identifier(span, ident), "wait"),
                Vec::new(),
            ));

            return AstScopeDef {
                body: stmts,
                named: None,
                is_temp: true,
                create_new_scope: false,
                define: false,
                is_function_body: false,
            }
            .lower(env, scope, span, None);
        }

        if self.items.len() == 1 {
            let value: AstNode = self.items.remove(0);

            if let AstNodeType::LoopDeclaration(AstLoop {
                loop_type,
                body,
                until,
                label,
                else_body,
            }) = value.node_type
            {
                let list_ident =
                    PotentialDollarIdentifier::new(span, env.context.get_temp("spawn_list"));

                let list_ident_node = AstNode::identifier(span, &list_ident);

                let body_ty = spawn_value_type(&body, env, scope, span);

                let elem_ty = if self.auto_wait {
                    ParserDataType::from(body_ty)
                } else {
                    ParserDataType::from(
                        task_type(env, scope, body_ty).unwrap_or(MirDataType::Dynamic),
                    )
                };

                let push_call = AstNode::call(
                    span,
                    AstNode::member(span, list_ident_node.clone(), "push_back"),
                    vec![CallArg::Value(AstNode::new(
                        span,
                        AstNodeType::Spawn(AstSpawn {
                            items: vec![*body],
                            auto_wait: self.auto_wait,
                        }),
                    ))],
                );

                let loop_node = AstNode::new(
                    span,
                    AstNodeType::LoopDeclaration(AstLoop {
                        loop_type,
                        body: Box::new(AstNode::new_temp_scope_with_create(vec![push_call], false)),
                        until,
                        label,
                        else_body,
                    }),
                );

                return AstNode::new_temp_scope(vec![
                    AstNode::var_decl(
                        span,
                        list_ident.clone(),
                        VarType::Mutable,
                        AstNode::new(
                            span,
                            AstNodeType::ListLiteral(AstList {
                                data_type: ParserDataType::new(span, ParserInnerType::Dynamic),
                                values: Vec::new(),
                            }),
                        ),
                        ParserDataType::new(span, ParserInnerType::List(Box::new(elem_ty))),
                    ),
                    loop_node,
                    list_ident_node.emit(),
                ])
                .lower(env, scope, span, None);
            }

            let elem_ty = spawn_value_type(&value, env, scope, span);

            let inner = match value.node_type {
                AstNodeType::ScopeDeclaration { .. } => AstNode::new(
                    span,
                    AstNodeType::FunctionDeclaration(AstFunction {
                        header: FunctionHeader {
                            generics: GenericTypes::default(),
                            parameters: Vec::new(),
                            return_type: ParserDataType::new(span, ParserInnerType::Dynamic),
                            param_destructures: Vec::new(),
                        },
                        body: Box::new(value.rewrite_main_emits_to_returns()),
                    }),
                ),
                AstNodeType::CallExpression { .. } => AstNode::new(
                    span,
                    AstNodeType::FunctionDeclaration(AstFunction {
                        header: FunctionHeader {
                            generics: GenericTypes::default(),
                            parameters: Vec::new(),
                            return_type: ParserDataType::new(span, ParserInnerType::Dynamic),
                            param_destructures: Vec::new(),
                        },
                        body: Box::new(AstNode::new_temp_scope(vec![value])),
                    }),
                ),
                AstNodeType::LoopDeclaration(_) => unreachable!(),
                AstNodeType::FunctionDeclaration { .. } => value,
                x => {
                    return Err(env
                        .context
                        .err_at_span(span, MiddleErr::InvalidSpawn(x.to_string())));
                }
            };

            let task_key = env
                .resolve(scope, &"Task", ResolutionOptions::typing())?
                .unwrap_typing();

            let identifier = if elem_ty.contains_generic(&env.scoping) {
                task_key
            } else {
                let template = MirDataType::Struct {
                    identifier: task_key.clone(),
                };

                match env.monomorphize_type(scope, template, vec![elem_ty])? {
                    MirDataType::Struct { identifier } => identifier,
                    MirDataType::Template(template) => match template.nominal_base() {
                        MirDataType::Struct { identifier } => identifier,
                        _ => task_key,
                    },
                    _ => task_key,
                }
            };

            Ok(MiddleNode::new(
                MiddleNodeType::AggregateExpression(MirAggregate {
                    identifier: Some(identifier),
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
                        CallArg::Value(AstNode::as_or_panic(
                            span,
                            item,
                            ParserDataType::object(span, "WaitGroup"),
                        )),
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
        span: Span,
    ) -> Option<MirDataType> {
        if self.items.len() == 1 {
            let item = self.items.first()?;

            if let AstNodeType::LoopDeclaration(AstLoop { body, .. }) = &item.node_type {
                let body_ty = spawn_value_type(body, env, scope, span);

                let elem_ty = if self.auto_wait {
                    body_ty
                } else {
                    task_type(env, scope, body_ty)?
                };

                return Some(MirDataType::List(Box::new(elem_ty)));
            }

            let item_ty = spawn_value_type(item, env, scope, span);

            return Some(if self.auto_wait {
                item_ty
            } else {
                task_type(env, scope, item_ty)?
            });
        }

        if self.auto_wait {
            Some(MirDataType::Null)
        } else {
            env.resolve_to_data_type(scope, &"WaitGroup").ok()
        }
    }
}
