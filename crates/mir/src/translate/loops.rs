use crate::{
    ast::{MiddleNode, MiddleNodeType, MirLoop, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::{LoopContext, ScopeId},
    symbols::{VariableKey, resolve::ResolutionOptions},
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        binary::BinaryOperator,
        comparison::ComparisonOperator,
        idents::{ParserText, PotentialDollarIdentifier},
        nodes::{
            AstNode, AstNodeType, IdentifierOrDestructure, VarType,
            access::AstIndex,
            binary::AstComparison,
            conditionals::{AstIf, IfComparisonType},
            declaration::AstDeclareDestructure,
            flow::AstBreak,
            functions::CallArg,
            literals::AstRange,
            loops::{AstLoop, LoopType},
            memory::AstMut,
            scopes::AstScopeDef,
            unary::AstNot,
        },
        types::{ParserDataType, ParserInnerType},
    },
};
use tracing::instrument;
use ustr::Ustr;

fn wrap_loop_body(target_body: AstNode, injection: AstNode, at_start: bool) -> AstNode {
    let mut instructions = target_body.nodes();
    if at_start {
        let mut reversed = Vec::with_capacity(instructions.len() + 1);
        reversed.append(&mut injection.nodes());
        reversed.extend(instructions);
        instructions = reversed;
    } else {
        instructions.append(&mut injection.nodes());
    }

    AstNode::new_temp_scope(instructions)
}

fn extract_label_from_named_scope(
    body: AstNode,
    span: Span,
) -> (Option<PotentialDollarIdentifier>, AstNode) {
    match body.node_type {
        AstNodeType::ScopeDeclaration(AstScopeDef {
            body: scope_body,
            named: Some(mut named),
            is_temp,
            create_new_scope,
            is_function_body,
            define: false,
        }) if named.args.is_empty() => {
            named.used_by_loop = true;
            (
                Some(named.name.clone()),
                AstNode::new(
                    span,
                    AstNodeType::ScopeDeclaration(AstScopeDef {
                        body: scope_body,
                        named: Some(named),
                        is_temp,
                        create_new_scope,
                        is_function_body,
                        define: false,
                    }),
                ),
            )
        }
        _ => (None, body),
    }
}

struct LoopTempNames {
    result: Option<Ustr>,
    iter: PotentialDollarIdentifier,
    idx: PotentialDollarIdentifier,
    next: PotentialDollarIdentifier,
}

impl LoopTempNames {
    fn new(env: &mut MiddleEnvironment, span: Span, needs_else: bool) -> Self {
        let result = if needs_else {
            let result = Ustr::from(&env.context.get_temp("loop_result"));
            Some(result)
        } else {
            None
        };

        let iter = PotentialDollarIdentifier::new(span, env.context.get_temp("loop_iter"));
        let idx = PotentialDollarIdentifier::new(span, env.context.get_temp("loop_index"));
        let next = PotentialDollarIdentifier::new(span, env.context.get_temp("loop_next"));

        Self {
            result,
            iter,
            idx,
            next,
        }
    }
}

fn create_for_loop_break_condition(
    span: Span,
    temp_names: &LoopTempNames,
    iter_node: &AstNode,
    is_indexable_loop: bool,
    is_count_loop: bool,
) -> AstNode {
    let idx_node = AstNode::identifier(span, &temp_names.idx);
    let next_node = AstNode::identifier(span, &temp_names.next);

    let condition = if is_indexable_loop {
        AstNode::new(
            span,
            AstNodeType::ComparisonExpression(AstComparison {
                left: Box::new(idx_node),
                right: Box::new(if is_count_loop {
                    iter_node.clone()
                } else {
                    AstNode::call(
                        span,
                        AstNode::identifier(span, "len"),
                        vec![CallArg::Value(iter_node.clone())],
                    )
                }),
                operator: ComparisonOperator::GreaterEqual,
            }),
        )
    } else {
        AstNode::call(
            span,
            AstNode::member(span, next_node, "is_none"),
            Vec::new(),
        )
    };

    AstNode::new(
        span,
        AstNodeType::IfStatement(AstIf {
            comparison: Box::new(IfComparisonType::If(condition)),
            then: Box::new(AstNode::new_temp_scope(vec![AstNode::new(
                span,
                AstNodeType::Break(AstBreak {
                    label: None,
                    value: None,
                }),
            )])),
            otherwise: None,
        }),
    )
}

fn create_next_assign_node(
    span: Span,
    temp_names: &LoopTempNames,
    iter_node: &AstNode,
    is_indexable_loop: bool,
) -> Option<AstNode> {
    if is_indexable_loop {
        return None;
    }

    Some(AstNode::assign(
        span,
        AstNode::identifier(span, &temp_names.next),
        AstNode::call(
            span,
            AstNode::member(span, iter_node.clone(), "next"),
            Vec::new(),
        ),
    ))
}

impl MirLowering for AstLoop {
    #[instrument(skip_all)]
    fn lower(
        mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let LoopType::While(x) = &*self.loop_type
            && let Some(condition_type) = x.type_of(env, scope, span)
            && !condition_type.is_bool()
        {
            return AstLoop {
                loop_type: Box::new(LoopType::For(
                    IdentifierOrDestructure::Identifier {
                        var_type: VarType::Immutable,
                        identifier: PotentialDollarIdentifier::new(span, "_"),
                    },
                    x.clone(),
                )),
                ..self
            }
            .lower(env, scope, span, data_type);
        }

        if self.label.is_none() {
            let (label, new_body) = extract_label_from_named_scope((*self.body).clone(), span);
            if let Some(label) = label {
                self.label = Some(label);
                self.body = Box::new(new_body);
            }
        }

        if let Some(until) = self.until.take() {
            let until_node = AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(*until)),
                    then: Box::new(AstNode::new_temp_scope(vec![AstNode::new(
                        span,
                        AstNodeType::Break(AstBreak {
                            value: None,
                            label: None,
                        }),
                    )])),
                    otherwise: None,
                }),
            );
            self.body = Box::new(wrap_loop_body(*self.body, until_node, false));
        }

        match *self.loop_type {
            LoopType::While(condition) => {
                let break_if_not = AstNode::new(
                    span,
                    AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::If(AstNode::new(
                            span,
                            AstNodeType::NotExpression(AstNot {
                                value: Box::new(condition),
                            }),
                        ))),
                        then: Box::new(AstNode::new_temp_scope(vec![AstNode::new(
                            span,
                            AstNodeType::Break(AstBreak {
                                label: None,
                                value: None,
                            }),
                        )])),
                        otherwise: None,
                    }),
                );

                self.body = Box::new(wrap_loop_body(*self.body, break_if_not, true));
                self.loop_type = Box::new(LoopType::Loop);
                self.lower(env, scope, span, data_type)
            }

            LoopType::Let { value, pattern } => {
                let break_else = AstNode::new(
                    span,
                    AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::IfLet { value, pattern }),
                        then: self.body,
                        otherwise: Some(Box::new(AstNode::new(
                            span,
                            AstNodeType::Break(AstBreak {
                                label: None,
                                value: None,
                            }),
                        ))),
                    }),
                );

                self.body = Box::new(break_else);
                self.loop_type = Box::new(LoopType::Loop);
                self.lower(env, scope, span, data_type)
            }

            LoopType::For(name, range) => {
                let iter_target = if let AstNodeType::Mut(AstMut { value, .. }) = &range.node_type {
                    match value.node_type {
                        AstNodeType::Identifier(_) => Some(*value.clone()),
                        _ => None,
                    }
                } else {
                    None
                };

                let range_data_type = range.type_of(env, scope, span);
                let data_type = self
                    .else_body
                    .as_ref()
                    .and_then(|x| x.type_of(env, scope, span))
                    .or(data_type.clone());

                let explicit_range = match &range.node_type {
                    AstNodeType::RangeDeclaration(AstRange {
                        from: Some(from),
                        to: Some(to),
                        inclusive,
                    }) => Some(((**from).clone(), (**to).clone(), *inclusive)),
                    _ => None,
                };

                let needs_result_target = self.else_body.is_some();
                let temp_names = LoopTempNames::new(env, span, needs_result_target);

                let iter_node = AstNode::identifier(span, &temp_names.iter);
                let idx_node = AstNode::identifier(span, &temp_names.idx);
                let next_node = AstNode::identifier(span, &temp_names.next);

                let range_direction = explicit_range.as_ref().and_then(|(from, to, _)| {
                    match (
                        env.resolve_int(scope, from, 0),
                        env.resolve_int(scope, to, 0),
                    ) {
                        (Some(from), Some(to)) => Some(if to > from { 1 } else { -1 }),
                        _ => None,
                    }
                });

                let count_range = explicit_range.is_some() && range_direction.is_some();

                let is_count_loop = count_range
                    || matches!(
                        range_data_type.as_ref().map(|x| x.unwrap_all_muts()),
                        Some(MirDataType::Int) | Some(MirDataType::UInt) | Some(MirDataType::Byte)
                    );

                let is_indexable_loop = is_count_loop
                    || matches!(
                        range_data_type.as_ref().map(|x| x.unwrap_all_muts()),
                        Some(MirDataType::List(_))
                            | Some(MirDataType::Array { .. })
                            | Some(MirDataType::Str)
                            | Some(MirDataType::Range)
                    );

                let (mut pre_nodes, break_node, next_assign_node, loop_item_value, increment_node) =
                    if let (Some((from, to, inclusive)), Some(direction)) =
                        (explicit_range, range_direction)
                    {
                        let descending = direction < 0;

                        let iter_value = if inclusive {
                            AstNode::binary(
                                span,
                                to,
                                AstNode::int(span, 1),
                                if descending {
                                    BinaryOperator::Sub
                                } else {
                                    BinaryOperator::Add
                                },
                            )
                        } else {
                            to
                        };

                        let pre_nodes = vec![
                            AstNode::var_decl(
                                span,
                                temp_names.iter.clone(),
                                VarType::Immutable,
                                iter_value,
                                ParserDataType::auto(span),
                            ),
                            AstNode::var_decl(
                                span,
                                temp_names.idx.clone(),
                                VarType::Mutable,
                                from,
                                ParserDataType::new(span, ParserInnerType::Int),
                            ),
                        ];

                        let break_node = if descending {
                            AstNode::new(
                                span,
                                AstNodeType::IfStatement(AstIf {
                                    comparison: Box::new(IfComparisonType::If(AstNode::new(
                                        span,
                                        AstNodeType::ComparisonExpression(AstComparison {
                                            left: Box::new(idx_node.clone()),
                                            right: Box::new(iter_node.clone()),
                                            operator: ComparisonOperator::LesserEqual,
                                        }),
                                    ))),
                                    then: Box::new(AstNode::new_temp_scope(vec![AstNode::new(
                                        span,
                                        AstNodeType::Break(AstBreak {
                                            label: None,
                                            value: None,
                                        }),
                                    )])),
                                    otherwise: None,
                                }),
                            )
                        } else {
                            create_for_loop_break_condition(
                                span,
                                &temp_names,
                                &iter_node,
                                true,
                                true,
                            )
                        };

                        let increment_node = AstNode::assign(
                            span,
                            idx_node.clone(),
                            AstNode::binary(
                                span,
                                idx_node.clone(),
                                AstNode::int(span, 1),
                                if descending {
                                    BinaryOperator::Sub
                                } else {
                                    BinaryOperator::Add
                                },
                            ),
                        );

                        (
                            pre_nodes,
                            break_node,
                            None,
                            idx_node.clone(),
                            increment_node,
                        )
                    } else {
                        let (iter_value, idx_initial) = (
                            if is_indexable_loop {
                                if let AstNodeType::Mut(AstMut { value, .. }) = &range.node_type {
                                    *value.clone()
                                } else {
                                    range.clone()
                                }
                            } else if let AstNodeType::Mut(AstMut { value, .. }) = &range.node_type
                            {
                                *value.clone()
                            } else {
                                range.clone()
                            },
                            AstNode::int(span, 0),
                        );

                        let mut pre_nodes = Vec::new();
                        pre_nodes.push(AstNode::var_decl(
                            span,
                            temp_names.iter.clone(),
                            if is_indexable_loop {
                                VarType::Immutable
                            } else {
                                VarType::Mutable
                            },
                            iter_value,
                            ParserDataType::auto(span),
                        ));

                        if is_indexable_loop {
                            pre_nodes.push(AstNode::var_decl(
                                span,
                                temp_names.idx.clone(),
                                VarType::Mutable,
                                idx_initial,
                                ParserDataType::new(span, ParserInnerType::Int),
                            ));
                        } else {
                            pre_nodes.push(AstNode::var_decl(
                                span,
                                temp_names.next.clone(),
                                VarType::Mutable,
                                AstNode::call(
                                    span,
                                    AstNode::member(span, iter_node.clone(), "next"),
                                    Vec::new(),
                                ),
                                ParserDataType::auto(span),
                            ));
                        }

                        let break_node = create_for_loop_break_condition(
                            span,
                            &temp_names,
                            &iter_node,
                            is_indexable_loop,
                            is_count_loop,
                        );

                        let next_assign_node = create_next_assign_node(
                            span,
                            &temp_names,
                            &iter_node,
                            is_indexable_loop,
                        );

                        let loop_item_value = if is_count_loop {
                            idx_node.clone()
                        } else if is_indexable_loop {
                            AstNode::new(
                                span,
                                AstNodeType::IndexAccess(AstIndex {
                                    base: Box::new(iter_node.clone()),
                                    index: Box::new(idx_node.clone()),
                                    panic: true,
                                }),
                            )
                        } else {
                            AstNode::member(span, next_node.clone(), "Some")
                        };

                        let increment_node = AstNode::assign(
                            span,
                            idx_node.clone(),
                            AstNode::binary(
                                span,
                                idx_node.clone(),
                                AstNode::int(span, 1),
                                BinaryOperator::Add,
                            ),
                        );

                        (
                            pre_nodes,
                            break_node,
                            next_assign_node,
                            loop_item_value,
                            increment_node,
                        )
                    };

                let var_name_node = match name {
                    IdentifierOrDestructure::Identifier {
                        var_type,
                        identifier,
                    } => AstNode::var_decl(
                        span,
                        identifier,
                        var_type,
                        loop_item_value,
                        ParserDataType::auto(span),
                    ),
                    IdentifierOrDestructure::Destructure(identifier) => AstNode {
                        node_type: AstNodeType::DestructureDeclaration(AstDeclareDestructure {
                            pattern: identifier,
                            value: Box::new(loop_item_value),
                        }),
                        span,
                    },
                };

                let mut inner_instructions = vec![break_node, var_name_node];

                if let Some(next_assign) = next_assign_node {
                    inner_instructions.push(next_assign);
                }

                inner_instructions.extend(self.body.nodes());

                if is_indexable_loop {
                    inner_instructions.push(increment_node.clone());
                }

                if let Some(target) = iter_target {
                    inner_instructions.push(AstNode::assign(span, target, iter_node.clone()));
                }

                if let Some(else_body) = self.else_body.take() {
                    let result_ident = ParserText::from(
                        temp_names
                            .result
                            .expect("loop result name not generated but required"),
                    );

                    let result_type = data_type
                        .clone()
                        .map(|t| {
                            ParserDataType::new(span, ParserInnerType::Option(Box::new(t.into())))
                        })
                        .unwrap_or(ParserDataType::auto(span));

                    let result_decl = AstNode::var_decl(
                        span,
                        result_ident.clone().into(),
                        VarType::Mutable,
                        AstNode::none(span),
                        result_type,
                    );

                    let mut scope_block = vec![result_decl];
                    scope_block.extend(pre_nodes);

                    let label = self.label.as_ref().and_then(|l| {
                        env.resolve(scope, l, ResolutionOptions::default().with_dollar())
                            .ok()
                            .map(|x| x.unwrap_dollar())
                    });

                    if let Some(label) = label {
                        let scope_data = env.scoping.scope_mut_or_err(scope)?;
                        scope_data
                            .mappings
                            .insert(label, VariableKey::from(label.as_str()));
                    }

                    scope_block.push(AstNode::new(
                        span,
                        AstNodeType::LoopDeclaration(AstLoop {
                            loop_type: Box::new(LoopType::Loop),
                            body: Box::new(AstNode::new_temp_scope(inner_instructions)),
                            label: self.label,
                            until: None,
                            else_body: None,
                        }),
                    ));

                    scope_block.push(
                        AstNode::new(
                            span,
                            AstNodeType::IfStatement(AstIf {
                                comparison: Box::new(IfComparisonType::If(AstNode::call(
                                    span,
                                    AstNode::member(
                                        span,
                                        AstNode::identifier(span, result_ident.clone()),
                                        AstNode::identifier(span, "is_some"),
                                    ),
                                    Vec::new(),
                                ))),
                                then: Box::new(AstNode::new_temp_scope(vec![AstNode::emit(
                                    AstNode::member(
                                        span,
                                        AstNode::identifier(span, result_ident),
                                        "Some",
                                    ),
                                )])),
                                otherwise: Some(else_body),
                            }),
                        )
                        .emit(),
                    );

                    let scope_block = AstNode::new_temp_scope(scope_block);

                    env.scoping.loop_stack.push(LoopContext {
                        label,
                        result_target: temp_names.result,
                        continue_inject: if is_indexable_loop {
                            Some(increment_node.clone())
                        } else {
                            None
                        },
                        data_type: data_type.map(|t| MirDataType::Option(Box::new(t))),
                        scope_id: scope,
                    });

                    let out = scope_block.lower(env, scope, span, None);
                    env.scoping.loop_stack.pop();

                    out
                } else {
                    let label = self.label.as_ref().and_then(|l| {
                        env.resolve(scope, l, ResolutionOptions::default().with_dollar())
                            .ok()
                            .map(|x| x.unwrap_dollar())
                    });

                    if let Some(label) = label {
                        let scope_data = env.scoping.scope_mut_or_err(scope)?;
                        scope_data
                            .mappings
                            .insert(label, VariableKey::from(label.as_str()));
                    }

                    pre_nodes.push(AstNode::new(
                        span,
                        AstNodeType::LoopDeclaration(AstLoop {
                            loop_type: Box::new(LoopType::Loop),
                            body: Box::new(AstNode::new_temp_scope(inner_instructions)),
                            label: self.label,
                            until: None,
                            else_body: None,
                        }),
                    ));

                    let scope_block = AstNode::new_temp_scope(pre_nodes);

                    env.scoping.loop_stack.push(LoopContext {
                        label,
                        result_target: None,
                        continue_inject: if is_indexable_loop {
                            Some(increment_node)
                        } else {
                            None
                        },
                        data_type,
                        scope_id: scope,
                    });

                    let out = scope_block.lower(env, scope, span, None);
                    env.scoping.loop_stack.pop();

                    out
                }
            }

            LoopType::Loop => {
                let injected_continue = env
                    .scoping
                    .loop_stack
                    .last()
                    .and_then(|c| c.continue_inject.clone());

                let label = self.label.as_ref().and_then(|l| {
                    env.resolve(scope, l, ResolutionOptions::default().with_dollar())
                        .ok()
                        .map(|x| x.unwrap_dollar())
                });

                if let Some(label) = label {
                    let scope_data = env.scoping.scope_mut_or_err(scope)?;
                    scope_data
                        .mappings
                        .insert(label, VariableKey::from(label.as_str()));
                }

                if let Some(else_body) = self.else_body.take() {
                    let temp_names = LoopTempNames::new(env, span, true);

                    let result_ident = ParserText::from(
                        temp_names
                            .result
                            .expect("loop result name not generated but required"),
                    );

                    let data_type = self
                        .else_body
                        .as_ref()
                        .and_then(|x| x.type_of(env, scope, span))
                        .or(data_type.clone());

                    let result_type = data_type
                        .clone()
                        .map(|t| {
                            ParserDataType::new(span, ParserInnerType::Option(Box::new(t.into())))
                        })
                        .unwrap_or(ParserDataType::auto(span));

                    let result_decl = AstNode::var_decl(
                        span,
                        result_ident.clone().into(),
                        VarType::Mutable,
                        AstNode::none(span),
                        result_type,
                    );

                    let mut scope_block = vec![result_decl];
                    scope_block.push(AstNode::new(span, AstNodeType::LoopDeclaration(self)));

                    scope_block.push(
                        AstNode::new(
                            span,
                            AstNodeType::IfStatement(AstIf {
                                comparison: Box::new(IfComparisonType::If(AstNode::call(
                                    span,
                                    AstNode::member(
                                        span,
                                        AstNode::identifier(span, result_ident.clone()),
                                        AstNode::identifier(span, "is_some"),
                                    ),
                                    Vec::new(),
                                ))),
                                then: Box::new(AstNode::new_temp_scope(vec![AstNode::emit(
                                    AstNode::member(
                                        span,
                                        AstNode::identifier(span, result_ident),
                                        "Some",
                                    ),
                                )])),
                                otherwise: Some(else_body),
                            }),
                        )
                        .emit(),
                    );

                    let temp_scope = AstNode::new_temp_scope(scope_block);

                    env.scoping.loop_stack.push(LoopContext {
                        label,
                        result_target: temp_names.result,
                        continue_inject: injected_continue,
                        data_type: data_type.map(|t| MirDataType::Option(Box::new(t))),
                        scope_id: scope,
                    });

                    let out = temp_scope.lower(env, scope, span, None);
                    env.scoping.loop_stack.pop();

                    return out;
                }

                let inner_scope = env.scoping.new_scope_from_parent_shallow(scope);

                let label = self.label.as_ref().and_then(|l| {
                    env.resolve(inner_scope, l, ResolutionOptions::default().with_dollar())
                        .ok()
                        .map(|x| x.unwrap_dollar())
                });

                if let Some(label) = label {
                    let scope_data = env.scoping.scope_mut_or_err(inner_scope)?;
                    scope_data
                        .mappings
                        .insert(label, VariableKey::from(label.as_str()));
                }

                let (result_target, continue_inject) =
                    if let Some(ctx) = env.scoping.loop_stack.last() {
                        (ctx.result_target, ctx.continue_inject.clone())
                    } else {
                        (None, None)
                    };

                let data_type = self
                    .else_body
                    .as_ref()
                    .and_then(|x| x.type_of(env, inner_scope, span))
                    .or(data_type.clone());

                env.scoping.loop_stack.push(LoopContext {
                    label,
                    result_target,
                    continue_inject,
                    scope_id: inner_scope,
                    data_type,
                });

                let body = self.body.lower(env, inner_scope, span, None)?;
                env.scoping.loop_stack.pop();

                Ok(MiddleNode {
                    node_type: MiddleNodeType::LoopDeclaration(MirLoop {
                        body: Box::new(body),
                        scope_id: inner_scope,
                        label,
                    }),
                    span,
                })
            }
        }
    }
    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        self.else_body
            .as_ref()
            .and_then(|x| x.type_of(env, scope, span))
    }
}
