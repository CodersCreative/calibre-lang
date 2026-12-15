use crate::{
    ast::{
        MiddleNode, MiddleNodeType, MirBreak, MirContinue, MirEmit, MirMove, MirReturn,
        MirScopeDecl, types::MirDataType,
    },
    environment::{InferredErrorFrame, MiddleEnvironment},
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{VariableKey, resolve::ResolutionOptions},
    tags::TagInfo,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        EqSpan,
        idents::{ParserText, PotentialDollarIdentifier},
        nodes::{
            AstNode, AstNodeType, VarType,
            declaration::AstDeclaration,
            flow::{
                AstBreak, AstContinue, AstDefer, AstEmit, AstPipe, AstReturn, AstTry, PipeSegment,
                TryType,
            },
            functions::CallArg,
            matching::{AstMatch, MatchArmType, MatchBody},
            memory::AstMove,
            scopes::AstScopeDef,
        },
        types::ParserDataType,
    },
};
use tracing::instrument;
use ustr::{Ustr, UstrMap};

impl MirLowering for AstEmit {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        match self {
            AstEmit::Channel {
                left,
                right,
                left_channel,
            } => {
                let (channel, value) = if left_channel {
                    (left, right)
                } else {
                    (right, left)
                };

                if env.context.type_check {
                    let channel_ty = channel.type_of(env, scope, span);
                    let expected = env.resolve_to_data_type(scope, &"Channel").ok();

                    env.compare_types_ref(
                        expected.as_ref(),
                        channel_ty.as_ref().map(|x| x.unwrap_all_muts()),
                        Some(&TagInfo::IgnoreInvalidTypeCheck),
                        span,
                    )?;
                }

                AstNode::call(
                    span,
                    AstNode::member(span, *channel, "send"),
                    vec![CallArg::Value(*value)],
                )
                .lower(env, scope, span, Some(MirDataType::Bool))
            }
            AstEmit::Scope { value, label } => {
                let mut label = label
                    .and_then(|label| {
                        env.resolve(scope, &label, ResolutionOptions::default().with_dollar())
                            .ok()
                    })
                    .map(|x| x.unwrap_dollar());

                let (target_scope, result_target, is_function_body) = if let Some(x) = label
                    .and_then(|label| {
                        env.scoping
                            .scope_stack
                            .iter()
                            .rev()
                            .find(|ctx| ctx.label.as_ref().is_some_and(|x| x == &label))
                    })
                    .or_else(|| env.scoping.scope_stack.last())
                {
                    label = label.or(x.label);

                    (Some(x.scope_id), x.result_target, x.is_function_body)
                } else {
                    (None, None, false)
                };

                let mut lst = Vec::new();

                if let Some(target_scope) = target_scope {
                    let chain_defers = env.scoping.collect_defers_until(scope, Some(target_scope));

                    for x in chain_defers {
                        lst.push(x.lower_or_empty(env, scope, span, None));
                    }
                } else if let Ok(s) = env.scoping.scope_or_err(scope) {
                    for x in s.defers.clone() {
                        lst.push(x.lower_or_empty(env, scope, span, None));
                    }
                }

                if is_function_body {
                    for x in env.symbols.function_defers.clone() {
                        let span = x.span;
                        lst.extend(
                            x.lower_or_empty(env, scope, span, None)
                                .nodes_if_no_new_scope(),
                        );
                    }
                }

                if lst.is_empty() && result_target.is_none() {
                    Ok(MiddleNode {
                        node_type: MiddleNodeType::Emit(MirEmit {
                            value: Box::new(value.lower(env, scope, span, data_type)?),
                        }),
                        span,
                    })
                } else {
                    let identifier = {
                        let value_ident = env.context.get_temp("emit_value");
                        let data_type = data_type.or_else(|| value.type_of(env, scope, span));

                        let value_key = env.register_variable(
                            scope,
                            Ustr::from(&value_ident),
                            data_type.clone().expect("Failed to get data type"),
                            VarType::Immutable,
                        )?;

                        lst.insert(
                            0,
                            AstNode::new(
                                span,
                                AstNodeType::VariableDeclaration(AstDeclaration {
                                    var_type: VarType::Immutable,
                                    identifier: PotentialDollarIdentifier::new(span, value_ident),
                                    value,
                                    data_type: data_type
                                        .clone()
                                        .map(ParserDataType::from)
                                        .unwrap_or(ParserDataType::auto(span)),
                                    declared: true,
                                }),
                            )
                            .lower_or_empty(env, scope, span, data_type),
                        );

                        value_key
                    };

                    let mut assigned_result = false;

                    let value = MiddleNode::new(
                        MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                            body: lst
                                .into_iter()
                                .chain(std::iter::once(
                                    if let Some(target) = result_target.as_ref() {
                                        assigned_result = true;
                                        AstNode::assign(
                                            span,
                                            AstNode::identifier(span, target),
                                            AstNode::call(
                                                span,
                                                AstNode::identifier(span, "some"),
                                                vec![CallArg::Value(AstNode {
                                                    node_type: AstNodeType::MoveExpression(
                                                        AstMove {
                                                            value: Box::new(AstNode::identifier(
                                                                span,
                                                                identifier.name(),
                                                            )),
                                                        },
                                                    ),
                                                    span,
                                                })],
                                            ),
                                        )
                                        .lower_or_empty(env, scope, span, None)
                                    } else {
                                        MiddleNode {
                                            node_type: MiddleNodeType::Emit(MirEmit {
                                                value: Box::new(MiddleNode {
                                                    node_type: MiddleNodeType::Move(MirMove {
                                                        identifier,
                                                    }),
                                                    span,
                                                }),
                                            }),
                                            span,
                                        }
                                    },
                                ))
                                .chain(assigned_result.then(|| {
                                    MiddleNode::new(
                                        MiddleNodeType::Break(MirBreak {
                                            to_loop: false,
                                            label,
                                        }),
                                        span,
                                    )
                                }))
                                .collect(),
                            label: None,
                            create_new_scope: false,
                            is_temp: true,
                            function_body: false,
                            scope_id: scope,
                        }),
                        span,
                    );

                    if assigned_result {
                        Ok(value)
                    } else {
                        Ok(MiddleNode {
                            node_type: MiddleNodeType::Emit(MirEmit {
                                value: Box::new(value),
                            }),
                            span,
                        })
                    }
                }
            }
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        match self {
            AstEmit::Scope { value, .. } => value.type_of(env, scope, span),
            _ => Some(MirDataType::Bool),
        }
    }
}

// Make this transform an AstNode which gets lowered to a MiddleNode once fully built
impl MirLowering for AstBreak {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        Ok(MiddleNode {
            node_type: {
                let mut lst = Vec::new();

                let mut label = self.label.as_ref().and_then(|l| {
                    env.resolve(scope, l, ResolutionOptions::default().with_dollar())
                        .ok()
                        .map(|x| x.unwrap_dollar())
                });

                let (result_target, target_scope, data_type) = {
                    let target_ctx = if self.label.is_some() {
                        env.scoping.loop_stack.iter().rev().find(|ctx| {
                            label
                                .as_ref()
                                .is_some_and(|l| ctx.label.as_ref().is_some_and(|x| x == l))
                        })
                    } else {
                        env.scoping.loop_stack.last()
                    };

                    label = label.or_else(|| target_ctx.and_then(|x| x.label));

                    (
                        target_ctx.and_then(|ctx| ctx.result_target),
                        target_ctx.map(|ctx| ctx.scope_id),
                        target_ctx.and_then(|ctx| ctx.data_type.clone()),
                    )
                };

                if let Some(break_value) = &self.value {
                    let expected_type = data_type.clone().map(|x| x.unwrap_one_option());
                    let value_type = break_value.type_of(env, scope, span);

                    env.compare_types_ref(expected_type.as_ref(), value_type.as_ref(), None, span)?;
                }

                let value = self
                    .value
                    .map(|v| v.lower_or_empty(env, scope, span, data_type));

                if value.is_some()
                    && let Some(result_target) = result_target
                    && let Some(value) = value
                {
                    let value = AstNode::call(
                        span,
                        AstNode::identifier(span, "some"),
                        vec![CallArg::Value(value.into())],
                    );

                    lst.push(
                        AstNode::assign(span, AstNode::identifier(span, result_target), value)
                            .lower_or_empty(env, scope, span, None),
                    );
                }

                if let Some(target_scope) = target_scope {
                    let chain_defers = env.scoping.collect_defers_until(scope, Some(target_scope));

                    for x in chain_defers {
                        lst.push(x.lower_or_empty(env, scope, span, None));
                    }
                } else if let Ok(s) = env.scoping.scope_or_err(scope) {
                    for x in s.defers.clone() {
                        lst.push(x.lower_or_empty(env, scope, span, None));
                    }
                }

                let break_node = MiddleNode::new(
                    MiddleNodeType::Break(MirBreak {
                        to_loop: true,
                        label,
                    }),
                    span,
                );

                if lst.is_empty() {
                    return Ok(MiddleNode::new(break_node.node_type, span));
                }

                lst.push(break_node);

                MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                    body: lst.into_boxed_slice(),
                    label: None,
                    create_new_scope: false,
                    function_body: false,
                    is_temp: true,
                    scope_id: scope,
                })
            },
            span,
        })
    }
}

impl MirLowering for AstDefer {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if self.function {
            env.symbols.function_defers.push(*self.value);
        } else {
            let scope_data = env.scoping.scope_mut_or_err(scope)?;
            scope_data.defers.push(*self.value);
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::EmptyLine,
            span,
        })
    }
}

impl MirLowering for AstTry {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let resolved_type = self.value.type_of(env, scope, span);

        let is_option = resolved_type
            .as_ref()
            .is_some_and(|x| x.unwrap_all_muts().is_option());

        let (function_err_type, function_is_null) = {
            match env.scoping.return_type_stack.last() {
                Some(x) => (
                    match x {
                        MirDataType::Result { err, .. } => Some(*err.clone()),
                        _ => None,
                    },
                    x.is_null(),
                ),
                None => (None, false),
            }
        };

        let enum_arm = |variant: &str, name: Option<PotentialDollarIdentifier>, body| {
            (
                MatchArmType::Enum {
                    value: ParserText::from(variant.to_string()).into(),
                    pattern: name.map(|name| {
                        Box::new(MatchArmType::Let {
                            var_type: VarType::Immutable,
                            name,
                        })
                    }),
                },
                Vec::new(),
                Box::new(body),
            )
        };

        let wildcard_arm = |body: AstNode| {
            (
                MatchArmType::Wildcard(EqSpan(body.span)),
                Vec::new(),
                Box::new(body),
            )
        };

        let return_call = |name: &str, args: Vec<CallArg>| {
            AstNode::new_temp_scope(vec![AstNode::ret(AstNode::call(
                span,
                AstNode::identifier(span, name),
                args,
            ))])
        };

        let emit_call = |name: &str, args: Vec<CallArg>| {
            AstNode::new_temp_scope(vec![
                AstNode::call(span, AstNode::identifier(span, name), args).emit(),
            ])
        };

        match self.try_type {
            TryType::Normal => AstNode {
                node_type: AstNodeType::MatchStatement(AstMatch {
                    value: Some(self.value),
                    body: if is_option {
                        let ok_name = env.context.get_temp("anon_ok_value");

                        let ok_arm = enum_arm(
                            "Some",
                            Some(ParserText::from(ok_name.to_string()).into()),
                            AstNode::new_temp_scope(vec![
                                AstNode::identifier(span, ok_name).emit(),
                            ]),
                        );

                        let err_arm = if let Some(catch) = self.catch {
                            wildcard_arm(*catch.body)
                        } else if function_is_null {
                            wildcard_arm(AstNode::new(
                                span,
                                AstNodeType::Return(AstReturn { value: None }),
                            ))
                        } else {
                            wildcard_arm(AstNode::ret(AstNode::identifier(span, "none")))
                        };

                        MatchBody {
                            values: vec![ok_arm, err_arm],
                        }
                    } else {
                        let ok_name = env.context.get_temp("anon_ok_value");

                        let ok_arm = enum_arm(
                            "Ok",
                            Some(ParserText::from(ok_name.to_string()).into()),
                            AstNode::new_temp_scope(vec![
                                AstNode::identifier(span, ok_name).emit(),
                            ]),
                        );

                        let err_arm = if let Some(catch) = self.catch {
                            enum_arm("Err", catch.name, *catch.body)
                        } else if function_is_null {
                            wildcard_arm(AstNode::new(
                                span,
                                AstNodeType::Return(AstReturn { value: None }),
                            ))
                        } else if let Some(err_type) = function_err_type {
                            let name = env.context.get_temp("anon_err_value");

                            let value = if err_type.is_dyn() {
                                AstNode::identifier(span, &name)
                            } else {
                                AstNode::as_or_panic(
                                    span,
                                    AstNode::identifier(span, &name),
                                    ParserDataType::from(err_type),
                                )
                            };

                            enum_arm(
                                "Err",
                                Some(ParserText::from(name.to_string()).into()),
                                return_call("err", vec![CallArg::Value(value)]),
                            )
                        } else {
                            enum_arm("Err", None, AstNode::ret(AstNode::identifier(span, "none")))
                        };

                        MatchBody {
                            values: vec![ok_arm, err_arm],
                        }
                    },
                }),
                span,
            }
            .lower(env, scope, span, data_type),
            TryType::Option => {
                if is_option {
                    self.value.lower(env, scope, span, data_type)
                } else {
                    let ok_name = env.context.get_temp("anon_ok_value");

                    let ok_arm = enum_arm(
                        "Ok",
                        Some(ParserText::from(ok_name.to_string()).into()),
                        emit_call(
                            "some",
                            vec![CallArg::Value(AstNode::identifier(span, ok_name))],
                        ),
                    );

                    let err_arm = enum_arm(
                        "Err",
                        None,
                        AstNode::new_temp_scope(vec![AstNode::identifier(span, "none").emit()]),
                    );

                    AstNode {
                        node_type: AstNodeType::MatchStatement(AstMatch {
                            value: Some(self.value),
                            body: MatchBody {
                                values: vec![ok_arm, err_arm],
                            },
                        }),
                        span,
                    }
                    .lower(env, scope, span, data_type)
                }
            }
            TryType::Result => {
                let ok_name = env.context.get_temp("anon_ok_value");
                let err_name = env.context.get_temp("anon_err_value");

                if is_option {
                    let ok_arm_some = enum_arm(
                        "Some",
                        Some(ParserText::from(ok_name.to_string()).into()),
                        emit_call(
                            "ok",
                            vec![CallArg::Value(AstNode::identifier(span, ok_name))],
                        ),
                    );

                    let err_arm_none = if let Some(ref catch) = self.catch {
                        wildcard_arm(emit_call("err", vec![CallArg::Value(*catch.body.clone())]))
                    } else {
                        wildcard_arm(emit_call("err", vec![CallArg::Value(AstNode::null(span))]))
                    };

                    AstNode {
                        node_type: AstNodeType::MatchStatement(AstMatch {
                            value: Some(self.value),
                            body: MatchBody {
                                values: vec![ok_arm_some, err_arm_none],
                            },
                        }),
                        span,
                    }
                    .lower(env, scope, span, data_type)
                } else {
                    let ok_arm_ok = enum_arm(
                        "Ok",
                        Some(ParserText::from(ok_name.to_string()).into()),
                        emit_call(
                            "ok",
                            vec![CallArg::Value(AstNode::identifier(span, ok_name))],
                        ),
                    );

                    let err_arm_err = if let Some(ref catch) = self.catch {
                        enum_arm(
                            "Err",
                            Some(ParserText::from(err_name.to_string()).into()),
                            emit_call("err", vec![CallArg::Value(*catch.body.clone())]),
                        )
                    } else {
                        enum_arm(
                            "Err",
                            Some(ParserText::from(err_name.to_string()).into()),
                            emit_call(
                                "err",
                                vec![CallArg::Value(AstNode::identifier(span, err_name))],
                            ),
                        )
                    };

                    AstNode {
                        node_type: AstNodeType::MatchStatement(AstMatch {
                            value: Some(self.value),
                            body: MatchBody {
                                values: vec![ok_arm_ok, err_arm_err],
                            },
                        }),
                        span,
                    }
                    .lower(env, scope, span, data_type)
                }
            }
            TryType::Panic => {
                let ok_name = env.context.get_temp("anon_ok_value");

                let ok_arm = if is_option {
                    enum_arm(
                        "Some",
                        Some(ParserText::from(ok_name.to_string()).into()),
                        AstNode::new_temp_scope(vec![AstNode::identifier(span, ok_name).emit()]),
                    )
                } else {
                    enum_arm(
                        "Ok",
                        Some(ParserText::from(ok_name.to_string()).into()),
                        AstNode::new_temp_scope(vec![AstNode::identifier(span, ok_name).emit()]),
                    )
                };

                let panic_arm = if let Some(catch) = self.catch {
                    if is_option {
                        wildcard_arm(AstNode::call(
                            span,
                            AstNode::identifier(span, "panic"),
                            vec![CallArg::Value(*catch.body)],
                        ))
                    } else {
                        let err_name = env.context.get_temp("anon_err_value");
                        enum_arm(
                            "Err",
                            Some(ParserText::from(err_name.to_string()).into()),
                            AstNode::call(
                                span,
                                AstNode::identifier(span, "panic"),
                                vec![CallArg::Value(*catch.body)],
                            ),
                        )
                    }
                } else {
                    if is_option {
                        wildcard_arm(AstNode::call(
                            span,
                            AstNode::identifier(span, "panic"),
                            Vec::new(),
                        ))
                    } else {
                        let err_name = env.context.get_temp("anon_err_value");
                        enum_arm(
                            "Err",
                            Some(ParserText::from(err_name.to_string()).into()),
                            AstNode::call(span, AstNode::identifier(span, "panic"), Vec::new()),
                        )
                    }
                };

                AstNode {
                    node_type: AstNodeType::MatchStatement(AstMatch {
                        value: Some(self.value),
                        body: MatchBody {
                            values: vec![ok_arm, panic_arm],
                        },
                    }),
                    span,
                }
                .lower(env, scope, span, data_type)
            }
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        let value_type = self.value.type_of(env, scope, span);

        let (value_type, is_mutable) = match value_type {
            Some(MirDataType::Mut(inner)) => (Some(*inner), true),
            other => (other, false),
        };

        let wrap_type_in_ref = |ty: MirDataType| {
            if is_mutable {
                MirDataType::Mut(Box::new(ty))
            } else {
                ty
            }
        };

        match self.try_type {
            TryType::Normal => match value_type {
                Some(MirDataType::Result { ok: x, err: _ }) | Some(MirDataType::Option(x)) => {
                    Some(wrap_type_in_ref(*x))
                }
                x => x.map(wrap_type_in_ref),
            },
            TryType::Option => match value_type {
                Some(MirDataType::Result { ok, .. }) => Some(MirDataType::Option(ok)),
                Some(opt @ MirDataType::Option(_)) => Some(wrap_type_in_ref(opt)),
                _ => None,
            },
            TryType::Result => match value_type {
                Some(MirDataType::Option(ok)) => Some(MirDataType::Result {
                    ok,
                    err: Box::new(MirDataType::Dynamic),
                }),
                Some(MirDataType::Result { ok, .. }) => Some(MirDataType::Result {
                    ok,
                    err: Box::new(MirDataType::Dynamic),
                }),
                _ => None,
            },
            TryType::Panic => match value_type {
                Some(MirDataType::Result { ok, .. }) | Some(MirDataType::Option(ok)) => {
                    Some(wrap_type_in_ref(*ok))
                }
                x => x.map(wrap_type_in_ref),
            },
        }
    }
}

impl MirLowering for AstContinue {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        Ok(MiddleNode {
            node_type: {
                let mut lst = Vec::new();

                let label_text = self.label.as_ref().and_then(|l| {
                    env.resolve(scope, l, ResolutionOptions::default().with_dollar())
                        .map(|x| x.unwrap_dollar())
                        .ok()
                });

                let continue_ctx = if self.label.is_some() {
                    env.scoping
                        .loop_stack
                        .iter()
                        .rev()
                        .find(|ctx| {
                            label_text
                                .as_ref()
                                .is_some_and(|l| ctx.label.as_deref() == Some(l.as_str()))
                        })
                        .cloned()
                } else {
                    env.scoping.loop_stack.last().cloned()
                };

                if let Some(ctx) = continue_ctx.as_ref() {
                    let chain_defers = env.scoping.collect_defers_until(scope, Some(ctx.scope_id));

                    for x in chain_defers {
                        lst.push(x.lower_or_empty(env, scope, span, None));
                    }
                } else if let Ok(s) = env.scoping.scope_or_err(scope) {
                    for x in s.defers.clone() {
                        lst.push(x.lower_or_empty(env, scope, span, None));
                    }
                }

                if let Some(ctx) = continue_ctx.clone()
                    && let Some(inject) = ctx.continue_inject.clone()
                {
                    lst.push(inject.lower_or_empty(env, scope, span, None));
                }

                let cont_node = MiddleNode::new(
                    MiddleNodeType::Continue(MirContinue { label: label_text }),
                    span,
                );

                if lst.is_empty() {
                    return Ok(MiddleNode::new(cont_node.node_type, span));
                }

                lst.push(cont_node);

                MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                    body: lst.into_boxed_slice(),
                    label: None,
                    create_new_scope: false,
                    is_temp: true,
                    function_body: false,
                    scope_id: scope,
                })
            },
            span,
        })
    }
}

fn named_call_arg<'a>(node: &'a AstNode, name: &str) -> Option<&'a AstNode> {
    let AstNodeType::CallExpression(call) = &node.node_type else {
        return None;
    };

    if !call.caller.is_identifier(name) {
        return None;
    }

    match call.args.first()? {
        CallArg::Value(arg) => Some(arg),
        _ => None,
    }
}

fn named_call_arg_mut<'a>(node: &'a mut AstNode, name: &str) -> Option<&'a mut AstNode> {
    let AstNodeType::CallExpression(call) = &mut node.node_type else {
        return None;
    };

    if !call.caller.is_identifier(name) {
        return None;
    }

    match call.args.first_mut()? {
        CallArg::Value(arg) => Some(arg),
        _ => None,
    }
}

impl MiddleEnvironment {
    fn error_source_type(
        &mut self,
        scope: ScopeId,
        node: &AstNode,
        span: Span,
    ) -> Option<MirDataType> {
        if let Some(ty) = node.type_of(self, scope, span) {
            let ty = ty.unwrap_all_muts();

            if !ty.is_dyn() {
                return Some(ty.clone());
            }
        }

        let type_key = match &node.node_type {
            AstNodeType::EnumExpression(e) => e
                .identifier
                .as_ref()
                .and_then(|ident| self.resolve_type_key(scope, ident)),
            AstNodeType::FieldAccess(f) => match &f.base.node_type {
                AstNodeType::Identifier(id) => self.resolve_type_key(scope, &id.value),
                _ => None,
            },
            _ => None,
        }?;

        Some(MirDataType::object(type_key))
    }

    fn inferred_error_contribution(
        &mut self,
        scope: ScopeId,
        value: &AstNode,
        span: Span,
    ) -> Option<MirDataType> {
        if let Some(arg) = named_call_arg(value, "err")
            && let Some(ty) = self.error_source_type(scope, arg, span)
        {
            return Some(ty);
        }

        value
            .type_of(self, scope, span)
            .and_then(|ty| match ty.unwrap_all_muts() {
                MirDataType::Result { err, .. } if !err.is_dyn() => Some((**err).clone()),
                MirDataType::Result { .. } if !is_ok_only_expr(value) => Some(MirDataType::Dynamic),
                _ => None,
            })
    }
}

fn is_ok_only_expr(node: &AstNode) -> bool {
    match &node.node_type {
        AstNodeType::Null => true,
        AstNodeType::Identifier(id) => id.value.get_ident().text() == "none",
        _ => node.is_named_call("ok") || node.is_named_call("some"),
    }
}

impl MirLowering for AstReturn {
    #[instrument(skip_all)]
    fn lower(
        mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        Ok(MiddleNode {
            node_type: MiddleNodeType::Return(MirReturn {
                value: {
                    let mut node_ty = None;

                    if env.context.in_generator {
                        match &self.value {
                            Some(value) if !value.is_none() => {
                                node_ty = value.type_of(env, scope, span);

                                if node_ty.as_ref().is_none_or(|x| !x.is_gen())
                                    && let Some(value) = self.value
                                {
                                    return AstNode::call(
                                        span,
                                        AstNode::identifier(span, "gen_suspend"),
                                        vec![CallArg::Value(*value)],
                                    )
                                    .lower(env, scope, span, data_type);
                                }
                            }
                            None => {
                                self.value = Some(Box::new(AstNode::identifier(span, "none")));
                                return self.lower(env, scope, span, data_type);
                            }
                            _ => {}
                        }
                    }

                    let mut data_type = None;

                    let err = env
                        .function_stack
                        .last()
                        .and_then(|frame| frame.inferred_err())
                        .cloned();

                    if let Some(err) = err
                        && let MirDataType::Struct {
                            identifier: set_key,
                            ..
                        } = err.unwrap_all_muts()
                    {
                        let members = env.error_set_members(set_key).unwrap_or_default();

                        let should_widen = !members.is_empty()
                            && self.value.as_ref().is_some_and(|value| {
                                named_call_arg(value, "err").is_some_and(|arg| {
                                    env.error_source_type(scope, arg, span)
                                        .and_then(|ty| env.error_set_key(ty.unwrap_all_muts()))
                                        .is_some_and(|key| {
                                            members.contains(&key) && key != *set_key
                                        })
                                })
                            });

                        if should_widen
                            && let Some(value) = self.value.as_mut()
                            && let Some(arg) = named_call_arg_mut(value, "err")
                        {
                            let inner = arg.clone();
                            *arg = AstNode::as_or_panic(span, inner, ParserDataType::from(err));
                        }
                    }

                    let should_record_err = env
                        .function_stack
                        .last()
                        .is_some_and(|frame| frame.is_recording());

                    if should_record_err && let Some(value) = &self.value {
                        let contribution = env.inferred_error_contribution(scope, value, span);

                        if let Some(contribution) = contribution
                            && let Some(InferredErrorFrame::Recording { contributions }) =
                                env.function_stack.last_mut()
                        {
                            contributions.push(contribution);
                        }
                    }

                    if !env.tagging.tag_info.contains(&TagInfo::IgnoreInvalidReturn) {
                        if let Some(ret_ty) = env.scoping.return_type_stack.last().cloned() {
                            let mut node_ty = node_ty.unwrap_or_else(|| {
                                if let Some(value) = &self.value {
                                    if let Some(x) = value.type_of(env, scope, span) {
                                        x.key()
                                    } else {
                                        MirDataType::Dynamic
                                    }
                                } else {
                                    MirDataType::Null
                                }
                            });

                            let ret_ty = if let Some(x) = ret_ty.get_gen()
                                && !node_ty.is_gen()
                            {
                                x
                            } else {
                                ret_ty
                            };

                            let is_inferred = env
                                .function_stack
                                .last()
                                .is_some_and(|frame| frame.is_inferred());

                            let mut type_matches = if is_inferred {
                                match (node_ty.unwrap_all_muts(), ret_ty.unwrap_all_muts()) {
                                    (
                                        MirDataType::Result { ok: a, .. },
                                        MirDataType::Result { ok: b, .. },
                                    ) => a.loose_eq(b),
                                    _ => node_ty.loose_eq(&ret_ty),
                                }
                            } else {
                                node_ty.loose_eq(&ret_ty)
                            };

                            if !type_matches
                                && let (
                                    MirDataType::Result {
                                        ok: node_ok,
                                        err: node_err,
                                    },
                                    MirDataType::Result {
                                        ok: ret_ok,
                                        err: ret_err,
                                    },
                                ) = (node_ty.unwrap_all_muts(), ret_ty.unwrap_all_muts())
                                && node_ok.loose_eq(ret_ok)
                                && !node_err.loose_eq(ret_err)
                                && self.value.is_some()
                            {
                                let value = self.value.take().expect("checked is_some");

                                self.value = Some(Box::new(AstNode::as_or_panic(
                                    span,
                                    *value,
                                    ParserDataType::from(ret_ty.clone()),
                                )));

                                node_ty = ret_ty.clone();
                                type_matches = true;
                            }

                            if !type_matches {
                                return Err(env.context.err_at_span(
                                    span,
                                    MiddleErr::InvalidReturnType {
                                        expected: Box::new(ret_ty),
                                        found: Box::new(node_ty),
                                    },
                                ));
                            }

                            data_type = Some(ret_ty);
                        } else {
                            return Err(env
                                .context
                                .err_at_span(span, MiddleErr::ReturnOutOfFunction));
                        }
                    }

                    let mut lst: Vec<MiddleNode> = env
                        .scoping
                        .collect_defers_until(scope, None)
                        .into_iter()
                        .chain(env.symbols.function_defers.clone().into_iter())
                        .map(|x| x.lower_or_empty(env, scope, span, None))
                        .collect();

                    if lst.is_empty() {
                        self.value
                            .map(|x| x.lower_or_empty(env, scope, span, data_type))
                            .map(Box::new)
                    } else {
                        let value = if let Some(value) = self.value {
                            let value_ident = env.context.get_temp("return_value");
                            data_type = data_type.or_else(|| value.type_of(env, scope, span));

                            let value_key = env.register_variable(
                                scope,
                                Ustr::from(&value_ident),
                                data_type.clone().expect("Failed to get data type"),
                                VarType::Immutable,
                            )?;

                            lst.insert(
                                0,
                                AstNode::new(
                                    span,
                                    AstNodeType::VariableDeclaration(AstDeclaration {
                                        var_type: VarType::Immutable,
                                        identifier: PotentialDollarIdentifier::new(
                                            span,
                                            value_ident,
                                        ),
                                        value,
                                        data_type: data_type
                                            .clone()
                                            .map(ParserDataType::from)
                                            .unwrap_or(ParserDataType::auto(span)),
                                        declared: true,
                                    }),
                                )
                                .lower_or_empty(env, scope, span, data_type),
                            );

                            Some(value_key)
                        } else {
                            None
                        };

                        Some(Box::new(MiddleNode::new(
                            MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                                body: lst
                                    .into_iter()
                                    .chain(value.map(|identifier| MiddleNode {
                                        node_type: MiddleNodeType::Emit(MirEmit {
                                            value: Box::new(MiddleNode {
                                                node_type: MiddleNodeType::Move(MirMove {
                                                    identifier,
                                                }),
                                                span,
                                            }),
                                        }),
                                        span,
                                    }))
                                    .collect(),
                                label: None,
                                create_new_scope: false,
                                is_temp: true,
                                function_body: false,
                                scope_id: scope,
                            }),
                            span,
                        )))
                    }
                },
            }),
            span,
        })
    }
}

// TODO Probably rewrite it to be more iterator heavy
impl MirLowering for AstPipe {
    #[instrument(skip_all)]
    fn lower(
        mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if self.values.is_empty() {
            return Ok(MiddleNode::new(MiddleNodeType::EmptyLine, span));
        }

        let mut value = self.values.remove(0).into();
        let mut prior_mappings = UstrMap::default();

        let is_callable_point = |env: &mut MiddleEnvironment, point: &PipeSegment| {
            if let AstNodeType::Identifier(id) = &point.get_node().node_type
                && let Ok(resolved) = env.resolve(scope, &id.value, ResolutionOptions::idents())
                && env
                    .symbols
                    .variables
                    .get(&resolved.unwrap_variable())
                    .is_some_and(|var| var.data_type.is_callable())
            {
                return true;
            }

            point
                .get_node()
                .type_of(env, scope, span)
                .map(|x| x.unwrap_all_muts().is_callable())
                .unwrap_or_default()
        };

        let get_mapping =
            |env: &MiddleEnvironment, key: &Ustr| -> Result<Option<VariableKey>, MiddleErr> {
                Ok(env.scoping.scope_or_err(scope)?.mappings.get(key).cloned())
            };

        let restore_mapping = |env: &mut MiddleEnvironment,
                               key: Ustr,
                               value: Option<VariableKey>|
         -> Result<(), MiddleErr> {
            let scope_ref = env.scoping.scope_mut_or_err(scope)?;
            if let Some(v) = value {
                scope_ref.mappings.insert(key, v);
            } else {
                scope_ref.mappings.remove(&key);
            }
            Ok(())
        };

        prior_mappings.insert(Ustr::from("$"), get_mapping(env, &Ustr::from("$"))?);

        let mut idx = 0usize;
        while idx < self.values.len() {
            let point = self.values[idx].clone();
            let next_point = self.values.get(idx + 1).cloned();
            let point_callable = is_callable_point(env, &point);
            let point_is_identifier =
                matches!(point.get_node().node_type, AstNodeType::Identifier(_));

            if !point.is_named()
                && !point.get_node().node_type.is_call()
                && !point_callable
                && let Some(next) = next_point
                && !next.is_named()
                && !next.get_node().node_type.is_call()
                && is_callable_point(env, &next)
            {
                value = AstNode::call(
                    span,
                    next.into(),
                    vec![CallArg::Value(value), CallArg::Value(point.into())],
                );
                idx += 2;
                continue;
            }

            match point_callable || point_is_identifier {
                true if !point.is_named() && !point.get_node().node_type.is_call() => {
                    value = AstNode::call(span, point.into(), vec![CallArg::Value(value)])
                }
                _ => {
                    let keep_scope = point.is_named();
                    let var_dec = match &point {
                        PipeSegment::Named { identifier, .. } => {
                            let ident = env
                                .resolve(
                                    scope,
                                    identifier,
                                    ResolutionOptions::default().with_dollar(),
                                )?
                                .unwrap_dollar();

                            prior_mappings.insert(ident, get_mapping(env, &ident)?);

                            AstNode::new(
                                span,
                                AstNodeType::VariableDeclaration(AstDeclaration {
                                    var_type: VarType::Mutable,
                                    identifier: PotentialDollarIdentifier::new(span, ident),
                                    value: Box::new(value),
                                    data_type: ParserDataType::auto(span),
                                    declared: false,
                                }),
                            )
                        }
                        _ => AstNode::new(
                            span,
                            AstNodeType::VariableDeclaration(AstDeclaration {
                                var_type: VarType::Mutable,
                                identifier: ParserText::from("$".to_string()).into(),
                                value: Box::new(value),
                                data_type: ParserDataType::auto(span),
                                declared: false,
                            }),
                        ),
                    };

                    let point: AstNode = point.into();
                    value = match point.node_type {
                        AstNodeType::ScopeDeclaration(AstScopeDef {
                            mut body,
                            named: None,
                            is_temp,
                            create_new_scope: _,
                            define,
                            is_function_body,
                        }) => {
                            body.insert(0, var_dec);

                            AstNode {
                                node_type: AstNodeType::ScopeDeclaration(AstScopeDef {
                                    body,
                                    named: None,
                                    is_temp,
                                    create_new_scope: !keep_scope,
                                    is_function_body,
                                    define,
                                }),
                                ..point
                            }
                        }
                        _ => AstNode::new(
                            span,
                            AstNodeType::ScopeDeclaration(AstScopeDef {
                                body: vec![var_dec, point],
                                named: None,
                                is_temp: true,
                                create_new_scope: !keep_scope,

                                is_function_body: false,
                                define: false,
                            }),
                        ),
                    }
                }
            }
            idx += 1;
        }

        for (k, v) in prior_mappings {
            restore_mapping(env, k, v)?;
        }

        value.lower(env, scope, span, data_type)
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        let mut iter = self.values.iter();
        let first = iter.next()?;
        let mut current = first.get_node().type_of(env, scope, span)?;

        let mut idx = 1usize;
        while idx < self.values.len() {
            let point = &self.values[idx];
            let point_ty = point.get_node().type_of(env, scope, span);
            let point_callable = point_ty.as_ref().is_some_and(|ty| {
                ty.is_callable() && !point.is_named() && !point.get_node().node_type.is_call()
            });

            if !point_callable && let Some(next) = self.values.get(idx + 1) {
                let next_ty = next.get_node().type_of(env, scope, span);
                let next_callable = next_ty.as_ref().is_some_and(|ty| {
                    ty.is_callable() && !next.is_named() && !next.get_node().node_type.is_call()
                });

                if next_callable {
                    current = next_ty
                        .and_then(|x| x.apply_callable())
                        .unwrap_or(MirDataType::Null);
                    idx += 2;
                    continue;
                }
            }

            current = if point_callable {
                point_ty
                    .and_then(|x| x.apply_callable())
                    .unwrap_or(MirDataType::Null)
            } else {
                point_ty.unwrap_or(MirDataType::Null)
            };
            idx += 1;
        }

        Some(current)
    }
}
