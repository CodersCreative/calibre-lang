use crate::{
    ast::{MiddleNode, MiddleNodeType, MirList, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::resolve::ResolutionOptions,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        binary::BinaryOperator,
        comparison::BooleanOperator,
        idents::{ParserText, PotentialDollarIdentifier},
        nodes::{
            AstNode, AstNodeType, IdentifierOrDestructure, VarType,
            assignment::AstAssignment,
            binary::{AstBinary, AstBoolean},
            conditionals::{AstIf, IfComparisonType},
            declaration::AstDeclaration,
            flow::{AstBreak, AstContinue},
            functions::CallArg,
            lists::AstList,
            loops::{AstIter, AstLoop, LoopType},
            matching::{AstMatch, MatchArmType, MatchBody},
            spawn::AstSpawn,
        },
        types::{ParserDataType, ParserInnerType},
    },
};
use tracing::instrument;

pub fn transform_spawn_iter(
    span: Span,
    data_type: ParserDataType,
    map: AstNode,
    loop_type: Box<LoopType>,
    conditionals: Vec<AstNode>,
    until: Option<Box<AstNode>>,
) -> AstNode {
    let chan_ident: PotentialDollarIdentifier =
        ParserText::from(String::from("anon_iter_chan")).into();

    let wg_ident: PotentialDollarIdentifier = ParserText::from(String::from("anon_iter_wg")).into();

    let list_ident: PotentialDollarIdentifier =
        ParserText::from(String::from("anon_iter_list")).into();
    let item_ident: PotentialDollarIdentifier =
        ParserText::from(String::from("anon_iter_item")).into();
    let value_ident: PotentialDollarIdentifier =
        ParserText::from(String::from("anon_iter_value")).into();

    let list_ident_node = AstNode::identifier(span, &list_ident);

    let mut spawned_loop_items: Vec<AstNode> = conditionals
        .into_iter()
        .map(|condition| {
            AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(condition)),
                    then: Box::new(AstNode::new(span, AstNodeType::EmptyLine)),
                    otherwise: Some(Box::new(AstNode::new(
                        span,
                        AstNodeType::Continue(AstContinue { label: None }),
                    ))),
                }),
            )
        })
        .collect();

    spawned_loop_items.push(AstNode::new(
        span,
        AstNodeType::VariableDeclaration(AstDeclaration {
            var_type: VarType::Immutable,
            identifier: value_ident.clone(),
            data_type: ParserDataType::auto(span),
            value: Box::new(map),
            declared: false,
        }),
    ));

    spawned_loop_items.push(AstNode::call(
        span,
        AstNode::member(span, AstNode::identifier(span, &chan_ident), "send"),
        vec![CallArg::Value(AstNode::new(
            span,
            AstNodeType::Identifier(value_ident.into()),
        ))],
    ));

    let dispatch_loop = AstNode::new(
        span,
        AstNodeType::LoopDeclaration(AstLoop {
            loop_type,
            until,
            label: None,
            else_body: None,
            body: Box::new(AstNode::new_temp_scope(vec![AstNode::call(
                span,
                AstNode::member(span, AstNode::identifier(span, &wg_ident), "join"),
                vec![CallArg::Value(AstNode::new(
                    span,
                    AstNodeType::Spawn(AstSpawn {
                        items: vec![AstNode::new_temp_scope(spawned_loop_items)],
                        auto_wait: false,
                    }),
                ))],
            )])),
        }),
    );

    let channel_get = AstNode::call(
        span,
        AstNode::member(span, AstNode::identifier(span, &chan_ident), "get"),
        Vec::new(),
    );

    let collect_loop = AstNode::new(
        span,
        AstNodeType::LoopDeclaration(AstLoop {
            loop_type: Box::new(LoopType::Loop),
            until: None,
            label: None,
            else_body: None,
            body: Box::new(AstNode::new_temp_scope(vec![AstNode::new(
                span,
                AstNodeType::MatchStatement(AstMatch {
                    value: Some(Box::new(channel_get)),
                    body: MatchBody {
                        values: vec![
                            (
                                MatchArmType::Enum {
                                    value: ParserText::from(String::from("Some")).into(),
                                    pattern: Some(Box::new(MatchArmType::Let {
                                        var_type: VarType::Immutable,
                                        name: item_ident.clone(),
                                    })),
                                },
                                Vec::new(),
                                Box::new(AstNode::new(
                                    span,
                                    AstNodeType::AssignmentExpression(AstAssignment {
                                        identifier: Box::new(list_ident_node.clone()),
                                        value: Box::new(AstNode::new(
                                            span,
                                            AstNodeType::BinaryExpression(AstBinary {
                                                left: Box::new(list_ident_node.clone()),
                                                right: Box::new(AstNode::new(
                                                    span,
                                                    AstNodeType::Identifier(
                                                        item_ident.clone().into(),
                                                    ),
                                                )),
                                                operator: BinaryOperator::Shl,
                                            }),
                                        )),
                                    }),
                                )),
                            ),
                            (
                                MatchArmType::Wildcard(span),
                                Vec::new(),
                                Box::new(AstNode::new(
                                    span,
                                    AstNodeType::Break(AstBreak {
                                        label: None,
                                        value: None,
                                    }),
                                )),
                            ),
                        ],
                    },
                }),
            )])),
        }),
    );

    let list_type = ParserDataType::new(span, ParserInnerType::List(Box::new(data_type.clone())));

    AstNode::new_temp_scope(vec![
        AstNode::new(
            span,
            AstNodeType::VariableDeclaration(AstDeclaration {
                var_type: VarType::Mutable,
                identifier: chan_ident.clone(),
                data_type: ParserDataType::auto(span),
                value: Box::new(AstNode::call_with_generics(
                    span,
                    AstNode::member(span, AstNode::identifier(span, "Channel"), "new"),
                    vec![data_type.clone()],
                    Vec::new(),
                )),
                declared: false,
            }),
        ),
        AstNode::new(
            span,
            AstNodeType::VariableDeclaration(AstDeclaration {
                var_type: VarType::Mutable,
                identifier: wg_ident.clone(),
                data_type: ParserDataType::object(span, "WaitGroup"),
                value: Box::new(AstNode::call(
                    span,
                    AstNode::member(span, AstNode::identifier(span, "WaitGroup"), "new"),
                    Vec::new(),
                )),
                declared: false,
            }),
        ),
        dispatch_loop,
        AstNode::call(
            span,
            AstNode::member(span, AstNode::identifier(span, &wg_ident), "wait"),
            Vec::new(),
        ),
        AstNode::call(
            span,
            AstNode::member(span, AstNode::identifier(span, &chan_ident), "close"),
            Vec::new(),
        ),
        AstNode::new(
            span,
            AstNodeType::VariableDeclaration(AstDeclaration {
                var_type: VarType::Mutable,
                identifier: list_ident.clone(),
                value: Box::new(AstNode::new(
                    span,
                    AstNodeType::ListLiteral(AstList {
                        data_type: data_type.clone(),
                        values: Vec::new(),
                    }),
                )),
                data_type: list_type.clone(),
                declared: false,
            }),
        ),
        collect_loop,
        list_ident_node,
    ])
}

impl MirLowering for AstIter {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let LoopType::While(x) = &*self.loop_type
            && let Some(condition_type) = x.type_of(env, scope, span)
            && !condition_type.is_bool()
        {
            return AstIter {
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

        let resolved_data_type = match if self.data_type.is_auto() {
            self.map.type_of(env, scope, span).ok_or_else(|| {
                env.context
                    .err_at_span(span, MiddleErr::CannotInferLoopIteratorType)
            })
        } else {
            env.resolve_data_type(scope, &self.data_type, ResolutionOptions::typing())
        } {
            Ok(x) => x,
            Err(e) => {
                if let Some(x) = data_type {
                    match x {
                        MirDataType::List(x) => *x,
                        x => x,
                    }
                } else {
                    return Err(e);
                }
            }
        };

        // Basically optimizing [...; ...] since I recently removed it and [... for _ in ...] is the closest alternative
        if self.conditionals.is_empty()
            && self.until.is_none()
            && !self.spawned
            && let LoopType::For(x, condition) = *self.loop_type.clone()
            && x.text().is_some_and(|x| x == "_")
            && let AstNodeType::IntLiteral(times) = env
                .resolve_macro_constant_or_node(scope, condition)
                .node_type
        {
            let map = self
                .map
                .lower(env, scope, span, Some(resolved_data_type.clone()))?;

            return Ok(MiddleNode {
                node_type: MiddleNodeType::ListLiteral(MirList {
                    data_type: resolved_data_type,
                    values: (0..times.value.value).map(|_| map.clone()).collect(),
                    dimensions: Vec::new(),
                }),
                span,
            });
        }

        let resolved_parser_data_type = ParserDataType::from(resolved_data_type.clone());

        if self.spawned {
            return transform_spawn_iter(
                span,
                resolved_parser_data_type.clone(),
                *self.map,
                self.loop_type,
                self.conditionals,
                self.until,
            )
            .lower(env, scope, span, Some(resolved_data_type.clone()));
        }

        let list_ident = PotentialDollarIdentifier::new(span, env.context.get_temp("iter_list"));
        let list_ident_node = AstNode::identifier(span, &list_ident);

        let list_type = ParserDataType::new(
            span,
            ParserInnerType::List(Box::new(resolved_parser_data_type.clone())),
        );

        let guard = self.conditionals.into_iter().reduce(|left, right| {
            AstNode::new(
                span,
                AstNodeType::BooleanExpression(AstBoolean {
                    left: Box::new(left),
                    right: Box::new(right),
                    operator: BooleanOperator::And,
                }),
            )
        });

        let block = AstNode::new_temp_scope(vec![AstNode::new(
            span,
            AstNodeType::AssignmentExpression(AstAssignment {
                identifier: Box::new(list_ident_node.clone()),
                value: Box::new(AstNode::new(
                    span,
                    AstNodeType::BinaryExpression(AstBinary {
                        left: Box::new(list_ident_node.clone()),
                        right: self.map,
                        operator: BinaryOperator::Shl,
                    }),
                )),
            }),
        )]);

        let block = if let Some(cond) = guard {
            AstNode::new_temp_scope(vec![AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(cond)),
                    then: Box::new(block),
                    otherwise: None,
                }),
            )])
        } else {
            block
        };

        let loop_node = AstNode::new(
            span,
            AstNodeType::LoopDeclaration(AstLoop {
                loop_type: self.loop_type,
                until: self.until,
                label: None,
                else_body: None,
                body: Box::new(block),
            }),
        );

        AstNode::new_temp_scope(vec![
            AstNode::new(
                span,
                AstNodeType::VariableDeclaration(AstDeclaration {
                    var_type: VarType::Mutable,
                    identifier: list_ident.clone(),
                    value: Box::new(AstNode::new(
                        span,
                        AstNodeType::ListLiteral(AstList {
                            data_type: self.data_type,
                            values: Vec::new(),
                        }),
                    )),
                    data_type: list_type,
                    declared: false,
                }),
            ),
            loop_node,
            AstNode::emit(AstNode::identifier(span, list_ident)),
        ])
        .lower(env, scope, span, Some(resolved_data_type))
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        let data_type = MirDataType::List(Box::new(if self.data_type.is_auto() {
            self.map
                .type_of(env, scope, span)
                .ok_or_else(|| {
                    env.context
                        .err_at_span(span, MiddleErr::CannotInferLoopIteratorType)
                })
                .ok()?
        } else {
            env.resolve_data_type(scope, &self.data_type, ResolutionOptions::typing())
                .ok()?
        }));

        if self.spawned {
            Some(MirDataType::Struct {
                identifier: env
                    .resolve(scope, &"Mutex", ResolutionOptions::typing())
                    .ok()?
                    .unwrap_typing(),
                generic_types: vec![data_type],
            })
        } else {
            Some(data_type)
        }
    }
}
