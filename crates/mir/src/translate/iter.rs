use crate::{
    ast::{
        MiddleNode, MiddleNodeType, MirList,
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
        binary::BinaryOperator,
        comparison::BooleanOperator,
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType, IdentifierOrDestructure, VarType,
            binary::{AstBinary, AstBoolean},
            conditionals::{AstIf, IfComparisonType},
            flow::AstContinue,
            functions::CallArg,
            lists::AstList,
            loops::{AstIter, AstLoop, LoopType},
            scopes::AstScopeDef,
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
    auto_wait: bool,
) -> AstNode {
    let list_ident = PotentialDollarIdentifier::new(span, "anon_iter_list");
    let value_ident = PotentialDollarIdentifier::new(span, "anon_iter_value");

    let list_ident_node = AstNode::identifier(span, &list_ident);

    let mut loop_body: Vec<AstNode> = conditionals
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

    let spawn_body = match map.node_type {
        AstNodeType::ScopeDeclaration(AstScopeDef { body, .. }) => body,
        _ => vec![
            AstNode::var_decl(
                span,
                value_ident.clone(),
                VarType::Immutable,
                map,
                ParserDataType::auto(span),
            ),
            AstNode::identifier(span, value_ident).emit(),
        ],
    };

    loop_body.push(AstNode::call(
        span,
        AstNode::member(span, list_ident_node.clone(), "push_back"),
        vec![CallArg::Value(AstNode::new(
            span,
            AstNodeType::Spawn(AstSpawn {
                items: vec![AstNode::new_temp_scope(spawn_body)],
                auto_wait,
            }),
        ))],
    ));

    let dispatch_loop = AstNode::new(
        span,
        AstNodeType::LoopDeclaration(AstLoop {
            loop_type,
            until,
            label: None,
            else_body: None,
            body: Box::new(AstNode::new_temp_scope(loop_body)),
        }),
    );

    let list_type = ParserDataType::new(span, ParserInnerType::List(Box::new(data_type.clone())));

    AstNode::new_temp_scope(vec![
        AstNode::var_decl(
            span,
            list_ident.clone(),
            VarType::Mutable,
            AstNode::new(
                span,
                AstNodeType::ListLiteral(AstList {
                    data_type: data_type.clone(),
                    values: Vec::new(),
                }),
            ),
            list_type,
        ),
        dispatch_loop,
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
            && let Some(times) = env.resolve_int(scope, &condition, 0)
        {
            let map = self
                .map
                .lower(env, scope, span, Some(resolved_data_type.clone()))?;

            return Ok(MiddleNode {
                node_type: MiddleNodeType::ListLiteral(MirList {
                    data_type: resolved_data_type,
                    values: (0..times).map(|_| map.clone()).collect(),
                    dimensions: Vec::new(),
                }),
                span,
            });
        }

        let resolved_parser_data_type = ParserDataType::from(resolved_data_type.clone());

        if self.spawned {
            let spawn_data_type = if self.auto_wait {
                resolved_parser_data_type.clone()
            } else {
                ParserDataType::new(span, ParserInnerType::Dynamic)
            };

            return transform_spawn_iter(
                span,
                spawn_data_type,
                *self.map,
                self.loop_type,
                self.conditionals,
                self.until,
                self.auto_wait,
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

        let block = AstNode::new_temp_scope(vec![AstNode::assign(
            span,
            list_ident_node.clone(),
            AstNode::new(
                span,
                AstNodeType::BinaryExpression(AstBinary {
                    left: Box::new(list_ident_node.clone()),
                    right: self.map,
                    operator: BinaryOperator::Shl,
                }),
            ),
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
            AstNode::var_decl(
                span,
                list_ident.clone(),
                VarType::Mutable,
                AstNode::new(
                    span,
                    AstNodeType::ListLiteral(AstList {
                        data_type: self.data_type,
                        values: Vec::new(),
                    }),
                ),
                list_type,
            ),
            loop_node,
            AstNode::identifier(span, list_ident).emit(),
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
            if self.auto_wait {
                Some(data_type)
            } else {
                let elem = match data_type {
                    MirDataType::List(inner) => *inner,
                    t => t,
                };

                Some(MirDataType::List(Box::new(MirDataType::Template(
                    Box::new(TemplateType::Struct {
                        identifier: env
                            .resolve(scope, &"Task", ResolutionOptions::typing())
                            .ok()?
                            .unwrap_typing(),
                        generic_types: vec![TemplateType::from(&elem)],
                    }),
                ))))
            }
        } else {
            Some(data_type)
        }
    }
}
