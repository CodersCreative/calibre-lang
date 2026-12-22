use crate::{
    ast::{MiddleNode, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::resolve::ResolutionOptions,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        comparison::BooleanOperator,
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType, VarType,
            binary::AstBoolean,
            conditionals::{AstIf, IfComparisonType},
            flow::AstContinue,
            functions::{AstFunction, FunctionHeader},
            generator::AstGenerator,
            loops::{AstLoop, LoopType},
        },
        types::{ParserDataType, ParserInnerType},
    },
};
use tracing::instrument;

impl MirLowering for AstGenerator {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let map_type = self.map.type_of(env, scope, span).map(|x| {
            ParserDataType::new(
                span,
                ParserInnerType::StructWithGenerics {
                    identifier: String::from("gen"),
                    generic_types: vec![x.into()],
                },
            )
        });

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

        let mut loop_body_items = Vec::new();
        let yield_node = self.map.ret();

        if let Some(guard) = guard {
            loop_body_items.push(AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(guard)),
                    then: Box::new(yield_node),
                    otherwise: Some(Box::new(AstNode::new(
                        span,
                        AstNodeType::Continue(AstContinue { label: None }),
                    ))),
                }),
            ));
        } else {
            loop_body_items.push(yield_node);
        }

        let mut prelude = Vec::new();

        let loop_type = match *self.loop_type {
            LoopType::For(ident, value) => {
                let iterable =
                    PotentialDollarIdentifier::new(span, env.context.get_temp("gen_iter"));

                prelude.push(AstNode::var_decl(
                    span,
                    iterable.clone(),
                    VarType::Immutable,
                    value,
                    ParserDataType::auto(span),
                ));

                LoopType::For(ident, AstNode::identifier(span, &iterable))
            }
            x => x,
        };

        let loop_node = AstNode::new(
            span,
            AstNodeType::LoopDeclaration(AstLoop {
                loop_type: Box::new(loop_type),
                body: Box::new(AstNode::new_temp_scope(loop_body_items)),
                until: self.until,
                label: None,
                else_body: None,
            }),
        );

        let data_type = self
            .data_type
            .or_else(|| data_type.map(|x| x.into()))
            .or(map_type)
            .unwrap_or(ParserDataType::new(
                span,
                ParserInnerType::StructWithGenerics {
                    identifier: String::from("gen"),
                    generic_types: vec![ParserDataType::new(span, ParserInnerType::Dynamic)],
                },
            ));

        let call = AstNode::call(
            span,
            AstNode::new(
                span,
                AstNodeType::FunctionDeclaration(AstFunction {
                    header: FunctionHeader {
                        return_type: data_type.clone(),
                        ..Default::default()
                    },
                    body: Box::new(AstNode::new_temp_scope(vec![loop_node])),
                }),
            ),
            Vec::new(),
        );

        let node = if prelude.is_empty() {
            call
        } else {
            prelude.push(call);
            AstNode::new_temp_scope(prelude)
        };

        node.lower(
            env,
            scope,
            span,
            env.resolve_data_type(scope, &data_type, ResolutionOptions::typing())
                .ok(),
        )
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        self.data_type
            .as_ref()
            .and_then(|x| {
                env.resolve_data_type(scope, x, ResolutionOptions::typing())
                    .ok()
            })
            .or_else(|| {
                self.map
                    .type_of(env, scope, span)
                    .map(|x| {
                        ParserDataType::new(
                            span,
                            ParserInnerType::StructWithGenerics {
                                identifier: String::from("gen"),
                                generic_types: vec![x.into()],
                            },
                        )
                    })
                    .and_then(|x| {
                        env.resolve_data_type(scope, &x, ResolutionOptions::typing())
                            .ok()
                    })
            })
    }
}
