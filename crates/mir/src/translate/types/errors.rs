use crate::{
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    typing::{ErrorVariant, MiddleTypeDefType},
};
use calibre_parser::{
    Span,
    ast::{
        idents::{ParserText, PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
        nodes::{
            AstNode, AstNodeType, VarType,
            access::AstIdentifier,
            conditionals::{AstIf, IfComparisonType},
            functions::{CallArg, FunctionHeader, FunctionParam},
            literals::AstEnum,
            types::Overload,
        },
        traversal::NodeVisitor,
        types::{GenericTypes, ParserDataType, ParserInnerType},
    },
};

struct PayloadIdentRewriter;

impl NodeVisitor for PayloadIdentRewriter {
    fn visit(&mut self, node: AstNode) -> AstNode {
        if let AstNodeType::Identifier(AstIdentifier { value }) = &node.node_type
            && matches!(
                value.get_ident(),
                PotentialDollarIdentifier::DollarIdentifier(_)
            )
        {
            return AstNode::identifier(node.span, "err_payload");
        }

        let span = node.span;
        AstNode::new(span, self.visit_children(node.node_type))
    }
}

fn message_node(span: Span, set_name: &str, variant: &ErrorVariant) -> AstNode {
    match &variant.message {
        Some(message) => PayloadIdentRewriter.visit(message.as_ref().clone()),
        None => AstNode::string(
            span,
            if variant.name.contains('.') {
                variant.name.to_string()
            } else {
                format!("{set_name}.{}", variant.name)
            },
        ),
    }
}

fn if_chain(span: Span, arms: Vec<(usize, AstNode)>, fallback: AstNode) -> AstNode {
    let mut chain = fallback;

    for (index, then) in arms.into_iter().rev() {
        chain = AstNode::new(
            span,
            AstNodeType::IfStatement(AstIf {
                comparison: Box::new(IfComparisonType::If(
                    AstNode::self_identifier(span).discriminant_eq(index),
                )),
                then: Box::new(then),
                otherwise: Some(Box::new(chain)),
            }),
        );
    }

    chain
}

impl MiddleEnvironment {
    pub fn synthesize_error_set_overloads(
        &mut self,
        scope: ScopeId,
        span: Span,
        set_name: &str,
        object: &MiddleTypeDefType,
    ) -> Result<(), MiddleErr> {
        let MiddleTypeDefType::ErrorSet { variants, members } = object else {
            return Ok(());
        };

        let str_type = ParserDataType::new(span, ParserInnerType::Str);

        let as_str_arms = variants
            .iter()
            .enumerate()
            .map(|(index, variant)| {
                let mut body = Vec::new();

                if variant.payload.is_some() {
                    body.push(AstNode::var_decl(
                        span,
                        PotentialDollarIdentifier::new(span, "err_payload"),
                        VarType::Immutable,
                        AstNode::member(
                            span,
                            AstNode::self_identifier(span),
                            variant.name.to_string(),
                        ),
                        ParserDataType::auto(span),
                    ));
                }

                body.push(AstNode::ret(message_node(span, set_name, variant).ok()));

                (index, AstNode::new_temp_scope(body))
            })
            .collect::<Vec<_>>();

        let as_str_body = if_chain(
            span,
            as_str_arms,
            AstNode::new_temp_scope(vec![AstNode::ret(AstNode::string(span, set_name).ok())]),
        );

        let as_str_overload = Overload {
            operator: ParserText::new(span, "as"),
            header: FunctionHeader {
                generics: GenericTypes::default(),
                parameters: vec![FunctionParam::self_param(
                    span,
                    false,
                    ParserDataType::object(span, set_name),
                )],
                return_type: str_type.ok(),
                param_destructures: Vec::new(),
            },
            body: Box::new(AstNode::new_temp_scope(vec![as_str_body])),
        };

        if let Some(processed) = self.process_overload(scope, as_str_overload, Vec::new())? {
            self.symbols.overloads.push(processed);
        }

        for member in members {
            let Some(member_obj) = self.typing.objects.get(member) else {
                continue;
            };

            let MiddleTypeDefType::ErrorSet {
                variants: member_variants,
                ..
            } = &member_obj.object_type
            else {
                continue;
            };

            let member_name = member.name().to_string();
            let set_type = ParserDataType::object(span, set_name);

            let widen_arms = member_variants
                .iter()
                .enumerate()
                .map(|(index, variant)| {
                    // TODO Probably rewrite this
                    let name = if variant.name.contains('.') {
                        variant.name.to_string()
                    } else {
                        format!("{member_name}.{}", variant.name)
                    };

                    let data = variant.payload.is_some().then(|| {
                        Box::new(AstNode::member(
                            span,
                            AstNode::self_identifier(span),
                            variant.name.to_string(),
                        ))
                    });

                    let node = AstNode::new(
                        span,
                        AstNodeType::EnumExpression(AstEnum {
                            identifier: Some(PotentialGenericTypeIdentifier::new(span, set_name)),
                            value: PotentialDollarIdentifier::new(span, name),
                            data,
                        }),
                    );

                    (
                        index,
                        AstNode::new_temp_scope(vec![AstNode::ret(node.ok())]),
                    )
                })
                .collect::<Vec<_>>();

            let widen_body = if_chain(
                span,
                widen_arms,
                AstNode::new_temp_scope(vec![AstNode::ret(AstNode::call(
                    span,
                    AstNode::identifier(span, "err"),
                    vec![CallArg::Value(AstNode::string(
                        span,
                        "unreachable error set widening",
                    ))],
                ))]),
            );

            let widen_overload = Overload {
                operator: ParserText::new(span, "as"),
                header: FunctionHeader {
                    generics: GenericTypes::default(),
                    parameters: vec![FunctionParam::self_param(
                        span,
                        false,
                        ParserDataType::object(span, &member_name),
                    )],
                    return_type: set_type.ok(),
                    param_destructures: Vec::new(),
                },
                body: Box::new(AstNode::new_temp_scope(vec![widen_body])),
            };

            if let Some(processed) = self.process_overload(scope, widen_overload, Vec::new())? {
                self.symbols.overloads.push(processed);
            }
        }

        Ok(())
    }
}
