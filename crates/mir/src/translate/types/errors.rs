use crate::{
    ast::types::MirDataType,
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::TypeKey,
    typing::{ErrorVariant, MiddleObject, MiddleTypeDefType, qualified_error_variant_name},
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
use ustr::Ustr;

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
    pub fn error_set_key(&self, ty: &MirDataType) -> Option<TypeKey> {
        let MirDataType::Struct { identifier, .. } = ty.unwrap_all_muts() else {
            return None;
        };

        match self.typing.objects.get(identifier).map(|x| &x.object_type) {
            Some(MiddleTypeDefType::ErrorSet { .. }) => Some(identifier.clone()),
            _ => None,
        }
    }

    pub fn error_set_members(&self, key: &TypeKey) -> Option<Vec<TypeKey>> {
        match &self.typing.objects.get(key)?.object_type {
            MiddleTypeDefType::ErrorSet { members, .. } => Some(members.clone()),
            _ => None,
        }
    }

    fn find_matching_error_set(
        &self,
        variants: &[ErrorVariant],
        members: &[TypeKey],
    ) -> Option<TypeKey> {
        self.typing.objects.iter().find_map(|(key, obj)| {
            let MiddleTypeDefType::ErrorSet {
                variants: existing_variants,
                members: existing_members,
            } = &obj.object_type
            else {
                return None;
            };

            let same_variants = existing_variants.len() == variants.len()
                && existing_variants
                    .iter()
                    .zip(variants.iter())
                    .all(|(a, b)| a.name == b.name && a.payload == b.payload);

            let same_members = existing_members.len() == members.len()
                && members.iter().all(|m| existing_members.contains(m));

            (same_variants && same_members).then(|| key.clone())
        })
    }

    pub fn infer_error_set_union(
        &mut self,
        scope: ScopeId,
        span: Span,
        contributions: &[MirDataType],
    ) -> Result<MirDataType, MiddleErr> {
        if contributions.is_empty() {
            return Ok(MirDataType::Null);
        }

        let mut sets: Vec<TypeKey> = Vec::new();

        for contribution in contributions {
            let ty = contribution.unwrap_all_muts();

            if ty.is_dyn() {
                return Ok(MirDataType::Dynamic);
            }

            if ty.is_null() {
                continue;
            }

            match self.error_set_key(ty) {
                Some(key) => {
                    if !sets.contains(&key) {
                        sets.push(key);
                    }
                }
                None => return Ok(MirDataType::Dynamic),
            }
        }

        if sets.is_empty() {
            return Ok(MirDataType::Null);
        }

        if sets.len() == 1 {
            return Ok(MirDataType::object(sets.remove(0)));
        }

        let mut variants: Vec<ErrorVariant> = Vec::new();
        let mut members: Vec<TypeKey> = Vec::new();

        for key in &sets {
            let Some(obj) = self.typing.objects.get(key) else {
                continue;
            };

            let MiddleTypeDefType::ErrorSet {
                variants: set_variants,
                members: set_members,
            } = &obj.object_type
            else {
                continue;
            };

            for member in set_members {
                if !members.contains(member) {
                    members.push(member.clone());
                }
            }

            for variant in set_variants {
                let name = qualified_error_variant_name(key.name(), variant.name);

                if variants.iter().any(|v| v.name == name) {
                    continue;
                }

                variants.push(ErrorVariant {
                    name,
                    payload: variant.payload.clone(),
                    message: variant.message.clone(),
                    tags: variant.tags.clone(),
                });
            }
        }

        for key in sets {
            if !members.contains(&key) {
                members.push(key);
            }
        }

        if let Some(existing) = self.find_matching_error_set(&variants, &members) {
            return Ok(MirDataType::object(existing));
        }

        let set_name = self.context.get_temp("inferred_error_set");
        let type_key = self.get_new_type_key(scope, Ustr::from(&set_name))?;
        let object_type = MiddleTypeDefType::ErrorSet { variants, members };

        self.typing.objects.insert(
            type_key.clone(),
            MiddleObject {
                object_type: object_type.clone(),
                variables: Default::default(),
                traits: Vec::new(),
                location: None,
                scope,
            },
        );

        self.synthesize_error_set_overloads(scope, span, &set_name, &object_type)?;

        Ok(MirDataType::object(type_key))
    }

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
