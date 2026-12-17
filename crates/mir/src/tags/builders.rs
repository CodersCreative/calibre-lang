use crate::{
    ast::MiddleNode, environment::MiddleEnvironment, errors::MiddleErr, scoping::ScopeId,
    tags::TagInfo, translate::MirLowering, typing::MiddleTypeDefType,
};
use calibre_parser::{
    Span,
    ast::{
        ObjectType,
        idents::{ParserText, PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
        nodes::{
            AstNode, AstNodeType, VarType,
            flow::{AstTry, TryCatch, TryType},
            functions::{AstFunction, CallArg, FunctionHeader, FunctionParam},
            literals::AstStruct,
            types::{AstImpl, AstType, TypeDefType},
        },
        types::{GenericTypes, ParserDataType, ParserInnerType},
    },
};

impl MiddleEnvironment {
    pub fn generate_builder(
        &mut self,
        scope: ScopeId,
        span: Span,
        identifier: ParserText,
        object_type: MiddleTypeDefType,
        has_default: bool,
    ) -> Result<(MiddleNode, MiddleNode), MiddleErr> {
        let MiddleTypeDefType::Struct(fields) = object_type else {
            return Err(MiddleErr::At(
                span,
                Box::new(MiddleErr::InternalBuilderOnlyForStructs),
            ));
        };

        let builder_name = format!("{}Builder", identifier.text.trim());

        let optional_fields: Vec<_> = fields
            .iter()
            .map(|(field, (ty, node, _))| {
                (
                    *field,
                    (
                        Vec::new(),
                        ParserDataType::new(
                            span,
                            ParserInnerType::Option(Box::new(ty.clone().into())),
                        ),
                        node.clone().map(|x| {
                            AstNode::call(
                                span,
                                AstNode::identifier(span, "some"),
                                vec![CallArg::Value(*x)],
                            )
                        }),
                    ),
                )
            })
            .collect();

        let builder = AstNode::new(
            span,
            AstNodeType::TypeDeclaration(AstType {
                identifier: PotentialGenericTypeIdentifier::new(span, &builder_name),
                object: TypeDefType::Struct {
                    fields: ObjectType::Map(optional_fields),
                },
            }),
        );

        let self_ty = ParserDataType::object(span, &builder_name);
        let target_ty = ParserDataType::object(span, &identifier.text);
        let self_id = AstNode::self_identifier(span);
        let target_default_id = AstNode::identifier(span, "target");
        let mut methods = Vec::new();

        for (field, (ty, _, _)) in fields.iter() {
            let value_id = AstNode::identifier(span, "value");
            let setter_fields = [(
                *field,
                AstNode::call(
                    span,
                    AstNode::identifier(span, "some"),
                    vec![CallArg::Value(value_id.clone())],
                ),
            )]
            .into_iter()
            .collect();

            let setter = AstNode::var_decl(
                span,
                PotentialDollarIdentifier::new(span, format!("set_{field}")),
                VarType::Constant,
                AstNode::new(
                    span,
                    AstNodeType::FunctionDeclaration(AstFunction {
                        header: FunctionHeader {
                            generics: GenericTypes::default(),
                            parameters: vec![
                                FunctionParam {
                                    var_type: VarType::Mutable,
                                    identifier: PotentialDollarIdentifier::new(span, "self"),
                                    data_type: Some(self_ty.clone()),
                                    default: None,
                                },
                                FunctionParam {
                                    var_type: VarType::Immutable,
                                    identifier: PotentialDollarIdentifier::new(span, "value"),
                                    data_type: Some(ty.clone().into()),
                                    default: None,
                                },
                            ],
                            return_type: self_ty.clone(),
                            param_destructures: Vec::new(),
                        },
                        body: Box::new(AstNode::new_temp_scope(vec![
                            AstNode::new(
                                span,
                                AstNodeType::StructLiteral(AstStruct {
                                    update: Some(Box::new(self_id.clone())),
                                    identifier: Some(PotentialGenericTypeIdentifier::new(
                                        span,
                                        &builder_name,
                                    )),
                                    value: ObjectType::Map(setter_fields),
                                }),
                            )
                            .ret(),
                        ])),
                    }),
                ),
                ParserDataType::auto(span),
            );
            methods.push(setter);
        }

        let built_fields = fields
            .iter()
            .map(|(field, _)| {
                (
                    *field,
                    AstNode::new(
                        span,
                        AstNodeType::Try(AstTry {
                            value: Box::new(AstNode::member(span, self_id.clone(), field)),
                            catch: Some(TryCatch {
                                name: None,
                                body: if has_default {
                                    Box::new(AstNode::member(
                                        span,
                                        target_default_id.clone(),
                                        field,
                                    ))
                                } else {
                                    Box::new(
                                        AstNode::string(
                                            span,
                                            format!(
                                                "Unable to build {}, field {} was None",
                                                self_ty, field
                                            ),
                                        )
                                        .err()
                                        .ret(),
                                    )
                                },
                            }),
                            try_type: TryType::Normal,
                        }),
                    ),
                )
            })
            .collect();

        methods.push(AstNode::var_decl(
            span,
            PotentialDollarIdentifier::new(span, "build"),
            VarType::Constant,
            AstNode::new(
                span,
                AstNodeType::FunctionDeclaration(AstFunction {
                    header: FunctionHeader {
                        generics: GenericTypes::default(),
                        parameters: vec![FunctionParam {
                            var_type: VarType::Immutable,
                            identifier: PotentialDollarIdentifier::new(span, "self"),
                            data_type: Some(self_ty.clone()),
                            default: None,
                        }],
                        return_type: ParserDataType::new(
                            span,
                            ParserInnerType::Result {
                                ok: Box::new(target_ty.clone()),
                                err: Box::new(ParserDataType::new(span, ParserInnerType::Str)),
                            },
                        ),
                        param_destructures: Vec::new(),
                    },
                    body: Box::new(AstNode::new_temp_scope(vec![
                        if has_default {
                            AstNode::var_decl(
                                span,
                                PotentialDollarIdentifier::new(span, &target_default_id),
                                VarType::Constant,
                                AstNode::call(
                                    span,
                                    AstNode::member(
                                        span,
                                        AstNode::identifier(span, &identifier.text),
                                        "default",
                                    ),
                                    Vec::new(),
                                ),
                                target_ty,
                            )
                        } else {
                            AstNode::null(span)
                        },
                        AstNode::new(
                            span,
                            AstNodeType::StructLiteral(AstStruct {
                                update: None,
                                identifier: Some(PotentialGenericTypeIdentifier::new(
                                    span,
                                    &identifier.text,
                                )),
                                value: ObjectType::Map(built_fields),
                            }),
                        )
                        .ok()
                        .ret(),
                    ])),
                }),
            ),
            ParserDataType::auto(span),
        ));

        let tags = std::mem::take(&mut self.tagging.tag_info);
        self.tagging.tag_info.push(TagInfo::Default);
        let builder = builder.lower_or_empty(self, scope, span, None);
        self.tagging.tag_info = tags;

        Ok((
            builder,
            AstNode::new(
                span,
                AstNodeType::ImplDeclaration(AstImpl {
                    generics: GenericTypes::default(),
                    target: ParserDataType::object(span, &builder_name),
                    variables: methods,
                }),
            )
            .lower_or_empty(self, scope, span, None),
        ))
    }
}
