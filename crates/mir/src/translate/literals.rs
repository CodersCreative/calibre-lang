use crate::{
    ast::{
        MiddleNode, MiddleNodeType, MirAggregate, MirBig, MirChar, MirEnum, MirField, MirFloat,
        MirInt, MirList, MirRange, MirString,
        types::{MirDataType, TemplateType},
        typing::MirTypable,
    },
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::resolve::ResolutionOptions,
    tags::TagInfo,
    translate::MirLowering,
    typing::MiddleTypeDefType,
};
use calibre_parser::{
    Span,
    ast::{
        ObjectMap, ObjectType,
        idents::{IntLiteralType, ParsedIntLiteral},
        nodes::{
            AstNode, AstNodeType,
            binary::{AsFailureMode, AstAs},
            functions::CallArg,
            literals::{
                AstBig, AstChar, AstEnum, AstFloat, AstInt, AstRange, AstString, AstStruct,
                AstTuple,
            },
        },
        types::{ParserDataType, ParserInnerType},
    },
};
use rustc_hash::FxHashMap;
use tracing::instrument;
use ustr::{Ustr, UstrSet};

impl MiddleEnvironment {
    pub(crate) fn lower_array_literal(
        &mut self,
        scope: ScopeId,
        span: Span,
        element: &MirDataType,
        dimensions: &[MirDataType],
        values: Vec<AstNode>,
    ) -> Result<MiddleNode, MiddleErr> {
        let expected_len = dimensions.first().and_then(MirDataType::get_int);

        if let Some(expected_len) = expected_len
            && values.len() != expected_len
        {
            return Err(self.context.err_at_span(
                span,
                MiddleErr::InvalidArrayLength {
                    expected: expected_len,
                    found: values.len(),
                },
            ));
        }

        let sub_type = MirDataType::array_index_type(element, dimensions.get(1..).unwrap_or(&[]));
        let mut lowered = Vec::with_capacity(values.len());

        for item in values {
            let item_span = item.span;
            let item = item.lower_or_empty(self, scope, item_span, Some(sub_type.clone()));

            if self.context.type_check {
                let lowered_ty = item.mir_type_of(self, scope, item_span);
                self.compare_types(
                    Some(sub_type.clone()),
                    lowered_ty,
                    Some(&TagInfo::IgnoreInvalidTypeCheck),
                    item_span,
                )?;
            }

            lowered.push(item);
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::ListLiteral(MirList {
                data_type: element.clone(),
                values: lowered.into_boxed_slice(),
                dimensions: dimensions.to_vec(),
            }),
            span,
        })
    }
}

impl MirLowering for AstStruct {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let update = self.update;

        // TODO Add support to named tuple structs
        if update.is_some() && matches!(self.value, ObjectType::Tuple(_)) {
            return Err(MiddleErr::At(
                span,
                Box::new(MiddleErr::CannotInferFromExpression(
                    "struct update syntax on tuple literal".to_string(),
                )),
            ));
        }

        if self.identifier.is_none()
            && let Some(MirDataType::Array {
                element,
                dimensions,
            }) = data_type.as_ref().map(|t| t.unwrap_all_muts())
        {
            return match self.value {
                ObjectType::Tuple(values) => {
                    env.lower_array_literal(scope, span, element, dimensions, values)
                }
                ObjectType::Map(_) => Err(env.context.err_at_span(
                    span,
                    MiddleErr::CannotInferFromExpression("array literal".to_string()),
                )),
            };
        }

        let mut identifier = if let Some(ident) = self.identifier {
            let resolved = env.resolve_to_data_type(scope, &ident)?;

            match resolved.unwrap_all_muts() {
                MirDataType::Template(template) => match template.as_ref() {
                    TemplateType::Struct {
                        identifier,
                        generic_types,
                    } if !generic_types.is_empty() => {
                        let args: Vec<MirDataType> =
                            generic_types.iter().map(MirDataType::from).collect();

                        let has_active_generic = args
                            .iter()
                            .any(|data_type| data_type.contains_generic(&env.scoping));

                        if has_active_generic {
                            identifier.clone()
                        } else {
                            let ty = MirDataType::Struct {
                                identifier: identifier.clone(),
                            };

                            match env.monomorphize_type(scope, ty, args)? {
                                MirDataType::Struct { identifier } => identifier,
                                _ => {
                                    return Err(MiddleErr::At(
                                        span,
                                        Box::new(MiddleErr::CannotInferFromExpression(
                                            "struct type inference".to_string(),
                                        )),
                                    ));
                                }
                            }
                        }
                    }
                    TemplateType::Struct { identifier, .. } => identifier.clone(),
                    _ => {
                        return Err(MiddleErr::At(
                            span,
                            Box::new(MiddleErr::CannotInferFromExpression(
                                "struct type inference".to_string(),
                            )),
                        ));
                    }
                },
                MirDataType::Struct { identifier } => identifier.clone(),
                _ => {
                    return Err(MiddleErr::At(
                        span,
                        Box::new(MiddleErr::CannotInferFromExpression(
                            "struct type inference".to_string(),
                        )),
                    ));
                }
            }
        } else {
            match data_type {
                Some(MirDataType::Struct { identifier }) => identifier.clone(),
                Some(MirDataType::Template(template)) => match template.as_ref() {
                    TemplateType::Struct { identifier, .. } => identifier.clone(),
                    _ => {
                        return Err(MiddleErr::At(
                            span,
                            Box::new(MiddleErr::CannotInferFromExpression(
                                "struct type inference".to_string(),
                            )),
                        ));
                    }
                },
                _ => {
                    return Err(MiddleErr::At(
                        span,
                        Box::new(MiddleErr::CannotInferFromExpression(
                            "struct type inference".to_string(),
                        )),
                    ));
                }
            }
        };

        let template_key = MirDataType::Struct {
            identifier: identifier.clone(),
        };

        let template = env
            .monomorphizer
            .generic_type_templates
            .get(&template_key)
            .cloned();

        let obj = env.typing.objects.get(&identifier).cloned();
        let mut field_types: Vec<(Ustr, MirDataType)> = Vec::new();

        let mut value = match self.value {
            ObjectType::Map(x) => {
                let mut map = Vec::new();

                if let Some(obj) = &obj
                    && let MiddleTypeDefType::Struct(fields) = &obj.object_type
                    && update.is_none()
                    && let Some(x) = fields
                        .iter()
                        .find(|field| !x.iter().any(|x| x.0 == field.0))
                {
                    return Err(env
                        .context
                        .err_at_span(span, MiddleErr::MissingStructField(x.0.to_string())));
                }

                let mut field_hashmap: UstrSet = UstrSet::default();

                for itm in x {
                    let item_span = itm.1.span;
                    let mut expected_type = None;

                    if let Some(obj) = &obj
                        && let MiddleTypeDefType::Struct(fields) = &obj.object_type
                    {
                        if let Some((_, (expected_ty, _, _))) =
                            fields.0.iter().find(|(name, _)| name == &itm.0)
                        {
                            expected_type = Some(expected_ty.clone());

                            if !field_hashmap.insert(itm.0) {
                                return Err(env.context.err_at_span(
                                    item_span,
                                    MiddleErr::StructFieldMultiple(itm.0.to_string()),
                                ));
                            }
                        } else {
                            return Err(env.context.err_at_span(
                                item_span,
                                MiddleErr::InvalidStructField {
                                    field: itm.0.to_string(),
                                    available: fields.0.iter().map(|x| x.0.to_string()).collect(),
                                    data_type: identifier.name().to_string(),
                                },
                            ));
                        }
                    }

                    let item = itm
                        .1
                        .lower_or_empty(env, scope, item_span, expected_type.clone());

                    if env.context.type_check
                        && let Some(expected_ty) = expected_type
                    {
                        let lowered_ty = item.mir_type_of(env, scope, item_span);
                        env.compare_types(
                            Some(expected_ty),
                            lowered_ty,
                            Some(&TagInfo::IgnoreInvalidTypeCheck),
                            item_span,
                        )?;
                    }

                    if template.is_some()
                        && let Some(field_ty) = item.mir_type_of(env, scope, item_span)
                    {
                        field_types.push((itm.0, field_ty));
                    }

                    map.push((itm.0, item));
                }

                map
            }
            ObjectType::Tuple(x) => {
                let mut map = Vec::new();

                for (idx, itm) in x.into_iter().enumerate() {
                    let item_span = itm.span;
                    let field_name = idx.to_string();
                    let mut expected_type = None;

                    if let Some(obj) = &obj
                        && let MiddleTypeDefType::Struct(fields) = &obj.object_type
                        && let Some((_, (expected_ty, _, _))) =
                            fields.0.iter().find(|(name, _)| name == &field_name)
                    {
                        expected_type = Some(expected_ty.clone());
                    }

                    let item = itm.lower_or_empty(env, scope, item_span, expected_type.clone());

                    if env.context.type_check
                        && let Some(expected_ty) = expected_type
                    {
                        let lowered_ty = item.mir_type_of(env, scope, item_span);
                        env.compare_types(
                            Some(expected_ty),
                            lowered_ty,
                            Some(&TagInfo::IgnoreInvalidTypeCheck),
                            item_span,
                        )?;
                    }

                    if template.is_some()
                        && let Some(field_ty) = item.mir_type_of(env, scope, item_span)
                    {
                        field_types.push((Ustr::from(&field_name), field_ty));
                    }

                    map.push((Ustr::from(&idx.to_string()), item));
                }

                map
            }
        };

        if let Some(template) = template
            && let MiddleTypeDefType::Struct(fields) =
                MiddleTypeDefType::from_type_def_type(env, scope, template.type_def.clone())?
        {
            let mut subst = FxHashMap::default();

            for (name, data_type) in &field_types {
                if let Some((_, (pattern, _, _))) =
                    fields.0.iter().find(|(field_name, _)| field_name == name)
                {
                    env.unify_types(
                        scope,
                        pattern,
                        data_type,
                        &template.generic_params,
                        &mut subst,
                    )?;
                }
            }

            let concrete_args = template
                .generic_params
                .iter()
                .map(|param| {
                    let arg = subst.get(param.as_str()).cloned().ok_or_else(|| {
                        MiddleErr::At(
                            span,
                            Box::new(MiddleErr::CannotInferFromExpression(format!(
                                "generic parameter {}",
                                param
                            ))),
                        )
                    })?;

                    Ok(arg)
                })
                .collect::<Result<Vec<_>, MiddleErr>>()?;

            let ty = MirDataType::Struct {
                identifier: identifier.clone(),
            };

            identifier = match env.monomorphize_type(scope, ty, concrete_args)? {
                MirDataType::Struct { identifier } => identifier,
                other => {
                    return Err(MiddleErr::At(
                        span,
                        Box::new(MiddleErr::CannotInferFromExpression(other.to_string())),
                    ));
                }
            };
        }

        if let Some(base) = update {
            let expected = MirDataType::Struct {
                identifier: identifier.clone(),
            };

            let field_names: Option<Vec<Ustr>> = match &obj {
                Some(obj) => match &obj.object_type {
                    MiddleTypeDefType::Struct(fields) => {
                        Some(fields.0.iter().map(|(name, _)| *name).collect())
                    }
                    _ => None,
                },
                None => None,
            };

            let Some(field_names) = field_names else {
                return Err(env.context.err_at_span(
                    span,
                    MiddleErr::CannotInferFromExpression("struct update base fields".to_string()),
                ));
            };

            let base_span = base.span;
            let base_node = base.lower_or_empty(env, scope, base_span, Some(expected.clone()));

            if env.context.type_check {
                let base_ty = base_node.mir_type_of(env, scope, base_span);

                env.compare_types(
                    Some(expected),
                    base_ty,
                    Some(&TagInfo::IgnoreInvalidTypeCheck),
                    base_span,
                )?;
            }

            let mut explicit: FxHashMap<Ustr, MiddleNode> = value.into_iter().collect();
            let mut merged = Vec::with_capacity(field_names.len());

            for name in field_names {
                match explicit.remove(&name) {
                    Some(node) => merged.push((name, node)),
                    None => merged.push((
                        name,
                        MiddleNode {
                            node_type: MiddleNodeType::FieldAccess(MirField {
                                base: Box::new(base_node.clone()),
                                field: name,
                            }),
                            span: base_span,
                        },
                    )),
                };
            }

            merged.extend(explicit);
            value = merged;
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::AggregateExpression(MirAggregate {
                identifier: Some(identifier),
                value: ObjectMap(value),
            }),
            span,
        })
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        self.identifier
            .as_ref()
            .and_then(|ident| env.resolve_to_data_type(scope, ident).ok())
    }
}

impl MirLowering for AstEnum {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let variant = env
            .resolve(
                scope,
                &self.value,
                ResolutionOptions::default().with_dollar(),
            )?
            .unwrap_dollar();

        if self.identifier.is_none() {
            let expected_type = data_type.as_ref().map(|t| t.unwrap_all_muts());

            match (variant.as_str(), expected_type) {
                ("Ok", Some(MirDataType::Result { .. })) => {
                    if let Some(data) = self.data {
                        return data.ok().lower(env, scope, span, data_type);
                    } else {
                        return Err(MiddleErr::At(
                            span,
                            Box::new(MiddleErr::CannotInferFromExpression(
                                "ok variant requires a value".to_string(),
                            )),
                        ));
                    }
                }
                ("Err", Some(MirDataType::Result { .. })) => {
                    if let Some(data) = self.data {
                        return data.err().lower(env, scope, span, data_type);
                    } else {
                        return Err(MiddleErr::At(
                            span,
                            Box::new(MiddleErr::CannotInferFromExpression(
                                "err variant requires a value".to_string(),
                            )),
                        ));
                    }
                }
                ("Some", Some(MirDataType::Option(_))) => {
                    if let Some(data) = self.data {
                        return AstNode::call(
                            span,
                            AstNode::identifier(span, "some"),
                            vec![CallArg::Value(*data)],
                        )
                        .lower(env, scope, span, data_type);
                    } else {
                        return Err(MiddleErr::At(
                            span,
                            Box::new(MiddleErr::CannotInferFromExpression(
                                "some variant requires a value".to_string(),
                            )),
                        ));
                    }
                }
                ("None", Some(MirDataType::Option(_))) => {
                    return AstNode::none(span).lower(env, scope, span, data_type);
                }
                _ => {}
            }
        }

        let identifier = if let Some(ident) = self.identifier {
            env.resolve(scope, &ident, ResolutionOptions::typing())?
                .unwrap_typing()
        } else {
            match data_type {
                Some(MirDataType::Struct { identifier }) => identifier.clone(),
                _ => {
                    return Err(MiddleErr::At(
                        span,
                        Box::new(MiddleErr::CannotInferFromExpression(
                            "enum type inference".to_string(),
                        )),
                    ));
                }
            }
        };

        let obj = env.typing.objects.get(&identifier);

        let (value, variant_data_type) = if let Some(obj) = obj
            && matches!(
                obj.object_type,
                MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. }
            )
            && let Some((_, canonical_name, payload)) =
                obj.object_type.find_variant(variant.as_str())
        {
            (canonical_name, payload)
        } else {
            return Err(MiddleErr::At(
                span,
                Box::new(MiddleErr::Object(identifier.to_string())),
            ));
        };

        Ok(MiddleNode {
            node_type: MiddleNodeType::EnumExpression(MirEnum {
                identifier: Some(identifier),
                value,
                data: if let Some(data) = self.data {
                    let data_span = data.span;

                    let data = data.lower(env, scope, data_span, variant_data_type.clone())?;

                    if env.context.type_check {
                        let lowered_ty = data.mir_type_of(env, scope, data_span);
                        env.compare_types(
                            lowered_ty,
                            variant_data_type,
                            Some(&TagInfo::IgnoreInvalidTypeCheck),
                            data_span,
                        )?;
                    }

                    Some(Box::new(data))
                } else {
                    None
                },
            }),
            span,
        })
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        if let Some(x) = self
            .identifier
            .as_ref()
            .and_then(|ident| env.resolve_to_data_type(scope, ident).ok())
        {
            Some(x)
        } else {
            let variant = env
                .resolve(
                    scope,
                    &self.value,
                    ResolutionOptions::default().with_dollar(),
                )
                .ok()?
                .unwrap_dollar();

            match variant.as_str() {
                "Some" => Some(MirDataType::Option(Box::new(
                    self.data.as_ref()?.type_of(env, scope, span)?,
                ))),
                "None" => Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                "Ok" => Some(MirDataType::Result {
                    ok: Box::new(self.data.as_ref()?.type_of(env, scope, span)?),
                    err: Box::new(MirDataType::Dynamic),
                }),
                "Err" => Some(MirDataType::Result {
                    ok: Box::new(MirDataType::Dynamic),
                    err: Box::new(self.data.as_ref()?.type_of(env, scope, span)?),
                }),
                _ => None,
            }
        }
    }
}

impl MirLowering for AstTuple {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(data_type) = data_type.clone()
            && !matches!(data_type, MirDataType::Tuple(_))
        {
            AstAs {
                value: Box::new(AstNode::new(span, AstNodeType::TupleLiteral(self))),
                failure_mode: AsFailureMode::Panic,
                data_type: data_type.into(),
            }
            .lower(env, scope, span, None)
        } else {
            AstNode::call(
                span,
                AstNode::identifier(span, "tuple"),
                self.values.into_iter().map(CallArg::Value).collect(),
            )
            .lower(env, scope, span, data_type)
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        let mut types = Vec::new();

        for value in &self.values {
            types.push(value.type_of(env, scope, span)?);
        }

        Some(MirDataType::Tuple(types))
    }
}

impl MirLowering for AstRange {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(data_type) = data_type
            && !matches!(data_type, MirDataType::Range)
        {
            return AstAs {
                value: Box::new(AstNode::new(span, AstNodeType::RangeDeclaration(self))),
                failure_mode: AsFailureMode::Panic,
                data_type: data_type.into(),
            }
            .lower(env, scope, span, None);
        }

        let open_bound = || {
            MiddleErr::At(
                span,
                Box::new(MiddleErr::CannotInferFromExpression(
                    "open range bound is only allowed in slices".to_string(),
                )),
            )
        };

        let from = self.from.ok_or_else(open_bound)?.lower_or_empty(
            env,
            scope,
            span,
            Some(MirDataType::Int),
        );

        let to = self.to.ok_or_else(open_bound)?.lower_or_empty(
            env,
            scope,
            span,
            Some(MirDataType::Int),
        );

        if env.context.type_check {
            let from_type = from.mir_type_of(env, scope, span);
            let to_type = to.mir_type_of(env, scope, span);

            if !(from_type.as_ref().is_none_or(|x| x.is_int())
                && to_type.as_ref().is_none_or(|x| x.is_int()))
            {
                return Err(env.context.err_at_span(
                    span,
                    MiddleErr::InvalidType {
                        expected: Box::new(MirDataType::Int),
                        found: Box::new(from_type.or(to_type).unwrap_or_default()),
                    },
                ));
            }
        }

        Ok(MiddleNode {
            node_type: MiddleNodeType::RangeDeclaration(MirRange {
                from: Box::new(from),
                to: Box::new(to),
                inclusive: self.inclusive,
            }),
            span,
        })
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(MirDataType::Range)
    }
}

impl MirLowering for AstString {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(suffix) = self.suffix {
            return Ok(MiddleNode::string(span, &self.value.text, Some(suffix)));
        }

        if let Some(data_type) = data_type
            && !matches!(data_type, MirDataType::Str)
        {
            AstAs {
                value: Box::new(AstNode::new(span, AstNodeType::StringLiteral(self))),
                failure_mode: AsFailureMode::Panic,
                data_type: data_type.into(),
            }
            .lower(env, scope, span, None)
        } else {
            Ok(MiddleNode {
                node_type: MiddleNodeType::StringLiteral(MirString {
                    value: Ustr::from(&self.value.text),
                }),
                span,
            })
        }
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(match self.suffix {
            None => MirDataType::Str,
            Some(suffix) => MirDataType::List(Box::new(match suffix {
                IntLiteralType::Byte => MirDataType::Byte,
                IntLiteralType::Int => MirDataType::Int,
                IntLiteralType::UInt => MirDataType::UInt,
                IntLiteralType::Char => MirDataType::Char,
            })),
        })
    }
}

impl MirLowering for AstInt {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if self.value.int_type == IntLiteralType::Char {
            let value = u32::try_from(self.value.value)
                .ok()
                .and_then(char::from_u32)
                .unwrap_or('\u{FFFD}');

            return AstChar {
                value,
                suffix: None,
            }
            .lower(env, scope, span, data_type);
        }

        if let Some(data_type) = data_type
            && !matches!(data_type, MirDataType::Int)
        {
            AstAs {
                value: Box::new(AstNode::new(span, AstNodeType::IntLiteral(self))),
                failure_mode: AsFailureMode::Panic,
                data_type: data_type.into(),
            }
            .lower(env, scope, span, None)
        } else {
            Ok(MiddleNode {
                node_type: MiddleNodeType::IntLiteral(MirInt {
                    value: ParsedIntLiteral::parse(self.value.clone()).ok_or_else(|| {
                        MiddleErr::At(
                            span,
                            Box::new(MiddleErr::InvalidIntegerLiteral(self.value.to_string())),
                        )
                    })?,
                }),
                span,
            })
        }
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(match self.value.int_type {
            IntLiteralType::Byte => MirDataType::Byte,
            IntLiteralType::UInt => MirDataType::UInt,
            IntLiteralType::Char => MirDataType::Char,
            IntLiteralType::Int => MirDataType::Int,
        })
    }
}

impl MirLowering for AstBig {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(data_type) = data_type
            && !matches!(data_type, MirDataType::Big)
        {
            AstAs {
                value: Box::new(AstNode::new(span, AstNodeType::BigLiteral(self))),
                failure_mode: AsFailureMode::Panic,
                data_type: data_type.into(),
            }
            .lower(env, scope, span, None)
        } else {
            Ok(MiddleNode {
                node_type: MiddleNodeType::BigLiteral(MirBig {
                    value: self
                        .value
                        .text
                        .strip_suffix('g')
                        .map(Ustr::from)
                        .unwrap_or(Ustr::from(&self.value.text)),
                }),
                span,
            })
        }
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(MirDataType::Big)
    }
}

impl MirLowering for AstFloat {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(data_type) = data_type
            && !matches!(data_type, MirDataType::Float)
        {
            AstAs {
                value: Box::new(AstNode::new(span, AstNodeType::FloatLiteral(self))),
                failure_mode: AsFailureMode::Panic,
                data_type: data_type.into(),
            }
            .lower(env, scope, span, None)
        } else {
            Ok(MiddleNode {
                node_type: MiddleNodeType::FloatLiteral(MirFloat { value: self.value }),
                span,
            })
        }
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(MirDataType::Float)
    }
}

impl MirLowering for AstChar {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(suffix) = self.suffix {
            return AstAs {
                value: Box::new(AstNode::new(
                    span,
                    AstNodeType::CharLiteral(AstChar {
                        value: self.value,
                        suffix: None,
                    }),
                )),
                failure_mode: AsFailureMode::Panic,
                data_type: ParserDataType::from(match suffix {
                    IntLiteralType::Byte => ParserInnerType::Byte,
                    IntLiteralType::Int => ParserInnerType::Int,
                    IntLiteralType::UInt => ParserInnerType::UInt,
                    IntLiteralType::Char => ParserInnerType::Char,
                }),
            }
            .lower(env, scope, span, None);
        }

        match data_type {
            Some(MirDataType::Char) | None => Ok(MiddleNode {
                node_type: MiddleNodeType::CharLiteral(MirChar { value: self.value }),
                span,
            }),
            Some(MirDataType::Str) => Ok(MiddleNode {
                node_type: MiddleNodeType::StringLiteral(MirString {
                    value: Ustr::from(&self.value.to_string()),
                }),
                span,
            }),
            Some(data_type) => AstAs {
                value: Box::new(AstNode::new(span, AstNodeType::CharLiteral(self))),
                failure_mode: AsFailureMode::Panic,
                data_type: data_type.into(),
            }
            .lower(env, scope, span, None),
        }
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(match self.suffix {
            Some(IntLiteralType::Byte) => MirDataType::Byte,
            Some(IntLiteralType::Int) => MirDataType::Int,
            Some(IntLiteralType::UInt) => MirDataType::UInt,
            Some(IntLiteralType::Char) | None => MirDataType::Char,
        })
    }
}
