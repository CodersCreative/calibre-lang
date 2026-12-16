use crate::{
    ast::{MiddleNode, MiddleNodeType, MirField, MirIndex, MirMut, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{
        TypeKey, VariableKey,
        resolve::{Key, KeyOrAstNode, ResolutionOptions},
    },
    translate::MirLowering,
    typing::MiddleTypeDefType,
};
use calibre_parser::{
    Span,
    ast::{
        Operator,
        idents::{ParserText, PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
        nodes::{
            AstNode, AstNodeType, VarType,
            access::{AstField, AstIdentifier, AstIndex, AstScope},
            functions::CallArg,
            literals::{AstEnum, AstRange},
        },
        types::ParserDataType,
    },
};
use tracing::instrument;
use ustr::Ustr;

fn lower_impl_member(
    env: &mut MiddleEnvironment,
    scope: ScopeId,
    span: Span,
    member: &VariableKey,
    data_type: Option<MirDataType>,
) -> Result<MiddleNode, MiddleErr> {
    if let Some(value) = env.symbols.constants.get(member).cloned() {
        value.lower(env, scope, span, data_type)
    } else {
        Ok(MiddleNode::identifier(span, member.clone()))
    }
}

impl MirLowering for AstField {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let field_name = env
            .resolve(
                scope,
                &self.field,
                ResolutionOptions::default().with_dollar(),
            )?
            .unwrap_dollar();

        let base_type = env.resolve_named_base_type(scope, &self.base);

        if let Some(ty) = base_type {
            if let Some(member) = env.typing.find_impl_member(&ty, field_name) {
                let symbol_name = member.symbol_name.clone();
                return lower_impl_member(env, scope, span, &symbol_name, data_type);
            }

            if let MirDataType::Struct { identifier, .. } = ty
                && let Some(object_type) = env
                    .typing
                    .find_object_from_type_key(&identifier)
                    .map(|x| &x.object_type)
                && matches!(
                    object_type,
                    MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. }
                )
            {
                let type_name = identifier.name().to_string();
                let ident = PotentialGenericTypeIdentifier::Identifier(
                    PotentialDollarIdentifier::Identifier(ParserText::new(
                        span,
                        type_name.as_str(),
                    )),
                );

                return AstNode::new(
                    span,
                    AstNodeType::EnumExpression(AstEnum {
                        identifier: Some(ident),
                        value: PotentialDollarIdentifier::new(span, field_name),
                        data: None,
                    }),
                )
                .lower(env, scope, span, data_type);
            }
        }

        let middle = MiddleNode::new(
            MiddleNodeType::FieldAccess(MirField {
                base: Box::new(self.base.clone().lower(env, scope, span, None)?),
                field: field_name,
            }),
            span,
        );

        let Some(ty) = self.base.type_of(env, scope, span) else {
            //TODO Fix monomorphization and remove this
            return Ok(middle);
            /*return Err(env.context.err_at_span(
                span,
                MiddleErr::CannotInferMemberAccessType(field_name.to_string()),
            ));*/
        };

        if let MirDataType::Array { dimensions, .. } = ty.unwrap_all_muts()
            && let Ok(index) = field_name.parse::<usize>()
        {
            if let Some(len) = dimensions.first().and_then(MirDataType::get_int)
                && index >= len
            {
                return Err(env
                    .context
                    .err_at_span(span, MiddleErr::ArrayIndexOutOfBounds { index, len }));
            }

            return AstIndex {
                base: self.base,
                index: Box::new(AstNode::int(span, index as i64)),
                panic: true,
            }
            .lower(env, scope, span, data_type);
        }

        if let Some(x) = env
            .typing
            .find_impl_member(&ty, field_name)
            .map(|x| x.symbol_name.clone())
        {
            return lower_impl_member(env, scope, span, &x, data_type);
        }

        // TODO Fix monomorphization and remove the "|| true"
        if env.resolve_member_field_type(&ty, &field_name).is_some() || true {
            Ok(middle)
        } else {
            Err(env.context.err_at_span(
                span,
                MiddleErr::CannotInferMemberAccessType(field_name.to_string()),
            ))
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        let ty = env.resolve_member_base_type(scope, span, &self.base).0?;

        let member = env
            .resolve(
                scope,
                &self.field,
                ResolutionOptions::default().with_dollar(),
            )
            .map(|x| x.unwrap_dollar())
            .unwrap_or_else(|_| Ustr::from(self.field.text()));

        if let Some(member_type) = env.resolve_member_fn_type(&ty, &member) {
            return Some(member_type);
        }

        if let Some(field_type) = env.resolve_member_field_type(&ty, &member) {
            return Some(field_type);
        }

        if let MirDataType::Struct { identifier, .. } = ty.unwrap_all_muts()
            && let Some(obj) = env.typing.objects.get(identifier)
            && matches!(
                obj.object_type,
                MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. }
            )
            && obj.object_type.find_variant(member.as_str()).is_some()
        {
            return Some(ty);
        }

        None
    }
}

enum ScopePathMember {
    Scope(ScopeId),
    Value(VariableKey, ScopeId),
    Type(MirDataType, ScopeId),
}

impl ScopePathMember {
    pub(crate) fn lookup(env: &MiddleEnvironment, scope: ScopeId, name: &Ustr) -> Option<Self> {
        let scope_ref = env.scoping.scope_or_err(scope).ok()?;

        if let Some(key) = scope_ref.mappings.get(name) {
            return Some(ScopePathMember::Value(key.clone(), scope));
        }

        if let Some(ty) = scope_ref.type_mappings.get(name) {
            return Some(ScopePathMember::Type(ty.clone(), scope));
        }

        if let Ok(child) = env.scoping.get_scope_from_children(scope, name) {
            return Some(ScopePathMember::Scope(child));
        }

        None
    }
}

fn peel_scope_path<'a>(
    env: &MiddleEnvironment,
    scope: ScopeId,
    segments: &'a [Ustr],
) -> Option<(ScopeId, &'a [Ustr])> {
    for i in (1..=segments.len()).rev() {
        if let Ok(module_scope) = env.resolve_module_scope(scope, &segments[..i]) {
            return Some((module_scope, &segments[i..]));
        }
    }

    None
}

pub(crate) enum ScopePathResolution {
    Scope(ScopeId),
    Value(VariableKey, ScopeId),
    Type(MirDataType),
    TypeMember(MirDataType, Ustr, ScopeId),
}

impl ScopePathResolution {
    pub(crate) fn resolve(
        env: &MiddleEnvironment,
        scope: ScopeId,
        segments: &[Ustr],
        member: &Ustr,
    ) -> Result<ScopePathResolution, MiddleErr> {
        let mut full = segments.to_vec();
        full.push(*member);

        let (module_scope, rest) = peel_scope_path(env, scope, &full).ok_or_else(|| {
            for i in (1..=full.len()).rev() {
                if env.get_scope_list(scope, &full[..i]).is_ok() {
                    return env.context.err_at_current(MiddleErr::ScopeNotImported(
                        full[..i]
                            .iter()
                            .map(|x| x.to_string())
                            .collect::<Vec<_>>()
                            .join("::"),
                    ));
                }
            }

            env.context.err_at_current(MiddleErr::Scope(
                full.iter()
                    .map(|x| x.to_string())
                    .collect::<Vec<_>>()
                    .join("::"),
            ))
        })?;

        match rest {
            [] => Err(env
                .context
                .err_at_current(MiddleErr::Scope(member.to_string()))),
            [name] => match ScopePathMember::lookup(env, module_scope, name) {
                Some(ScopePathMember::Scope(child)) => {
                    if env.scoping.is_scope_imported(scope, child) {
                        Ok(ScopePathResolution::Scope(child))
                    } else {
                        Err(env
                            .context
                            .err_at_current(MiddleErr::ScopeNotImported(name.to_string())))
                    }
                }
                Some(ScopePathMember::Value(key, s)) => Ok(ScopePathResolution::Value(key, s)),
                Some(ScopePathMember::Type(ty, _)) => Ok(ScopePathResolution::Type(ty)),
                None => Err(env
                    .context
                    .err_at_current(MiddleErr::Object(name.to_string()))),
            },
            [type_name, assoc] => match ScopePathMember::lookup(env, module_scope, type_name) {
                Some(ScopePathMember::Type(ty, s)) => {
                    Ok(ScopePathResolution::TypeMember(ty, *assoc, s))
                }
                _ => Err(env
                    .context
                    .err_at_current(MiddleErr::Scope(type_name.to_string()))),
            },
            _ => Err(env
                .context
                .err_at_current(MiddleErr::Scope(rest[0].to_string()))),
        }
    }

    pub(crate) fn resolve_type(
        env: &MiddleEnvironment,
        scope: ScopeId,
        segments: &[Ustr],
    ) -> Result<MirDataType, MiddleErr> {
        let Some((last, prefix)) = segments.split_last() else {
            return Err(env.context.err_at_current(MiddleErr::Scope("".to_string())));
        };

        match Self::resolve(env, scope, prefix, last)? {
            ScopePathResolution::Type(ty) | ScopePathResolution::TypeMember(ty, _, _) => Ok(ty),
            _ => Err(env
                .context
                .err_at_current(MiddleErr::Object(last.to_string()))),
        }
    }
}

fn lower_type_member(
    env: &mut MiddleEnvironment,
    scope: ScopeId,
    span: Span,
    ty: &MirDataType,
    member: &Ustr,
    member_scope: ScopeId,
    data_type: Option<MirDataType>,
) -> Result<MiddleNode, MiddleErr> {
    if let Some(m) = env.typing.find_impl_member(ty, member) {
        let symbol_name = m.symbol_name.clone();
        return lower_impl_member(env, scope, span, &symbol_name, data_type);
    }

    if let MirDataType::Struct { identifier, .. } = ty.unwrap_all_muts()
        && let Some(obj) = env.typing.objects.get(identifier)
        && matches!(
            obj.object_type,
            MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. }
        )
    {
        let type_name = identifier.name().to_string();
        let ident = PotentialGenericTypeIdentifier::Identifier(
            PotentialDollarIdentifier::Identifier(ParserText::new(span, type_name.as_str())),
        );

        return AstNode::new(
            span,
            AstNodeType::EnumExpression(AstEnum {
                identifier: Some(ident),
                value: PotentialDollarIdentifier::new(span, member.to_string()),
                data: None,
            }),
        )
        .lower(env, member_scope, span, data_type);
    }

    Err(env
        .context
        .err_at_current(MiddleErr::Scope(member.to_string())))
}

impl MirLowering for AstScope {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let mut module_path = Vec::new();
        if !self.base.scope_access_path(&mut module_path) {
            return Err(MiddleErr::Scope(format!(
                "Unable to resolve scope expression : {}::{}",
                self.base, self.field
            )));
        }

        let member = env
            .resolve(
                scope,
                &self.field,
                ResolutionOptions::default().with_dollar(),
            )?
            .unwrap_dollar();

        match ScopePathResolution::resolve(env, scope, &module_path, &member)? {
            ScopePathResolution::Value(key, member_scope) => {
                if let Some(value) = env.symbols.constants.get(&key).cloned() {
                    return value.lower(env, member_scope, span, data_type);
                }

                env.scoping
                    .is_variable_moved(scope, &key)
                    .map_err(|e| env.context.err_at_span(span, e))?;

                Ok(MiddleNode::identifier(span, key))
            }
            ScopePathResolution::TypeMember(ty, assoc, member_scope) => {
                lower_type_member(env, scope, span, &ty, &assoc, member_scope, data_type)
            }
            ScopePathResolution::Type(ty) => {
                if let Some(identifier) = ty.get_if_empty_struct(&env.typing) {
                    Ok(MiddleNode::empty_struct(span, identifier))
                } else {
                    Err(env.context.err_at_span(
                        span,
                        MiddleErr::CannotInferFromExpression(format!(
                            "type `{ty}` cannot be used as a value"
                        )),
                    ))
                }
            }
            ScopePathResolution::Scope(child) => Err(env.context.err_at_span(
                span,
                MiddleErr::Scope(format!("{child} is a module, not a value")),
            )),
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        let mut module_path = Vec::new();
        if !self.base.scope_access_path(&mut module_path) {
            return None;
        }

        let member = env
            .resolve(
                scope,
                &self.field,
                ResolutionOptions::default().with_dollar(),
            )
            .map(|x| x.unwrap_dollar())
            .ok()?;

        match ScopePathResolution::resolve(env, scope, &module_path, &member).ok()? {
            ScopePathResolution::TypeMember(ty, assoc, _) => {
                if let Some(data_type) = env
                    .typing
                    .find_impl_member(&ty, assoc)
                    .and_then(|m| env.symbols.variables.get(&m.symbol_name))
                    .map(|x| x.data_type.clone())
                {
                    Some(data_type)
                } else if let MirDataType::Struct { identifier, .. } = ty.unwrap_all_muts()
                    && let Some(obj) = env.typing.objects.get(identifier)
                    && matches!(
                        obj.object_type,
                        MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. }
                    )
                    && obj.object_type.find_variant(assoc.as_str()).is_some()
                {
                    Some(ty)
                } else {
                    None
                }
            }
            ScopePathResolution::Value(key, _) => {
                env.symbols.variables.get(&key).map(|x| x.data_type.clone())
            }
            ScopePathResolution::Type(..) | ScopePathResolution::Scope(_) => None,
        }
    }
}

impl MiddleEnvironment {
    fn resolve_empty_struct_key(
        &mut self,
        scope: ScopeId,
        ident: &PotentialGenericTypeIdentifier,
    ) -> Option<TypeKey> {
        let PotentialGenericTypeIdentifier::Identifier(PotentialDollarIdentifier::Identifier(name)) =
            ident
        else {
            return None;
        };

        let ty = self
            .resolve_to_data_type(scope, Ustr::from(name.text.as_str()))
            .ok()?;

        ty.get_if_empty_struct(&self.typing)
    }

    fn resolve_named_base_type(&mut self, scope: ScopeId, base: &AstNode) -> Option<MirDataType> {
        match &base.node_type {
            AstNodeType::Identifier(ident) => {
                if self
                    .resolve_potential_node(scope, &ident.value, ResolutionOptions::idents())
                    .is_ok_and(|resolved| {
                        matches!(resolved, KeyOrAstNode::Key(Key::VariableKey(_)))
                    })
                {
                    None
                } else {
                    self.resolve_to_data_type(scope, &ident.value).ok()
                }
            }
            AstNodeType::ScopeAccess(_) => {
                let mut segments = Vec::new();
                if base.scope_access_path(&mut segments) {
                    ScopePathResolution::resolve_type(self, scope, &segments).ok()
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    pub(crate) fn resolve_member_base_type(
        &mut self,
        scope: ScopeId,
        span: Span,
        base: &AstNode,
    ) -> (Option<MirDataType>, bool) {
        let named_type = self.resolve_named_base_type(scope, base);
        let value_type = base.type_of(self, scope, span);
        let is_instance_call = value_type.is_some() && named_type.is_none();

        (value_type.or(named_type), is_instance_call)
    }

    fn range_len(&mut self, scope: ScopeId, index: &AstNode) -> Option<usize> {
        let AstNodeType::RangeDeclaration(AstRange {
            from: Some(from),
            to: Some(to),
            inclusive,
        }) = &index.node_type
        else {
            return None;
        };

        let from = self.resolve_int(scope, from.as_ref(), 0)?;
        let to = self.resolve_int(scope, to.as_ref(), 0)?;

        if from < 0 || to < 0 {
            return None;
        }

        let len = (to - from).unsigned_abs() as isize + isize::from(*inclusive);
        usize::try_from(len).ok()
    }
}

impl MirLowering for AstIndex {
    #[instrument(skip_all)]
    fn lower(
        mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if self.panic
            && let AstNodeType::IndexAccess(x) = &mut self.base.node_type
        {
            x.panic = true
        }

        if let AstNodeType::RangeDeclaration(AstRange {
            from,
            to,
            inclusive,
        }) = &self.index.node_type
            && (from.is_none() || to.is_none())
        {
            let from = from
                .as_ref()
                .map(|x| (**x).clone())
                .unwrap_or_else(|| AstNode::int(span, 0));

            let to = to.as_ref().map(|x| (**x).clone()).unwrap_or_else(|| {
                AstNode::call(
                    span,
                    AstNode::identifier(span, "len"),
                    vec![CallArg::Value((*self.base).clone())],
                )
            });

            let temp = PotentialDollarIdentifier::new(span, env.context.get_temp("slice_base"));

            let index = AstNode::new(
                span,
                AstNodeType::IndexAccess(AstIndex {
                    base: Box::new(AstNode::identifier(span, &temp)),
                    index: Box::new(AstNode::new(
                        span,
                        AstNodeType::RangeDeclaration(AstRange {
                            from: Some(Box::new(from)),
                            to: Some(Box::new(to)),
                            inclusive: *inclusive,
                        }),
                    )),
                    panic: self.panic,
                }),
            );

            return AstNode::new_temp_scope(vec![
                AstNode::var_decl(
                    span,
                    temp,
                    VarType::Immutable,
                    (*self.base).clone(),
                    ParserDataType::auto(span),
                ),
                index,
            ])
            .lower(env, scope, span, data_type);
        }

        if let Some(overloaded) = env.handle_operator_overloads(
            scope,
            span,
            *self.base.clone(),
            *self.index.clone(),
            data_type.as_ref(),
            Operator::Index,
        )? {
            return Ok(overloaded);
        }

        let is_assign_target = env.scoping.left_side_stack.last().is_some_and(|x| {
            matches!(&x.node_type, AstNodeType::IndexAccess(inner)
                    if inner.base.span == self.base.span && inner.index.span == self.index.span)
        });

        let base_is_mut = !is_assign_target
            && self
                .base
                .type_of(env, scope, span)
                .map(|x| match x {
                    MirDataType::Option(inner) => *inner,
                    x => x,
                })
                .is_some_and(|x| x.is_mut());

        let node = MiddleNode::new(
            MiddleNodeType::IndexAccess(MirIndex {
                base: Box::new(self.base.lower_or_empty(env, scope, span, None)),
                index: Box::new(self.index.lower_or_empty(env, scope, span, None)),
                panic: self.panic,
            }),
            span,
        );

        if base_is_mut {
            return Ok(MiddleNode::new(
                MiddleNodeType::Mut(MirMut {
                    value: Box::new(node),
                }),
                span,
            ));
        }

        Ok(node)
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        if let Some(x) =
            env.get_operator_overload(scope, &self.base, &self.index, None, &Operator::Index)
        {
            let ret = x.return_type.clone();
            return if self.panic {
                Some(ret.unwrap_one_option())
            } else {
                Some(ret)
            };
        }

        let base_type = self.base.type_of(env, scope, span).map(|x| match x {
            MirDataType::Option(x) => *x,
            x => x,
        });

        let index_type = self.index.type_of(env, scope, span);

        let is_mutable = base_type.as_ref().is_some_and(|x| x.is_mut());

        let data_type = match (base_type, index_type) {
            (Some(base_type), Some(MirDataType::Range)) => {
                Some(match base_type.unwrap_all_muts() {
                    MirDataType::List(_) => base_type,
                    MirDataType::Array {
                        element,
                        dimensions,
                    } => {
                        let len = env.range_len(scope, &self.index)?;
                        MirDataType::array_slice_type(element, dimensions, len)
                    }
                    MirDataType::Str => MirDataType::Str,
                    MirDataType::Range => MirDataType::Range,
                    _ => return None,
                })
            }
            (Some(base_type), _) => Some(match base_type.unwrap_all_muts() {
                MirDataType::List(inner) => *inner.clone(),
                MirDataType::Array {
                    element,
                    dimensions,
                } => MirDataType::array_index_type(element, dimensions.get(1..).unwrap_or(&[])),
                MirDataType::Str => MirDataType::Char,
                MirDataType::Range => MirDataType::Int,
                _ => return None,
            }),
            _ => None,
        };

        data_type.map(|data_type| {
            let data_type = if is_mutable {
                MirDataType::Mut(Box::new(data_type))
            } else {
                data_type
            };

            if self.panic {
                data_type
            } else {
                MirDataType::Option(Box::new(data_type))
            }
        })
    }
}

impl MirLowering for AstIdentifier {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let PotentialDollarIdentifier::DollarIdentifier(text) = &self.value.get_ident()
            && text.trim() == "_"
            && let Some(value) = env.scoping.left_side_stack.last().cloned()
        {
            return value.lower(env, scope, span, data_type);
        }

        match env.resolve_potential_node(scope, &self.value, ResolutionOptions::idents()) {
            Ok(KeyOrAstNode::Key(x)) => {
                let key = x.unwrap_variable();

                if let Some(x) = env.symbols.constants.get(&key) {
                    return x.clone().lower(env, scope, span, data_type);
                }

                env.scoping
                    .is_variable_moved(scope, &key)
                    .map_err(|e| env.context.err_at_span(span, e))?;

                Ok(MiddleNode::identifier(span, key))
            }
            Ok(KeyOrAstNode::Node(x)) => x.lower(env, scope, span, data_type),
            Err(err) => {
                if let Some(identifier) = env.resolve_empty_struct_key(scope, &self.value) {
                    Ok(MiddleNode::empty_struct(span, identifier))
                } else {
                    Err(err)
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
        match env
            .resolve_potential_node(scope, &self.value, ResolutionOptions::idents())
            .ok()?
        {
            KeyOrAstNode::Key(iden) => env
                .symbols
                .variables
                .get(&iden.unwrap_variable())
                .map(|x| x.data_type.clone()),
            KeyOrAstNode::Node(x) => x.type_of(env, scope, span),
        }
    }
}
