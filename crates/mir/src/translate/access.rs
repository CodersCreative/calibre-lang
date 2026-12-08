use crate::{
    ast::{MiddleNode, MiddleNodeType, MirField, MirIndex, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{
        VariableKey,
        resolve::{KeyOrAstNode, ResolutionOptions},
    },
    translate::MirLowering,
    typing::MiddleTypeDefType,
};
use calibre_parser::{
    Span,
    ast::{
        Operator,
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType,
            access::{AstField, AstIdentifier, AstIndex, AstScope},
            literals::{AstEnum, AstInt, AstRange},
        },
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

        if let AstNodeType::Identifier(ident) = &self.base.node_type
            && let Ok(ty) = env.resolve_to_data_type(scope, &ident.value)
        {
            if let Some(member) = env.typing.find_impl_member(&ty, field_name) {
                let symbol_name = member.symbol_name.clone();
                return lower_impl_member(env, scope, span, &symbol_name, data_type);
            }

            if let MirDataType::Struct { identifier, .. } = ty
                && let Some(MiddleTypeDefType::Enum { .. }) = env
                    .typing
                    .find_object_from_type_key(&identifier)
                    .map(|x| &x.object_type)
            {
                return AstNode::new(
                    span,
                    AstNodeType::EnumExpression(AstEnum {
                        identifier: Some(ident.value.clone()),
                        value: PotentialDollarIdentifier::new(span, field_name),
                        data: None,
                    }),
                )
                .lower(env, scope, span, data_type);
            }
        }

        let middle =
            MiddleNode::new(
                MiddleNodeType::FieldAccess(MirField {
                    base: Box::new(self.base.clone().lower(env, scope, span, None).map_err(
                        |_| {
                            env.context.err_at_span(
                                span,
                                MiddleErr::FieldAccess(
                                    self.base.to_string(),
                                    field_name.to_string(),
                                ),
                            )
                        },
                    )?),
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
        let ty = self.base.type_of(env, scope, span).or_else(|| {
            if let AstNodeType::Identifier(id) = &self.base.node_type {
                env.resolve_to_data_type(scope, &id.value).ok()
            } else {
                None
            }
        })?;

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

        env.resolve_member_field_type(&ty, &member)
    }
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
        if self.base.scope_access_path(&mut module_path)
            && let Ok(new_scope) = env
                .get_scope_list(scope, &module_path)
                .or_else(|_| env.import_scope_list(scope, &module_path).map(|x| x.0))
        {
            let resolved = env
                .resolve(
                    new_scope,
                    &self.field,
                    ResolutionOptions::default().with_dollar(),
                )?
                .unwrap_dollar();

            return AstNode::identifier(span, resolved).lower(env, new_scope, span, data_type);
        }

        Err(MiddleErr::Scope(format!(
            "Unable to resolve scope expression : {}::{}",
            self.base, self.field
        )))
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        let mut module_path = Vec::new();
        if self.base.scope_access_path(&mut module_path)
            && let Ok(member_scope) = env
                .get_scope_list(scope, &module_path.clone())
                .or_else(|_| env.import_scope_list(scope, &module_path).map(|x| x.0))
        {
            let resolved = env
                .resolve(member_scope, &self.field, ResolutionOptions::idents())
                .map(|x| x.unwrap_variable())
                .ok()?;

            return env
                .symbols
                .variables
                .get(&resolved)
                .map(|x| x.data_type.clone());
        }

        None
    }
}

impl MiddleEnvironment {
    fn range_len(&mut self, scope: ScopeId, index: &AstNode) -> Option<usize> {
        let AstNodeType::RangeDeclaration(AstRange {
            from,
            to,
            inclusive,
        }) = &index.node_type
        else {
            return None;
        };

        let from = self.resolve_macro_constant_or_node(scope, from.as_ref().clone());
        let to = self.resolve_macro_constant_or_node(scope, to.as_ref().clone());

        let AstNodeType::IntLiteral(AstInt { value: from, .. }) = from.node_type else {
            return None;
        };

        let AstNodeType::IntLiteral(AstInt { value: to, .. }) = to.node_type else {
            return None;
        };

        if from.value < 0 || to.value < 0 {
            return None;
        }

        let len = to.value - from.value + isize::from(*inclusive);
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

        // TODO Find a way to get a type to pass into index
        Ok(MiddleNode::new(
            MiddleNodeType::IndexAccess(MirIndex {
                base: Box::new(self.base.lower_or_empty(env, scope, span, None)),
                index: Box::new(self.index.lower_or_empty(env, scope, span, None)),
                panic: self.panic,
            }),
            span,
        ))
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

        Ok(MiddleNode::identifier(
            span,
            match env.resolve_potential_node(scope, &self.value, ResolutionOptions::idents())? {
                KeyOrAstNode::Key(x) => {
                    let key = x.unwrap_variable();

                    if let Some(x) = env.symbols.constants.get(&key) {
                        return x.clone().lower(env, scope, span, data_type);
                    } else {
                        env.scoping
                            .is_variable_moved(scope, &key)
                            .map_err(|e| env.context.err_at_span(span, e))?;

                        key
                    }
                }
                KeyOrAstNode::Node(x) => return x.lower(env, scope, span, data_type),
            },
        ))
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
