use crate::{
    ast::{
        MiddleNode, MiddleNodeType, MirScopeDecl, MirVarDecl,
        types::{MirDataType, TemplateType, unify::TypeImplKey},
    },
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::{FullyQualifiedPath, ScopeId},
    symbols::{
        TypeKey,
        resolve::{Key, ResolutionOptions},
    },
    tags::TagInfo,
    translate::MirLowering,
    typing::{MiddleImpl, MiddleImplMember, MiddleObject, MiddleTypeDefType},
};
use calibre_parser::{
    Span,
    ast::{
        ObjectType, Substitutable,
        idents::{ParserText, PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
        nodes::{
            AstNode, AstNodeType, VarType,
            declaration::AstDeclaration,
            functions::AstFunction,
            misc::AstTag,
            types::{AstImpl, AstType, TypeDefType},
        },
        types::{GenericTypes, ParserDataType},
    },
};
use rustc_hash::FxHashMap;
use std::sync::Arc;
use tracing::instrument;
use ustr::{Ustr, UstrMap};
pub mod errors;

fn function_from_member(node: &AstNode) -> Option<&AstFunction> {
    match &node.node_type {
        AstNodeType::FunctionDeclaration(function) => Some(function),
        AstNodeType::Tag(AstTag { nodes, .. }) => nodes.iter().find_map(function_from_member),
        AstNodeType::VariableDeclaration(AstDeclaration { value, .. }) => {
            function_from_member(value)
        }
        _ => None,
    }
}

impl MirLowering for AstType {
    #[instrument(skip_all, fields(scope, identifier))]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let mut has_default = false;
        let mut has_builder = false;

        for tag in &env.tagging.tag_info {
            if has_builder && has_default {
                break;
            }

            match tag {
                TagInfo::Builder => {
                    has_builder = true;
                }
                TagInfo::Default => {
                    has_default = true;
                }
                _ => {}
            }
        }

        match &self.object {
            TypeDefType::Struct {
                fields: ObjectType::Tuple(fields),
            } if fields.is_empty() => {
                return Err(MiddleErr::At(
                    span,
                    Box::new(MiddleErr::EmptyTypeDef { kind: "struct" }),
                ));
            }
            TypeDefType::Enum { variants, .. } if variants.is_empty() => {
                return Err(MiddleErr::At(
                    span,
                    Box::new(MiddleErr::EmptyTypeDef { kind: "enum" }),
                ));
            }
            _ => {}
        }

        // TODO Work on NewTypes
        if let TypeDefType::NewType(inner) = &self.object {
            let identifier = env
                .resolve(
                    scope,
                    &self.identifier,
                    ResolutionOptions::default().with_dollar(),
                )?
                .unwrap_dollar();

            let inner =
                env.resolve_data_type(scope, inner.as_ref(), ResolutionOptions::typing())?;

            let target_name = match &inner {
                MirDataType::Struct { identifier, .. } => Some(identifier.clone()),
                _ => None,
            };

            {
                let scope_ref = env.scoping.scope_mut_or_err(scope)?;

                scope_ref.type_mappings.insert(identifier, inner);
                scope_ref.type_aliases.insert(identifier);
            }

            if let Some(x) = env.context.in_stdlib
                && let Some(ref y) = target_name
            {
                env.symbols.native_mappings.insert(
                    Ustr::from(&format!("{}.{}", x, identifier)),
                    Key::TypeKey(y.clone()),
                );
            }

            return Ok(MiddleNode {
                node_type: MiddleNodeType::EmptyLine,
                span,
            });
        }

        let ident_key = env.resolve(
            scope,
            &self.identifier,
            ResolutionOptions::default().with_dollar(),
        )?;

        let type_key = match ident_key {
            Key::TypeKey(tk) => tk,
            Key::VariableKey(vk) => TypeKey {
                fully_qualified_path: vk.fully_qualified_path,
            },
        };

        let ident_ustr = *type_key.name();

        let generic_params = match self.identifier {
            PotentialGenericTypeIdentifier::Generic { generic_types, .. } => generic_types
                .iter()
                .map(|x| {
                    env.resolve_data_type(scope, x, ResolutionOptions::default().with_dollar())
                        .map(|x| Ustr::from(&x.impl_name()))
                })
                .collect::<Result<_, MiddleErr>>()?,
            _ => Vec::new(),
        };

        let template_key = MirDataType::Struct {
            identifier: type_key.clone(),
            generic_types: Vec::new(),
        };

        if !generic_params.is_empty() {
            env.add_type_template(
                template_key.clone(),
                generic_params.clone(),
                self.object.clone(),
            );
        }

        if !generic_params.is_empty() {
            env.scoping.push_generic_params(generic_params.clone());
        }

        let object = MiddleTypeDefType::from_type_def_type(env, scope, self.object.clone())?;

        if !generic_params.is_empty() {
            env.scoping.pop_generic_params();
            env.set_type_template_object(&template_key, object.clone());
        }

        has_default = has_default
            || match &object {
                MiddleTypeDefType::Enum {
                    default_variant, ..
                } => default_variant.is_some(),
                MiddleTypeDefType::Struct(_) => false,
                _ => false,
            };

        let default_ident = env
            .resolve(scope, &"Default", ResolutionOptions::typing())
            .ok()
            .map(|k| k.unwrap_typing());

        if generic_params.is_empty() {
            env.typing.objects.insert(
                type_key.clone(),
                MiddleObject {
                    object_type: object.clone(),
                    variables: UstrMap::default(),
                    traits: if let Some(x) = default_ident
                        && has_default
                    {
                        vec![x]
                    } else {
                        Vec::new()
                    },
                    location: env.context.current_location.clone(),
                    scope,
                },
            );
        }

        if generic_params.is_empty()
            && let MiddleTypeDefType::ErrorSet { .. } = &object
        {
            env.synthesize_error_set_overloads(scope, span, ident_ustr.as_str(), &object)?;
        }

        if let Some(x) = env.context.in_stdlib
            && generic_params.is_empty()
        {
            env.symbols.native_mappings.insert(
                Ustr::from(&format!("{}.{}", x, ident_ustr)),
                Key::TypeKey(type_key.clone()),
            );
        }

        let previous_self_type = {
            let scope = env.scoping.scope_mut_or_err(scope)?;

            scope.type_mappings.insert(
                ident_ustr,
                MirDataType::Struct {
                    identifier: type_key.clone(),
                    generic_types: Vec::new(),
                },
            );

            scope.type_mappings.insert(
                Ustr::from("Self"),
                MirDataType::Struct {
                    identifier: type_key.clone(),
                    generic_types: Vec::new(),
                },
            )
        };

        let identifier = ParserText::new(span, ident_ustr);

        let default_node = if has_default && generic_params.is_empty() {
            Some(env.generate_default_impl(scope, span, identifier.clone(), object.clone())?)
        } else {
            None
        };

        let builder_nodes = if has_builder && generic_params.is_empty() {
            Some(env.generate_builder(
                scope,
                span,
                identifier.clone(),
                object.clone(),
                has_default,
            )?)
        } else {
            None
        };

        let accessor_fields = match &self.object {
            TypeDefType::Struct {
                fields: ObjectType::Map(map),
            } => map
                .iter()
                .map(|(name, (tags, ty, _))| (*name, tags.clone(), ty.clone()))
                .collect::<Vec<_>>(),
            _ => Vec::new(),
        };

        let accessor_node = if generic_params.is_empty() && !accessor_fields.is_empty() {
            env.generate_accessors(scope, span, identifier.clone(), accessor_fields)?
        } else {
            None
        };

        let accessor_variants = match &self.object {
            TypeDefType::Enum { variants, .. } => variants
                .iter()
                .map(|(tags, name, payload)| {
                    let resolved = env
                        .resolve(scope, name, ResolutionOptions::default().with_dollar())
                        .ok()
                        .map(|k| k.unwrap_dollar())
                        .unwrap_or_else(|| Ustr::from(name.text()));
                    (resolved, tags.clone(), payload.clone())
                })
                .collect::<Vec<_>>(),
            _ => Vec::new(),
        };

        let accessor_node = if generic_params.is_empty() && !accessor_variants.is_empty() {
            env.generate_enum_accessors(scope, span, identifier.clone(), accessor_variants)?
        } else {
            None
        }
        .or(accessor_node);

        {
            let scope = env.scoping.scope_mut_or_err(scope)?;

            if let Some(prev) = previous_self_type {
                scope.type_mappings.insert(Ustr::from("Self"), prev);
            }
        }

        let mut body = Vec::new();

        if let Some(node) = default_node {
            body.push(node);
        }

        if let Some(nodes) = builder_nodes {
            body.push(nodes.0);
            body.push(nodes.1);
        }

        if let Some(node) = accessor_node {
            body.push(node);
        }

        match body.len() {
            0 => Ok(MiddleNode {
                node_type: MiddleNodeType::EmptyLine,
                span,
            }),
            1 => Ok(body.remove(0)),
            _ => Ok(MiddleNode {
                node_type: MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                    label: None,
                    body: body.into_boxed_slice(),
                    create_new_scope: false,
                    is_temp: false,
                    function_body: false,
                    scope_id: scope,
                }),
                span,
            }),
        }
    }
}

struct GenericParamState {
    params: Vec<Ustr>,
    prev_mappings: Vec<(Ustr, Option<MirDataType>)>,
}

impl GenericParamState {
    fn setup(
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        generics: &GenericTypes,
    ) -> Result<Self, MiddleErr> {
        let mut prev_mappings = Vec::new();
        let generics = generics
            .0
            .iter()
            .map(|generic| {
                let name = env
                    .resolve(scope, generic, ResolutionOptions::default().with_dollar())
                    .map(|k| k.unwrap_dollar())?;
                Ok((
                    name,
                    TypeKey {
                        fully_qualified_path: Arc::new(FullyQualifiedPath {
                            name: Some(name),
                            parent: None,
                        }),
                    },
                ))
            })
            .collect::<Result<Vec<_>, MiddleErr>>()?;

        if let Ok(scope_ref) = env.scoping.scope_mut_or_err(scope) {
            for (name, key) in generics.clone().into_iter() {
                prev_mappings.push((name, scope_ref.type_mappings.get(&name).cloned()));
                scope_ref.type_mappings.insert(
                    name,
                    MirDataType::Struct {
                        identifier: key,
                        generic_types: Vec::new(),
                    },
                );
            }
        }

        let params: Vec<Ustr> = generics.into_iter().map(|x| x.0).collect();

        if !params.is_empty() {
            env.scoping.push_generic_params(params.clone());

            for param in &params {
                let _ = env.register_variable(scope, *param, MirDataType::Int, VarType::Constant);
            }
        }

        Ok(GenericParamState {
            params,
            prev_mappings,
        })
    }

    fn restore(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        previous_self_type: Option<MirDataType>,
    ) {
        let scope = env.scoping.scope_mut_or_err(scope);

        if let Ok(scope) = scope {
            if let Some(prev) = previous_self_type {
                scope.type_mappings.insert(Ustr::from("Self"), prev);
            }

            for (name, prev) in self.prev_mappings {
                if let Some(prev) = prev {
                    scope.type_mappings.insert(name, prev);
                } else {
                    scope.type_mappings.remove(&name);
                }
            }

            if !self.params.is_empty() {
                env.scoping.pop_generic_params();
            }
        }
    }
}

struct ProcessedVariable {
    node: AstNode,
    identifier: Ustr,
    is_dependant: bool,
}

impl ProcessedVariable {
    fn process(
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        resolved_target: &TemplateType,
        generic_params: &[Ustr],
        impl_key: Ustr,
        var: AstNode,
    ) -> Result<Option<Self>, MiddleErr> {
        let span = var.span;

        match var.node_type {
            AstNodeType::VariableDeclaration(AstDeclaration {
                var_type,
                identifier,
                value,
                data_type,
                declared: _,
            }) => {
                let value_span = value.span;

                let value = match value.node_type {
                    AstNodeType::FnMatchDeclaration(function) => Box::new(AstNode::new(
                        value_span,
                        AstNodeType::FunctionDeclaration(function.to_function(value_span)),
                    )),
                    node_type => Box::new(AstNode {
                        span: value_span,
                        node_type,
                    }),
                };

                let mut subst = FxHashMap::default();

                subst.insert(
                    String::from("Self"),
                    ParserDataType::from(MirDataType::from(resolved_target)),
                );

                let value = Box::new((*value).clone().substitute(&subst));

                let identifier = env
                    .resolve(
                        scope,
                        &identifier,
                        ResolutionOptions::default().with_dollar(),
                    )?
                    .unwrap_dollar();

                let resolved_iden = format!("{}.{}", impl_key, identifier);

                let is_dependant = match &value.node_type {
                    AstNodeType::FunctionDeclaration(AstFunction { header, .. }) => {
                        let param_type = if let Some(Some(param)) =
                            header.parameters.first().map(|x| &x.data_type)
                        {
                            env.resolve_data_type(scope, param, ResolutionOptions::typing())
                                .ok()
                                .map(|x| x.unwrap_all_muts().clone())
                        } else if let Some(Some(node)) =
                            header.parameters.first().map(|x| x.default.clone())
                        {
                            env.resolve_type_from_node(scope, &node)
                                .map(|x| x.unwrap_all_muts().clone())
                        } else {
                            None
                        };

                        if let Some(ref param_type) = param_type {
                            resolved_target.can_unify(
                                &env.template_form(param_type),
                                generic_params,
                                &mut FxHashMap::default(),
                            )
                        } else {
                            false
                        }
                    }
                    _ => false,
                };

                Ok(Some(ProcessedVariable {
                    node: AstNode {
                        span,
                        node_type: AstNodeType::VariableDeclaration(AstDeclaration {
                            var_type,
                            identifier: PotentialDollarIdentifier::Identifier(ParserText::from(
                                resolved_iden,
                            )),
                            value,
                            data_type,
                            declared: false,
                        }),
                    },
                    identifier,
                    is_dependant,
                }))
            }
            AstNodeType::Tag(AstTag {
                mut nodes,
                tag,
                arguments,
            }) => {
                if nodes.len() != 1 {
                    return Err(MiddleErr::At(
                        span,
                        Box::new(MiddleErr::InternalExpectedVariableInImpl),
                    ));
                }

                let node = nodes.swap_remove(0);

                if let Some(inner) =
                    Self::process(env, scope, resolved_target, generic_params, impl_key, node)?
                {
                    Ok(Some(ProcessedVariable {
                        node: AstNode::new(
                            Span::default(),
                            AstNodeType::Tag(AstTag {
                                nodes: vec![inner.node],
                                tag,
                                arguments,
                            }),
                        ),
                        identifier: inner.identifier,
                        is_dependant: inner.is_dependant,
                    }))
                } else {
                    Ok(None)
                }
            }
            AstNodeType::TypeDeclaration { .. } => Ok(None),
            _ => Err(MiddleErr::At(
                span,
                Box::new(MiddleErr::InternalExpectedVariableInImpl),
            )),
        }
    }
}

impl MirLowering for AstImpl {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if env.is_type_alias(scope, &self.target) {
            return Err(MiddleErr::At(
                span,
                Box::new(MiddleErr::ImplOnTypeAlias(self.target.to_string())),
            ));
        }

        let generic_state = GenericParamState::setup(env, scope, &self.generics)?;
        let generic_params = &generic_state.params;

        let resolved_template = env
            .resolve_template_type(scope, &self.target, ResolutionOptions::typing())?
            .unwrap_all_muts()
            .clone();

        let resolved = MirDataType::from(&resolved_template);

        if !generic_params.is_empty()
            && let TemplateType::Struct { identifier, .. } = &resolved_template
        {
            // TODO Probably add the generic types here
            let key = MirDataType::Struct {
                identifier: identifier.clone(),
                generic_types: Vec::new(),
            };

            if let Some(template) = env.monomorphizer.generic_type_templates.get_mut(&key) {
                template.impls.push(AstNode::new(
                    span,
                    AstNodeType::ImplDeclaration(AstImpl {
                        generics: self.generics.clone(),
                        target: self.target.clone(),
                        variables: self.variables.clone(),
                    }),
                ));
            }
        }

        let impl_key = Ustr::from(&resolved_template.to_string());
        let target_key = TypeImplKey::from(&resolved_template);

        let mut imp = MiddleImpl::new_inherent(
            resolved_template.clone(),
            generic_params.clone(),
            env.context.current_location.clone(),
        );

        let placeholders: Vec<_> = self
            .variables
            .iter()
            .filter_map(|var| {
                if let AstNodeType::VariableDeclaration(AstDeclaration { identifier, .. }) =
                    &var.node_type
                {
                    let identifier = env
                        .resolve(
                            scope,
                            identifier,
                            ResolutionOptions::default().with_dollar(),
                        )
                        .ok()?
                        .unwrap_dollar();

                    let resolved_iden = Ustr::from(&format!("{}.{}", impl_key, identifier));
                    let symbol_name = env.get_new_variable_key(scope, resolved_iden).ok()?;

                    Some((identifier, symbol_name, generic_params.clone()))
                } else {
                    None
                }
            })
            .collect();

        let type_defs: Vec<_> = self
            .variables
            .iter()
            .filter_map(|var| {
                if let AstNodeType::TypeDeclaration(AstType {
                    identifier, object, ..
                }) = &var.node_type
                {
                    let ident = env
                        .resolve(
                            scope,
                            identifier.get_ident(),
                            ResolutionOptions::default().with_dollar(),
                        )
                        .ok()?
                        .unwrap_dollar();
                    if let TypeDefType::NewType(inner) = object {
                        let resolved_ty = env
                            .resolve_data_type(scope, inner.as_ref(), ResolutionOptions::typing())
                            .ok()?
                            .unwrap_all_muts()
                            .clone();
                        Some((ident, resolved_ty))
                    } else {
                        None
                    }
                } else {
                    None
                }
            })
            .collect();

        for (identifier, symbol_name, generic_params) in placeholders {
            imp.insert_member_placeholder(identifier, symbol_name, generic_params);
        }

        for (ident, ty) in type_defs {
            imp.assoc_types.insert(ident, ty);
        }

        let previous_self_type = env.scoping.scope_mut_or_err(scope).ok().and_then(|scope| {
            scope
                .type_mappings
                .insert(Ustr::from("Self"), resolved.clone())
        });

        env.typing.add_inherent_impl(imp);

        let statements = self
            .variables
            .into_iter()
            .filter_map(|var| {
                let processed = match ProcessedVariable::process(
                    env,
                    scope,
                    &resolved_template,
                    generic_params,
                    impl_key,
                    var,
                ) {
                    Ok(Some(x)) => x,
                    Ok(None) => return None,
                    Err(e) => return Some(Err(e)),
                };

                let generic_function = function_from_member(&processed.node).cloned();
                let func_template = if let Some(func) = &generic_function
                    && !func.header.generics.0.is_empty()
                {
                    Some(processed.node.clone())
                } else {
                    None
                };

                let dec = processed.node.lower_or_empty(env, scope, span, None);

                let new_name = match &dec.node_type {
                    MiddleNodeType::VariableDeclaration(MirVarDecl { identifier, .. }) => {
                        identifier
                    }
                    MiddleNodeType::EmptyLine => return None,
                    x => {
                        return Some(Err(MiddleErr::At(
                            dec.span,
                            Box::new(MiddleErr::InternalImplBodyNotVariableDeclaration(Box::new(
                                x.clone().into(),
                            ))),
                        )));
                    }
                };

                if let Some(function) = &generic_function
                    && (!generic_params.is_empty() || !function.header.generics.0.is_empty())
                {
                    env.add_function_template(
                        scope,
                        new_name.clone(),
                        function,
                        generic_params.clone(),
                    );
                }

                if let Some(impl_ref) = env
                    .typing
                    .inherent_impls
                    .get_mut(&target_key)
                    .and_then(|v| v.last_mut())
                {
                    let has_method_generics = func_template.is_some();

                    impl_ref.insert_member(
                        processed.identifier,
                        MiddleImplMember {
                            symbol_name: new_name.clone(),
                            generic_params: generic_params.clone(),
                            dependant: processed.is_dependant,
                            has_method_generics,
                        },
                    );
                }

                Some(Ok(dec))
            })
            .collect::<Result<Vec<_>, MiddleErr>>()?;

        generic_state.restore(env, scope, previous_self_type);

        Ok(MiddleNode {
            node_type: MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                label: None,
                body: statements.into_boxed_slice(),
                create_new_scope: false,
                is_temp: false,
                function_body: false,
                scope_id: scope,
            }),
            span,
        })
    }
}
