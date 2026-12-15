use crate::{
    ast::{MiddleNode, MiddleNodeType, MirVarDecl, types::MirDataType, typing::MirTypable},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{FunctionParamDefault, VariableKey, resolve::ResolutionOptions},
    tags::TagInfo,
    translate::{MirLowering, matching::ast_fn_match_to_function},
};
use calibre_parser::{
    Span,
    ast::{
        binary::BinaryOperator,
        idents::{PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
        nodes::{
            AstNode, AstNodeType, DestructurePattern, VarType,
            access::{AstField, AstIdentifier, AstIndex},
            assignment::AstAssignment,
            binary::AstBinary,
            declaration::{AstDeclaration, AstDeclareDestructure},
            functions::{AstCall, FunctionHeader},
            memory::AstMut,
            scopes::AstScopeDef,
        },
        types::ParserDataType,
    },
};
use tracing::instrument;

impl MiddleEnvironment {
    pub(crate) fn process_parameter_defaults(
        &mut self,
        scope: ScopeId,
        header: &FunctionHeader,
        new_name: VariableKey,
    ) {
        let defaults = FunctionParamDefault::get(self, scope, header);

        if !defaults.is_empty() {
            let index = self.context.increment_counter();

            self.symbols.function_param_defaults.insert(index, defaults);
            self.symbols.name_to_param_defaults.insert(new_name, index);
        }
    }

    pub fn emit_destructure_statements(
        &self,
        tmp_ident: &PotentialDollarIdentifier,
        pattern: &DestructurePattern,
        span: Span,
        is_declaration: bool,
        tuple_len: Option<usize>,
    ) -> Vec<AstNode> {
        let estimated = match pattern {
            DestructurePattern::Tuple(bindings) => bindings.iter().flatten().count(),
            DestructurePattern::Struct(fields) => fields.len(),
        };
        let mut out = Vec::with_capacity(estimated);

        let tmp_member_base = || {
            AstNode::new(
                span,
                AstNodeType::Identifier(AstIdentifier {
                    value: PotentialGenericTypeIdentifier::Identifier(tmp_ident.clone()),
                }),
            )
        };

        let push_binding = |out: &mut Vec<AstNode>,
                            var_type: &VarType,
                            name: &PotentialDollarIdentifier,
                            member: AstNode| {
            if is_declaration {
                out.push(AstNode::new(
                    span,
                    AstNodeType::VariableDeclaration(AstDeclaration {
                        var_type: *var_type,
                        identifier: name.clone(),
                        data_type: ParserDataType::auto(span),
                        value: Box::new(member),
                        declared: false,
                    }),
                ));
            } else {
                out.push(AstNode::new(
                    span,
                    AstNodeType::AssignmentExpression(AstAssignment {
                        identifier: Box::new(AstNode::new(
                            span,
                            AstNodeType::Identifier(AstIdentifier {
                                value: PotentialGenericTypeIdentifier::Identifier(name.clone()),
                            }),
                        )),
                        value: Box::new(member),
                    }),
                ));
            }
        };
        match pattern {
            DestructurePattern::Tuple(bindings) => {
                let mut head = Vec::new();
                let mut tail = Vec::new();
                let mut in_tail = false;

                for binding in bindings {
                    if binding.is_none() {
                        in_tail = true;
                        continue;
                    }

                    if in_tail {
                        tail.push(binding);
                    } else {
                        head.push(binding);
                    }
                }

                let total_tail = tail.len() as i64;
                for (idx, entry) in head.into_iter().enumerate() {
                    if let Some((var_type, name)) = entry {
                        push_binding(&mut out, var_type, name, {
                            AstNode::new(
                                span,
                                AstNodeType::FieldAccess(AstField {
                                    base: Box::new(tmp_member_base()),
                                    field: PotentialDollarIdentifier::new(span, idx),
                                }),
                            )
                        });
                    }
                }

                for (i, entry) in tail.into_iter().enumerate() {
                    if let Some((var_type, name)) = entry {
                        let index = tuple_len.and_then(|len| {
                            let index = len as i64 - total_tail + i as i64;
                            (index >= 0).then_some(index)
                        });

                        let member = if let Some(index) = index {
                            AstNode::new(
                                span,
                                AstNodeType::FieldAccess(AstField {
                                    base: Box::new(tmp_member_base()),
                                    field: PotentialDollarIdentifier::new(span, index),
                                }),
                            )
                        } else {
                            let index_expr = AstNode::new(
                                span,
                                AstNodeType::BinaryExpression(AstBinary {
                                    left: Box::new(AstNode::len(
                                        span,
                                        AstNode::new(
                                            span,
                                            AstNodeType::Identifier(AstIdentifier {
                                                value: PotentialGenericTypeIdentifier::Identifier(
                                                    tmp_ident.clone(),
                                                ),
                                            }),
                                        ),
                                    )),
                                    right: Box::new(AstNode::int(span, total_tail - i as i64)),
                                    operator: BinaryOperator::Sub,
                                }),
                            );

                            // TODO Rewrite this
                            AstNode::new(
                                span,
                                AstNodeType::IndexAccess(AstIndex {
                                    base: Box::new(tmp_member_base()),
                                    index: Box::new(index_expr),
                                    panic: true,
                                }),
                            )
                        };

                        push_binding(&mut out, var_type, name, member);
                    }
                }
            }
            DestructurePattern::Struct(fields) => {
                for (field, var_type, name) in fields {
                    push_binding(
                        &mut out,
                        var_type,
                        name,
                        AstNode::new(
                            span,
                            AstNodeType::FieldAccess(AstField {
                                base: Box::new(tmp_member_base()),
                                field: PotentialDollarIdentifier::new(span, field),
                            }),
                        ),
                    );
                }
            }
        }

        out
    }
}

impl MirLowering for AstDeclaration {
    #[instrument(skip_all)]
    fn lower(
        mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let AstNodeType::FnMatchDeclaration(function) = self.value.node_type.clone() {
            *self.value = AstNode::new(
                self.value.span,
                AstNodeType::FunctionDeclaration(ast_fn_match_to_function(
                    function,
                    self.value.span,
                )),
            );
        }

        let identifier = env
            .resolve(
                scope,
                &self.identifier,
                ResolutionOptions::default().with_dollar(),
            )?
            .unwrap_dollar();

        if let AstNodeType::CallExpression(AstCall {
            caller,
            generic_types,
            args,
            reverse_args,
            ..
        }) = &self.value.node_type
            && let AstNodeType::Identifier(callee_ident) = &caller.node_type
            && callee_ident.value.get_ident().text() == identifier
            && let Some(first_arg) = args.first()
        {
            let first_arg_node: AstNode = first_arg.clone().into();
            let first_ty = env
                .resolve_type_from_node(scope, &first_arg_node)
                .or_else(|| match &first_arg_node.node_type {
                    AstNodeType::Mut(AstMut { value, .. }) => {
                        env.resolve_type_from_node(scope, value.as_ref())
                    }
                    _ => None,
                });

            // TODO Fix invalid conversion of FQP Ident to str
            if let Some(first_ty) = first_ty
                && let Some(mapped_name) = env.resolve_member_fn_name(
                    first_ty.unwrap_all_muts(),
                    &callee_ident.value.get_ident().text(),
                )
                && mapped_name.name() != callee_ident.value.get_ident().text()
            {
                *self.value = AstNode::new(
                    self.value.span,
                    AstNodeType::CallExpression(AstCall {
                        string_fn: None,
                        caller: Box::new(AstNode::identifier(self.value.span, mapped_name)),
                        generic_types: generic_types.clone(),
                        args: args.clone(),
                        reverse_args: reverse_args.clone(),
                    }),
                );
            }
        }

        let node_ty = self.value.type_of(env, scope, span);

        let mut data_type = if self.data_type.is_auto() {
            None
        } else {
            Some(env.resolve_data_type(scope, &self.data_type, ResolutionOptions::typing())?)
        };

        let inferred_error_return = matches!(
            &self.value.node_type,
            AstNodeType::FunctionDeclaration(func) if func.header.has_inferred_error()
        );

        let var_key = if let AstNodeType::FunctionDeclaration(func) = &self.value.node_type {
            data_type = Some(env.compare_types(
                data_type,
                node_ty.clone(),
                Some(&TagInfo::IgnoreInvalidLet),
                span,
            )?);

            let key = if self.declared {
                env.resolve(scope, identifier, ResolutionOptions::idents())?
                    .unwrap_variable()
            } else {
                env.register_variable(
                    scope,
                    identifier,
                    data_type.clone().expect("data_type should be Some by now"),
                    self.var_type,
                )?
            };

            env.add_function_template(scope, key.clone(), func, Vec::new());

            for tag in &env.tagging.tag_info {
                match tag {
                    TagInfo::Init(priority) => {
                        env.tagging.init_functions.push((*priority, key.clone()))
                    }
                    TagInfo::Fin(priority) => {
                        env.tagging.fin_functions.push((*priority, key.clone()))
                    }
                    _ => {}
                }
            }

            env.process_parameter_defaults(scope, &func.header, key.clone());

            Some(key)
        } else {
            None
        };

        if self.var_type == VarType::Constant && var_key.is_none() {
            let var_key = {
                let node_ty = self.value.type_of(env, scope, span).or(node_ty);

                data_type = Some(env.compare_types(
                    data_type,
                    node_ty.clone(),
                    Some(&TagInfo::IgnoreInvalidLet),
                    span,
                )?);

                if self.declared {
                    env.resolve(scope, identifier, ResolutionOptions::idents())?
                        .unwrap_variable()
                } else {
                    env.register_variable(
                        scope,
                        identifier,
                        data_type.clone().expect("data_type should be Some by now"),
                        self.var_type,
                    )?
                }
            };

            env.symbols.constants.insert(var_key, *self.value);

            return Ok(MiddleNode::new(MiddleNodeType::EmptyLine, span));
        }

        let value = self
            .value
            .lower_or_empty(env, scope, span, data_type.clone());

        let var_key = if let Some(var_key) = var_key {
            var_key
        } else {
            let node_ty = value.mir_type_of(env, scope, span).or(node_ty);

            data_type = Some(env.compare_types(
                data_type,
                node_ty.clone(),
                Some(&TagInfo::IgnoreInvalidLet),
                span,
            )?);

            if self.declared {
                env.resolve(scope, identifier, ResolutionOptions::idents())?
                    .unwrap_variable()
            } else {
                env.register_variable(
                    scope,
                    identifier,
                    data_type.clone().expect("data_type should be Some by now"),
                    self.var_type,
                )?
            }
        };

        if inferred_error_return && let MiddleNodeType::FunctionDeclaration(func) = &value.node_type
        {
            if let Some(var) = env.symbols.variables.get_mut(&var_key) {
                var.data_type.set_return_type(func.return_type.clone());
            }

            if let Some(data_type) = data_type.as_mut() {
                data_type.set_return_type(func.return_type.clone());
            }
        }

        Ok(MiddleNode::new(
            MiddleNodeType::VariableDeclaration(MirVarDecl {
                var_type: self.var_type,
                identifier: var_key,
                value: Box::new(value),
                data_type: data_type.expect("data_type should be Some by now"),
            }),
            span,
        ))
    }
}

impl MirLowering for AstDeclareDestructure {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let tmp_ident = PotentialDollarIdentifier::new(span, env.context.get_temp("destructure"));

        let tuple_len = self
            .value
            .type_of(env, scope, span)
            .and_then(|data_type| match data_type.unwrap_all_muts() {
                MirDataType::Tuple(items) => Some(items.len()),
                _ => None,
            });

        let tmp_decl = AstNode::new(
            span,
            AstNodeType::VariableDeclaration(AstDeclaration {
                var_type: VarType::Immutable,
                identifier: tmp_ident.clone(),
                data_type: ParserDataType::auto(span),
                value: self.value,
                declared: false,
            }),
        );

        let mut body = vec![tmp_decl];

        body.extend(env.emit_destructure_statements(
            &tmp_ident,
            &self.pattern,
            span,
            true,
            tuple_len,
        ));

        AstScopeDef {
            body,
            named: None,
            is_temp: true,
            create_new_scope: false,
            define: false,
            is_function_body: false,
        }
        .lower(env, scope, span, None)
    }
}
