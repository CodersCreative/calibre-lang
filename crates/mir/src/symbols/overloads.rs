use crate::{
    ast::{InlineMode, MiddleNode, MiddleNodeType, MirCall, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::MiddleOverload,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        Operator,
        nodes::{AstNode, AstNodeType, memory::AstMut},
    },
};
use rustc_hash::FxHashMap;
use tracing::instrument;

impl MiddleEnvironment {
    #[inline]
    pub fn resolve_operator_or_bool(
        &mut self,
        scope: ScopeId,
        left: &AstNode,
        right: &AstNode,
        data_type: Option<&MirDataType>,
        operator: Operator,
    ) -> Option<MirDataType> {
        self.get_operator_overload(scope, left, right, data_type, &operator)
            .map(|x| MirDataType::from(&x.return_type))
            .or(Some(MirDataType::Bool))
    }

    #[instrument(skip_all)]
    pub fn handle_operator_overloads(
        &mut self,
        scope: ScopeId,
        span: Span,
        mut left: AstNode,
        right: AstNode,
        data_type: Option<&MirDataType>,
        operator: Operator,
    ) -> Result<Option<MiddleNode>, MiddleErr> {
        if matches!(operator, Operator::As) {
            return Ok(None);
        }

        if let (Some(mut left_ty), Some(right_ty)) = (
            self.resolve_type_from_node(scope, &left),
            self.resolve_type_from_node(scope, &right),
        ) {
            let left_is_option = matches!(left_ty, MirDataType::Option(_));
            if operator == Operator::Index {
                left_ty = match left_ty {
                    MirDataType::Option(inner) => *inner,
                    x => x,
                };
            }

            let left_is_mut = left_ty.is_mut();

            let left_template = self.template_form(&left_ty);
            let right_template = self.template_form(&right_ty);

            let expected_template = data_type.map(|x| self.template_form(x));

            let matches_overload = |overload: &MiddleOverload| {
                overload.parameters.len() == 2
                    && overload.operator == operator
                    && overload.parameters[0].matches(
                        &left_template,
                        &overload
                            .generic_params
                            .iter()
                            .map(|x| x.as_str())
                            .collect::<Vec<_>>(),
                    )
                    && overload.parameters[1].matches(
                        &right_template,
                        &overload
                            .generic_params
                            .iter()
                            .map(|x| x.as_str())
                            .collect::<Vec<_>>(),
                    )
                    && expected_template.as_ref().is_none_or(|x| {
                        overload.return_type.matches(
                            x,
                            &overload
                                .generic_params
                                .iter()
                                .map(|x| x.as_str())
                                .collect::<Vec<_>>(),
                        )
                    })
            };

            let candidates: Vec<MiddleOverload> = self
                .symbols
                .overloads
                .iter()
                .filter(|x| matches_overload(x))
                .cloned()
                .collect();

            let overload = if operator == Operator::Index {
                candidates
                    .iter()
                    .find(|x| x.parameters[0].is_mut() == left_is_mut)
                    .or_else(|| candidates.first())
                    .cloned()
            } else {
                candidates.first().cloned()
            };

            if let Some(overload) = overload {
                if operator == Operator::Index && left_is_option {
                    left = AstNode::unwrap_or_panic(span, left);
                }

                if operator == Operator::Index
                    && overload.parameters.first().is_some_and(|p| p.is_mut())
                    && !left_is_mut
                {
                    left = AstNode::new(
                        left.span,
                        AstNodeType::Mut(AstMut {
                            value: Box::new(left),
                        }),
                    );
                }

                if overload.generic_params.is_empty() {
                    return Ok(Some(MiddleNode {
                        node_type: MiddleNodeType::CallExpression(MirCall {
                            caller: Box::new(MiddleNode::identifier(span, overload.func.clone())),
                            args: Box::new([
                                left.lower(
                                    self,
                                    scope,
                                    span,
                                    overload.parameters.first().map(MirDataType::from),
                                )?,
                                right.lower(
                                    self,
                                    scope,
                                    span,
                                    overload.parameters.last().map(MirDataType::from),
                                )?,
                            ]),
                            inline: InlineMode::Auto,
                        }),
                        span,
                    }));
                }

                let arg_types = vec![left_ty.clone(), right_ty.clone()];
                let key = self.monomorphize_overload(scope, &overload, arg_types, data_type)?;

                return Ok(Some(MiddleNode {
                    node_type: MiddleNodeType::CallExpression(MirCall {
                        caller: Box::new(MiddleNode::identifier(span, key)),
                        args: Box::new([
                            left.lower(self, scope, span, Some(left_ty.clone()))?,
                            right.lower(self, scope, span, Some(right_ty.clone()))?,
                        ]),
                        inline: InlineMode::Auto,
                    }),
                    span,
                }));
            }
        }

        Ok(None)
    }

    #[instrument(skip_all)]
    pub fn handle_as_overload(
        &mut self,
        scope: ScopeId,
        span: Span,
        value: AstNode,
        target: &MirDataType,
    ) -> Result<Option<MiddleNode>, MiddleErr> {
        let Some(left_ty) = self
            .resolve_type_from_node(scope, &value)
            .map(|ty| self.template_form(&ty))
        else {
            return Ok(None);
        };
        let target_template = self.template_form(target);
        let left_is_mut = left_ty.is_mut();
        let candidates: Vec<MiddleOverload> = self
            .symbols
            .overloads
            .iter()
            .filter(|x| matches!(x.operator, Operator::As))
            .filter(|x| x.parameters.len() == 1)
            .filter(|x| {
                let generic_names = x
                    .generic_params
                    .iter()
                    .map(|x| x.as_str())
                    .collect::<Vec<_>>();

                if !x.parameters[0].matches(&left_ty, &generic_names) {
                    return false;
                }

                if let Some(t) = x.return_type.unwrap_one_result() {
                    t.matches(&target_template, &generic_names)
                } else {
                    x.return_type.is_gen()
                        && x.return_type.matches(&target_template, &generic_names)
                }
            })
            .cloned()
            .collect();

        let overload = candidates
            .iter()
            .find(|x| x.parameters[0].is_mut() == left_is_mut)
            .or_else(|| candidates.first())
            .cloned();

        if let Some(overload) = overload {
            if overload.generic_params.is_empty() {
                return Ok(Some(MiddleNode {
                    node_type: MiddleNodeType::CallExpression(MirCall {
                        caller: Box::new(MiddleNode::identifier(span, overload.func.clone())),
                        args: Box::new([value.lower(
                            self,
                            scope,
                            span,
                            overload.parameters.first().map(MirDataType::from),
                        )?]),
                        inline: InlineMode::Auto,
                    }),
                    span,
                }));
            }

            let arg_types = vec![MirDataType::from(&left_ty)];

            let mut overload = overload;
            if let Some(ok) = overload.return_type.unwrap_one_result().cloned() {
                overload.return_type = ok;
            }

            if !self.as_overload_return_matches(&overload, &arg_types, target)? {
                return Ok(None);
            }

            let key = self.monomorphize_overload(scope, &overload, arg_types, Some(target))?;

            return Ok(Some(MiddleNode {
                node_type: MiddleNodeType::CallExpression(MirCall {
                    caller: Box::new(MiddleNode::identifier(span, key)),
                    args: Box::new([value.lower(
                        self,
                        scope,
                        span,
                        Some(MirDataType::from(&left_ty)),
                    )?]),
                    inline: InlineMode::Auto,
                }),
                span,
            }));
        }

        Ok(None)
    }

    #[instrument(skip_all)]
    pub fn handle_as_overload_exists(
        &mut self,
        scope: ScopeId,
        value: AstNode,
        target: &MirDataType,
    ) -> Result<bool, MiddleErr> {
        let Some(left_ty) = self
            .resolve_type_from_node(scope, &value)
            .map(|ty| self.template_form(&ty))
        else {
            return Ok(false);
        };
        let target_template = self.template_form(target);
        let overload = self
            .symbols
            .overloads
            .iter()
            .filter(|x| matches!(x.operator, Operator::As))
            .filter(|x| x.parameters.len() == 1)
            .find(|x| {
                if x.parameters[0].matches(
                    &left_ty,
                    &x.generic_params
                        .iter()
                        .map(|x| x.as_str())
                        .collect::<Vec<_>>(),
                ) && let Some(t) = x.return_type.unwrap_one_result()
                    && t.matches(
                        &target_template,
                        &x.generic_params
                            .iter()
                            .map(|x| x.as_str())
                            .collect::<Vec<_>>(),
                    )
                {
                    true
                } else {
                    false
                }
            })
            .cloned();

        let Some(overload) = overload else {
            return Ok(false);
        };

        if overload.generic_params.is_empty() {
            return Ok(true);
        }

        self.as_overload_return_matches(&overload, &[MirDataType::from(&left_ty)], target)
    }

    fn as_overload_return_matches(
        &mut self,
        overload: &MiddleOverload,
        arg_types: &[MirDataType],
        target: &MirDataType,
    ) -> Result<bool, MiddleErr> {
        let mut return_type = overload.return_type.clone();
        if let Some(ok) = return_type.unwrap_one_result().cloned() {
            return_type = ok;
        }

        let concrete_args = self.infer_concrete_type_args_template(
            &overload.generic_params,
            &overload.parameters,
            &return_type,
            arg_types,
            Some(target),
        )?;

        if concrete_args.iter().any(|x| x.is_dyn()) {
            return Ok(true);
        }

        let subst: FxHashMap<String, MirDataType> = overload
            .generic_params
            .iter()
            .map(|p| p.as_str().to_string())
            .zip(concrete_args)
            .collect();

        Ok(return_type
            .substitute(&subst)
            .matches(&self.template_form(target), &[]))
    }

    #[instrument(skip_all)]
    pub fn handle_index_assign_overload(
        &mut self,
        scope: ScopeId,
        span: Span,
        mut base: AstNode,
        index: AstNode,
        value: AstNode,
        data_type: Option<&MirDataType>,
    ) -> Result<Option<MiddleNode>, MiddleErr> {
        if let AstNodeType::IndexAccess(inner) = &base.node_type {
            let is_overloaded = self
                .get_operator_overload(
                    scope,
                    inner.base.as_ref(),
                    inner.index.as_ref(),
                    None,
                    &Operator::Index,
                )
                .is_some();

            if is_overloaded {
                base = AstNode::unwrap_or_panic(span, base);
            } else if let AstNodeType::IndexAccess(index_access) = &mut base.node_type {
                index_access.panic = true;
            }
        }

        let (Some(base_ty), Some(index_ty), Some(value_ty)) = (
            self.resolve_type_from_node(scope, &base),
            self.resolve_type_from_node(scope, &index),
            self.resolve_type_from_node(scope, &value),
        ) else {
            return Ok(None);
        };

        let base_ty = match base_ty {
            MirDataType::Option(inner) => *inner,
            x => x,
        };

        let base_template = self.template_form(&base_ty);
        let index_template = self.template_form(&index_ty);
        let value_template = self.template_form(&value_ty);

        let expected_template = data_type.map(|x| self.template_form(x));

        let candidates: Vec<MiddleOverload> = self
            .symbols
            .overloads
            .iter()
            .filter(|x| matches!(x.operator, Operator::IndexAssign))
            .filter(|x| x.parameters.len() == 3)
            .filter(|overload| {
                overload.parameters[0].matches(
                    &base_template,
                    &overload
                        .generic_params
                        .iter()
                        .map(|x| x.as_str())
                        .collect::<Vec<_>>(),
                ) && overload.parameters[1].matches(
                    &index_template,
                    &overload
                        .generic_params
                        .iter()
                        .map(|x| x.as_str())
                        .collect::<Vec<_>>(),
                ) && overload.parameters[2].matches(
                    &value_template,
                    &overload
                        .generic_params
                        .iter()
                        .map(|x| x.as_str())
                        .collect::<Vec<_>>(),
                ) && expected_template.as_ref().is_none_or(|x| {
                    overload.return_type.matches(
                        x,
                        &overload
                            .generic_params
                            .iter()
                            .map(|x| x.as_str())
                            .collect::<Vec<_>>(),
                    )
                })
            })
            .cloned()
            .collect();

        let overload = candidates
            .iter()
            .find(|x| x.parameters.first().is_some_and(|p| p.is_mut()))
            .or_else(|| candidates.first())
            .cloned();

        if let Some(overload) = overload {
            let base =
                if overload.parameters.first().is_some_and(|p| p.is_mut()) && !base_ty.is_mut() {
                    AstNode::new(
                        base.span,
                        AstNodeType::Mut(AstMut {
                            value: Box::new(base),
                        }),
                    )
                } else {
                    base
                };

            if overload.generic_params.is_empty() {
                return Ok(Some(MiddleNode {
                    node_type: MiddleNodeType::CallExpression(MirCall {
                        caller: Box::new(MiddleNode::identifier(span, overload.func.clone())),
                        args: Box::new([
                            base.lower(
                                self,
                                scope,
                                span,
                                overload.parameters.first().map(MirDataType::from),
                            )?,
                            index.lower(
                                self,
                                scope,
                                span,
                                overload.parameters.get(1).map(MirDataType::from),
                            )?,
                            value.lower(
                                self,
                                scope,
                                span,
                                overload.parameters.last().map(MirDataType::from),
                            )?,
                        ]),
                        inline: InlineMode::Auto,
                    }),
                    span,
                }));
            }

            let arg_types = vec![base_ty.clone(), index_ty.clone(), value_ty.clone()];
            let key = self.monomorphize_overload(scope, &overload, arg_types, data_type)?;

            return Ok(Some(MiddleNode {
                node_type: MiddleNodeType::CallExpression(MirCall {
                    caller: Box::new(MiddleNode::identifier(span, key)),
                    args: Box::new([
                        base.lower(self, scope, span, Some(base_ty.clone()))?,
                        index.lower(self, scope, span, Some(index_ty.clone()))?,
                        value.lower(self, scope, span, Some(value_ty.clone()))?,
                    ]),
                    inline: InlineMode::Auto,
                }),
                span,
            }));
        }

        Ok(None)
    }

    pub fn get_operator_overload(
        &mut self,
        scope: ScopeId,
        left: &AstNode,
        right: &AstNode,
        data_type: Option<&MirDataType>,
        operator: &Operator,
    ) -> Option<&MiddleOverload> {
        let (Some(mut left_ty), Some(right_ty)) = (
            self.resolve_type_from_node(scope, left),
            self.resolve_type_from_node(scope, right),
        ) else {
            return None;
        };

        if operator == &Operator::Index {
            left_ty = match left_ty {
                MirDataType::Option(inner) => *inner,
                x => x,
            };
        }

        let left_is_mut = left_ty.is_mut();

        let left_template = self.template_form(&left_ty);
        let right_template = self.template_form(&right_ty);

        let expected_template = data_type.map(|x| self.template_form(x));

        let candidates: Vec<&MiddleOverload> = self
            .symbols
            .overloads
            .iter()
            .filter(|x| x.parameters.len() == 2 && &x.operator == operator)
            .filter(|overload| {
                overload.parameters[0].matches(
                    &left_template,
                    &overload
                        .generic_params
                        .iter()
                        .map(|x| x.as_str())
                        .collect::<Vec<_>>(),
                ) && overload.parameters[1].matches(
                    &right_template,
                    &overload
                        .generic_params
                        .iter()
                        .map(|x| x.as_str())
                        .collect::<Vec<_>>(),
                ) && expected_template.as_ref().is_none_or(|x| {
                    overload.return_type.matches(
                        x,
                        &overload
                            .generic_params
                            .iter()
                            .map(|x| x.as_str())
                            .collect::<Vec<_>>(),
                    )
                })
            })
            .collect();

        if operator == &Operator::Index {
            candidates
                .iter()
                .find(|x| x.parameters[0].is_mut() == left_is_mut)
                .copied()
                .or_else(|| candidates.first().copied())
        } else {
            candidates.first().copied()
        }
    }
}
