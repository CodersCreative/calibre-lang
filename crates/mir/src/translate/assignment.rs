use crate::{
    ast::{MiddleNode, MiddleNodeType, MirAssignment, types::MirDataType, typing::MirTypable},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::resolve::ResolutionOptions,
    tags::TagInfo,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        binary::BinaryOperator,
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType, DestructurePattern, VarType,
            access::{AstField, AstIndex, AstScope},
            assignment::{AstAssignDestructure, AstAssignment},
            binary::AstBinary,
            conditionals::{AstIf, AstTernary, IfComparisonType, TernaryType},
            declaration::AstDeclaration,
            functions::CallArg,
            memory::AstMut,
        },
        types::ParserDataType,
    },
};
use tracing::instrument;

impl MiddleEnvironment {
    pub fn check_if_mutable(&mut self, scope: ScopeId, node: &AstNode) -> Option<bool> {
        let is_mutable = match &node.node_type {
            AstNodeType::Identifier(x) => {
                let ident = self
                    .resolve(scope, &x.value, ResolutionOptions::idents())
                    .ok()?
                    .unwrap_variable();
                self.symbols.variables.get(&ident)?.var_type == VarType::Mutable
            }
            AstNodeType::Ternary(x) => self.check_if_mutable(scope, &x.then).map(|y| {
                x.otherwise
                    .as_ref()
                    .and_then(|y| self.check_if_mutable(scope, y))
                    .unwrap_or(true)
                    && y
            })?,
            AstNodeType::Mut(AstMut { value, .. }) => self.check_if_mutable(scope, value)?,
            AstNodeType::FieldAccess(AstField { base, .. })
            | AstNodeType::IndexAccess(AstIndex { base, .. })
            | AstNodeType::ScopeAccess(AstScope { base, .. }) => {
                self.check_if_mutable(scope, base)?
            }
            _ => return None,
        };

        if is_mutable {
            Some(is_mutable)
        } else {
            let ty = node.type_of(self, scope, node.span);
            Some(ty.is_some_and(|x| matches!(x, MirDataType::Mut(_))))
        }
    }
}

impl MirLowering for AstAssignment {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        original_data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let AstNodeType::TupleLiteral(values) = self.identifier.node_type {
            return AstAssignDestructure {
                pattern: DestructurePattern::Tuple(
                    values
                        .values
                        .into_iter()
                        .map(|x| {
                            if let AstNodeType::Identifier(x) = x.node_type {
                                Some((VarType::Constant, x.value.get_ident().clone()))
                            } else {
                                None
                            }
                        })
                        .collect(),
                ),
                value: self.value,
            }
            .lower(env, scope, span, original_data_type);
        }

        env.scoping.left_side_stack.push(*self.identifier.clone());

        let mut identifier_type = self
            .identifier
            .type_of(env, scope, self.identifier.span)
            .map(|x| {
                if matches!(self.identifier.node_type, AstNodeType::IndexAccess(_)) {
                    match x {
                        MirDataType::Option(inner) => *inner,
                        other => other,
                    }
                } else {
                    x
                }
            })
            .or(original_data_type.clone());

        let value_type = self.value.type_of(env, scope, span);

        let data_type = original_data_type
            .clone()
            .or_else(|| identifier_type.clone())
            .or_else(|| value_type.clone());

        if env
            .check_if_mutable(scope, &self.identifier)
            .is_some_and(|x| !x)
        {
            return Err(env.context.err_at_span(
                self.identifier.span,
                MiddleErr::InvalidMutation(self.identifier.to_string()),
            ));
        }

        if let AstNodeType::BinaryExpression(AstBinary {
            left,
            right,
            operator,
        }) = &self.value.node_type
            && matches!(operator, BinaryOperator::Shl | BinaryOperator::Shr)
            && left.node_type == self.identifier.as_ref().node_type
            && identifier_type
                .clone()
                .map(|x| x.unwrap_all_muts().clone())
                .is_some_and(|x| x.is_list())
        {
            let method = if matches!(operator, BinaryOperator::Shl) {
                "push_back"
            } else {
                "push_front"
            };

            let identifier =
                PotentialDollarIdentifier::new(span, env.context.get_temp("list_append"));
            let target = (*self.identifier).clone();

            let node = AstNode::new_temp_scope(vec![
                AstNode::new(
                    span,
                    AstNodeType::VariableDeclaration(AstDeclaration {
                        var_type: VarType::Immutable,
                        identifier: identifier.clone(),
                        data_type: ParserDataType::auto(span),
                        value: Box::new((**right).clone()),
                        declared: false,
                    }),
                ),
                AstNode::call(
                    span,
                    AstNode::member(span, target, method),
                    vec![CallArg::Value(AstNode::identifier(span, &identifier))],
                ),
                AstNode::new(span, AstNodeType::EmptyLine),
            ]);

            let _ = env.scoping.left_side_stack.pop();
            return node.lower(env, scope, span, None);
        }

        let mut value = match self.identifier.node_type {
            AstNodeType::Ternary(AstTernary {
                comparison,
                then,
                otherwise: Some(otherwise),
                ternary_type: TernaryType::Normal,
            }) => {
                return AstNode {
                    node_type: AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::If(*comparison)),
                        then: Box::new(AstNode::new(
                            span,
                            AstNodeType::AssignmentExpression(AstAssignment {
                                identifier: then,
                                value: self.value.clone(),
                            }),
                        )),
                        otherwise: Some(Box::new(AstNode::new(
                            span,
                            AstNodeType::AssignmentExpression(AstAssignment {
                                identifier: otherwise,
                                value: self.value,
                            }),
                        ))),
                    }),
                    span,
                }
                .lower(env, scope, span, None);
            }
            AstNodeType::Ternary(AstTernary {
                comparison,
                then,
                otherwise: None,
                ternary_type: TernaryType::Option,
            }) => {
                return AstNode {
                    node_type: AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::If(*comparison)),
                        then: Box::new(AstNode::new(
                            span,
                            AstNodeType::AssignmentExpression(AstAssignment {
                                identifier: then,
                                value: self.value.clone(),
                            }),
                        )),
                        otherwise: None,
                    }),
                    span,
                }
                .lower(env, scope, span, None);
            }
            AstNodeType::FieldAccess(AstField { base, field }) => MirAssignment {
                identifier: Box::new(
                    AstNode::new(span, AstNodeType::FieldAccess(AstField { base, field }))
                        .lower_or_empty(env, scope, span, data_type.clone()),
                ),
                value: Box::new(
                    self.value
                        .lower_or_empty(env, scope, span, data_type.clone()),
                ),
                data_type: MirDataType::Dynamic,
            },
            AstNodeType::ScopeAccess(AstScope { base, field }) => MirAssignment {
                identifier: Box::new(
                    AstNode::new(span, AstNodeType::ScopeAccess(AstScope { base, field }))
                        .lower_or_empty(env, scope, span, data_type.clone()),
                ),
                value: Box::new(
                    self.value
                        .lower_or_empty(env, scope, span, data_type.clone()),
                ),
                data_type: MirDataType::Dynamic,
            },
            AstNodeType::IndexAccess(AstIndex { base, index, .. }) => {
                if let Some(overloaded) = env.handle_index_assign_overload(
                    scope,
                    span,
                    *base.clone(),
                    *index.clone(),
                    *self.value.clone(),
                    original_data_type.as_ref(),
                )? {
                    let _ = env.scoping.left_side_stack.pop();
                    return Ok(overloaded);
                }

                identifier_type = identifier_type.map(|x| match x {
                    MirDataType::Option(inner) => *inner,
                    other => other,
                });

                MirAssignment {
                    identifier: Box::new(
                        AstNode::new(
                            span,
                            AstNodeType::IndexAccess(AstIndex {
                                base,
                                index,
                                panic: true,
                            }),
                        )
                        .lower_or_empty(
                            env,
                            scope,
                            span,
                            data_type.clone(),
                        ),
                    ),
                    value: Box::new(
                        self.value
                            .lower_or_empty(env, scope, span, data_type.clone()),
                    ),
                    data_type: MirDataType::Dynamic,
                }
            }
            _ => MirAssignment {
                identifier: Box::new(self.identifier.lower_or_empty(
                    env,
                    scope,
                    span,
                    data_type.clone(),
                )),
                value: Box::new(
                    self.value
                        .lower_or_empty(env, scope, span, data_type.clone()),
                ),
                data_type: MirDataType::Dynamic,
            },
        };

        if env.context.type_check {
            let value_type = value.value.mir_type_of(env, scope, span).or(value_type);

            value.data_type = env.compare_types(
                identifier_type,
                value_type,
                Some(&TagInfo::IgnoreInvalidTypeCheck),
                span,
            )?;
        }

        let _ = env.scoping.left_side_stack.pop();

        Ok(MiddleNode {
            node_type: MiddleNodeType::AssignmentExpression(value),
            span,
        })
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        self.identifier
            .type_of(env, scope, span)
            .or_else(|| self.value.type_of(env, scope, span))
    }
}

impl MirLowering for AstAssignDestructure {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let tmp_ident: PotentialDollarIdentifier =
            PotentialDollarIdentifier::new(span, env.context.get_temp("destructure"));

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
            false,
            tuple_len,
        ));

        AstNode::new_temp_scope_with_create(body, false).lower(env, scope, span, None)
    }
}
