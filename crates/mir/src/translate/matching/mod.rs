pub mod bindings;
pub mod exhaustiveness;
pub mod guards;
pub mod patterns;
pub mod translator;

use crate::{
    ast::{MiddleNode, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{TypeKey, resolve::ResolutionOptions},
    translate::MirLowering,
    typing::MiddleTypeDefType,
};
pub use bindings::BindingExtractor;
pub use exhaustiveness::{ExhaustivenessCheckerDispatcher, ExhaustivenessReport};
pub use guards::GuardProcessor;
pub use translator::PatternTranslatorDispatcher;

use calibre_parser::{
    Span,
    ast::{
        comparison::{BooleanOperator, ComparisonOperator},
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType, VarType,
            access::AstIndex,
            binary::{AstBoolean, AstComparison},
            conditionals::{AstIf, IfComparisonType},
            declaration::AstDeclaration,
            functions::{AstFunction, CallArg, FunctionHeader},
            matching::{AstFnMatch, AstMatch, MatchArmType},
            scopes::AstScopeDef,
        },
        types::ParserDataType,
    },
};
use ustr::Ustr;

impl MiddleEnvironment {
    pub fn match_index_access(&self, base: AstNode, index: usize) -> AstNode {
        AstNode::new(
            self.context.current_span(),
            AstNodeType::IndexAccess(AstIndex {
                base: Box::new(base),
                index: Box::new(AstNode::int(self.context.current_span(), index)),
                panic: true,
            }),
        )
    }

    fn builtin_enum_variant_index(variant_name: &str) -> Option<usize> {
        match variant_name {
            "Ok" | "Some" => Some(0),
            "Err" | "None" => Some(1),
            _ => None,
        }
    }

    fn enum_key_from_data_type(data_type: &MirDataType) -> Option<TypeKey> {
        match data_type.clone().unwrap_all_muts() {
            MirDataType::Struct { identifier, .. } => Some(identifier.clone()),
            _ => None,
        }
    }

    fn enum_variant_index_from_data_type(
        &self,
        data_type: &MirDataType,
        variant_name: &Ustr,
    ) -> Option<usize> {
        if let Some(key) = Self::enum_key_from_data_type(data_type)
            && let Some(obj) = self.typing.objects.get(&key)
            && matches!(
                obj.object_type,
                MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. }
            )
            && let Some((index, _, _)) = obj.object_type.find_variant(variant_name.as_str())
        {
            return Some(index);
        }
        Self::builtin_enum_variant_index(variant_name)
    }

    fn enum_variant_name_from_data_type(
        &self,
        data_type: &MirDataType,
        variant_name: &Ustr,
    ) -> Option<Ustr> {
        if let Some(key) = Self::enum_key_from_data_type(data_type)
            && let Some(obj) = self.typing.objects.get(&key)
            && matches!(
                obj.object_type,
                MiddleTypeDefType::Enum { .. } | MiddleTypeDefType::ErrorSet { .. }
            )
            && let Some((_, canonical, _)) = obj.object_type.find_variant(variant_name.as_str())
        {
            return Some(canonical);
        }
        None
    }

    pub fn bool_and_nodes(&self, left: AstNode, right: AstNode) -> AstNode {
        AstNode::new(
            self.context.current_span(),
            AstNodeType::BooleanExpression(AstBoolean {
                left: Box::new(left),
                right: Box::new(right),
                operator: BooleanOperator::And,
            }),
        )
    }

    pub fn fold_and_conditions(&self, mut conditions: Vec<AstNode>) -> AstNode {
        if conditions.is_empty() {
            return AstNode::bool(self.context.current_span(), true);
        }
        let first = conditions.remove(0);
        conditions
            .into_iter()
            .fold(first, |acc, node| self.bool_and_nodes(acc, node))
    }

    pub fn discriminant_eq(&self, value: AstNode, index: usize) -> AstNode {
        AstNode::new(
            self.context.current_span(),
            AstNodeType::ComparisonExpression(AstComparison {
                left: Box::new(AstNode::call(
                    self.context.current_span(),
                    AstNode::identifier(self.context.current_span(), "discriminant"),
                    vec![CallArg::Value(value)],
                )),
                right: Box::new(AstNode::int(
                    self.context.current_span(),
                    format!("{}u", index),
                )),
                operator: ComparisonOperator::Equal,
            }),
        )
    }

    pub fn enum_variant_index_from_value(
        &mut self,
        scope: ScopeId,
        value_node: &AstNode,
        variant_name: &Ustr,
    ) -> Option<usize> {
        if let Some(dt) = self.resolve_type_from_node(scope, value_node) {
            return self.enum_variant_index_from_data_type(dt.unwrap_all_muts(), variant_name);
        }
        Self::builtin_enum_variant_index(variant_name)
    }
}

impl MirLowering for AstMatch {
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let mut value_type = None;
        let (decl, value) = match self.value.map(|x| *x) {
            Some(value) => match &value.node_type {
                AstNodeType::Identifier(_) => (None, Some(value)),
                _ => {
                    value_type = value.type_of(env, scope, span);
                    let tmp_name = env.context.get_temp("match_ident");
                    (
                        Some(AstNode::new(
                            span,
                            AstNodeType::VariableDeclaration(AstDeclaration {
                                var_type: VarType::Mutable,
                                identifier: PotentialDollarIdentifier::new(span, &tmp_name),
                                data_type: ParserDataType::auto(span),
                                value: Box::new(value),
                                declared: false,
                            }),
                        )),
                        Some(AstNode::identifier(span, tmp_name)),
                    )
                }
            },
            None => (None, None),
        };

        if let Some(ref _value_node) = value {
            if let Some(matched_type) = value_type.clone() {
                let patterns: Vec<MatchArmType> =
                    self.body.values.iter().map(|(p, _, _)| p.clone()).collect();
                let report =
                    ExhaustivenessCheckerDispatcher::check(env, scope, &patterns, &matched_type)?;
                ExhaustivenessCheckerDispatcher::add_errors(env, &report, span);
            }
        } else {
            // TODO match without value exhaustiveness checking
        }

        let mut ifs: Vec<AstNode> = Vec::new();

        for mut pattern in self.body.values {
            // This is just to turn idents that cant be resolved into new let match arms
            if let MatchArmType::Value(AstNode {
                node_type: AstNodeType::Identifier(id),
                ..
            }) = &pattern.0
                && env
                    .resolve(scope, &id.value, ResolutionOptions::idents())
                    .is_err()
            {
                pattern.0 = MatchArmType::Let {
                    var_type: VarType::Immutable,
                    name: id.value.get_ident().clone(),
                };
            }

            let guard_nodes = pattern.1.clone();

            if let Some(value_node) = value.clone() {
                let compilation = PatternTranslatorDispatcher::translate(
                    env,
                    scope,
                    &pattern.0,
                    &value_node,
                    value_type.as_ref(),
                )?;

                let mut body_nodes =
                    PatternTranslatorDispatcher::bindings_to_decls(&compilation.bindings, env);

                let guard_bindings: Vec<(Ustr, AstNode)> = compilation
                    .bindings
                    .iter()
                    .map(|b| (b.name, b.value.clone()))
                    .collect();

                let final_cond = if guard_nodes.is_empty() {
                    compilation.condition
                } else {
                    let guard_cond =
                        GuardProcessor::rewrite_guards(env, &guard_nodes, &guard_bindings);
                    env.bool_and_nodes(compilation.condition, guard_cond)
                };

                body_nodes.append(&mut pattern.2.nodes());

                ifs.push(AstNode::new(
                    span,
                    AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::If(final_cond)),
                        then: Box::new(AstNode::new_temp_scope(body_nodes)),
                        otherwise: None,
                    }),
                ));
            } else {
                ifs.push(*pattern.2);
            }
        }

        let ifs = if let Some(mut current) = ifs.pop() {
            while let Some(mut prev) = ifs.pop() {
                if let AstNodeType::IfStatement(AstIf { otherwise, .. }) = &mut prev.node_type {
                    *otherwise = Some(Box::new(current));
                }
                current = prev;
            }

            current
        } else {
            AstNode::new(span, AstNodeType::EmptyLine)
        };

        if let Some(decl) = decl {
            AstNode::new_temp_scope(vec![decl, ifs.emit()])
        } else {
            ifs
        }
        .lower(env, scope, span, data_type)
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        if let Some((_arm_type, _guards, arm_body)) = self.body.values.first() {
            arm_body.type_of(env, scope, span)
        } else {
            None
        }
    }
}

impl MirLowering for AstFnMatch {
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        AstNode::new(
            span,
            AstNodeType::FunctionDeclaration(ast_fn_match_to_function(self, span)),
        )
        .lower(env, scope, span, data_type)
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        self.header.type_of(env, scope, span)
    }
}

pub(crate) fn ast_fn_match_to_function(value: AstFnMatch, span: Span) -> AstFunction {
    AstFunction {
        body: Box::new(AstNode::new(
            span,
            AstNodeType::ScopeDeclaration(AstScopeDef {
                body: vec![AstNode::new(
                    span,
                    AstNodeType::MatchStatement(AstMatch {
                        value: Some(Box::new(AstNode::identifier(
                            span,
                            value.header.parameters[0].identifier.clone(),
                        ))),
                        body: value.body,
                    }),
                )],
                named: None,
                is_temp: true,
                create_new_scope: true,
                define: false,
                is_function_body: false,
            }),
        )),
        header: FunctionHeader {
            param_destructures: Vec::new(),
            ..value.header
        },
    }
}
