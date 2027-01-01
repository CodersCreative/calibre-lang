use crate::{
    ast::{MiddleNode, MiddleNodeType, MirConditional, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{VariableKey, resolve::ResolutionOptions},
    tags::TagInfo,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        EqSpan,
        comparison::BooleanOperator,
        nodes::{
            AstNode, AstNodeType,
            binary::AstBoolean,
            binary::IsType,
            conditionals::{AstIf, AstLet, AstTernary, IfComparisonType, TernaryType},
            functions::CallArg,
            matching::{AstMatch, MatchArmType, MatchBody},
        },
    },
};
use rustc_hash::{FxHashMap, FxHashSet};
use tracing::instrument;

pub(crate) enum ChainOperand {
    Expr(AstNode),
    Let {
        value: AstNode,
        pattern: (Vec<MatchArmType>, Vec<AstNode>),
    },
}

impl From<ChainOperand> for IfComparisonType {
    fn from(value: ChainOperand) -> Self {
        match value {
            ChainOperand::Expr(node) => IfComparisonType::If(node),
            ChainOperand::Let { value, pattern } => IfComparisonType::IfLet { value, pattern },
        }
    }
}
impl ChainOperand {
    pub(crate) fn from_node(node: AstNode) -> Vec<ChainOperand> {
        match node.node_type {
            AstNodeType::BooleanExpression(AstBoolean {
                left,
                right,
                operator: BooleanOperator::And,
            }) => {
                let mut operands = Self::from_node(*left);
                operands.extend(Self::from_node(*right));
                operands
            }
            AstNodeType::LetExpression(AstLet { value, pattern }) => {
                vec![ChainOperand::Let {
                    value: *value,
                    pattern,
                }]
            }
            _ => vec![ChainOperand::Expr(node)],
        }
    }

    pub(crate) fn build(
        operands: Vec<ChainOperand>,
        span: Span,
        then: Box<AstNode>,
        otherwise: Option<Box<AstNode>>,
    ) -> AstNode {
        let mut iter = operands.into_iter().rev();
        let last = IfComparisonType::from(
            iter.next()
                .expect("condition chain must have at least one operand"),
        );

        let mut node = AstNode::new(
            span,
            AstNodeType::IfStatement(AstIf {
                comparison: Box::new(last),
                then,
                otherwise: otherwise.clone(),
            }),
        );

        for operand in iter {
            node = AstNode::new(
                span,
                AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::from(operand)),
                    then: Box::new(AstNode::new_temp_scope(vec![node])),
                    otherwise: otherwise.clone(),
                }),
            );
        }

        node
    }
}

impl MirLowering for AstLet {
    fn lower(
        self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        Err(MiddleErr::At(
            span,
            Box::new(MiddleErr::LetExpressionOutsideCondition),
        ))
    }

    fn type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(MirDataType::Bool)
    }
}

#[derive(Debug, Default)]
pub struct TypeNarrowing {
    variables: FxHashMap<VariableKey, MirDataType>,
    owned: FxHashSet<VariableKey>,
}

impl From<FxHashMap<VariableKey, MirDataType>> for TypeNarrowing {
    fn from(value: FxHashMap<VariableKey, MirDataType>) -> Self {
        Self {
            variables: value,
            owned: FxHashSet::default(),
        }
    }
}

impl TypeNarrowing {
    fn analyze(
        &mut self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        node: &AstNode,
        negated: bool,
    ) -> Result<(), MiddleErr> {
        match &node.node_type {
            AstNodeType::IsExpression(is_expr) => {
                if let AstNodeType::Identifier(id) = &is_expr.value.node_type
                    && let Ok(key) = env
                        .resolve(scope, &id.value, ResolutionOptions::idents())
                        .map(|x| x.unwrap_variable())
                    && let IsType::DataType(data_type) = &is_expr.right
                {
                    let target_type =
                        env.resolve_data_type(scope, data_type, ResolutionOptions::typing())?;

                    if target_type.is_host() {
                        return Ok(());
                    }

                    if let Some(variable) = env.symbols.variables.get_mut(&key)
                        && !negated
                    {
                        let data_type = variable.data_type.clone();

                        if !env.symbols.narrowed_variables.contains_key(&key) {
                            env.symbols
                                .narrowed_variables
                                .insert(key.clone(), data_type.clone());

                            self.owned.insert(key.clone());
                        }

                        self.variables.entry(key.clone()).or_insert(data_type);
                        variable.data_type = target_type;
                    }
                }
            }
            AstNodeType::ParenExpression(x) => {
                self.analyze(env, scope, &x.value, negated)?;
            }
            AstNodeType::NotExpression(x) => {
                self.analyze(env, scope, &x.value, !negated)?;
            }
            AstNodeType::BooleanExpression(x) => match x.operator {
                BooleanOperator::And => {
                    self.analyze(env, scope, &x.left, negated)?;
                    self.analyze(env, scope, &x.right, negated)?;
                }
                BooleanOperator::Or => {}
            },
            _ => {}
        }

        Ok(())
    }

    pub fn restore(self, env: &mut MiddleEnvironment) {
        for (variable_key, original_type) in self.variables {
            if let Some(variable) = env.symbols.variables.get_mut(&variable_key) {
                variable.data_type = original_type;
            }
        }

        for variable_key in self.owned {
            env.symbols.narrowed_variables.remove(&variable_key);
        }
    }
}

impl MirLowering for AstIf {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        mut data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if !env.context.type_check && data_type.is_some() {
            let then_type = self.then.type_of(env, scope, span);
            let otherwise_type = self
                .otherwise
                .as_ref()
                .and_then(|x| x.type_of(env, scope, span));

            data_type = Some(env.compare_types(
                then_type,
                otherwise_type,
                Some(&TagInfo::IgnoreInvalidTypeCheck),
                span,
            )?);
        }

        match *self.comparison {
            IfComparisonType::If(x) => {
                if x.contains_let_expression() {
                    return ChainOperand::build(
                        ChainOperand::from_node(x),
                        span,
                        self.then,
                        self.otherwise,
                    )
                    .lower(env, scope, span, data_type);
                }

                let mut narrowing = TypeNarrowing::default();
                narrowing.analyze(env, scope, &x, false)?;

                let comparison = x.lower_or_empty(env, scope, span, Some(MirDataType::Bool));

                match &comparison.node_type {
                    MiddleNodeType::Identifier(x) if x.identifier.name() == "true" => {
                        let then = self.then.lower(env, scope, span, data_type.clone());
                        narrowing.restore(env);

                        if let Some(otherwise) = self.otherwise {
                            otherwise.lower_or_empty(env, scope, span, data_type);
                        }

                        return then;
                    }
                    MiddleNodeType::Identifier(x)
                        if x.identifier.name() == "false"
                            && let Some(otherwise) = self.otherwise =>
                    {
                        self.then
                            .lower_or_empty(env, scope, span, data_type.clone());

                        narrowing.restore(env);
                        return otherwise.lower(env, scope, span, data_type);
                    }
                    _ => {}
                }

                let then = self
                    .then
                    .lower_or_empty(env, scope, span, data_type.clone());

                narrowing.restore(env);

                Ok(MiddleNode {
                    node_type: MiddleNodeType::Conditional(MirConditional {
                        comparison: Box::new(comparison),
                        then: Box::new(then),
                        otherwise: self.otherwise.map(|x| {
                            Box::new(x.lower_or_empty(env, scope, span, data_type.clone()))
                        }),
                        data_type,
                    }),
                    span,
                })
            }
            IfComparisonType::IfLet { value, pattern } => AstNode {
                node_type: AstNodeType::MatchStatement(AstMatch {
                    value: Some(Box::new(value)),
                    body: {
                        let mut lst: Vec<(MatchArmType, Vec<AstNode>, Box<AstNode>)> = pattern
                            .0
                            .clone()
                            .into_iter()
                            .map(|x| (x, pattern.1.clone(), self.then.clone()))
                            .collect();

                        lst.push((
                            MatchArmType::Wildcard(EqSpan::default()),
                            Vec::new(),
                            self.otherwise.unwrap_or(Box::new(AstNode {
                                node_type: AstNodeType::EmptyLine,
                                span: Span::default(),
                            })),
                        ));

                        MatchBody { values: lst }
                    },
                }),
                span,
            }
            .lower(env, scope, span, data_type),
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        if let Some(otherwise) = &self.otherwise {
            let then_ty = self.then.type_of(env, scope, span);
            let else_ty = otherwise.type_of(env, scope, span);

            match (then_ty, else_ty) {
                (Some(a), Some(b))
                    if a.loose_eq_with_generics(&b, &env.scoping.all_time_generics) =>
                {
                    Some(a)
                }
                (Some(a), Some(b)) if a.is_null() => Some(b),
                (Some(a), Some(b)) if b.is_null() => Some(a),
                (Some(a), _) | (_, Some(a)) => Some(a),
                _ => None,
            }
        } else {
            self.then.type_of(env, scope, span)
        }
    }
}

impl MirLowering for AstTernary {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        match self.ternary_type {
            TernaryType::Normal => {
                let otherwise = self
                    .otherwise
                    .expect("Otherwise with TernaryType::Normal should be Some");

                AstNode {
                    node_type: AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::If(*self.comparison)),
                        then: Box::new(AstNode::new_temp_scope(vec![self.then.emit()])),
                        otherwise: Some(Box::new(AstNode::new_temp_scope(vec![otherwise.emit()]))),
                    }),
                    span,
                }
                .lower(env, scope, span, data_type)
            }
            TernaryType::Option => AstNode {
                node_type: AstNodeType::IfStatement(AstIf {
                    comparison: Box::new(IfComparisonType::If(*self.comparison)),
                    then: Box::new(AstNode::new_temp_scope(vec![
                        AstNode::call(
                            span,
                            AstNode::identifier(span, "some"),
                            vec![CallArg::Value(*self.then)],
                        )
                        .emit(),
                    ])),
                    otherwise: Some(Box::new(AstNode::new_temp_scope(vec![
                        AstNode::none(span).emit(),
                    ]))),
                }),
                span,
            }
            .lower(env, scope, span, data_type),
            TernaryType::Result => {
                let otherwise = self
                    .otherwise
                    .expect("Otherwise with TernaryType::Result should be Some");

                AstNode {
                    node_type: AstNodeType::IfStatement(AstIf {
                        comparison: Box::new(IfComparisonType::If(*self.comparison)),
                        then: Box::new(AstNode::new_temp_scope(vec![self.then.ok().emit()])),
                        otherwise: Some(Box::new(AstNode::new_temp_scope(vec![
                            otherwise.err().emit(),
                        ]))),
                    }),
                    span,
                }
                .lower(env, scope, span, data_type)
            }
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        match self.ternary_type {
            TernaryType::Normal => self.then.type_of(env, scope, span),
            TernaryType::Option => Some(MirDataType::Option(Box::new(
                self.then.type_of(env, scope, span)?,
            ))),
            TernaryType::Result => {
                if let Some(otherwise) = &self.otherwise {
                    Some(MirDataType::Result {
                        ok: Box::new(self.then.type_of(env, scope, span)?),
                        err: Box::new(otherwise.type_of(env, scope, span)?),
                    })
                } else {
                    None
                }
            }
        }
    }
}
