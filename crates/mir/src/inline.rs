use crate::{
    MirRenamable, MirRenameState,
    ast::{
        InlineMode, MiddleNode, MiddleNodeType, MirEmit, MirFunction, MirFunctionParam,
        MirIdentifier, MirScopeDecl, MirVarDecl,
    },
    scoping::ScopeId,
    symbols::VariableKey,
};
use rustc_hash::{FxHashMap, FxHashSet};
use tracing::instrument;

const MAX_INLINE_DEPTH: usize = 32;

enum InlineBody {
    Expr(MiddleNode),
    Scope {
        stmts: Box<[MiddleNode]>,
        tail: MiddleNode,
    },
}

struct InlineFn {
    params: Box<[MirFunctionParam]>,
    scope_id: ScopeId,
    tagged: bool,
    small: bool,
    body: InlineBody,
}

impl MiddleNode {
    #[instrument(skip_all)]
    pub fn inline_calls(&mut self, max_nodes: usize) {
        let mut forced = FxHashSet::default();
        collect_forced_calls(self, &mut forced);

        let mut map = FxHashMap::default();
        collect_functions(self, &mut map, &forced, max_nodes);

        let mut counter = 0usize;
        let mut active = FxHashSet::default();
        inline_in_node(self, &map, &mut counter, &mut active, 0);
    }
}

fn collect_forced_calls(node: &MiddleNode, forced: &mut FxHashSet<VariableKey>) {
    if let MiddleNodeType::CallExpression(call) = &node.node_type
        && call.inline == InlineMode::Always
        && let MiddleNodeType::Identifier(MirIdentifier { identifier }) = &call.caller.node_type
    {
        forced.insert(identifier.clone());
    }

    for child in node.children() {
        collect_forced_calls(child, forced);
    }
}

fn collect_functions(
    node: &MiddleNode,
    map: &mut FxHashMap<VariableKey, InlineFn>,
    forced: &FxHashSet<VariableKey>,
    max_nodes: usize,
) {
    if let MiddleNodeType::VariableDeclaration(MirVarDecl {
        identifier, value, ..
    }) = &node.node_type
        && let MiddleNodeType::FunctionDeclaration(func) = &value.node_type
        && func.inline != InlineMode::Never
        && let Some(body) = inline_body(func)
        && !func.memo
        && !func.return_type.is_gen()
        && !func.body.calls_self(identifier)
        && !func
            .body
            .contains(|n| matches!(n.node_type, MiddleNodeType::FunctionDeclaration(_)))
    {
        let is_tagged = func.inline == InlineMode::Always;
        let is_small = func.body.len() <= max_nodes;

        if is_tagged || is_small || forced.contains(identifier) {
            map.insert(
                identifier.clone(),
                InlineFn {
                    params: func.parameters.clone(),
                    scope_id: func.scope_id,
                    tagged: is_tagged,
                    small: is_small,
                    body,
                },
            );
        }
    }

    for child in node.children() {
        collect_functions(child, map, forced, max_nodes);
    }
}

fn inline_body(func: &MirFunction) -> Option<InlineBody> {
    if let Some(expr) = extract_single_return_expr(&func.body)
        && expr.count_returns() == 0
        && !expr.contains(|n| matches!(n.node_type, MiddleNodeType::FunctionDeclaration(_)))
    {
        return Some(InlineBody::Expr(expr));
    }

    if let Some((stmts, tail)) = extract_tail_scope(&func.body)
        && tail.count_returns() == 0
        && !tail.contains(|n| matches!(n.node_type, MiddleNodeType::FunctionDeclaration(_)))
        && stmts.iter().all(|stmt| {
            stmt.count_returns() == 0
                && !stmt.contains(|n| matches!(n.node_type, MiddleNodeType::FunctionDeclaration(_)))
        })
    {
        return Some(InlineBody::Scope {
            stmts: stmts.into_boxed_slice(),
            tail,
        });
    }

    None
}

fn extract_single_return_expr(body: &MiddleNode) -> Option<MiddleNode> {
    let body = body.nodes_ref();

    if body.len() != 1 {
        return None;
    }

    match &body[0].node_type {
        MiddleNodeType::Return(ret) => ret.value.as_ref().map(|expr| (**expr).clone()),
        _ => None,
    }
}

fn extract_tail_scope(body: &MiddleNode) -> Option<(Vec<MiddleNode>, MiddleNode)> {
    let MiddleNodeType::ScopeDeclaration(scope) = &body.node_type else {
        return None;
    };

    let mut items = scope.body.to_vec();

    while let Some(MiddleNodeType::EmptyLine) = items.last().map(|n| &n.node_type) {
        items.pop();
    }

    let last = items.pop()?;

    let tail = match last.node_type {
        MiddleNodeType::Return(ret) => ret
            .value
            .map(|value| *value)
            .unwrap_or_else(|| MiddleNode::new(MiddleNodeType::Null, last.span)),
        MiddleNodeType::Emit(MirEmit { value }) => *value,
        _ if is_inlineable_tail(&last) => last,
        _ => return None,
    };

    Some((items, tail))
}

fn is_inlineable_tail(node: &MiddleNode) -> bool {
    !matches!(
        node.node_type,
        MiddleNodeType::VariableDeclaration(_)
            | MiddleNodeType::AssignmentExpression(_)
            | MiddleNodeType::LoopDeclaration(_)
            | MiddleNodeType::ScopeDeclaration(_)
            | MiddleNodeType::FunctionDeclaration(_)
            | MiddleNodeType::ExternFunction(_)
            | MiddleNodeType::Break(_)
            | MiddleNodeType::Continue(_)
            | MiddleNodeType::EmptyLine
    )
}

fn inline_in_node(
    node: &mut MiddleNode,
    map: &FxHashMap<VariableKey, InlineFn>,
    counter: &mut usize,
    active: &mut FxHashSet<VariableKey>,
    depth: usize,
) {
    for child in node.children_mut() {
        inline_in_node(child, map, counter, active, depth);
    }

    if depth >= MAX_INLINE_DEPTH {
        return;
    }

    let span = node.span;

    let replacement = {
        let MiddleNodeType::CallExpression(call) = &mut node.node_type else {
            return;
        };

        let MiddleNodeType::Identifier(MirIdentifier { identifier }) = &call.caller.node_type
        else {
            return;
        };

        let Some(func) = map.get(identifier) else {
            return;
        };

        if call.inline == InlineMode::Never
            || !(call.inline == InlineMode::Always || func.tagged || func.small)
            || active.contains(identifier)
            || func.params.len() != call.args.len()
        {
            return;
        }

        active.insert(identifier.clone());

        let mut bindings = Vec::with_capacity(func.params.len());
        let mut replacements: FxHashMap<VariableKey, MiddleNode> = FxHashMap::default();

        for (param, arg) in func.params.iter().zip(call.args.iter()) {
            let name = format!("__calibre_inline_{}", *counter);
            *counter += 1;
            let temp = VariableKey::from(name.as_str());

            replacements.insert(
                param.identifier.clone(),
                MiddleNode::identifier(arg.span, temp.clone()),
            );

            bindings.push(MiddleNode::new(
                MiddleNodeType::VariableDeclaration(MirVarDecl {
                    var_type: param.var_type,
                    identifier: temp,
                    value: Box::new(arg.clone()),
                    data_type: param.data_type.clone(),
                }),
                arg.span,
            ));
        }

        let (mut stmts, mut tail) = match &func.body {
            InlineBody::Expr(expr) => (Vec::new(), expr.clone()),
            InlineBody::Scope { stmts, tail } => (stmts.to_vec(), tail.clone()),
        };

        let mut rename_state = MirRenameState::default();

        for stmt in &mut stmts {
            stmt.rename(&mut rename_state);
        }

        tail.rename(&mut rename_state);

        for stmt in &mut stmts {
            stmt.substitute(&replacements);
        }

        tail.substitute(&replacements);

        for stmt in &mut stmts {
            inline_in_node(stmt, map, counter, active, depth + 1);
        }

        inline_in_node(&mut tail, map, counter, active, depth + 1);

        active.remove(identifier);

        let body = bindings
            .into_iter()
            .chain(stmts)
            .chain(std::iter::once(MiddleNode::new(
                MiddleNodeType::Emit(MirEmit {
                    value: Box::new(tail),
                }),
                span,
            )))
            .collect::<Vec<_>>()
            .into_boxed_slice();

        Some(MiddleNode::new(
            MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                label: None,
                body,
                scope_id: func.scope_id,
                create_new_scope: false,
                is_temp: true,
                function_body: false,
            }),
            span,
        ))
    };

    if let Some(replacement) = replacement {
        *node = replacement;
    }
}
