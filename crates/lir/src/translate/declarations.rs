/*
This file handles :
VariableDeclaration,
ScopeDeclaration,
FunctionDeclaration,
ExternFunction
*/

use crate::{
    ast::{
        BlockId, LirBlock, LirCapture, LirClone, LirClosure, LirDeclare, LirExtern, LirNode,
        LirNodeType, LirTerminator,
    },
    environment::{LabelContext, LirEnvironment, LirFunction, LirGlobal},
    translate::LirLowering,
};
use calibre_mir::{
    ast::{MiddleNodeType, MirExtern, MirFunction, MirScopeDecl, MirVarDecl, types::MirDataType},
    symbols::VariableKey,
};
use calibre_parser::{Span, ast::nodes::VarType};
use rustc_hash::FxHashSet;

impl LirLowering for MirVarDecl {
    #[inline(always)]
    fn lower<'a>(self, env: &mut LirEnvironment<'a>, span: Span) -> LirNodeType {
        if let MiddleNodeType::FunctionDeclaration { .. } = self.value.node_type {
            env.last_ident = Some(self.identifier.clone());
        } else {
            env.last_ident = None;
        }

        let mut val = env.lower_node(*self.value);

        // This works but theres definitely potential to reduce the number of referenced variables substantially
        let is_referenced = self.var_type == VarType::Mutable
            || env.referenced_identifiers.contains(&self.identifier);

        if self.var_type == VarType::Mutable && !self.data_type.contains_mut() {
            val = LirNodeType::Clone(LirClone {
                value: Box::new(val),
            });
        }

        env.add_instr(LirNode::new(
            span,
            LirNodeType::Declare(LirDeclare {
                dest: self.identifier,
                data_type: self.data_type,
                value: Box::new(val),
                is_referenced,
            }),
        ));

        LirNodeType::null()
    }
}

impl LirLowering for MirScopeDecl {
    #[inline(always)]
    fn lower<'a>(mut self, env: &mut LirEnvironment<'a>, span: Span) -> LirNodeType {
        if self.function_body || (!env.allow_global_hoist && !self.is_temp) {
            let mut body = std::mem::take(&mut self.body).into_vec();
            let last = body.pop();

            if let Some(label) = self.label {
                let exit_id = env.create_block();
                env.label_stack.push(LabelContext {
                    header: None,
                    exit: exit_id,
                    label: Some(label),
                    is_loop: false,
                });
            }

            env.lower_scope_items(body);

            let result = match last {
                Some(last) => env.lower_node(last),
                None => LirNodeType::null(),
            };

            if self.label.is_some()
                && let Some(ctx) = env.label_stack.pop()
            {
                if env.current_block_open() {
                    env.set_terminator(LirTerminator::Jump {
                        span,
                        target: ctx.exit,
                    });
                }

                env.switch_to(ctx.exit);
            }

            return result;
        } else if self.is_temp {
            let body = std::mem::take(&mut self.body);
            let mut body = body.into_vec();
            let last = body.pop();

            if let Some(label) = self.label {
                let exit_id = env.create_block();
                env.label_stack.push(LabelContext {
                    header: None,
                    exit: exit_id,
                    label: Some(label),
                    is_loop: false,
                });
            }

            env.lower_scope_items(body);

            let Some(last) = last else {
                if self.label.is_some()
                    && let Some(ctx) = env.label_stack.pop()
                {
                    env.switch_to(ctx.exit);
                }

                return LirNodeType::null();
            };

            let result = env.lower_node(last.clone());

            if self.label.is_some()
                && let Some(ctx) = env.label_stack.pop()
            {
                if env.current_block_open() {
                    env.set_terminator(LirTerminator::Jump {
                        span,
                        target: ctx.exit,
                    });
                }

                env.switch_to(ctx.exit);
            }

            return result;
        }

        for stmt in self.body {
            let is_non_fn_var_decl = matches!(
                &stmt.node_type,
                MiddleNodeType::VariableDeclaration(MirVarDecl { value, .. }) if !value.is_function()
            );

            if is_non_fn_var_decl {
                if let MiddleNodeType::VariableDeclaration(MirVarDecl {
                    identifier,
                    data_type,
                    var_type,
                    ..
                }) = &stmt.node_type
                {
                    let data_type = data_type.clone();
                    let identifier = identifier.clone();
                    let mutable = var_type == &VarType::Mutable;

                    let task_local = env
                        .env
                        .symbols
                        .variables
                        .get(&identifier)
                        .is_some_and(|variable| variable.task_local);

                    let mut sub_lowerer =
                        LirEnvironment::new_with_hoist(env.env, env.counter, false);

                    let _ = sub_lowerer.lower_node(stmt);

                    env.counter = sub_lowerer.counter;

                    env.registry.append(sub_lowerer.registry);

                    if !env.registry.global_order.contains(&identifier) {
                        env.registry.global_order.push(identifier.clone());
                    }

                    if task_local && !env.registry.task_locals.contains(&identifier) {
                        env.registry.task_locals.push(identifier.clone());
                    }

                    env.registry.globals.insert(
                        identifier.clone(),
                        LirGlobal {
                            name: identifier,
                            data_type,
                            blocks: sub_lowerer.blocks.into_iter().map(Some).collect(),
                            mutable,
                            source_file: env.source_file(self.scope_id),
                        },
                    );
                }
            } else {
                env.lower_and_add_node(stmt);
            }
        }

        LirNodeType::null()
    }
}

impl LirLowering for MirFunction {
    #[inline(always)]
    fn lower<'a>(self, env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        let referenced_names = self.body.identifiers_referenced(true, false);
        let mut referenced_params = 0;
        let param_names: FxHashSet<VariableKey> = self
            .parameters
            .iter()
            .enumerate()
            .map(|(i, param)| {
                if referenced_names.contains(&param.identifier) {
                    referenced_params |= 1 << i;
                }

                param.identifier.clone()
            })
            .collect();

        let mut seen_captures = FxHashSet::default();
        let mut phantom_captures = Vec::new();

        let captures: Vec<LirCapture> = self
            .body
            .captured()
            .into_iter()
            .filter(|x| !param_names.contains(*x))
            .filter(|x| seen_captures.insert(VariableKey::clone(*x)))
            .map(|cap| {
                let variable = env.env.symbols.variables.get(cap);

                if let Some(variable) = variable
                    && !variable.data_type.contains_mut()
                    && env
                        .env
                        .scoping
                        .scope_or_err(self.scope_id)
                        .is_ok_and(|scope| !scope.path.to_string_lossy().contains("stdlib"))
                    && !self
                        .scope_id
                        .ancestors(&env.env.scoping.scopes)
                        .any(|scope| scope == variable.scope)
                {
                    phantom_captures.push(cap.clone());
                }

                LirCapture {
                    name: cap.clone(),
                    data_type: variable
                        .map(|v| v.data_type.clone())
                        .unwrap_or_else(|| MirDataType::Dynamic),
                    mutable: variable.is_some_and(|v| v.var_type == VarType::Mutable),
                    task_local: variable.is_some_and(|v| v.task_local),
                }
            })
            .collect();

        for key in phantom_captures {
            if env.registry.globals.contains_key(&key) {
                continue;
            }

            let variable = env.env.symbols.variables.get(&key);

            let (data_type, mutable) = variable
                .map(|v| (v.data_type.clone(), v.var_type == VarType::Mutable))
                .unwrap_or((MirDataType::Dynamic, false));

            env.registry.globals.insert(
                key.clone(),
                LirGlobal {
                    name: key.clone(),
                    data_type: data_type.clone(),
                    blocks: vec![Some(LirBlock {
                        id: BlockId(0),
                        instructions: vec![LirNode {
                            span: _span,
                            node_type: LirNodeType::Declare(LirDeclare {
                                dest: key.clone(),
                                value: Box::new(LirNodeType::null()),
                                data_type,
                                is_referenced: mutable,
                            }),
                        }],
                        terminator: None,
                    })]
                    .into_boxed_slice(),
                    mutable,
                    source_file: env.source_file(self.scope_id),
                },
            );

            if !env.registry.global_order.contains(&key) {
                env.registry.global_order.push(key);
            }
        }

        let internal_name = env.next_function_label();

        let mut sub_lowerer = LirEnvironment::new_with_hoist(env.env, env.counter, false);
        sub_lowerer.referenced_identifiers = referenced_names;

        let body_span = self.body.span;

        let (has_body_value, body_val) = {
            let body = sub_lowerer.lower_node(*self.body);
            (!body.is_null(), body)
        };

        if sub_lowerer.current_block_open() && has_body_value {
            sub_lowerer.emit_return_value(body_span, Some(body_val));
        }

        env.counter = sub_lowerer.counter;

        let mut captured_params = 0;
        for function in sub_lowerer.registry.functions.values() {
            for capture in function.captures.iter().filter(|capture| capture.mutable) {
                for (index, param) in self.parameters.iter().enumerate() {
                    if param.identifier == capture.name {
                        captured_params |= 1 << index;
                    }
                }
            }
        }

        env.registry.append(sub_lowerer.registry);

        let mut memo_params = 0;
        for (i, param) in self.parameters.iter().enumerate() {
            if self.memo_params.contains(param.identifier.name()) {
                memo_params |= 1 << i;
            }
        }

        env.registry.functions.insert(
            internal_name.clone(),
            LirFunction {
                name: internal_name.clone(),
                params: self
                    .parameters
                    .into_iter()
                    .map(|x| x.into())
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                captures: captures.clone().into_boxed_slice(),
                return_type: self.return_type,
                blocks: sub_lowerer.blocks.into_iter().map(Some).collect(),
                pure: self.pure,
                referenced_params,
                captured_params,
                memo_params,
                memo: self.memo,
                source_file: env.source_file(self.scope_id),
            },
        );

        LirNodeType::Closure(LirClosure {
            label: internal_name,
            captures: captures.into_boxed_slice(),
        })
    }
}

impl LirLowering for MirExtern {
    #[inline(always)]
    fn lower<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        let mut memo_params = 0;
        for entry in &self.memo_params {
            if let Ok(index) = entry.parse::<usize>()
                && index < self.parameters.len()
            {
                memo_params |= 1 << index;
            }
        }

        LirNodeType::ExternFunction(LirExtern {
            abi: self.abi,
            library: self.library,
            symbol: self.symbol,
            parameters: self.parameters,
            return_type: self.return_type,
            memo: self.memo,
            pure: self.pure,
            memo_params,
        })
    }
}
