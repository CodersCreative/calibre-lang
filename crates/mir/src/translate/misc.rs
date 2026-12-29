use std::collections::hash_map::Entry;

use crate::{
    ast::{MiddleNode, MiddleNodeType, MirScopeDecl, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::resolve::ResolutionOptions,
    translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode, AstNodeType, VarType,
            declaration::AstDeclaration,
            functions::{AstFunction, FunctionHeader},
            misc::{AstImport, AstParen, AstTag, AstTest},
        },
        types::{GenericTypes, ParserDataType},
    },
};
use tracing::instrument;
use ustr::Ustr;

impl MirLowering for AstParen {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        self.value.lower(env, scope, span, data_type)
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        self.value.type_of(env, scope, span)
    }
}

impl MirLowering for AstTag {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        if let Some(handler) = env
            .tagging
            .tag_handlers
            .get(&Ustr::from(&self.tag.text))
            .cloned()
            && let Ok(handler_fn) = handler.handler.lock()
        {
            let mut nodes = self
                .nodes
                .into_iter()
                .map(|x| handler_fn(env, scope, x, data_type.clone(), self.arguments.clone()))
                .collect::<Result<Box<[_]>, MiddleErr>>()?;

            match nodes.len() {
                0 => Ok(MiddleNode::new(MiddleNodeType::EmptyLine, span)),
                1 => Ok(std::mem::replace(
                    &mut nodes[0],
                    MiddleNode::new(MiddleNodeType::EmptyLine, span),
                )),
                _ => Ok(MiddleNode::new(
                    MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                        label: None,
                        body: nodes,
                        scope_id: scope,
                        create_new_scope: false,
                        is_temp: false,
                        function_body: false,
                    }),
                    span,
                )),
            }
        } else {
            env.context.push_error(MiddleErr::InvalidTag(self.tag.text));

            let mut nodes = self
                .nodes
                .into_iter()
                .map(|x| x.lower_or_empty(env, scope, span, data_type.clone()))
                .collect::<Box<[_]>>();

            match nodes.len() {
                0 => Ok(MiddleNode::new(MiddleNodeType::EmptyLine, span)),
                1 => Ok(std::mem::replace(
                    &mut nodes[0],
                    MiddleNode::new(MiddleNodeType::EmptyLine, span),
                )),
                _ => Ok(MiddleNode::new(
                    MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                        label: None,
                        body: nodes,
                        scope_id: scope,
                        create_new_scope: false,
                        is_temp: false,
                        function_body: false,
                    }),
                    span,
                )),
            }
        }
    }

    fn type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        if self.nodes.len() == 1 {
            self.nodes[0].type_of(env, scope, span)
        } else {
            None
        }
    }
}

impl MirLowering for AstTest {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let identifier = Ustr::from(&format!("test::{}", self.identifier.text.trim()));

        let func_identifier = env.register_variable(
            scope,
            identifier,
            MirDataType::Function {
                return_type: Box::new(MirDataType::Null),
                parameters: Vec::new(),
            },
            VarType::Constant,
        )?;

        let file_path = env.scoping.scope_or_err(scope).map(|s| s.path.clone()).ok();

        env.register_test(
            Ustr::from(&self.identifier.text),
            func_identifier.clone(),
            scope,
            file_path,
        );

        AstNode::new(
            span,
            AstNodeType::VariableDeclaration(AstDeclaration {
                var_type: VarType::Constant,
                identifier: PotentialDollarIdentifier::new(span, identifier),
                data_type: ParserDataType::auto(span),
                value: Box::new(AstNode::new(
                    span,
                    AstNodeType::FunctionDeclaration(AstFunction {
                        header: FunctionHeader {
                            generics: GenericTypes::default(),
                            parameters: Vec::new(),
                            return_type: ParserDataType::null(span),
                            param_destructures: Vec::new(),
                        },
                        body: self.body,
                    }),
                )),
                declared: true,
            }),
        )
        .lower(env, scope, span, None)
    }
}

impl MirLowering for AstImport {
    #[instrument(skip_all)]
    fn lower(
        self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
        _data_type: Option<MirDataType>,
    ) -> Result<MiddleNode, MiddleErr> {
        let values: Vec<(Ustr, Option<Ustr>)> = self
            .values
            .into_iter()
            .map(|val| {
                (
                    Ustr::from(&val.name.to_string()),
                    val.alias.map(|alias| Ustr::from(&alias.to_string())),
                )
            })
            .collect();

        let module_path: Vec<Ustr> = self
            .module
            .iter()
            .map(|x| Ustr::from(&x.to_string()))
            .collect();

        if module_path.starts_with(&[Ustr::from("std"), Ustr::from("build")])
            && !env.can_import_build_stdlib(scope)
        {
            return Err(MiddleErr::At(
                span,
                Box::new(MiddleErr::CantImport(
                    "std::build is only available to the project root build.cal script".into(),
                )),
            ));
        }

        let alias = if let Some(alias) = &self.alias {
            env.resolve(scope, alias, ResolutionOptions::default().with_dollar())
                .ok()
        } else {
            None
        }
        .map(|x| x.unwrap_dollar());

        if let Some(alias) = alias {
            if ["super", "root"].contains(&alias.as_str()) {
                // TODO return err
                return Ok(MiddleNode {
                    node_type: MiddleNodeType::EmptyLine,
                    span,
                });
            }

            let (new_scope, node) = env.import_scope_list(scope, &module_path)?;

            let scope_ref = env.scoping.scope_mut_or_err(scope)?;
            scope_ref.children.insert(alias, new_scope);
            scope_ref.imported_scopes.insert(new_scope);

            return Ok(node.unwrap_or(MiddleNode {
                node_type: MiddleNodeType::EmptyLine,
                span,
            }));
        }

        let (new_scope, node) = env.import_scope_list(scope, &module_path)?;

        if values.is_empty() {
            let scope_ref = env.scoping.scope_mut_or_err(scope)?;
            scope_ref.imported_scopes.insert(new_scope);

            if let Some(leaf) = module_path.last() {
                scope_ref.children.insert(*leaf, new_scope);
            }

            return Ok(node.unwrap_or(MiddleNode {
                node_type: MiddleNodeType::EmptyLine,
                span,
            }));
        }

        env.scoping
            .scope_mut_or_err(scope)?
            .imported_scopes
            .insert(new_scope);

        let (ident_map, type_map, alias_set) = {
            let scope = env.scoping.scope_or_err(new_scope)?;

            (
                scope.mappings.clone(),
                scope.type_mappings.clone(),
                scope.type_aliases.clone(),
            )
        };

        if values[0].0.as_str() == "*" {
            let scope = env.scoping.scope_mut_or_err(scope)?;

            for (key, value) in ident_map {
                scope.mappings.entry(key).or_insert(value);
            }

            for (key, value) in type_map {
                if let Entry::Vacant(entry) = scope.type_mappings.entry(key) {
                    let key = *entry.key();
                    entry.insert(value);

                    if alias_set.contains(&key) {
                        scope.type_aliases.insert(key);
                    }
                }
            }
        } else {
            let scope = env.scoping.scope_mut_or_err(scope)?;

            for (key, alias) in values {
                let name = alias.unwrap_or(key);

                if let Some(value) = ident_map.get(&key).cloned() {
                    scope.mappings.insert(name, value);
                    continue;
                }

                if let Some(value) = type_map.get(&key).cloned() {
                    scope.type_mappings.insert(name, value);

                    if alias_set.contains(&key) {
                        scope.type_aliases.insert(name);
                    } else {
                        scope.type_aliases.remove(&name);
                    }
                } else {
                    return Err(MiddleErr::At(
                        span,
                        Box::new(MiddleErr::CantImport(format!(
                            "{} at {:?}",
                            key, self.module
                        ))),
                    ));
                }
            }
        }

        Ok(node.unwrap_or(MiddleNode {
            node_type: MiddleNodeType::EmptyLine,
            span,
        }))
    }
}
