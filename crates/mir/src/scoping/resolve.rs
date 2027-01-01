use crate::{
    ast::{MiddleNode, MiddleNodeType, MirScopeDecl},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    translate::MirLowering,
};
use calibre_parser::{
    Parser,
    ast::nodes::{AstNodeType, scopes::AstScopeDef},
};
use calibre_std::get_stdlib_file;
use std::fs;
use tracing::{debug, instrument};
use ustr::Ustr;

impl MiddleEnvironment {
    #[instrument(skip_all, fields(list = ?list))]
    pub fn get_scope_list(&self, scope: ScopeId, list: &[Ustr]) -> Result<ScopeId, MiddleErr> {
        debug!("getting scope list");
        if let Some(first) = list.first() {
            debug!(first = %first, "importing scope");
            let scope = self.get_next_scope(scope, first)?;
            self.get_scope_list(scope, &list[1..])
        } else {
            Ok(scope)
        }
    }

    pub fn import_scope_list(
        &mut self,
        scope: ScopeId,
        list: &[Ustr],
    ) -> Result<(ScopeId, Option<MiddleNode>), MiddleErr> {
        self.import_scope_list_with_depth(scope, list, 32)
    }

    #[instrument(skip_all, fields(list = ?list))]
    pub fn import_scope_list_with_depth(
        &mut self,
        scope: ScopeId,
        list: &[Ustr],
        depth: usize,
    ) -> Result<(ScopeId, Option<MiddleNode>), MiddleErr> {
        if depth == 0 {
            return Ok((scope, None));
        }

        debug!("importing scope list at depth {}", depth);
        if let Some(first) = list.first() {
            debug!(first = %first, "importing scope");

            let scope = self.import_next_scope(scope, first)?;
            let new_scope = self.import_scope_list_with_depth(scope.0, &list[1..], depth - 1)?;

            let scope_id = new_scope.0;

            Ok((
                scope_id,
                match (scope.1, new_scope.1) {
                    (None, Some(x)) | (Some(x), None) => Some(x),
                    (Some(x), Some(y)) => {
                        let span = y.span;
                        Some(MiddleNode::new(
                            MiddleNodeType::ScopeDeclaration(MirScopeDecl {
                                body: x.nodes().into_iter().chain(y.nodes()).collect(),
                                create_new_scope: false,
                                is_temp: false,
                                function_body: false,
                                label: None,
                                scope_id,
                            }),
                            span,
                        ))
                    }
                    _ => None,
                },
            ))
        } else {
            Ok((scope, None))
        }
    }

    #[instrument(skip_all)]
    pub fn import_next_scope(
        &mut self,
        scope: ScopeId,
        key: &Ustr,
    ) -> Result<(ScopeId, Option<MiddleNode>), MiddleErr> {
        Ok(match key {
            x if x.contains("super") => {
                let parent = scope
                    .ancestors(&self.scoping.scopes)
                    .nth(1)
                    .ok_or_else(|| MiddleErr::Scope("super".to_string()))?;
                (parent, None)
            }
            _ => {
                let scope = if let Ok(x) = self.scoping.get_scope_from_children(scope, key) {
                    x
                } else if let Some(x) = self
                    .scoping
                    .get_global_scope()
                    .and_then(|scope| self.scoping.get_scope_from_children(scope, key).ok())
                {
                    x
                } else if let Some(x) = self
                    .scoping
                    .get_root_scope()
                    .and_then(|scope| self.scoping.get_scope_from_children(scope, key).ok())
                {
                    x
                } else {
                    self.scoping.new_scope_from_parent(scope, key)?
                };

                self.load_import_scope(scope)?
            }
        })
    }

    #[instrument(skip_all)]
    fn load_import_scope(
        &mut self,
        scope: ScopeId,
    ) -> Result<(ScopeId, Option<MiddleNode>), MiddleErr> {
        debug!("loading import scope");

        if self.scoping.scope_or_err(scope)?.built {
            debug!("scope already loaded");
            return Ok((scope, None));
        }

        let mut parser = Parser::default();
        let path = self.scoping.scope_or_err(scope)?.path.clone();

        debug!(path = ?path, "reading source file for import");

        let source = if let Some(bundled) = get_stdlib_file(path.to_str().unwrap_or("")) {
            bundled.to_string()
        } else {
            fs::read_to_string(&path).map_err(|err| {
                self.context.err_at_current(MiddleErr::FileReadFailed {
                    path: path.clone(),
                    error: err.to_string(),
                })
            })?
        };

        parser.set_source_path(Some(path.clone()));
        let mut program = parser.produce_ast(&source);

        if !parser.errors.is_empty() {
            let errors = std::mem::take(&mut parser.errors);
            return Err(MiddleErr::ParserErrors {
                path,
                contents: source,
                errors,
            });
        }

        if let AstNodeType::ScopeDeclaration(AstScopeDef { body, .. }) = &mut program.node_type {
            self.predeclare_nodes(scope, body);
        }

        debug!("evaluating imported scope");
        let error_count_before = self.context.errors.len();
        let span = program.span;
        let middle = program.lower_or_empty(self, scope, span, None);

        if let Ok(x) = self.scoping.scope_mut_or_err(scope) {
            x.built = true
        };

        if self.context.errors.len() > error_count_before {
            let new_errors: Vec<_> = self.context.errors.drain(error_count_before..).collect();

            for err in new_errors {
                let (extracted_span, err) = err.unwrap();
                self.context.errors.push(MiddleErr::AtWithFile {
                    path: path.clone(),
                    contents: source.clone(),
                    span: if extracted_span.is_none() {
                        span
                    } else {
                        extracted_span
                    },
                    error: Box::new(err),
                });
            }
        }

        Ok((scope, Some(middle)))
    }

    pub fn resolve_module_scope(
        &self,
        scope: ScopeId,
        path: &[Ustr],
    ) -> Result<ScopeId, MiddleErr> {
        let target = self.get_scope_list(scope, path)?;

        if self.scoping.is_scope_imported(scope, target)
            || scope
                .ancestors(&self.scoping.scopes)
                .any(|ancestor| ancestor == target)
        {
            Ok(target)
        } else {
            Err(self.context.err_at_current(MiddleErr::ScopeNotImported(
                path.iter()
                    .map(|x| x.to_string())
                    .collect::<Vec<_>>()
                    .join("::"),
            )))
        }
    }

    #[instrument(skip_all)]
    pub fn get_next_scope(&self, scope: ScopeId, key: &Ustr) -> Result<ScopeId, MiddleErr> {
        Ok(match key {
            x if x.contains("super") => {
                scope
                    .ancestors(&self.scoping.scopes)
                    .nth(1)
                    .ok_or_else(|| {
                        self.context
                            .err_at_current(MiddleErr::Scope("super".to_string()))
                    })?
            }
            _ => {
                if let Ok(x) = self.scoping.get_scope_from_children(scope, key) {
                    x
                } else if let Some(x) = self
                    .scoping
                    .get_global_scope()
                    .and_then(|scope| self.scoping.get_scope_from_children(scope, key).ok())
                {
                    x
                } else if let Some(x) = self
                    .scoping
                    .get_root_scope()
                    .and_then(|scope| self.scoping.get_scope_from_children(scope, key).ok())
                {
                    x
                } else {
                    return Err(self
                        .context
                        .err_at_current(MiddleErr::Scope(key.to_string())));
                }
            }
        })
    }
}
