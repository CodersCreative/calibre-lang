use crate::{
    ast::types::MirDataType,
    environment::MiddleEnvironment,
    monomorphization::Monomorphizer,
    scoping::{FullyQualifiedPath, MiddleScope, ScopeId, Scoping},
    symbols::{MiddleOverload, MiddleVariable, Symbols, VariableKey, resolve::Key},
    tags::{Tagging, context::PackageMetadata},
    typing::Typing,
};
use calibre_parser::ast::nodes::AstNode;
use indextree::Arena;
use rustc_hash::{FxHashMap, FxHashSet};
use serde::{Deserialize, Serialize};
use std::sync::Arc;
use tracing::instrument;
use ustr::{Ustr, UstrMap, UstrSet};

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct Manifest {
    pub metadata: PackageMetadata,
    pub scoping: ManifestScoping,
    pub symbols: ManifestSymbols,
    pub typing: Typing,
    pub tagging: ManifestTagging,
    pub monomorphizer: Monomorphizer,
}

// TODO Convert to a TryFrom
// Makes the assertion that package_metadata is set... could be bad...
impl From<&MiddleEnvironment> for Manifest {
    fn from(value: &MiddleEnvironment) -> Self {
        Self {
            scoping: ManifestScoping::from_scoping(
                value
                    .context
                    .package_metadata
                    .as_ref()
                    .map(|x| x.name)
                    .unwrap_or(Ustr::from("root")),
                &value.scoping,
            ),
            metadata: value
                .context
                .package_metadata
                .clone()
                .expect("Package Metadata needs to be set to build a Manifest"),
            symbols: ManifestSymbols::from(&value.symbols),
            tagging: ManifestTagging::from(&value.tagging),
            monomorphizer: value.monomorphizer.clone(),
            typing: value.typing.clone(),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ManifestTagging {
    pub init_functions: Vec<(i32, VariableKey)>,
    pub fin_functions: Vec<(i32, VariableKey)>,
}

impl From<&Tagging> for ManifestTagging {
    fn from(value: &Tagging) -> Self {
        Self {
            init_functions: value.init_functions.clone(),
            fin_functions: value.fin_functions.clone(),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ManifestSymbols {
    pub variables: FxHashMap<VariableKey, MiddleVariable>,
    pub constants: FxHashMap<VariableKey, AstNode>,
    pub native_mappings: UstrMap<Key>,
    #[serde(default)]
    pub native_aliases: UstrMap<Ustr>,
    pub overloads: Vec<MiddleOverload>,
    pub fn_specializations: UstrMap<Ustr>,
}

impl From<&Symbols> for ManifestSymbols {
    fn from(value: &Symbols) -> Self {
        Self {
            variables: value.variables.clone(),
            constants: value.constants.clone(),
            native_mappings: value.native_mappings.clone(),
            native_aliases: value.native_aliases.clone(),
            overloads: value.overloads.clone(),
            fn_specializations: value.function_specializations.clone(),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ManifestScope {
    pub namespace: Ustr,
    pub fully_qualified_path: Arc<FullyQualifiedPath>,
    pub mappings: UstrMap<VariableKey>,
    pub type_mappings: UstrMap<MirDataType>,
    #[serde(default)]
    pub type_aliases: UstrSet,
    pub children: UstrMap<ScopeId>,
    #[serde(default)]
    pub imported_scopes: FxHashSet<ScopeId>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ManifestScoping {
    pub all_time_generics: UstrSet,
    pub scopes: Arena<ManifestScope>,
}

impl ManifestScoping {
    #[instrument(skip_all)]
    fn from_scoping(root_name: Ustr, value: &Scoping) -> Self {
        let mut scopes = Arena::default();
        let mut ids = FxHashMap::default();

        for node in value.scopes.iter() {
            let Some(original_id) = value.scopes.get_node_id(node) else {
                continue;
            };

            let scope = node.get();

            let manifest = ManifestScope {
                fully_qualified_path: scope.fully_qualified_path.clone(),
                namespace: if scope.namespace == "root" {
                    root_name
                } else {
                    scope.namespace
                },
                mappings: scope.mappings.clone(),
                type_mappings: scope.type_mappings.clone(),
                type_aliases: scope.type_aliases.clone(),
                children: scope.children.clone(),
                imported_scopes: scope.imported_scopes.clone(),
            };

            let new_id = scopes.new_node(manifest);
            ids.insert(original_id, new_id);
        }

        for node in value.scopes.iter() {
            let Some(original_id) = value.scopes.get_node_id(node) else {
                continue;
            };

            if let Some(new_id) = ids.get(&original_id)
                && let Some(scope_mut) = scopes.get_mut(*new_id)
            {
                let children = scope_mut
                    .get()
                    .children
                    .iter()
                    .filter_map(|(k, v)| ids.get(v).map(|&new_v| (*k, new_v)))
                    .collect();
                scope_mut.get_mut().children = children;
            }
        }

        for node in value.scopes.iter() {
            let Some(original_id) = value.scopes.get_node_id(node) else {
                continue;
            };

            if let Some(new_id) = ids.get(&original_id)
                && let Some(original_parent) = original_id.parent(&value.scopes)
                && let Some(new_parent_id) = ids.get(&original_parent)
            {
                new_parent_id.append(*new_id, &mut scopes);
            }
        }

        Self {
            all_time_generics: value.all_time_generics.clone(),
            scopes,
        }
    }
}

impl Scoping {
    #[instrument(skip_all)]
    pub fn append_manifest(&mut self, root_name: Ustr, value: ManifestScoping) {
        let mut ids = FxHashMap::default();

        for node in value.scopes.iter() {
            let Some(original_id) = value.scopes.get_node_id(node) else {
                continue;
            };

            let scope = node.get();

            let middle_scope = MiddleScope {
                fully_qualified_path: scope.fully_qualified_path.clone(),
                namespace: scope.namespace,
                mappings: scope.mappings.clone(),
                type_mappings: scope.type_mappings.clone(),
                type_aliases: scope.type_aliases.clone(),
                macros: Default::default(),
                macro_args: Default::default(),
                children: scope.children.clone(),
                path: Default::default(),
                defers: Default::default(),
                moved: Default::default(),
                built: true,
                imported_scopes: Default::default(),
            };

            let new_id = self.scopes.new_node(middle_scope);
            ids.insert(original_id, new_id);
        }

        for node in value.scopes.iter() {
            let Some(original_id) = value.scopes.get_node_id(node) else {
                continue;
            };

            if let Some(new_id) = ids.get(&original_id)
                && let Some(scope_mut) = self.scopes.get_mut(*new_id)
            {
                let scope_data = scope_mut.get_mut();

                scope_data.children = scope_data
                    .children
                    .iter()
                    .filter_map(|(k, v)| ids.get(v).map(|&new_v| (*k, new_v)))
                    .collect();

                scope_data.imported_scopes = node
                    .get()
                    .imported_scopes
                    .iter()
                    .filter_map(|id| ids.get(id).copied())
                    .collect();
            }
        }

        for node in value.scopes.iter() {
            let Some(original_id) = value.scopes.get_node_id(node) else {
                continue;
            };

            if let Some(new_id) = ids.get(&original_id)
                && let Some(original_parent) = original_id.parent(&value.scopes)
                && let Some(new_parent_id) = ids.get(&original_parent)
            {
                new_parent_id.append(*new_id, &mut self.scopes);

                if node.get().namespace == root_name
                    && let Some(parent) = self.get_root_parent()
                {
                    parent.append(*new_id, &mut self.scopes);
                    self.scopes
                        .get_mut(parent)
                        .map(|x| x.get_mut().children.insert(root_name, *new_id));
                }
            }
        }

        self.all_time_generics.extend(value.all_time_generics);
    }
}
