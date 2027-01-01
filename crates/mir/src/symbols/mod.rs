use crate::{
    MirRenamable, MirRenameState,
    ast::{
        MiddleNode,
        types::{MirDataType, TemplateType},
    },
    environment::MiddleEnvironment,
    scoping::{FullyQualifiedPath, ScopeId},
    symbols::resolve::{Key, KeyOrAstNode, ResolutionOptions},
    translate::MirLowering,
};
use calibre_parser::{
    Location,
    ast::{
        Operator,
        idents::{ParserText, PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
        nodes::{AstNode, AstNodeType, VarType, functions::FunctionHeader},
    },
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::{
    fmt::{Debug, Display},
    hash::{DefaultHasher, Hash, Hasher},
    rc::Rc,
    sync::Arc,
};
use ustr::{Ustr, UstrMap};

pub mod node;
pub mod overloads;
pub mod resolve;

#[derive(Debug, Clone, Default)]
pub struct Symbols {
    pub variables: FxHashMap<VariableKey, MiddleVariable>,
    pub constants: FxHashMap<VariableKey, AstNode>,

    pub native_mappings: UstrMap<Key>,
    pub native_aliases: UstrMap<Ustr>,
    pub overloads: Vec<MiddleOverload>,

    pub name_to_param_defaults: FxHashMap<VariableKey, usize>,
    pub function_param_defaults: FxHashMap<usize, Rc<[FunctionParamDefault]>>,

    pub narrowed_variables: FxHashMap<VariableKey, MirDataType>,

    pub function_specializations: UstrMap<Ustr>,
    pub function_defers: Vec<AstNode>,
}

impl Symbols {
    pub fn native_name_for(&self, key: &VariableKey) -> Option<Ustr> {
        self.native_mappings
            .iter()
            .find(|(_, value)| matches!(value, Key::VariableKey(v) if v == key))
            .map(|(name, _)| *name)
    }
}

impl MiddleEnvironment {
    pub fn resolve_macro_constant_or_node(&mut self, scope: ScopeId, node: AstNode) -> AstNode {
        match node.node_type {
            AstNodeType::Identifier(ident) => {
                match self.resolve_potential_node(scope, &ident.value, ResolutionOptions::idents())
                {
                    Ok(KeyOrAstNode::Key(x)) => {
                        let key = x.unwrap_variable();

                        if let Some(x) = self.symbols.constants.get(&key) {
                            x.clone()
                        } else {
                            AstNode {
                                span: node.span,
                                node_type: AstNodeType::Identifier(ident),
                            }
                        }
                    }
                    Ok(KeyOrAstNode::Node(x)) => *x,
                    _ => AstNode {
                        span: node.span,
                        node_type: AstNodeType::Identifier(ident),
                    },
                }
            }
            x => AstNode {
                span: node.span,
                node_type: x,
            },
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct FunctionParamDefault {
    pub name: Ustr,
    pub explicit_default: Option<MiddleNode>,
    pub implicit_none: bool,
}

impl FunctionParamDefault {
    pub fn get(env: &mut MiddleEnvironment, scope: ScopeId, header: &FunctionHeader) -> Rc<[Self]> {
        header
            .parameters
            .iter()
            .map(|param| {
                let param_ty = param.data_type.as_ref().and_then(|x| {
                    env.resolve_type_annotation(scope, x, ResolutionOptions::typing())
                        .ok()
                });

                FunctionParamDefault {
                    name: Ustr::from(&param.identifier.to_string()),
                    explicit_default: param
                        .default
                        .clone()
                        .map(|node| {
                            let span = node.span;
                            Box::new(node.lower_or_empty(env, scope, span, param_ty.clone()))
                        })
                        .map(|x| *x),
                    implicit_none: param.default.is_none()
                        && param.data_type.as_ref().is_some_and(|x| x.is_option()),
                }
            })
            .collect()
    }
}

#[derive(Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct VariableKey {
    pub fully_qualified_path: Arc<FullyQualifiedPath>,
    pub shadow_counter: Option<u32>,
}

impl<'a> From<&'a str> for VariableKey {
    fn from(value: &'a str) -> Self {
        VariableKey {
            fully_qualified_path: FullyQualifiedPath::combine(None, Ustr::from(value)),
            shadow_counter: None,
        }
    }
}

impl VariableKey {
    pub fn name(&self) -> &Ustr {
        self.fully_qualified_path
            .name
            .as_ref()
            .expect("VariableKey name attempted to be retrieved, but was None")
    }
}

impl Debug for VariableKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}({:?})", self, self.shadow_counter)
    }
}

impl Display for VariableKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.fully_qualified_path)
    }
}

impl From<VariableKey> for PotentialDollarIdentifier {
    fn from(value: VariableKey) -> Self {
        Self::Identifier(ParserText::from(value.name().to_string()))
    }
}

impl From<VariableKey> for PotentialGenericTypeIdentifier {
    fn from(value: VariableKey) -> Self {
        Self::Identifier(PotentialDollarIdentifier::from(value))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct TypeKey {
    pub fully_qualified_path: Arc<FullyQualifiedPath>,
}

impl<T: AsRef<str>> From<T> for TypeKey {
    fn from(value: T) -> Self {
        Self {
            fully_qualified_path: FullyQualifiedPath::combine(None, Ustr::from(value.as_ref())),
        }
    }
}

impl TypeKey {
    pub fn name(&self) -> &Ustr {
        self.fully_qualified_path
            .name
            .as_ref()
            .expect("VariableKey name attempted to be retrieved, but was None")
    }

    pub fn get_type_id(&self) -> u64 {
        let mut hasher = DefaultHasher::new();
        self.to_string().hash(&mut hasher);
        hasher.finish()
    }

    pub fn default_function_key(&self) -> VariableKey {
        VariableKey {
            fully_qualified_path: FullyQualifiedPath::combine(
                self.fully_qualified_path.parent.clone(),
                Ustr::from(&format!("{}.default", self.name())),
            ),
            shadow_counter: None,
        }
    }
}

impl Display for TypeKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.fully_qualified_path)
    }
}

impl From<TypeKey> for PotentialDollarIdentifier {
    fn from(value: TypeKey) -> Self {
        Self::Identifier(ParserText::from(value.name().to_string()))
    }
}

impl From<TypeKey> for PotentialGenericTypeIdentifier {
    fn from(value: TypeKey) -> Self {
        Self::Identifier(PotentialDollarIdentifier::from(value))
    }
}

impl MirRenamable for VariableKey {
    fn rename(&mut self, state: &mut MirRenameState) {
        *self = state.mapped_variable_or_original(self.clone());
    }
}

impl MirRenamable for TypeKey {
    fn rename(&mut self, state: &mut MirRenameState) {
        *self = state.mapped_type_or_original(self.clone());
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MiddleVariable {
    pub data_type: MirDataType,
    pub var_type: VarType,
    pub location: Option<Location>,
    pub key: VariableKey,
    pub scope: ScopeId,
    #[serde(default)]
    pub task_local: bool,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct MiddleOverload {
    pub operator: Operator,
    pub parameters: Vec<TemplateType>,
    pub return_type: TemplateType,
    pub func: VariableKey,
    pub generic_params: Vec<Ustr>,
}

impl From<&MiddleOverload> for MirDataType {
    fn from(value: &MiddleOverload) -> Self {
        Self::Function {
            return_type: Box::new(MirDataType::from(&value.return_type)),
            parameters: value.parameters.iter().map(MirDataType::from).collect(),
        }
    }
}
