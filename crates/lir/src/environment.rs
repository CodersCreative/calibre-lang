use crate::ast::{BlockId, LirBlock, LirCapture, LirExtern, LirNode, LirTerminator};
use calibre_mir::{
    ast::{MirFunctionParam, types::MirDataType},
    environment::MiddleEnvironment,
    scoping::{FullyQualifiedPath, ScopeId},
    symbols::{TypeKey, VariableKey, resolve::Key},
    typing::MiddleTypeDefType,
};
use calibre_parser::ast::{ObjectMap, nodes::VarType};
use rustc_hash::{FxHashMap, FxHashSet};
use serde::{Deserialize, Serialize};
use std::{
    fmt::Display,
    hash::{DefaultHasher, Hash, Hasher},
};
use tracing::{debug, instrument};
use ustr::{Ustr, UstrMap};

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum LirType {
    Enum(Vec<(Ustr, Option<MirDataType>)>),
    Struct(ObjectMap<MirDataType>),
}

impl<'a> From<&'a MiddleTypeDefType> for LirType {
    fn from(value: &'a MiddleTypeDefType) -> Self {
        match value {
            MiddleTypeDefType::Enum { variants, .. } => Self::Enum(variants.clone()),
            MiddleTypeDefType::ErrorSet { variants, .. } => Self::Enum(
                variants
                    .iter()
                    .map(|variant| (variant.name, variant.payload.clone()))
                    .collect(),
            ),
            MiddleTypeDefType::Struct(x) => {
                Self::Struct(ObjectMap(x.iter().map(|x| (x.0, x.1.0.clone())).collect()))
            }
            _ => unreachable!(),
        }
    }
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct LirRegistry {
    pub functions: FxHashMap<VariableKey, LirFunction>,
    pub globals: FxHashMap<VariableKey, LirGlobal>,
    pub types: FxHashMap<TypeKey, LirType>,
    pub natives: UstrMap<Key>,
    #[serde(default)]
    pub native_aliases: UstrMap<Ustr>,
    pub scope_to_file: FxHashMap<ScopeId, Ustr>,
}

impl LirRegistry {
    pub fn append(&mut self, other: LirRegistry) {
        self.functions.extend(other.functions);
    }

    pub fn enums(&self) -> impl Iterator<Item = &TypeKey> {
        self.types.iter().filter_map(|x| match x.1 {
            LirType::Enum(_) => Some(x.0),
            _ => None,
        })
    }

    pub fn get_type_id(&self, data_type: &MirDataType) -> Option<u64> {
        if let MirDataType::Struct { identifier, .. } = data_type
            && self.types.contains_key(identifier)
        {
            return Some(identifier.get_type_id());
        }

        None
    }

    pub fn get_type_from_string(text: &str) -> u64 {
        let mut hasher = DefaultHasher::new();
        text.hash(&mut hasher);
        hasher.finish()
    }
}

impl Display for LirRegistry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for val in &self.globals {
            writeln!(f, "{}", val.1)?;
        }

        for func in &self.functions {
            writeln!(f, "{}\n", func.1)?;
        }

        Ok(())
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LirGlobal {
    pub name: VariableKey,
    pub data_type: MirDataType,
    pub blocks: Box<[Option<LirBlock>]>,
    pub mutable: bool,
}

impl Display for LirGlobal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut txt = format!("const {} : {} =", self.name, self.data_type);

        for block in self.blocks.iter().flatten() {
            txt.push_str(&format!("\n{}", block).replace("\n", "\n\t"));
        }

        write!(f, "{}", txt)
    }
}

impl LirGlobal {
    pub fn detect_extern(&self) -> Option<(LirExtern, MirDataType)> {
        LirBlock::detect_extern(&self.blocks)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LirFunctionParam {
    pub var_type: VarType,
    pub identifier: VariableKey,
    pub data_type: MirDataType,
}

impl From<MirFunctionParam> for LirFunctionParam {
    fn from(value: MirFunctionParam) -> Self {
        LirFunctionParam {
            var_type: value.var_type,
            identifier: value.identifier,
            data_type: value.data_type,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LirFunction {
    pub name: VariableKey,
    pub params: Box<[LirFunctionParam]>,
    pub captures: Box<[LirCapture]>,
    pub return_type: MirDataType,
    pub blocks: Box<[Option<LirBlock>]>,
    pub pure: bool,
    // Highkey probably overkill having this be a usize but it guarantees nothing goes wrong unless some idiot has over 32 args...
    pub referenced_params: usize,
    #[serde(default)]
    pub captured_params: usize,
    pub memo_params: usize,
    pub memo: bool,
}

impl Display for LirFunction {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut txt = format!("const {} = fn(", self.name);
        for param in &self.params {
            txt.push_str(&format!(
                "{} {} : {}, ",
                param.var_type, param.identifier, param.data_type
            ));
        }

        txt = txt.trim_end().trim_end_matches(",").to_string();
        txt.push_str(&format!(") -> {}:", self.return_type));

        for block in self.blocks.iter().flatten() {
            txt.push_str(&format!("\n{}", block).replace("\n", "\n\t"));
        }

        write!(f, "{}", txt)
    }
}

impl LirFunction {
    pub fn detect_extern(&self) -> Option<(LirExtern, MirDataType)> {
        LirBlock::detect_extern(&self.blocks)
    }
}

#[derive(Debug, Clone)]
pub struct LabelContext {
    pub header: Option<BlockId>,
    pub exit: BlockId,
    pub label: Option<Ustr>,
    pub is_loop: bool,
}

#[derive(Debug, Clone)]
pub struct LirEnvironment<'a> {
    pub env: &'a MiddleEnvironment,
    pub last_ident: Option<VariableKey>,
    pub registry: LirRegistry,
    pub blocks: Vec<LirBlock>,
    pub current_block: BlockId,
    pub referenced_identifiers: FxHashSet<VariableKey>,
    pub label_stack: Vec<LabelContext>,
    pub allow_global_hoist: bool,
    pub counter: usize,
}

impl<'a> LirEnvironment<'a> {
    pub fn new(env: &'a MiddleEnvironment) -> Self {
        Self::new_with_hoist(env, 0, true)
    }

    #[instrument(skip_all, fields(allow_global_hoist = allow_global_hoist))]
    pub fn new_with_hoist(
        env: &'a MiddleEnvironment,
        count: usize,
        allow_global_hoist: bool,
    ) -> Self {
        debug!("creating LIR environment");
        let entry_id = BlockId(0);

        let scope_to_file: FxHashMap<ScopeId, Ustr> = env
            .scoping
            .scopes
            .iter()
            .filter_map(|x| {
                env.scoping
                    .get_id(x)
                    .map(|id| (id, Ustr::from(&x.get().path.to_string_lossy())))
            })
            .collect();

        debug!(
            scope_count = scope_to_file.len(),
            "built scope to file mapping"
        );

        Self {
            env,
            last_ident: None,
            registry: LirRegistry {
                types: env
                    .typing
                    .objects
                    .iter()
                    .map(|x| (x.0.clone(), LirType::from(&x.1.object_type)))
                    .collect(),
                functions: FxHashMap::default(),
                globals: FxHashMap::default(),
                natives: env.symbols.native_mappings.clone(),
                native_aliases: env.symbols.native_aliases.clone(),
                scope_to_file,
            },
            blocks: vec![LirBlock {
                id: entry_id,
                instructions: Vec::new(),
                terminator: None,
            }],
            current_block: entry_id,
            referenced_identifiers: FxHashSet::default(),
            label_stack: Vec::new(),
            allow_global_hoist,
            counter: count,
        }
    }

    pub fn get_temp_ustr(&mut self) -> Ustr {
        let id = self.counter;
        self.counter += 1;
        Ustr::from(&format!("tmp_{}", id))
    }

    pub fn get_temp(&mut self) -> VariableKey {
        VariableKey {
            fully_qualified_path: FullyQualifiedPath::combine(None, self.get_temp_ustr()),
            shadow_counter: None,
        }
    }

    #[inline]
    pub fn current_block_open(&self) -> bool {
        self.blocks[self.current_block.0 as usize]
            .terminator
            .is_none()
    }

    #[inline]
    pub fn find_label_target(
        &self,
        label: Option<&Ustr>,
        is_loop: bool,
        use_exit: bool,
    ) -> Option<BlockId> {
        let labeled = label.and_then(|label| {
            self.label_stack.iter().rev().find(|context| {
                context.is_loop == is_loop && context.label.as_ref().is_some_and(|x| x == label)
            })
        });

        labeled
            .or_else(|| {
                self.label_stack
                    .iter()
                    .rev()
                    .find(|context| context.is_loop == is_loop)
            })
            .map(|context| {
                if let Some(header) = context.header
                    && !use_exit
                {
                    header
                } else {
                    context.exit
                }
            })
    }

    pub fn add_instr(&mut self, instr: LirNode) {
        let idx = self.current_block.0 as usize;
        self.blocks[idx].instructions.push(instr);
    }

    pub fn set_terminator(&mut self, term: LirTerminator) {
        let idx = self.current_block.0 as usize;
        if self.blocks[idx].terminator.is_none() {
            self.blocks[idx].terminator = Some(term);
        }
    }

    pub fn create_block(&mut self) -> BlockId {
        let id = BlockId(self.blocks.len() as u32);
        self.blocks.push(LirBlock {
            id,
            instructions: Vec::new(),
            terminator: None,
        });
        id
    }

    pub fn switch_to(&mut self, id: BlockId) {
        self.current_block = id;
    }
}
