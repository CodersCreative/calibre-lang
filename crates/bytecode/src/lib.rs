use crate::instructions::{
    VMInstruction,
    registers::VMCopy,
    variables::{VMDropVar, VMLoadVar, VMLoadVarRef, VMMoveVar, VMStoreVar},
};
use calibre_lir::{
    Key, MirDataType, TypeKey, VariableKey,
    ast::{BlockId, LirLiteral},
    environment::{LirFunctionParam, LirGlobal, LirRegistry},
};
use calibre_parser::ast::idents::ParserText;
use calibre_parser::{Span, ast::nodes::VarType};
use indextree::NodeId;
use rustc_hash::{FxHashMap, FxHashSet};
use serde::{Deserialize, Serialize};
use std::{fmt::Display, sync::Arc};
use ustr::{Ustr, UstrMap};

pub mod instructions;
pub mod lowering;

pub type Reg = u16;

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct VMRegistry {
    pub functions: FxHashMap<VariableKey, Arc<VMFunction>>,
    pub globals: FxHashMap<VariableKey, VMGlobal>,
    pub natives: UstrMap<Key>,
    #[serde(default)]
    pub native_aliases: UstrMap<Ustr>,
    #[serde(default)]
    pub scope_to_file: FxHashMap<NodeId, Ustr>,
}

impl Display for VMRegistry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut txt = String::new();

        for val in &self.globals {
            txt.push_str(&format!("{}\n", val.1));
        }

        for func in &self.functions {
            txt.push_str(&format!("{}\n\n", func.1.as_ref()));
        }

        write!(f, "{}", txt)
    }
}

impl From<LirRegistry> for VMRegistry {
    fn from(value: LirRegistry) -> Self {
        let mut functions =
            FxHashMap::with_capacity_and_hasher(value.functions.len(), Default::default());
        for (k, func) in value.functions {
            functions.insert(k, Arc::new(func.into()));
        }

        let mut globals =
            FxHashMap::with_capacity_and_hasher(value.globals.len(), Default::default());
        for (k, v) in value.globals {
            globals.insert(k, v.into());
        }

        Self {
            functions,
            globals,
            natives: value.natives,
            native_aliases: value.native_aliases,
            scope_to_file: value.scope_to_file,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VMGlobal {
    pub name: VariableKey,
    pub blocks: Box<[Option<VMBlock>]>,
    pub reg_count: Reg,
    pub entry: BlockId,
    pub block_map: FxHashMap<BlockId, usize>,
}

impl Display for VMGlobal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut txt = format!("CONST {}", self.name);

        for block in &self.blocks {
            if let Some(block) = &block {
                txt.push_str(&format!("\n{}", block).replace("\n", "\n\t"));
            }
        }

        write!(f, "{}", txt)
    }
}

impl From<LirGlobal> for VMGlobal {
    fn from(value: LirGlobal) -> Self {
        let func = VMFunction::from_global(value.name.clone(), value.blocks);
        Self {
            name: value.name.clone(),
            blocks: func.blocks,
            reg_count: func.reg_count,
            entry: func.entry,
            block_map: func.block_map,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VMFunctionParam {
    pub var_type: VarType,
    pub is_ref: bool,
    pub identifier: VariableKey,
}

impl From<LirFunctionParam> for VMFunctionParam {
    fn from(value: LirFunctionParam) -> Self {
        Self {
            var_type: value.var_type,
            is_ref: value.data_type.is_ref(),
            identifier: value.identifier,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct VMFunctionCapture {
    pub name: VariableKey,
    pub mutable: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VMFunction {
    pub name: VariableKey,
    pub params: Box<[VMFunctionParam]>,
    #[serde(skip)]
    pub param_names: FxHashSet<VariableKey>,
    pub captures: Box<[VMFunctionCapture]>,
    pub returns_value: bool,
    pub blocks: Box<[Option<VMBlock>]>,
    pub renamed: UstrMap<Ustr>,
    pub reg_count: Reg,
    pub param_regs: Vec<Reg>,
    pub ret_reg: Reg,
    pub entry: BlockId,
    pub block_map: FxHashMap<BlockId, usize>,
    pub pure: bool,
    pub memo: bool,
    pub memo_params: usize,
    pub referenced_params: usize,
    #[serde(default)]
    pub captured_params: usize,
    pub var_map: Arc<FxHashMap<VariableKey, Reg>>,
}

impl VMFunction {
    pub fn rename(mut self, mut declared: UstrMap<Ustr>) -> Self {
        for param in self.params.iter_mut() {
            let param_name = *param.identifier.name();
            let new_name = Ustr::from(&format!("{}->{}", param_name, fastrand::u32(0..u32::MAX)));
            declared.insert(param_name, new_name);
            let mut new_path = (*param.identifier.fully_qualified_path).clone();
            new_path.name = Some(new_name);
            let new_key = VariableKey {
                fully_qualified_path: Arc::new(new_path),
                shadow_counter: param.identifier.shadow_counter,
            };

            param.identifier = new_key;
        }

        for block in self.blocks.iter_mut().flatten() {
            for instruction in block.instructions.iter() {
                match instruction {
                    VMInstruction::StoreVar(VMStoreVar { name, .. })
                    | VMInstruction::DropVar(VMDropVar { name })
                    | VMInstruction::LoadVar(VMLoadVar { name, .. })
                    | VMInstruction::MoveVar(VMMoveVar { name, .. })
                    | VMInstruction::LoadVarRef(VMLoadVarRef { name, .. }) => {
                        if let Some(dest) = block.local_variables.get(*name as usize)
                            && !declared.contains_key(dest.name())
                        {
                            let dest_name = *dest.name();
                            let new_name = Ustr::from(&format!(
                                "{}->{}",
                                dest_name,
                                fastrand::u32(0..u32::MAX)
                            ));
                            declared.insert(dest_name, new_name);
                        }
                    }
                    _ => {}
                }
            }

            for var in block.local_variables.iter_mut() {
                if let Some(new_name) = declared.get(var.name()) {
                    let mut new_path = (*var.fully_qualified_path).clone();
                    new_path.name = Some(*new_name);
                    let new_key = VariableKey {
                        fully_qualified_path: Arc::new(new_path),
                        shadow_counter: var.shadow_counter,
                    };
                    *var = new_key;
                }
            }

            for literal in block.local_literals.iter_mut() {
                if let VMLiteral::Closure { label, captures: _ } = literal
                    && let Some(new_name) = declared.get(label.name())
                {
                    let mut new_path = (*label.fully_qualified_path).clone();
                    new_path.name = Some(*new_name);
                    let new_key = VariableKey {
                        fully_qualified_path: Arc::new(new_path),
                        shadow_counter: label.shadow_counter,
                    };
                    *label = new_key;
                }
            }
        }

        self.var_map = Arc::new(
            self.var_map
                .iter()
                .map(|(key, reg)| (key.remap(&declared), *reg))
                .collect(),
        );

        self.renamed = declared;
        self
    }
}

impl Display for VMFunction {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut txt = format!(
            "{} {} (",
            if self.returns_value {
                "FUNCTION"
            } else {
                "PROCEDURE"
            },
            self.name
        );

        for param in &self.params {
            txt.push_str(&format!("{} {}, ", param.var_type, param.identifier));
        }

        txt = txt.trim_end().trim_end_matches(",").to_string();
        txt.push(')');

        for block in &self.blocks {
            if let Some(block) = &block {
                txt.push_str(&format!("\n{}", block).replace("\n", "\n\t"));
            }
        }

        txt.push_str(&format!(
            "\nEND{}",
            if self.returns_value {
                "FUNCTION"
            } else {
                "PROCEDURE"
            }
        ));
        write!(f, "{}", txt)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VMBlock {
    pub id: BlockId,
    pub instructions: Vec<VMInstruction>,
    pub instruction_spans: Vec<Span>,
    pub local_literals: Vec<VMLiteral>,
    pub local_strings: Vec<Ustr>,
    pub local_variables: Vec<VariableKey>,
    pub local_types: Vec<TypeKey>,
    pub aggregate_layouts: Vec<AggregateLayout>,
    #[serde(default)]
    pub edge_copies: Vec<EdgeCopy>,
    #[serde(skip)]
    pub phis: Vec<PhiNode>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EdgeCopy {
    pub target: BlockId,
    pub copies: Box<[VMCopy]>,
}

impl EdgeCopy {
    pub fn get<'a>(block: &'a VMBlock, target: &BlockId) -> Option<&'a Self> {
        block
            .edge_copies
            .binary_search_by_key(&target.0, |plan| plan.target.0)
            .ok()
            .map(|index| &block.edge_copies[index])
    }
}

impl Display for VMBlock {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut txt = format!("BLK {}:", self.id.0);
        if !self.local_literals.is_empty() {
            txt.push_str("\nLITERALS:");
            for (i, literal) in self.local_literals.iter().enumerate() {
                txt.push_str(&format!("\n\t{} : {}", i, literal));
            }
        }

        if !self.local_strings.is_empty() {
            txt.push_str("\nSTRINGS:");
            for (i, string) in self.local_strings.iter().enumerate() {
                txt.push_str(&format!("\n\t{} : {}", i, string));
            }
        }

        if !self.local_types.is_empty() {
            txt.push_str("\nTYPES:");
            for (i, string) in self.local_types.iter().enumerate() {
                txt.push_str(&format!("\n\t{} : {}", i, string));
            }
        }

        if !self.local_variables.is_empty() {
            txt.push_str("\nVARIABLES:");
            for (i, string) in self.local_variables.iter().enumerate() {
                txt.push_str(&format!("\n\t{} : {}", i, string));
            }
        }

        if !self.phis.is_empty() {
            txt.push_str("\nPHI NODES:");
            for phi in &self.phis {
                txt.push_str(&format!("\n\t{}", phi));
            }
        }

        for instr in &self.instructions {
            txt.push_str(&format!("\n{};", instr));
        }

        if !self.edge_copies.is_empty() {
            for edge in &self.edge_copies {
                txt.push_str(&format!("\nEDGE COPIES FOR BLK {}:", edge.target.0));
                for copy in &edge.copies {
                    txt.push_str(&format!("\n\t{};", copy));
                }
            }
        }

        write!(f, "{}", txt.replace("\n", "\n\t"))
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PhiNode {
    pub dest: Reg,
    pub sources: Vec<(BlockId, Reg)>,
    pub name: Option<VariableKey>,
}

impl Display for PhiNode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "%r{} = {}{}",
            self.dest,
            self.name
                .as_ref()
                .map(|x| format!("{} ", x))
                .unwrap_or_default(),
            self.sources
                .iter()
                .map(|x| format!("{} from BLK {}", x.1, x.0.0))
                .collect::<Box<[_]>>()
                .join(" or ")
        )
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AggregateLayout {
    pub name: Option<TypeKey>,
    pub members: Vec<Ustr>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum VMLiteral {
    Bool(bool),
    Big(Ustr),
    Int(isize),
    UInt(usize),
    Byte(u8),
    Float(f64),
    Char(char),
    String(Ustr),
    Null,
    Closure {
        label: VariableKey,
        captures: Box<[VMFunctionCapture]>,
    },
    ExternFunction {
        abi: Ustr,
        library: Ustr,
        symbol: Ustr,
        parameters: Box<[MirDataType]>,
        return_type: MirDataType,
        memo_params: usize,
        memo: bool,
        pure: bool,
    },
}

impl Display for VMLiteral {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Bool(x) => write!(f, "{x}"),
            Self::Int(x) => write!(f, "{x}"),
            Self::UInt(x) => write!(f, "{x}u"),
            Self::Byte(x) => write!(f, "{x}b"),
            Self::Float(x) => write!(f, "{x}f"),
            Self::Char(x) => write!(f, "{}", ParserText::format_char_literal(*x)),
            Self::Big(x) => write!(f, "{x}g"),
            Self::String(x) => write!(f, "{}", ParserText::format_string_value(x)),
            Self::Null => write!(f, "null"),
            Self::Closure { label, .. } => write!(f, "CLOSURE {label}"),
            Self::ExternFunction {
                abi,
                library,
                symbol,
                parameters,
                return_type,
                ..
            } => {
                let mut txt = format!("EXTERN \"{}\" {}(", abi, symbol);
                for (i, param) in parameters.iter().enumerate() {
                    if i > 0 {
                        txt.push_str(", ");
                    }
                    txt.push_str(&param.to_string());
                }
                txt.push_str(") -> ");
                txt.push_str(&return_type.to_string());
                txt.push_str(&format!(" from {}", library));
                write!(f, "{}", txt)
            }
        }
    }
}

impl From<LirLiteral> for VMLiteral {
    fn from(value: LirLiteral) -> Self {
        match value {
            LirLiteral::Bool(x) => Self::Bool(x),
            LirLiteral::Int(x) => Self::Int(x),
            LirLiteral::UInt(x) => Self::UInt(x),
            LirLiteral::Byte(x) => Self::Byte(x),
            LirLiteral::Float(x) => Self::Float(x),
            LirLiteral::Char(x) => Self::Char(x),
            LirLiteral::String(x) => Self::String(x),
            LirLiteral::Big(x) => Self::Big(x),
            LirLiteral::Null => Self::Null,
        }
    }
}
