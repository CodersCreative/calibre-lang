use crate::instructions::{VMInstruction, registers::VMCopy};
use calibre_lir::{
    Key, MirDataType, MirFieldTag, TypeKey, VariableKey,
    ast::{BlockId, LirLiteral},
    environment::{LirFunctionParam, LirGlobal, LirRegistry, LirTypeKind},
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

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct VMTag {
    pub name: String,
    pub args: Vec<String>,
}

impl From<&MirFieldTag> for VMTag {
    fn from(value: &MirFieldTag) -> Self {
        Self {
            name: value.name.to_string(),
            args: value.args.clone(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct VMMemberInfo {
    pub name: String,
    pub type_name: String,
    #[serde(default)]
    pub data_type: Option<MirDataType>,
    pub tags: Vec<VMTag>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum VMTypeKind {
    Struct,
    Enum,
    ErrorSet,
    List,
    Option,
    Result,
    Primitive,
    Other,
}

impl VMTypeKind {
    pub fn from_primitive(name: impl AsRef<str>) -> Option<VMTypeKind> {
        matches!(
            name.as_ref(),
            "bool"
                | "byte"
                | "char"
                | "float"
                | "int"
                | "uint"
                | "big"
                | "str"
                | "null"
                | "range"
                | "dyn"
                | "host"
        )
        .then_some(VMTypeKind::Primitive)
    }
}

impl From<LirTypeKind> for VMTypeKind {
    fn from(value: LirTypeKind) -> Self {
        match value {
            LirTypeKind::Struct => Self::Struct,
            LirTypeKind::Enum => Self::Enum,
            LirTypeKind::ErrorSet => Self::ErrorSet,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VMTypeInfo {
    pub name: String,
    pub kind: VMTypeKind,
    pub type_key: TypeKey,
    pub members: Vec<VMMemberInfo>,
    #[serde(default)]
    pub type_args: Vec<VMTypeInfo>,
}

impl VMTypeInfo {
    pub fn synthetic(
        name: &str,
        kind: VMTypeKind,
        type_key: TypeKey,
        type_args: Vec<VMTypeInfo>,
    ) -> VMTypeInfo {
        VMTypeInfo {
            name: name.to_string(),
            kind,
            type_key,
            members: Vec::new(),
            type_args,
        }
    }

    pub fn matches_name(&self, name: &str) -> bool {
        self.name == name
            || self.type_key.name().as_str() == name
            || self.name.rsplit("::").next().is_some_and(|x| x == name)
    }
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct VMRegistry {
    pub functions: FxHashMap<VariableKey, Arc<VMFunction>>,
    pub globals: FxHashMap<VariableKey, VMGlobal>,
    pub types: FxHashMap<u64, VMTypeInfo>,
    pub natives: UstrMap<Key>,
    #[serde(default)]
    pub native_aliases: UstrMap<Ustr>,
    #[serde(default)]
    pub scope_to_file: FxHashMap<NodeId, Ustr>,
    #[serde(default)]
    pub global_order: Vec<VariableKey>,
    #[serde(default)]
    pub task_locals: Vec<VariableKey>,
}

impl VMRegistry {
    pub fn registered_type(&self, key: &TypeKey) -> Option<VMTypeInfo> {
        self.types.get(&key.get_type_id()).cloned()
    }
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

        let types = value
            .types
            .iter()
            .map(|(key, ty)| {
                let (kind, info) = ty.to_kind_and_info();

                (
                    key.get_type_id(),
                    VMTypeInfo {
                        name: key.to_string(),
                        kind: kind.into(),
                        type_key: key.clone(),
                        members: info
                            .members
                            .iter()
                            .map(|member| VMMemberInfo {
                                name: member.name.to_string(),
                                type_name: member
                                    .data_type
                                    .as_ref()
                                    .map(|ty| ty.to_string())
                                    .unwrap_or_default(),
                                data_type: member.data_type.clone(),
                                tags: member.tags.iter().map(VMTag::from).collect(),
                            })
                            .collect(),
                        type_args: Vec::new(),
                    },
                )
            })
            .collect();

        Self {
            functions,
            globals,
            types,
            natives: value.natives,
            native_aliases: value.native_aliases,
            scope_to_file: value.scope_to_file,
            global_order: value.global_order,
            task_locals: value.task_locals,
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
    #[serde(default)]
    pub source_file: Option<Ustr>,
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
        let func = VMFunction::from_global(value.name.clone(), value.blocks, value.source_file);
        Self {
            name: value.name.clone(),
            blocks: func.blocks,
            reg_count: func.reg_count,
            entry: func.entry,
            block_map: func.block_map,
            source_file: value.source_file,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VMFunctionParam {
    pub var_type: VarType,
    pub is_mut: bool,
    pub identifier: VariableKey,
}

impl From<LirFunctionParam> for VMFunctionParam {
    fn from(value: LirFunctionParam) -> Self {
        Self {
            var_type: value.var_type,
            is_mut: value.data_type.is_mut(),
            identifier: value.identifier,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct VMFunctionCapture {
    pub name: VariableKey,
    pub mutable: bool,
    #[serde(default)]
    pub task_local: bool,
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
    #[serde(default)]
    pub mut_regs: Arc<FxHashSet<Reg>>,
    #[serde(default)]
    pub source_file: Option<Ustr>,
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
    #[serde(default)]
    pub debug_bindings: Vec<VMDebugBinding>,
    #[serde(skip)]
    pub phis: Vec<PhiNode>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct VMDebugBinding {
    pub ip: u32,
    pub variable: u16,
    pub reg: Option<Reg>,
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

        if !self.debug_bindings.is_empty() {
            txt.push_str("\nDEBUG BINDINGS:");
            for binding in &self.debug_bindings {
                let name = self
                    .local_variables
                    .get(binding.variable as usize)
                    .map(|v| v.to_string())
                    .unwrap_or_default();

                txt.push_str(&format!(
                    "\n\t@{} {} -> {}",
                    binding.ip,
                    name,
                    binding
                        .reg
                        .map(|r| r.to_string())
                        .unwrap_or_else(|| "-".into())
                ));
            }
        }

        for (i, instr) in self.instructions.iter().enumerate() {
            let span = self.instruction_spans.get(i).copied().unwrap_or_default();
            txt.push_str(&format!("\n{} ({}) {};", i, span, instr));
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
