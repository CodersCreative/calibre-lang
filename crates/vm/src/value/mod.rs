#[cfg(not(target_arch = "wasm32"))]
use crate::value::ffi::ExternFunction;
use crate::{
    VM,
    error::RuntimeError,
    native::{NativeFunction, stdlib::json::JsonHost},
    race::{self, RaceAccessKind, RaceActor, RaceContext, RaceObjectKey, RaceObjectKind},
    value::{
        hashable::{HashKey, RuntimeHashMap, RuntimeHashSet},
        spawn::{ChannelInner, CondInner, MutexGuardInner, MutexInner, TaskInner, WaitGroupInner},
    },
};
use astro_float::{BigFloat, Consts, RoundingMode};
use calibre_bytecode::{VMLiteral, VMMemberInfo, VMTypeInfo, VMTypeKind};
use calibre_lir::{TypeImplKey, TypeKey, VariableKey, ast::BlockId};
use calibre_parser::ast::{
    ObjectMap,
    idents::{IntLiteralType, ParsedIntLiteral},
};
use dumpster::sync::Gc;
use dumpster::{TraceWith, Visitor};
use serde_json::Value as JsonValue;
use ustr::Ustr;

use dyn_hash::DynHash;
use std::{any::Any, collections::VecDeque, io::BufRead, ops::DerefMut, sync::MutexGuard};
use std::{
    fmt::{Debug, Display},
    ops::Deref,
    sync::Arc,
};
use wasm_sync::Mutex;

mod bridge;
pub mod clone;
pub mod context;
pub mod conversion;
mod display;
pub mod embedded;
pub mod hashable;
pub mod json;
pub mod natives;
pub mod spawn;

#[cfg(not(target_arch = "wasm32"))]
pub mod ffi;

pub mod operation;
pub use bridge::TerminateValue;

pub const BIG_PRECISION: usize = 128;
pub const BIG_ROUNDING: RoundingMode = RoundingMode::ToEven;

#[derive(Debug, Clone)]
pub struct ValueSlot(Gc<Mutex<RuntimeValue>>);

struct SlotRace {
    context: Arc<RaceContext>,
    actor: RaceActor,
    key: RaceObjectKey,
}

// Basically just a MutexGuard but more functionality to allow me
// to use it when dealing with my race condition detector.
pub struct SlotGuard<'a> {
    guard: MutexGuard<'a, RuntimeValue>,
    race: Option<SlotRace>,
}

impl SlotGuard<'_> {
    fn record(&self, kind: RaceAccessKind) {
        if let Some(race) = &self.race {
            race.context.access(race.key, kind, &race.actor);
        }
    }
}

impl Deref for SlotGuard<'_> {
    type Target = RuntimeValue;

    fn deref(&self) -> &Self::Target {
        self.record(RaceAccessKind::Read);
        &self.guard
    }
}

impl DerefMut for SlotGuard<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.record(RaceAccessKind::Write);
        &mut self.guard
    }
}

impl Display for SlotGuard<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.record(RaceAccessKind::Read);
        write!(f, "{}", self.guard)
    }
}

impl Debug for SlotGuard<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.record(RaceAccessKind::Read);
        write!(f, "{:?}", self.guard)
    }
}

impl Drop for SlotGuard<'_> {
    fn drop(&mut self) {
        if let Some(race) = &self.race {
            race.context.unlock(race.key, &race.actor);
        }
    }
}

pub trait DeepClone {
    fn deep_clone(self, env: &mut VM) -> Self;
}

impl ValueSlot {
    #[inline]
    pub fn new(value: RuntimeValue) -> Self {
        Self(Gc::new(Mutex::new(value)))
    }

    #[inline]
    pub fn get(&self) -> SlotGuard<'_> {
        let guard = self.0.lock().expect("Value was poisoned");

        let race = race::current().map(|(context, actor)| {
            let key = RaceObjectKey::from_ptr(RaceObjectKind::ValueSlot, Gc::as_ptr(&self.0));
            context.lock(key, &actor);

            SlotRace {
                context,
                actor,
                key,
            }
        });

        SlotGuard { guard, race }
    }

    #[inline]
    pub fn replace(&self, value: RuntimeValue) -> RuntimeValue {
        std::mem::replace(&mut *self.get(), value)
    }

    #[inline]
    pub fn is_dead(&self) -> bool {
        Gc::is_dead(&self.0)
    }

    #[inline]
    pub(crate) fn ptr_eq(&self, other: &Self) -> bool {
        Gc::ptr_eq(&self.0, &other.0)
    }

    pub(crate) fn chain_contains(&self, target: &Self) -> bool {
        let mut current = self.clone();

        for _ in 0..MAX_REF_DEPTH {
            let next = {
                let inner = current.get();
                match &*inner {
                    RuntimeValue::GcRef(next) => next.clone(),
                    _ => return false,
                }
            };

            if next.ptr_eq(target) {
                return true;
            }

            current = next;
        }

        false
    }

    pub(crate) fn get_innermost(&self) -> RuntimeValue {
        let mut current = self.clone();

        for _ in 0..MAX_REF_DEPTH {
            let step = {
                let inner = current.get();
                match &*inner {
                    RuntimeValue::GcRef(next) => {
                        if next.ptr_eq(&current) {
                            return RuntimeValue::Null;
                        }

                        next.clone()
                    }
                    _ => return (*inner).clone(),
                }
            };

            current = step;
        }

        RuntimeValue::Null
    }

    pub fn to_json(&self, env: &VM) -> Result<JsonValue, RuntimeError> {
        let guard = self.get();
        guard.to_json(env)
    }
}

impl From<ValueSlot> for RuntimeValue {
    fn from(value: ValueSlot) -> Self {
        value.get().clone()
    }
}

impl From<&ValueSlot> for RuntimeValue {
    fn from(value: &ValueSlot) -> Self {
        value.get().clone()
    }
}

impl From<RuntimeValue> for ValueSlot {
    fn from(value: RuntimeValue) -> Self {
        Self::new(value)
    }
}

unsafe impl<V: Visitor> TraceWith<V> for ValueSlot {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        self.0.accept(visitor)
    }
}

#[derive(Debug, Clone)]
pub struct GcVec(Gc<VecDeque<ValueSlot>>);

impl GcVec {
    pub fn new(values: Vec<RuntimeValue>) -> Self {
        Self(Gc::new(values.into_iter().map(ValueSlot::new).collect()))
    }

    fn race_key(&self) -> RaceObjectKey {
        RaceObjectKey::from_ptr(RaceObjectKind::List, Gc::as_ptr(&self.0))
    }

    fn record(&self, kind: RaceAccessKind) {
        if let Some((context, actor)) = race::current() {
            context.access(self.race_key(), kind, &actor);
        }
    }

    pub fn get_bytes(&self) -> Result<Vec<u8>, String> {
        let mut out = Vec::new();

        for slot in self.iter() {
            match RuntimeValue::from(slot) {
                RuntimeValue::Byte(b) => out.push(b),
                RuntimeValue::UInt(u) if u <= 255 => out.push(u as u8),
                RuntimeValue::Int(u) if u <= 255 => out.push(u as u8),
                RuntimeValue::Char(u) if u as u32 <= 255 => out.push(u as u8),
                _ => return Err("expected a list of bytes".to_string()),
            }
        }

        Ok(out)
    }
}

impl Deref for GcVec {
    type Target = VecDeque<ValueSlot>;

    fn deref(&self) -> &Self::Target {
        self.record(RaceAccessKind::Read);
        self.0.deref()
    }
}

impl DerefMut for GcVec {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.record(RaceAccessKind::Write);
        Gc::make_mut(&mut self.0)
    }
}

impl From<Vec<ValueSlot>> for GcVec {
    fn from(value: Vec<ValueSlot>) -> Self {
        Self(Gc::new(value.into()))
    }
}

impl From<VecDeque<ValueSlot>> for GcVec {
    fn from(value: VecDeque<ValueSlot>) -> Self {
        Self(Gc::new(value))
    }
}

impl From<Gc<VecDeque<ValueSlot>>> for GcVec {
    fn from(value: Gc<VecDeque<ValueSlot>>) -> Self {
        Self(value)
    }
}

#[derive(Debug, Clone)]
pub struct GcMap(ObjectMap<ValueSlot>);

impl GcMap {
    pub fn new(map: ObjectMap<RuntimeValue>) -> Self {
        Self(ObjectMap(
            map.0
                .into_iter()
                .map(|(key, value)| (key, ValueSlot::new(value)))
                .collect(),
        ))
    }

    fn race_key(&self) -> RaceObjectKey {
        RaceObjectKey::from_ptr(RaceObjectKind::Map, self as *const GcMap)
    }

    fn record(&self, kind: RaceAccessKind) {
        if let Some((context, actor)) = race::current() {
            context.access(self.race_key(), kind, &actor);
        }
    }
}

#[derive(Clone)]
pub struct StringReader(pub Arc<Mutex<dyn BufRead + Send + Sync>>);

impl Debug for StringReader {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Reader")
    }
}

impl Deref for GcMap {
    type Target = ObjectMap<ValueSlot>;

    fn deref(&self) -> &Self::Target {
        self.record(RaceAccessKind::Read);
        &self.0
    }
}

impl DerefMut for GcMap {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.record(RaceAccessKind::Write);
        &mut self.0
    }
}

impl From<ObjectMap<ValueSlot>> for GcMap {
    fn from(value: ObjectMap<ValueSlot>) -> Self {
        Self(value)
    }
}

unsafe impl<V: Visitor> TraceWith<V> for GcVec {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        self.0.accept(visitor)
    }
}

unsafe impl<V: Visitor> TraceWith<V> for GcMap {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        for (_, value) in self.0.0.iter() {
            value.accept(visitor)?;
        }
        Ok(())
    }
}

pub trait HostInner: Debug + Any + Send + DynHash {
    fn as_any(&self) -> &dyn Any;
    fn as_any_mut(&mut self) -> &mut dyn Any;
}

impl<T: Debug + Any + Send + DynHash> HostInner for T {
    fn as_any(&self) -> &dyn Any {
        self
    }

    fn as_any_mut(&mut self) -> &mut dyn Any {
        self
    }
}

dyn_hash::hash_trait_object!(HostInner);

unsafe impl<V: Visitor> TraceWith<V> for dyn HostInner + Send {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        if let Some(ctx) = self.as_any().downcast_ref::<context::ContextInner>() {
            ctx.accept(visitor)?;
        }

        if let Some(cond) = self.as_any().downcast_ref::<CondInner>() {
            cond.accept(visitor)?;
        }

        Ok(())
    }
}

#[derive(Debug, Clone, Default)]
pub struct Captures(pub Vec<(VariableKey, RuntimeValue)>);

impl Deref for Captures {
    type Target = Vec<(VariableKey, RuntimeValue)>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl DerefMut for Captures {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.0
    }
}

unsafe impl<V: Visitor> TraceWith<V> for Captures {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        for (_, value) in self.iter() {
            value.accept(visitor)?;
        }

        Ok(())
    }
}

pub type Host = Gc<Mutex<Box<dyn HostInner + Send>>>;

pub fn host_wrap<T>(mutex: Mutex<T>) -> Host
where
    T: HostInner,
{
    let value = mutex.into_inner().unwrap_or_else(|e| e.into_inner());
    let boxed: Box<dyn HostInner + Send> = Box::new(value);
    Gc::new(Mutex::new(boxed))
}

pub(crate) fn host_lock(host: &Host) -> Result<HostGuard<'_>, std::sync::PoisonError<()>> {
    let guard = host.lock().map_err(|_| std::sync::PoisonError::new(()))?;

    let race = race::current().map(|(context, actor)| {
        let key = RaceObjectKey::from_ptr(RaceObjectKind::HostObject, Gc::as_ptr(host));
        context.lock(key, &actor);
        (context, actor, key)
    });

    Ok(HostGuard { guard, race })
}

pub struct HostGuard<'a> {
    guard: MutexGuard<'a, Box<dyn HostInner + Send>>,
    race: Option<(Arc<race::RaceContext>, race::RaceActor, RaceObjectKey)>,
}

impl HostGuard<'_> {
    fn record(&self, kind: RaceAccessKind) {
        if let Some((context, actor, key)) = &self.race {
            context.access(*key, kind, actor);
        }
    }
}

impl Deref for HostGuard<'_> {
    type Target = dyn HostInner + Send;

    fn deref(&self) -> &Self::Target {
        self.record(RaceAccessKind::Read);
        &**self.guard
    }
}

impl DerefMut for HostGuard<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.record(RaceAccessKind::Write);
        &mut **self.guard
    }
}

impl Drop for HostGuard<'_> {
    fn drop(&mut self) {
        if let Some((context, actor, key)) = &self.race {
            context.unlock(*key, actor);
        }
    }
}

pub(crate) const MAX_REF_DEPTH: usize = 64;

#[derive(Clone, Debug)]
pub enum SlotOrRuntimeValue<'a> {
    Slot(ValueSlot),
    Value(&'a RuntimeValue),
    Owned(RuntimeValue),
}

impl<'a> From<SlotOrRuntimeValue<'a>> for RuntimeValue {
    fn from(value: SlotOrRuntimeValue) -> Self {
        match value {
            SlotOrRuntimeValue::Slot(x) => RuntimeValue::from(x),
            SlotOrRuntimeValue::Value(x) => x.clone(),
            SlotOrRuntimeValue::Owned(x) => x,
        }
    }
}

#[derive(Debug)]
pub enum SlotOrRuntimeValueMut<'a> {
    Slot(ValueSlot),
    Value(&'a mut RuntimeValue),
    Owned(RuntimeValue),
}

impl<'a> From<SlotOrRuntimeValueMut<'a>> for RuntimeValue {
    fn from(value: SlotOrRuntimeValueMut) -> Self {
        match value {
            SlotOrRuntimeValueMut::Slot(x) => RuntimeValue::from(x),
            SlotOrRuntimeValueMut::Value(x) => x.clone(),
            SlotOrRuntimeValueMut::Owned(x) => x,
        }
    }
}

#[derive(Debug, Clone, Default)]
pub enum RuntimeValue {
    #[default]
    Null,
    Float(f64),
    Big(BigFloat),
    Int(isize),
    UInt(usize),
    Byte(u8),
    Ptr(u64),
    Range(isize, isize),
    Bool(bool),
    Str(String),
    Char(char),
    Aggregate(Option<TypeKey>, Gc<GcMap>),
    Enum(TypeKey, usize, Option<ValueSlot>),
    Ref(VariableKey),
    GcRef(ValueSlot),
    List(GcVec),
    Option(Option<ValueSlot>),
    Result(Result<ValueSlot, ValueSlot>),
    Channel(Gc<ChannelInner>),
    WaitGroup(Arc<WaitGroupInner>),
    Task(Arc<TaskInner>),
    Mutex(Gc<MutexInner>),
    MutexGuard(Arc<MutexGuardInner>),
    Reader(StringReader),
    HashMap(RuntimeHashMap),
    HashSet(RuntimeHashSet),
    NativeFunction(Arc<dyn NativeFunction>),
    #[cfg(not(target_arch = "wasm32"))]
    ExternFunction(Arc<ExternFunction>),
    Function {
        name: VariableKey,
        captures: Gc<Captures>,
    },
    Host(Host),
}

pub(crate) fn json_tag_name(member: &VMMemberInfo) -> Option<String> {
    calibre_backend::tags::json_tag_name(member_tags(member))
}

pub(crate) fn sql_tag_name(member: &VMMemberInfo) -> Option<String> {
    calibre_backend::tags::sql_tag_name(member_tags(member))
}

fn member_tags(member: &VMMemberInfo) -> impl Iterator<Item = (&str, &[String])> {
    member
        .tags
        .iter()
        .map(|tag| (tag.name.as_str(), tag.args.as_slice()))
}

unsafe impl<V: Visitor> TraceWith<V> for RuntimeValue {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        match self {
            RuntimeValue::Aggregate(_, map) => map.accept(visitor),
            RuntimeValue::Enum(_, _, Some(x)) => x.accept(visitor),
            RuntimeValue::GcRef(x) => x.accept(visitor),
            RuntimeValue::List(x) => x.accept(visitor),
            RuntimeValue::Option(Some(x)) => x.accept(visitor),
            RuntimeValue::Result(Ok(x)) => x.accept(visitor),
            RuntimeValue::Result(Err(x)) => x.accept(visitor),
            RuntimeValue::Channel(ch) => ch.accept(visitor),
            RuntimeValue::WaitGroup(_) => Ok(()),
            RuntimeValue::Task(task) => {
                if let Ok(guard) = task.result.lock()
                    && let Some(value) = guard.as_ref()
                {
                    value.accept(visitor)?;
                }
                Ok(())
            }
            RuntimeValue::Mutex(m) => m.accept(visitor),
            RuntimeValue::MutexGuard(guard) => guard.as_ref().accept(visitor),
            RuntimeValue::HashMap(map) => map.map.accept(visitor),
            RuntimeValue::HashSet(set) => set.set.accept(visitor),
            RuntimeValue::Host(host) => host.accept(visitor),
            RuntimeValue::Function { captures, .. } => captures.accept(visitor),
            #[cfg(not(target_arch = "wasm32"))]
            RuntimeValue::ExternFunction(_) => Ok(()),
            RuntimeValue::Ptr(_) => Ok(()),
            _ => Ok(()),
        }
    }
}

impl RuntimeValue {
    pub fn init(env: &VM, info: &VMTypeInfo) -> Option<RuntimeValue> {
        match info.kind {
            VMTypeKind::Struct => Some(RuntimeValue::aggregate(
                Some(info.type_key.clone()),
                info.members
                    .iter()
                    .map(|member| {
                        (
                            member.name.as_str(),
                            RuntimeValue::init(env, &env.member_type_info(member))
                                .unwrap_or(RuntimeValue::Null),
                        )
                    })
                    .collect(),
            )),
            VMTypeKind::List => Some(RuntimeValue::List(GcVec::new(Vec::new()))),
            VMTypeKind::Option => Some(RuntimeValue::Option(None)),
            VMTypeKind::Result => Some(RuntimeValue::Result(Ok(ValueSlot::new(
                info.type_args
                    .first()
                    .and_then(|arg| RuntimeValue::init(env, arg))
                    .unwrap_or(RuntimeValue::Null),
            )))),
            VMTypeKind::Primitive => Some(match info.name.as_str() {
                "bool" => RuntimeValue::Bool(false),
                "byte" => RuntimeValue::Byte(0),
                "char" => RuntimeValue::Char('\0'),
                "float" => RuntimeValue::Float(0.0),
                "int" => RuntimeValue::Int(0),
                "uint" => RuntimeValue::UInt(0),
                "str" => RuntimeValue::Str(String::new()),
                _ => RuntimeValue::Null,
            }),
            _ => None,
        }
    }

    pub fn from_number_literal(text: &str) -> Result<RuntimeValue, String> {
        if text.to_ascii_lowercase().ends_with('f') {
            let number = &text[..text.len() - 1];
            return number
                .parse::<f64>()
                .map(RuntimeValue::Float)
                .map_err(|error| format!("invalid float `{number}`: {error}"));
        }

        if text.contains('.') {
            return text
                .parse::<f64>()
                .map(RuntimeValue::Float)
                .map_err(|error| format!("invalid float `{text}`: {error}"));
        }

        let value =
            ParsedIntLiteral::parse(text).ok_or_else(|| format!("invalid number `{text}`"))?;

        Ok(match value.int_type {
            IntLiteralType::UInt => RuntimeValue::UInt(value.value as usize),
            IntLiteralType::Byte => RuntimeValue::Byte(value.value as u8),
            IntLiteralType::Char => RuntimeValue::Char(
                char::from_u32(value.value.cast_unsigned() as u32).unwrap_or('\u{FFFD}'),
            ),
            IntLiteralType::Int => RuntimeValue::Int(value.value),
        })
    }

    pub fn negate(self) -> Result<RuntimeValue, String> {
        match self {
            RuntimeValue::Int(value) => Ok(RuntimeValue::Int(value.wrapping_neg())),
            RuntimeValue::UInt(value) => Ok(RuntimeValue::UInt(value.wrapping_neg())),
            RuntimeValue::Byte(value) => Ok(RuntimeValue::Byte(value.wrapping_neg())),
            RuntimeValue::Float(value) => Ok(RuntimeValue::Float(-value)),
            _ => Err("cannot negate value".to_string()),
        }
    }

    pub fn truthy(&self) -> bool {
        match self {
            RuntimeValue::Null => false,
            RuntimeValue::Bool(value) => *value,
            RuntimeValue::Int(value) => *value != 0,
            RuntimeValue::UInt(value) => *value != 0,
            RuntimeValue::Byte(value) => *value != 0,
            RuntimeValue::Float(value) => *value != 0.0,
            RuntimeValue::Str(value) => !value.is_empty(),
            RuntimeValue::Char(value) => *value != '\0',
            RuntimeValue::Option(None) => false,
            RuntimeValue::Result(Err(_)) => false,
            _ => true,
        }
    }

    pub fn is_null(&self) -> bool {
        matches!(self, RuntimeValue::Null)
    }

    #[inline]
    pub fn is_ref_like(&self) -> bool {
        matches!(
            self,
            RuntimeValue::Ref(_) | RuntimeValue::MutexGuard(_) | RuntimeValue::GcRef(_)
        )
    }

    #[inline]
    pub fn should_pass_by_reg_ref(&self) -> bool {
        matches!(
            self,
            RuntimeValue::Aggregate(_, _)
                | RuntimeValue::List(_)
                | RuntimeValue::Enum(_, _, _)
                | RuntimeValue::Option(_)
                | RuntimeValue::Result(_)
                | RuntimeValue::Ptr(_)
        )
    }

    pub fn impl_key(&self) -> Option<TypeImplKey> {
        match self {
            RuntimeValue::Big(_) => Some(TypeImplKey::Primitive(Ustr::from("big"))),
            RuntimeValue::Int(_) => Some(TypeImplKey::Primitive(Ustr::from("int"))),
            RuntimeValue::UInt(_) => Some(TypeImplKey::Primitive(Ustr::from("uint"))),
            RuntimeValue::Byte(_) => Some(TypeImplKey::Primitive(Ustr::from("byte"))),
            RuntimeValue::Float(_) => Some(TypeImplKey::Primitive(Ustr::from("float"))),
            RuntimeValue::Bool(_) => Some(TypeImplKey::Primitive(Ustr::from("bool"))),
            RuntimeValue::Str(_) => Some(TypeImplKey::Primitive(Ustr::from("str"))),
            RuntimeValue::Char(_) => Some(TypeImplKey::Primitive(Ustr::from("char"))),
            RuntimeValue::Range(_, _) => Some(TypeImplKey::Primitive(Ustr::from("range"))),
            RuntimeValue::Ptr(_) => Some(TypeImplKey::Ptr),
            RuntimeValue::Aggregate(Some(name), _) | RuntimeValue::Enum(name, _, _) => {
                Some(TypeImplKey::from(name.clone()))
            }
            RuntimeValue::List(_) => Some(TypeImplKey::List),
            RuntimeValue::Option(_) => Some(TypeImplKey::Option),
            RuntimeValue::Result(_) => Some(TypeImplKey::Result),
            RuntimeValue::Null => Some(TypeImplKey::Primitive(Ustr::from("null"))),
            _ => None,
        }
    }

    pub fn type_info(self, env: &VM) -> Result<VMTypeInfo, RuntimeError> {
        fn synthetic(name: &str) -> VMTypeInfo {
            VMTypeInfo::synthetic(name, VMTypeKind::Other, TypeKey::from(name), Vec::new())
        }

        let value = env.resolve_value(self)?;

        Ok(match value {
            RuntimeValue::Aggregate(Some(key), _) => {
                env.registry.registered_type(&key).unwrap_or_else(|| {
                    VMTypeInfo::synthetic(&key.to_string(), VMTypeKind::Struct, key, Vec::new())
                })
            }
            RuntimeValue::Aggregate(None, _) => synthetic("tuple"),
            RuntimeValue::Enum(key, _, _) => {
                env.registry.registered_type(&key).unwrap_or_else(|| {
                    VMTypeInfo::synthetic(&key.to_string(), VMTypeKind::Enum, key, Vec::new())
                })
            }
            RuntimeValue::Bool(_) => synthetic("bool"),
            RuntimeValue::Int(_) => synthetic("int"),
            RuntimeValue::UInt(_) => synthetic("uint"),
            RuntimeValue::Byte(_) => synthetic("byte"),
            RuntimeValue::Float(_) => synthetic("float"),
            RuntimeValue::Big(_) => synthetic("big"),
            RuntimeValue::Str(_) => synthetic("str"),
            RuntimeValue::Char(_) => synthetic("char"),
            RuntimeValue::Range(_, _) => synthetic("range"),
            RuntimeValue::Ptr(_) => synthetic("ptr"),
            RuntimeValue::List(_) => synthetic("list"),
            RuntimeValue::Option(_) => synthetic("option"),
            RuntimeValue::Result(_) => synthetic("result"),
            RuntimeValue::HashMap(_) => synthetic("hashmap"),
            RuntimeValue::HashSet(_) => synthetic("hashset"),
            RuntimeValue::Reader(_) => synthetic("reader"),
            RuntimeValue::Function { .. } | RuntimeValue::NativeFunction(_) => {
                synthetic("function")
            }
            RuntimeValue::Host(_) => synthetic("host"),
            RuntimeValue::Null => synthetic("null"),
            _ => synthetic("dynamic"),
        })
    }

    pub fn from_vm_literal(value: VMLiteral, cc: &mut Consts) -> Self {
        match value {
            VMLiteral::Bool(x) => Self::Bool(x),
            VMLiteral::Big(x) => Self::Big(BigFloat::parse(
                &x,
                astro_float::Radix::Dec,
                BIG_PRECISION,
                BIG_ROUNDING,
                cc,
            )),
            VMLiteral::Int(x) => Self::Int(x),
            VMLiteral::UInt(x) => Self::UInt(x),
            VMLiteral::Byte(x) => Self::Byte(x),
            VMLiteral::Float(x) => Self::Float(x),
            VMLiteral::Char(x) => Self::Char(x),
            VMLiteral::String(x) => Self::Str(x.to_string()),
            VMLiteral::Null => Self::Null,
            VMLiteral::Closure { label, captures: _ } => Self::Function {
                name: label,
                captures: Gc::new(Captures(Vec::new())),
            },
            VMLiteral::ExternFunction { .. } => Self::Null,
        }
    }

    pub fn to_json(&self, env: &VM) -> Result<JsonValue, RuntimeError> {
        let value = env.resolve_value(self.clone())?;

        Ok(match value {
            RuntimeValue::Null => JsonValue::Null,
            RuntimeValue::Bool(b) => JsonValue::Bool(b),
            RuntimeValue::Int(i) => JsonValue::from(i as i64),
            RuntimeValue::UInt(i) => JsonValue::from(i as u64),
            RuntimeValue::Byte(b) => JsonValue::from(b),
            RuntimeValue::Float(f) => match serde_json::Number::from_f64(f) {
                Some(n) => JsonValue::Number(n),
                None => return Err(RuntimeError::unsupported(RuntimeValue::Float(f))),
            },
            RuntimeValue::Big(b) => {
                let text = b.to_string();
                if let Ok(i) = text.parse::<i64>() {
                    JsonValue::from(i)
                } else if let Ok(u) = text.parse::<u64>() {
                    JsonValue::from(u)
                } else {
                    match text
                        .parse::<f64>()
                        .ok()
                        .and_then(serde_json::Number::from_f64)
                    {
                        Some(n) => JsonValue::Number(n),
                        None => return Err(RuntimeError::unsupported(RuntimeValue::Null)),
                    }
                }
            }
            RuntimeValue::Char(c) => JsonValue::String(c.to_string()),
            RuntimeValue::Str(s) => JsonValue::String(s.to_string()),
            RuntimeValue::List(list) => {
                let mut items = Vec::with_capacity(list.len());

                for slot in list.iter() {
                    items.push(slot.to_json(env)?);
                }

                JsonValue::Array(items)
            }
            RuntimeValue::Option(Some(slot)) => slot.to_json(env)?,
            RuntimeValue::Option(None) => JsonValue::Null,
            RuntimeValue::Result(Ok(slot)) => slot.to_json(env)?,
            RuntimeValue::Result(Err(_)) => JsonValue::Null,
            RuntimeValue::HashMap(map) => {
                let guard = map
                    .map
                    .lock()
                    .map_err(|e| RuntimeError::Io(e.to_string()))?;

                let mut obj = serde_json::Map::new();

                for (key, slot) in guard.iter() {
                    if let HashKey::Str(s) = key {
                        obj.insert(s.to_string(), slot.to_json(env)?);
                    } else {
                        return Err(RuntimeError::unsupported(RuntimeValue::Null));
                    }
                }

                JsonValue::Object(obj)
            }
            RuntimeValue::Enum(key, index, payload) => {
                let info = env.registry.registered_type(&key);
                let member = info.as_ref().and_then(|info| info.members.get(index));

                let name = member
                    .and_then(json_tag_name)
                    .filter(|name| name != "skip")
                    .unwrap_or_else(|| {
                        member
                            .map(|member| member.name.clone())
                            .unwrap_or_else(|| key.to_string())
                    });

                let value = match payload {
                    Some(slot) => slot.to_json(env)?,
                    None => JsonValue::Null,
                };

                let mut obj = serde_json::Map::new();
                obj.insert(name, value);
                JsonValue::Object(obj)
            }
            RuntimeValue::Aggregate(type_key, map) => {
                if let [(name, slot)] = map.0.as_slice()
                    && name.as_str() == "inner"
                {
                    let inner = env.resolve_value(slot.get().clone())?;
                    if matches!(inner, RuntimeValue::HashMap(_) | RuntimeValue::Host(_)) {
                        return inner.to_json(env);
                    }
                }

                let info = type_key
                    .as_ref()
                    .and_then(|key| env.registry.registered_type(key));

                let mut obj = serde_json::Map::new();

                for (name, slot) in map.iter() {
                    let json_name = info
                        .as_ref()
                        .and_then(|info| info.members.iter().find(|m| m.name == name.as_str()))
                        .and_then(json_tag_name)
                        .unwrap_or_else(|| name.to_string());

                    if json_name == "skip" {
                        continue;
                    }

                    obj.insert(json_name, slot.to_json(env)?);
                }

                JsonValue::Object(obj)
            }
            RuntimeValue::Host(host) => {
                let guard = host_lock(&host).map_err(|e| RuntimeError::Io(e.to_string()))?;
                guard
                    .as_any()
                    .downcast_ref::<JsonHost>()
                    .map(|x| x.value.clone())
                    .ok_or_else(|| RuntimeError::unsupported(RuntimeValue::Null))?
            }
            other => return Err(RuntimeError::unsupported(other)),
        })
    }

    pub fn get_enum_type_key(self, env: &VM) -> Option<TypeKey> {
        if let Ok(RuntimeValue::Enum(key, _, _)) = env.resolve_value(self.clone()) {
            return Some(key);
        }

        None
    }

    pub fn aggregate(type_key: Option<TypeKey>, fields: Vec<(&str, RuntimeValue)>) -> RuntimeValue {
        RuntimeValue::Aggregate(
            type_key,
            Gc::new(GcMap::new(ObjectMap(
                fields
                    .into_iter()
                    .map(|(name, value)| (Ustr::from(name), value))
                    .collect::<Vec<_>>(),
            ))),
        )
    }

    pub fn enum_value(key: TypeKey, variant: usize, payload: Option<RuntimeValue>) -> RuntimeValue {
        RuntimeValue::Enum(key, variant, payload.map(ValueSlot::new))
    }

    pub fn json(value: JsonValue) -> RuntimeValue {
        RuntimeValue::Host(host_wrap(Mutex::new(JsonHost { value })))
    }

    pub fn ok(self) -> RuntimeValue {
        RuntimeValue::Result(Ok(ValueSlot::new(self)))
    }

    pub fn some(self) -> RuntimeValue {
        RuntimeValue::Option(Some(ValueSlot::new(self)))
    }

    pub fn err(message: impl ToString) -> RuntimeValue {
        RuntimeValue::Result(Err(ValueSlot::new(RuntimeValue::Str(message.to_string()))))
    }

    pub fn result(result: Result<RuntimeValue, String>) -> RuntimeValue {
        match result {
            Ok(value) => value.ok(),
            Err(message) => Self::err(message),
        }
    }
}
