use crate::value::host_lock;
use std::{
    hash::{Hash, Hasher},
    ops::{Deref, DerefMut},
    sync::{Arc, MutexGuard},
};

use crate::{
    error::RuntimeError,
    race::{self, RaceAccessKind, RaceActor, RaceContext, RaceObjectKey, RaceObjectKind},
    value::{Captures, GcVec, Host, RuntimeValue, ValueSlot},
};
use calibre_bytecode::VMFunction;
use calibre_lir::{FullyQualifiedPath, TypeKey, VariableKey};
use calibre_parser::ast::{ObjectMap, types::ParserInnerType};
use dumpster::{TraceWith, Visitor, sync::Gc};
use rustc_hash::{FxHashMap, FxHashSet};
use ustr::Ustr;
use wasm_sync::Mutex;

#[derive(Debug, Clone)]
pub enum HashKey {
    Null,
    Int(isize),
    UInt(usize),
    Bool(bool),
    Char(char),
    Str(String),
    Float(u64),
    Big(String),
    Ptr(u64),
    Range(isize, isize),
    List(Vec<HashKey>),
    Aggregate(Option<TypeKey>, Vec<(Ustr, HashKey)>),
    Option(Option<Box<HashKey>>),
    Result(Box<HashKey>, bool),
    Function(VariableKey, Option<Vec<HashKey>>),
    Host(Host),
}

impl HashKey {
    pub fn memo_key(func: &Arc<VMFunction>, args: &[RuntimeValue]) -> Option<Vec<HashKey>> {
        args.iter()
            .enumerate()
            .filter(|(index, _)| func.memo_params == 0 || func.memo_params & (1 << index) != 0)
            .map(|(_, arg)| HashKey::try_from(arg.clone()).ok())
            .collect()
    }
}

impl Hash for HashKey {
    fn hash<H: Hasher>(&self, state: &mut H) {
        core::mem::discriminant(self).hash(state);

        match self {
            HashKey::Null => {}
            HashKey::Int(v) => v.hash(state),
            HashKey::UInt(v) => v.hash(state),
            HashKey::Bool(v) => v.hash(state),
            HashKey::Char(v) => v.hash(state),
            HashKey::Str(v) => v.hash(state),
            HashKey::Float(v) => v.hash(state),
            HashKey::Big(v) => v.hash(state),
            HashKey::Ptr(v) => v.hash(state),
            HashKey::Range(a, b) => {
                a.hash(state);
                b.hash(state);
            }
            HashKey::List(v) => v.hash(state),
            HashKey::Aggregate(name, fields) => {
                name.hash(state);
                fields.hash(state);
            }
            HashKey::Option(opt) => opt.hash(state),
            HashKey::Result(res, b) => {
                res.hash(state);
                b.hash(state);
            }
            HashKey::Function(name, args) => {
                name.hash(state);
                args.hash(state);
            }
            HashKey::Host(host) => {
                if let Ok(guard) = host_lock(host) {
                    dyn_hash::DynHash::dyn_hash(&*guard, state);
                }
            }
        }
    }
}

impl PartialEq for HashKey {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (HashKey::Null, HashKey::Null) => true,
            (HashKey::Int(a), HashKey::Int(b)) => a == b,
            (HashKey::UInt(a), HashKey::UInt(b)) => a == b,
            (HashKey::Bool(a), HashKey::Bool(b)) => a == b,
            (HashKey::Char(a), HashKey::Char(b)) => a == b,
            (HashKey::Str(a), HashKey::Str(b)) => a == b,
            (HashKey::Float(a), HashKey::Float(b)) => a == b,
            (HashKey::Big(a), HashKey::Big(b)) => a == b,
            (HashKey::Ptr(a), HashKey::Ptr(b)) => a == b,
            (HashKey::Range(a1, a2), HashKey::Range(b1, b2)) => a1 == b1 && a2 == b2,
            (HashKey::List(a), HashKey::List(b)) => a == b,
            (HashKey::Aggregate(n1, f1), HashKey::Aggregate(n2, f2)) => n1 == n2 && f1 == f2,
            (HashKey::Option(a), HashKey::Option(b)) => a == b,
            (HashKey::Result(a1, a2), HashKey::Result(b1, b2)) => a1 == b1 && a2 == b2,
            (HashKey::Function(n1, a1), HashKey::Function(n2, a2)) => n1 == n2 && a1 == a2,
            (HashKey::Host(a), HashKey::Host(b)) => Gc::ptr_eq(a, b),
            _ => false,
        }
    }
}

impl Eq for HashKey {}

impl TryFrom<RuntimeValue> for HashKey {
    type Error = RuntimeError;
    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Null => Ok(Self::Null),
            RuntimeValue::Int(x) => Ok(Self::Int(x)),
            RuntimeValue::Float(x) => Ok(Self::Float(x.to_bits())),
            RuntimeValue::Big(x) => Ok(Self::Big(x.to_string())),
            RuntimeValue::Function { name, captures } => {
                let mut converted = Vec::new();

                for (_, cap_val) in captures.iter() {
                    converted.push(HashKey::try_from(cap_val.clone())?);
                }

                Ok(Self::Function(name, Some(converted)))
            }
            RuntimeValue::UInt(x) => Ok(Self::UInt(x)),
            RuntimeValue::Byte(x) => Ok(Self::UInt(x as usize)),
            RuntimeValue::Bool(x) => Ok(Self::Bool(x)),
            RuntimeValue::Char(x) => Ok(Self::Char(x)),
            RuntimeValue::Str(x) => Ok(Self::Str(x)),
            RuntimeValue::List(lst) => {
                let mut out = Vec::with_capacity(lst.len());

                for v in lst.iter() {
                    out.push(HashKey::try_from(RuntimeValue::from(v.clone()))?);
                }

                Ok(Self::List(out))
            }
            RuntimeValue::Aggregate(name, map) => {
                let mut entries = Vec::with_capacity(map.as_ref().len());

                for (k, v) in map.as_ref().iter() {
                    let key = Ustr::from(k.as_str());
                    let hk = HashKey::try_from(RuntimeValue::from(v.clone()))?;
                    entries.push((key, hk));
                }

                Ok(Self::Aggregate(name, entries))
            }
            RuntimeValue::Option(opt) => match opt {
                Some(inner) => Ok(Self::Option(Some(Box::new(HashKey::try_from(
                    inner.get().clone(),
                )?)))),
                None => Ok(Self::Option(None)),
            },
            RuntimeValue::Result(res) => match res {
                Ok(value) => Ok(Self::Result(
                    Box::new(HashKey::try_from(value.get().clone())?),
                    false,
                )),
                Err(value) => Ok(Self::Result(
                    Box::new(HashKey::try_from(value.get().clone())?),
                    true,
                )),
            },
            RuntimeValue::Ptr(id) => Ok(Self::Ptr(id)),
            RuntimeValue::Range(a, b) => Ok(Self::Range(a, b)),
            RuntimeValue::Host(x) => Ok(Self::Host(x)),
            other => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(other),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

impl From<HashKey> for RuntimeValue {
    fn from(value: HashKey) -> Self {
        match value {
            HashKey::Null => RuntimeValue::Null,
            HashKey::Int(x) => RuntimeValue::Int(x),
            HashKey::UInt(x) => RuntimeValue::UInt(x),
            HashKey::Bool(x) => RuntimeValue::Bool(x),
            HashKey::Char(x) => RuntimeValue::Char(x),
            HashKey::Str(x) => RuntimeValue::Str(x),
            HashKey::Float(bits) => RuntimeValue::Float(f64::from_bits(bits)),
            HashKey::Big(s) => RuntimeValue::Str(s),
            HashKey::Ptr(p) => RuntimeValue::Ptr(p),
            HashKey::Range(a, b) => RuntimeValue::Range(a, b),
            HashKey::List(values) => RuntimeValue::List(GcVec::new(
                values.into_iter().map(RuntimeValue::from).collect(),
            )),
            HashKey::Option(opt) => match opt {
                Some(bx) => RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::from(*bx)))),
                None => RuntimeValue::Option(None),
            },
            HashKey::Result(bx, is_err) => {
                let v = RuntimeValue::from(*bx);
                if is_err {
                    RuntimeValue::Result(Err(ValueSlot::new(v)))
                } else {
                    RuntimeValue::Result(Ok(ValueSlot::new(v)))
                }
            }
            HashKey::Aggregate(name, values) => {
                let mut entries = Vec::with_capacity(values.len());

                for (k, v) in values {
                    entries.push((k, RuntimeValue::from(v)));
                }

                RuntimeValue::Aggregate(name, Gc::new(super::GcMap::new(ObjectMap(entries))))
            }
            HashKey::Function(name, captures) => RuntimeValue::Function {
                name,
                captures: Gc::new(Captures(
                    captures
                        .map(|b| {
                            b.into_iter()
                                .map(|k| {
                                    (
                                        VariableKey {
                                            fully_qualified_path: Arc::new(FullyQualifiedPath {
                                                name: None,
                                                parent: None,
                                            }),
                                            shadow_counter: None,
                                        },
                                        RuntimeValue::from(k),
                                    )
                                })
                                .collect()
                        })
                        .unwrap_or_default(),
                )),
            },
            HashKey::Host(x) => RuntimeValue::Host(x),
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct HashMapStore(pub FxHashMap<HashKey, ValueSlot>);

impl Deref for HashMapStore {
    type Target = FxHashMap<HashKey, ValueSlot>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl DerefMut for HashMapStore {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.0
    }
}

unsafe impl<V: Visitor> TraceWith<V> for HashMapStore {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        for (key, value) in self.iter() {
            key.accept(visitor)?;
            value.accept(visitor)?;
        }

        Ok(())
    }
}

#[derive(Debug, Clone, Default)]
pub struct HashSetStore(pub FxHashSet<HashKey>);

impl Deref for HashSetStore {
    type Target = FxHashSet<HashKey>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl DerefMut for HashSetStore {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.0
    }
}

unsafe impl<V: Visitor> TraceWith<V> for HashSetStore {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        for key in self.iter() {
            key.accept(visitor)?;
        }

        Ok(())
    }
}

#[derive(Debug, Clone)]
pub struct RuntimeHashMap {
    pub map: Gc<Mutex<HashMapStore>>,
}

#[derive(Debug, Clone)]
pub struct RuntimeHashSet {
    pub set: Gc<Mutex<HashSetStore>>,
}

struct StoreRace {
    context: Arc<RaceContext>,
    actor: RaceActor,
    key: RaceObjectKey,
}

#[derive(Debug)]
pub struct StoreLockError;

macro_rules! store_guard {
    ($guard:ident, $store:ty, $kind:expr) => {
        pub struct $guard<'a> {
            guard: MutexGuard<'a, $store>,
            race: Option<StoreRace>,
        }

        impl $guard<'_> {
            fn record(&self, access: RaceAccessKind) {
                if let Some(race) = &self.race {
                    race.context.access(race.key, access, &race.actor);
                }
            }
        }

        impl Deref for $guard<'_> {
            type Target = $store;

            fn deref(&self) -> &Self::Target {
                self.record(RaceAccessKind::Read);
                &self.guard
            }
        }

        impl DerefMut for $guard<'_> {
            fn deref_mut(&mut self) -> &mut Self::Target {
                self.record(RaceAccessKind::Write);
                &mut self.guard
            }
        }

        impl Drop for $guard<'_> {
            fn drop(&mut self) {
                if let Some(race) = &self.race {
                    race.context.unlock(race.key, &race.actor);
                }
            }
        }
    };
}

store_guard!(HashMapGuard, HashMapStore, RaceObjectKind::HashMap);
store_guard!(HashSetGuard, HashSetStore, RaceObjectKind::HashSet);

impl RuntimeHashMap {
    pub fn lock(&self) -> Result<HashMapGuard<'_>, StoreLockError> {
        let guard = self.map.lock().map_err(|_| StoreLockError)?;

        let race = race::current().map(|(context, actor)| {
            let key = RaceObjectKey::from_ptr(RaceObjectKind::HashMap, Gc::as_ptr(&self.map));
            context.lock(key, &actor);
            StoreRace {
                context,
                actor,
                key,
            }
        });

        Ok(HashMapGuard { guard, race })
    }
}

impl RuntimeHashSet {
    pub fn lock(&self) -> Result<HashSetGuard<'_>, StoreLockError> {
        let guard = self.set.lock().map_err(|_| StoreLockError)?;

        let race = race::current().map(|(context, actor)| {
            let key = RaceObjectKey::from_ptr(RaceObjectKind::HashSet, Gc::as_ptr(&self.set));
            context.lock(key, &actor);
            StoreRace {
                context,
                actor,
                key,
            }
        });

        Ok(HashSetGuard { guard, race })
    }
}

unsafe impl<V: Visitor> TraceWith<V> for HashKey {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        match self {
            HashKey::List(items) => {
                for item in items {
                    item.accept(visitor)?;
                }
            }
            HashKey::Aggregate(_, fields) => {
                for (_, value) in fields {
                    value.accept(visitor)?;
                }
            }
            HashKey::Option(Some(value)) => value.accept(visitor)?,
            HashKey::Result(value, _) => value.accept(visitor)?,
            HashKey::Function(_, Some(captures)) => {
                for capture in captures {
                    capture.accept(visitor)?;
                }
            }
            HashKey::Host(host) => host.accept(visitor)?,
            _ => {}
        }

        Ok(())
    }
}
