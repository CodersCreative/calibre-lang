use crate::{
    VM,
    value::{
        DeepClone, GcMap, GcVec, MAX_REF_DEPTH, RuntimeValue, ValueSlot,
        hashable::{HashMapStore, HashSetStore, RuntimeHashMap, RuntimeHashSet},
        spawn::MutexInner,
    },
};
use calibre_parser::ast::ObjectMap;
use dumpster::sync::Gc;
use wasm_sync::Mutex;

impl DeepClone for ValueSlot {
    fn deep_clone(self, vm: &mut VM) -> Self {
        if Gc::ref_count(&self.0).get() > 1 {
            ValueSlot::from(self.get().clone().deep_clone(vm))
        } else {
            self
        }
    }
}

impl DeepClone for RuntimeValue {
    fn deep_clone(self, vm: &mut VM) -> Self {
        match self {
            RuntimeValue::Aggregate(name, values) => RuntimeValue::Aggregate(
                name,
                Gc::new(GcMap::from(ObjectMap(
                    values
                        .iter()
                        .map(|x| (x.0, x.1.clone().deep_clone(vm)))
                        .collect(),
                ))),
            ),
            RuntimeValue::Enum(name, index, Some(payload)) => {
                RuntimeValue::Enum(name, index, Some(payload.clone().deep_clone(vm)))
            }
            RuntimeValue::GcRef(value) => {
                let mut inner = value.get().clone();

                for _ in 0..MAX_REF_DEPTH {
                    match inner {
                        RuntimeValue::GcRef(next) => inner = next.get().clone(),
                        other => return other.deep_clone(vm),
                    }
                }

                RuntimeValue::Null
            }
            RuntimeValue::HashMap(value) => {
                #[allow(clippy::mutable_key_type)]
                let map = value
                    .map
                    .lock()
                    .map(|map| {
                        map.iter()
                            .map(|x| (x.0.clone(), x.1.clone().deep_clone(vm)))
                            .collect()
                    })
                    .unwrap_or_default();

                RuntimeValue::HashMap(RuntimeHashMap {
                    map: Gc::new(Mutex::new(HashMapStore(map))),
                })
            }
            RuntimeValue::HashSet(value) => {
                #[allow(clippy::mutable_key_type)]
                let set = value
                    .set
                    .lock()
                    .map(|set| set.iter().cloned().collect())
                    .unwrap_or_default();

                RuntimeValue::HashSet(RuntimeHashSet {
                    set: Gc::new(Mutex::new(HashSetStore(set))),
                })
            }
            RuntimeValue::Mutex(value) => RuntimeValue::Mutex(Gc::new(MutexInner::new(
                value.get_mut_unsafe().clone().deep_clone(vm),
            ))),
            RuntimeValue::MutexGuard(value) => value.get_clone().deep_clone(vm),
            RuntimeValue::List(values) => RuntimeValue::List(GcVec::from(Gc::new(
                values.iter().map(|x| x.clone().deep_clone(vm)).collect(),
            ))),
            RuntimeValue::Result(value) => RuntimeValue::Result(match value {
                Ok(value) => Ok(value.deep_clone(vm)),
                Err(value) => Err(value.deep_clone(vm)),
            }),
            RuntimeValue::Option(value) => RuntimeValue::Option(value.map(|x| x.deep_clone(vm))),
            RuntimeValue::Reader(value) => RuntimeValue::Reader(value.clone()),
            RuntimeValue::Ref(value) => vm
                .variables
                .get(&value)
                .cloned()
                .unwrap_or(RuntimeValue::Null)
                .deep_clone(vm),
            x => x,
        }
    }
}
