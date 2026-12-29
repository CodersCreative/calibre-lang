use crate::{
    VM,
    error::RuntimeError,
    evaluate::instruction::{VMEvaluation, resolve_slice_range},
    race::{RaceAccessKind, RaceObjectKey, RaceObjectKind},
    value::{
        GcVec, RuntimeValue, SlotOrRuntimeValue, TerminateValue, ValueSlot, hashable::HashKey,
    },
};
use calibre_bytecode::{
    VMBlock,
    instructions::access::{VMDiscriminant, VMIndex, VMLoadMember},
};
use calibre_lir::{FullyQualifiedPath, TypeKey, ast::BlockId};
use dumpster::sync::Gc;
use std::sync::Arc;
use tracing::instrument;
use ustr::Ustr;

impl VMEvaluation for VMDiscriminant {
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let value = vm.with_value(vm.get_reg_value(self.value), |value| {
            Ok(match value {
                RuntimeValue::Enum(_, index, _) => *index,
                RuntimeValue::Option(Some(_)) | RuntimeValue::Result(Ok(_)) => 0,
                RuntimeValue::Option(None) | RuntimeValue::Result(Err(_)) => 1,
                _ => 0,
            })
        })?;

        vm.set_reg_value(self.dst, RuntimeValue::UInt(value));
        Ok(TerminateValue::None)
    }
}

#[inline]
fn normalize_index(len: usize, index: isize) -> Option<usize> {
    let len_i64 = len as isize;
    let actual = if index < 0 { len_i64 + index } else { index };

    if actual >= 0 && actual < len_i64 {
        Some(actual.cast_unsigned())
    } else {
        None
    }
}

#[inline]
fn resolve_element_index(len: usize, index: &RuntimeValue) -> Result<Option<usize>, RuntimeError> {
    match index {
        RuntimeValue::Int(idx) => Ok(normalize_index(len, *idx)),
        RuntimeValue::UInt(idx) => Ok((*idx < len).then_some(*idx)),
        other => Err(RuntimeError::ExpectedIntIndexFound {
            found: Box::new(other.clone()),
        }),
    }
}

impl RuntimeValue {
    fn index(&self, index: &RuntimeValue) -> Result<Option<ValueSlot>, RuntimeError> {
        if let RuntimeValue::Option(Some(x)) = self {
            let inner = x.get();
            return inner.index(index);
        }

        let val: Option<ValueSlot> = match self {
            RuntimeValue::List(list) => {
                let items = list;
                match index {
                    RuntimeValue::Range(start, end) => {
                        resolve_slice_range(items.len(), *start, *end).map(|(s, e)| {
                            ValueSlot::new(RuntimeValue::List(GcVec::from(Gc::new(
                                items.iter().skip(s).take(e - s).cloned().collect(),
                            ))))
                        })
                    }
                    other => {
                        let resolved = resolve_element_index(items.len(), other)?;
                        resolved.map(|i| items[i].clone())
                    }
                }
            }
            RuntimeValue::HashMap(map) => {
                let key = HashKey::try_from((*index).clone()).map_err(|_| {
                    RuntimeError::UnexpectedTypeInIndexAccess {
                        target: Box::new(RuntimeValue::HashMap(map.clone())),
                        index: Box::new((*index).clone()),
                    }
                })?;

                map.map
                    .lock()
                    .ok()
                    .and_then(|map| map.get(&key).cloned())
                    .map(|slot| ValueSlot::new(RuntimeValue::GcRef(slot)))
            }
            RuntimeValue::Range(start, end) => {
                let step = if *end < *start { -1 } else { 1 };
                let len = (*end - *start).unsigned_abs();

                match index {
                    RuntimeValue::Range(slice_start, slice_end) => {
                        resolve_slice_range(len, *slice_start, *slice_end).map(|(s, e)| {
                            ValueSlot::new(RuntimeValue::Range(
                                start + s as isize * step,
                                start + e as isize * step,
                            ))
                        })
                    }
                    other => {
                        let resolved = resolve_element_index(len, other)?;
                        resolved.map(|i| {
                            let num = start + i as isize * step;
                            ValueSlot::new(RuntimeValue::Int(num))
                        })
                    }
                }
            }
            RuntimeValue::Str(s) => {
                let chars: Vec<char> = s.chars().collect();
                match index {
                    RuntimeValue::Range(start, end) => {
                        resolve_slice_range(chars.len(), *start, *end)
                            .and_then(|(s, e)| chars.get(s..e))
                            .map(|x| {
                                ValueSlot::new(RuntimeValue::Str(x.iter().collect::<String>()))
                            })
                    }
                    other => {
                        let resolved = resolve_element_index(chars.len(), other)?;
                        resolved
                            .and_then(|i| chars.get(i))
                            .map(|ch| ValueSlot::new(RuntimeValue::Char(*ch)))
                    }
                }
            }
            _ => match index {
                RuntimeValue::Range(..) => {
                    return Err(RuntimeError::ExpectedListOrStrFound {
                        found: Box::new((*self).clone()),
                    });
                }
                _ => {
                    return Err(RuntimeError::UnexpectedTypeInIndexAccess {
                        target: Box::new((*self).clone()),
                        index: Box::new((*index).clone()),
                    });
                }
            },
        };

        Ok(val)
    }
}

impl VMEvaluation for VMLoadMember {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let member = vm.local_string(block, self.member)?;
        let tuple_index = member.parse::<isize>().ok();
        let is_next_or_zero = member == "next" || member == "0";

        let missing = |target: RuntimeValue| RuntimeError::MissingMember {
            target: Box::new(target),
            member: member.to_string(),
        };

        let resolved = vm.resolve_value_from_ref(vm.get_reg_value(self.value))?;

        let val = match resolved {
            RuntimeValue::Null if member == "done" => RuntimeValue::Bool(true),
            RuntimeValue::Reader(reader) => match member.as_str() {
                "gen_next" | "next" => RuntimeValue::Option((|| {
                    let mut guard = reader.0.lock().ok()?;
                    let key =
                        RaceObjectKey::from_ptr(RaceObjectKind::Reader, Arc::as_ptr(&reader.0));

                    key.lock();
                    key.access(RaceAccessKind::Write);

                    let mut txt = String::new();

                    let value = guard
                        .read_line(&mut txt)
                        .ok()
                        .filter(|n| *n > 0)
                        .map(|_| ValueSlot::new(RuntimeValue::Str(txt)));

                    key.unlock();
                    value
                })()),
                "done" => RuntimeValue::Bool(false),
                _ => {
                    return Err(missing(RuntimeValue::Reader(reader)));
                }
            },
            RuntimeValue::Aggregate(None, map) => {
                if let Some(idx) = tuple_index.and_then(|i| normalize_index(map.as_ref().len(), i))
                {
                    map.as_ref()
                        .0
                        .get(idx)
                        .map(|(_, v)| RuntimeValue::GcRef(v.clone()))
                        .ok_or_else(|| missing(RuntimeValue::Aggregate(None, map)))?
                } else if let Some((_, value)) = map
                    .as_ref()
                    .0
                    .iter()
                    .find(|(field, _)| field.as_str() == member.as_str())
                {
                    RuntimeValue::GcRef(value.clone())
                } else {
                    return Err(missing(RuntimeValue::Aggregate(None, map)));
                }
            }
            RuntimeValue::Aggregate(Some(type_name), map) => {
                if let Some(idx) = vm.resolve_aggregate_member_slot(&type_name, &map, member) {
                    RuntimeValue::GcRef(map.0[idx].1.clone())
                } else if let Some((_, wrapped)) = map.iter().find(|(field, _)| field == "0") {
                    if tuple_index.is_some() {
                        RuntimeValue::GcRef(wrapped.clone())
                    } else {
                        let wrapped_val = vm.resolve_value_from_ref(&wrapped.get())?;

                        let RuntimeValue::Aggregate(inner_type, inner_map) = wrapped_val else {
                            return Err(missing(RuntimeValue::Aggregate(Some(type_name), map)));
                        };

                        let inner_name = inner_type
                            .as_ref()
                            .map(|k| *k.name())
                            .unwrap_or_else(|| Ustr::from(""));

                        let inner_type_key = TypeKey {
                            fully_qualified_path: inner_type
                                .as_ref()
                                .map(|k| k.fully_qualified_path.clone())
                                .unwrap_or_else(|| {
                                    Arc::new(FullyQualifiedPath {
                                        name: Some(inner_name),
                                        parent: None,
                                    })
                                }),
                        };

                        let idx = vm
                            .resolve_aggregate_member_slot(&inner_type_key, &inner_map, member)
                            .ok_or_else(|| {
                                missing(RuntimeValue::Aggregate(Some(type_name), map.clone()))
                            })?;

                        RuntimeValue::GcRef(inner_map.0[idx].1.clone())
                    }
                } else {
                    return Err(missing(RuntimeValue::Aggregate(
                        Some(type_name.clone()),
                        map.clone(),
                    )));
                }
            }
            RuntimeValue::Enum(_, _, Some(x)) => RuntimeValue::GcRef(x),
            RuntimeValue::Enum(_, _, None) => RuntimeValue::Null,
            RuntimeValue::Option(Some(x)) if member.as_str() == "Some" => RuntimeValue::GcRef(x),
            RuntimeValue::Option(None) if member.as_str() == "None" => RuntimeValue::Null,
            RuntimeValue::Result(Ok(x)) | RuntimeValue::Result(Err(x))
                if member.as_str() == "Ok" || member.as_str() == "Err" =>
            {
                RuntimeValue::GcRef(x)
            }
            RuntimeValue::Ptr(id) if is_next_or_zero => {
                vm.ptr_heap.get(&id).cloned().unwrap_or_default()
            }
            other => {
                return Err(RuntimeError::ExpectedStructOrAggregateFound {
                    found: Box::new(other),
                });
            }
        };

        vm.set_reg_value(self.dst, val);
        Ok(TerminateValue::None)
    }
}
impl VMEvaluation for VMIndex {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let index_val = vm.resolve_value_from_ref(vm.get_reg_value(self.index))?;
        let resolved = vm.resolve_value_ref(vm.get_reg_value(self.value))?;

        let val: Option<ValueSlot> = match resolved {
            SlotOrRuntimeValue::Value(target) => target.index(&index_val)?,
            SlotOrRuntimeValue::Owned(target) => target.index(&index_val)?,
            SlotOrRuntimeValue::Slot(slot) => {
                let target = slot.get();
                target.index(&index_val)?
            }
        };

        let val = match val {
            Some(x) if self.panic => RuntimeValue::GcRef(x),
            Some(x) => RuntimeValue::Option(Some(x)),
            _ if self.panic => {
                return Err(RuntimeError::InvalidIndex {
                    target: Box::new(vm.resolve_value_from_ref(vm.get_reg_value(self.value))?),
                    index: Box::new(index_val),
                });
            }
            _ => RuntimeValue::Option(None),
        };

        vm.set_reg_value(self.dst, val);
        Ok(TerminateValue::None)
    }
}
