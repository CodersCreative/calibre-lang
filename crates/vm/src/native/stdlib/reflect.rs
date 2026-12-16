use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_host, resolve_str},
    },
    value::{GcVec, RuntimeValue, ValueSlot},
};
use calibre_bytecode::{VMMemberInfo, VMTag, VMTypeInfo, VMTypeKind};
use calibre_lir::{FullyQualifiedPath, VariableKey};
use std::{
    hash::{Hash, Hasher},
    sync::Arc,
};
use ustr::Ustr;
use wasm_sync::Mutex;

#[derive(Debug)]
pub struct ReflectTypeHost {
    info: VMTypeInfo,
}

impl Hash for ReflectTypeHost {
    fn hash<H: Hasher>(&self, state: &mut H) {
        serde_json::to_string(&self.info)
            .unwrap_or_default()
            .hash(state);
    }
}

impl From<VMTypeInfo> for RuntimeValue {
    fn from(value: VMTypeInfo) -> Self {
        RuntimeValue::Host(Arc::new(Mutex::new(ReflectTypeHost { info: value })))
    }
}

fn resolve_type(env: &VM, value: RuntimeValue) -> Result<VMTypeInfo, RuntimeError> {
    let host = resolve_host(env, value)?;
    let guard = host.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

    guard
        .as_any()
        .downcast_ref::<ReflectTypeHost>()
        .map(|host| host.info.clone())
        .ok_or_else(|| RuntimeError::unsupported(RuntimeValue::Null))
}

fn default_function(info: &VMTypeInfo) -> Option<VariableKey> {
    let path = &info.type_key.fully_qualified_path;
    let name = Ustr::from(&format!("{}.default", info.type_key.name()));

    Some(VariableKey {
        fully_qualified_path: FullyQualifiedPath::combine(path.parent.clone(), name),
        shadow_counter: None,
    })
}

fn tag_value(env: &VM, tag: &VMTag) -> RuntimeValue {
    RuntimeValue::aggregate(
        env.internal_type_key("reflect::Tag"),
        vec![
            ("name", RuntimeValue::Str(Ustr::from(tag.name.as_str()))),
            ("args", RuntimeValue::from(tag.args.clone())),
        ],
    )
}

fn field_value(env: &VM, member: &VMMemberInfo) -> RuntimeValue {
    RuntimeValue::aggregate(
        env.internal_type_key("reflect::Field"),
        vec![
            ("name", RuntimeValue::Str(Ustr::from(member.name.as_str()))),
            (
                "type_name",
                RuntimeValue::Str(Ustr::from(member.type_name.as_str())),
            ),
            (
                "tags",
                RuntimeValue::List(GcVec::new(
                    member.tags.iter().map(|tag| tag_value(env, tag)).collect(),
                )),
            ),
        ],
    )
}

fn variant_value(env: &VM, member: &VMMemberInfo) -> RuntimeValue {
    RuntimeValue::aggregate(
        env.internal_type_key("reflect::Variant"),
        vec![
            ("name", RuntimeValue::Str(Ustr::from(member.name.as_str()))),
            (
                "payload_type",
                RuntimeValue::Str(Ustr::from(member.type_name.as_str())),
            ),
            (
                "tags",
                RuntimeValue::List(GcVec::new(
                    member.tags.iter().map(|tag| tag_value(env, tag)).collect(),
                )),
            ),
        ],
    )
}

fn members_value(env: &VM, info: &VMTypeInfo, variant: bool) -> RuntimeValue {
    RuntimeValue::List(GcVec::new(
        info.members
            .iter()
            .map(|member| {
                if variant {
                    variant_value(env, member)
                } else {
                    field_value(env, member)
                }
            })
            .collect(),
    ))
}

pub struct TypeOfValue;

impl NativeFunction for TypeOfValue {
    fn name(&self) -> String {
        String::from("reflect.type_of_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let info = pop_or_null(&mut args).type_info(env)?;
        Ok(RuntimeValue::from(info))
    }
}

pub struct TypeNamedValue;

impl NativeFunction for TypeNamedValue {
    fn name(&self) -> String {
        String::from("reflect.type_named_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let name = resolve_str(env, pop_or_null(&mut args))?;

        Ok(match env.find_type_info(name.as_str()) {
            Some(info) => RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::from(info)))),
            None => RuntimeValue::Option(None),
        })
    }
}

pub struct TypeNameValue;

impl NativeFunction for TypeNameValue {
    fn name(&self) -> String {
        String::from("reflect.type_name_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let info = resolve_type(env, pop_or_null(&mut args))?;
        Ok(RuntimeValue::Str(Ustr::from(info.name.as_str())))
    }
}

pub struct TypeKindValue;

impl NativeFunction for TypeKindValue {
    fn name(&self) -> String {
        String::from("reflect.type_kind_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let info = resolve_type(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Str(Ustr::from(match info.kind {
            VMTypeKind::Struct => "struct",
            VMTypeKind::Enum => "enum",
            VMTypeKind::ErrorSet => "error",
            VMTypeKind::Other => "other",
        })))
    }
}

pub struct TypeFieldsValue;

impl NativeFunction for TypeFieldsValue {
    fn name(&self) -> String {
        String::from("reflect.type_fields_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let info = resolve_type(env, pop_or_null(&mut args))?;

        Ok(if info.kind == VMTypeKind::Struct {
            RuntimeValue::Option(Some(ValueSlot::new(members_value(env, &info, false))))
        } else {
            RuntimeValue::Option(None)
        })
    }
}

pub struct TypeFieldValue;

impl NativeFunction for TypeFieldValue {
    fn name(&self) -> String {
        String::from("reflect.type_field_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let name = resolve_str(env, pop_or_null(&mut args))?;
        let info = resolve_type(env, pop_or_null(&mut args))?;

        Ok(
            match info
                .members
                .iter()
                .find(|member| member.name == name.as_str())
            {
                Some(member) => {
                    RuntimeValue::Option(Some(ValueSlot::new(field_value(env, member))))
                }
                None => RuntimeValue::Option(None),
            },
        )
    }
}

pub struct TypeVariantsValue;

impl NativeFunction for TypeVariantsValue {
    fn name(&self) -> String {
        String::from("reflect.type_variants_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let info = resolve_type(env, pop_or_null(&mut args))?;

        Ok(
            if matches!(info.kind, VMTypeKind::Enum | VMTypeKind::ErrorSet) {
                RuntimeValue::Option(Some(ValueSlot::new(members_value(env, &info, true))))
            } else {
                RuntimeValue::Option(None)
            },
        )
    }
}

pub struct TypeNewValue;

impl NativeFunction for TypeNewValue {
    fn name(&self) -> String {
        String::from("reflect.type_new_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let info = resolve_type(env, pop_or_null(&mut args))?;

        let Some(key) = default_function(&info) else {
            return Ok(RuntimeValue::Option(None));
        };

        let Some(function) = env.registry.functions.get(&key).cloned() else {
            return Ok(RuntimeValue::Option(None));
        };

        let function = env.make_runtime_function(function.as_ref());
        let value = env.call_runtime_callable(function, Vec::new(), true)?;

        Ok(RuntimeValue::Option(Some(ValueSlot::new(value))))
    }
}

pub struct FieldGetValue;

impl NativeFunction for FieldGetValue {
    fn name(&self) -> String {
        String::from("reflect.field_get_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let name = resolve_str(env, pop_or_null(&mut args))?;
        let value = env.resolve_value(pop_or_null(&mut args))?;

        Ok(match value {
            RuntimeValue::Aggregate(_, map) => match map.get(name.as_str()) {
                Some(slot) => RuntimeValue::Option(Some(slot.clone())),
                None => RuntimeValue::Option(None),
            },
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct FieldSetValue;

impl NativeFunction for FieldSetValue {
    fn name(&self) -> String {
        String::from("reflect.field_set_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let field = pop_or_null(&mut args);
        let name = resolve_str(env, pop_or_null(&mut args))?;
        let mut value = pop_or_null(&mut args);

        let has_updated = env.update_value(&mut value, |value| match value {
            RuntimeValue::Aggregate(_, map) => {
                if let Some(slot) = map.get(name.as_str()) {
                    slot.replace(field);
                    Ok(true)
                } else {
                    Ok(false)
                }
            }
            _ => Ok(false),
        })?;

        Ok(RuntimeValue::Bool(has_updated))
    }
}

pub struct EnumVariantValue;

impl NativeFunction for EnumVariantValue {
    fn name(&self) -> String {
        String::from("reflect.enum_variant_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = env.resolve_value(pop_or_null(&mut args))?;

        Ok(match value {
            RuntimeValue::Enum(key, index, _) => env
                .registry
                .registered_type(&key)
                .and_then(|info| info.members.get(index).map(|member| member.name.clone()))
                .map(|name| RuntimeValue::Str(Ustr::from(name.as_str())))
                .map(|name| RuntimeValue::Option(Some(ValueSlot::new(name))))
                .unwrap_or(RuntimeValue::Option(None)),
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct EnumPayloadValue;

impl NativeFunction for EnumPayloadValue {
    fn name(&self) -> String {
        String::from("reflect.enum_payload_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = env.resolve_value(pop_or_null(&mut args))?;

        Ok(match value {
            RuntimeValue::Enum(_, _, Some(slot)) => {
                let payload = env.resolve_value(RuntimeValue::from(slot))?;
                RuntimeValue::Option(Some(ValueSlot::new(payload)))
            }
            _ => RuntimeValue::Option(None),
        })
    }
}
