use crate::value::host_lock;
use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_host, resolve_str},
    },
    value::{GcVec, RuntimeValue, ValueSlot, host_wrap},
};
use calibre_backend::type_expr::{TypeExpr, TypeExprKind};
use calibre_bytecode::{VMMemberInfo, VMTag, VMTypeInfo, VMTypeKind};
use calibre_lir::{MirDataType, TemplateType, TypeKey};
use std::hash::{Hash, Hasher};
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
        RuntimeValue::Host(host_wrap(Mutex::new(ReflectTypeHost { info: value })))
    }
}

impl VM {
    pub fn member_type_info(&self, member: &VMMemberInfo) -> VMTypeInfo {
        member
            .data_type
            .as_ref()
            .map(|ty| data_type_info(self, ty))
            .or_else(|| parse_type_info(self, &member.type_name))
            .unwrap_or_else(|| named_type_info(self, &member.type_name))
    }
}

fn resolve_type(env: &VM, value: RuntimeValue) -> Result<VMTypeInfo, RuntimeError> {
    let host = resolve_host(env, value)?;
    let guard = host_lock(&host).map_err(|e| RuntimeError::Io(e.to_string()))?;

    guard
        .as_any()
        .downcast_ref::<ReflectTypeHost>()
        .map(|host| host.info.clone())
        .ok_or_else(|| RuntimeError::unsupported(RuntimeValue::Null))
}

fn tag_value(env: &VM, tag: &VMTag) -> RuntimeValue {
    RuntimeValue::aggregate(
        env.internal_type_key("reflect::Tag"),
        vec![
            ("name", RuntimeValue::Str(tag.name.clone())),
            ("args", RuntimeValue::from(tag.args.clone())),
        ],
    )
}

fn expr_type_info(env: &VM, expr: &TypeExpr) -> Option<VMTypeInfo> {
    match &expr.kind {
        TypeExprKind::Optional(inner) => Some(VMTypeInfo::synthetic(
            &expr.text,
            VMTypeKind::Option,
            TypeKey::from(&expr.text),
            vec![expr_type_info_or(env, inner)],
        )),
        TypeExprKind::Result { left, right } => Some(VMTypeInfo::synthetic(
            &expr.text,
            VMTypeKind::Result,
            TypeKey::from(&expr.text),
            vec![expr_type_info_or(env, right), expr_type_info_or(env, left)],
        )),
        TypeExprKind::Applied { name, args } => {
            let kind = match name.as_str() {
                "list" => VMTypeKind::List,
                "option" => VMTypeKind::Option,
                "result" => VMTypeKind::Result,
                "tuple" | "function" | "ptr" => VMTypeKind::Other,
                _ => VMTypeKind::Struct,
            };

            let type_args = if name == "result" && args.len() == 2 {
                vec![
                    expr_type_info_or(env, &args[1]),
                    expr_type_info_or(env, &args[0]),
                ]
            } else {
                args.iter().map(|arg| expr_type_info_or(env, arg)).collect()
            };

            Some(VMTypeInfo::synthetic(
                &expr.text,
                kind,
                TypeKey::from(&expr.text),
                type_args,
            ))
        }
        TypeExprKind::Name => {
            if let Some(info) = env.find_type_info(&expr.text) {
                return Some(info);
            }

            if let Some(kind) = VMTypeKind::from_primitive(&expr.text) {
                return Some(VMTypeInfo::synthetic(
                    &expr.text,
                    kind,
                    TypeKey::from(&expr.text),
                    Vec::new(),
                ));
            }

            matches!(expr.text.as_str(), "tuple" | "function" | "ptr").then(|| {
                VMTypeInfo::synthetic(
                    &expr.text,
                    VMTypeKind::Other,
                    TypeKey::from(&expr.text),
                    Vec::new(),
                )
            })
        }
    }
}

fn expr_type_info_or(env: &VM, expr: &TypeExpr) -> VMTypeInfo {
    expr_type_info(env, expr).unwrap_or_else(|| {
        VMTypeInfo::synthetic(
            &expr.text,
            VMTypeKind::Other,
            TypeKey::from(&expr.text),
            Vec::new(),
        )
    })
}

fn parse_type_info(env: &VM, name: &str) -> Option<VMTypeInfo> {
    let expr = TypeExpr::parse(name)?;
    expr_type_info(env, &expr)
}

fn named_type_info(env: &VM, name: &str) -> VMTypeInfo {
    env.find_type_info(name)
        .or_else(|| parse_type_info(env, name))
        .unwrap_or_else(|| {
            VMTypeInfo::synthetic(name, VMTypeKind::Other, TypeKey::from(name), Vec::new())
        })
}

pub(crate) fn data_type_info(env: &VM, data_type: &MirDataType) -> VMTypeInfo {
    match data_type.unwrap_all_muts() {
        MirDataType::Struct { identifier } => {
            env.registry.registered_type(identifier).unwrap_or_else(|| {
                VMTypeInfo::synthetic(
                    &identifier.to_string(),
                    VMTypeKind::Struct,
                    identifier.clone(),
                    Vec::new(),
                )
            })
        }
        MirDataType::Template(template) => match template.as_ref() {
            TemplateType::Struct {
                identifier,
                generic_types,
            } if !generic_types.is_empty() => {
                let name = data_type.to_string();
                VMTypeInfo::synthetic(
                    &name,
                    VMTypeKind::Struct,
                    TypeKey::from(&name),
                    generic_types
                        .iter()
                        .map(|ty| data_type_info(env, &MirDataType::from(ty)))
                        .collect(),
                )
            }
            TemplateType::Struct { identifier, .. } => {
                env.registry.registered_type(identifier).unwrap_or_else(|| {
                    VMTypeInfo::synthetic(
                        &identifier.to_string(),
                        VMTypeKind::Struct,
                        identifier.clone(),
                        Vec::new(),
                    )
                })
            }
            _ => {
                let name = data_type.to_string();
                VMTypeInfo::synthetic(&name, VMTypeKind::Other, TypeKey::from(&name), Vec::new())
            }
        },
        MirDataType::List(inner) => VMTypeInfo::synthetic(
            &data_type.to_string(),
            VMTypeKind::List,
            TypeKey::from(data_type.to_string()),
            vec![data_type_info(env, inner)],
        ),
        MirDataType::Option(inner) => VMTypeInfo::synthetic(
            &data_type.to_string(),
            VMTypeKind::Option,
            TypeKey::from(data_type.to_string()),
            vec![data_type_info(env, inner)],
        ),
        MirDataType::Result { ok, err } => VMTypeInfo::synthetic(
            &data_type.to_string(),
            VMTypeKind::Result,
            TypeKey::from(data_type.to_string()),
            vec![data_type_info(env, ok), data_type_info(env, err)],
        ),
        ty => {
            let name = ty.to_string();
            let kind = VMTypeKind::from_primitive(&name).unwrap_or(VMTypeKind::Other);
            VMTypeInfo::synthetic(&name, kind, TypeKey::from(&name), Vec::new())
        }
    }
}

fn type_handle(env: &VM, info: VMTypeInfo) -> RuntimeValue {
    RuntimeValue::aggregate(
        env.internal_type_key("reflect::Type"),
        vec![("inner", RuntimeValue::from(info))],
    )
}

fn field_value(env: &VM, member: &VMMemberInfo) -> RuntimeValue {
    RuntimeValue::aggregate(
        env.internal_type_key("reflect::Field"),
        vec![
            ("name", RuntimeValue::Str(member.name.clone())),
            ("field_type", type_handle(env, env.member_type_info(member))),
            ("type_name", RuntimeValue::Str(member.type_name.clone())),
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
    let payload_type = if member.type_name.is_empty() {
        String::from("null")
    } else {
        member.type_name.clone()
    };

    let payload_info = member
        .data_type
        .as_ref()
        .map(|ty| data_type_info(env, ty))
        .or_else(|| parse_type_info(env, &payload_type))
        .unwrap_or_else(|| named_type_info(env, &payload_type));

    RuntimeValue::aggregate(
        env.internal_type_key("reflect::Variant"),
        vec![
            ("name", RuntimeValue::Str(member.name.clone())),
            ("payload", type_handle(env, payload_info)),
            ("payload_type", RuntimeValue::Str(payload_type)),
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

        Ok(
            match env
                .find_type_info(name.as_str())
                .or_else(|| parse_type_info(env, name.as_str()))
            {
                Some(info) => RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::from(info)))),
                None => RuntimeValue::Option(None),
            },
        )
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
        Ok(RuntimeValue::Str(info.name))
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

        Ok(RuntimeValue::Str(String::from(match info.kind {
            VMTypeKind::Struct => "struct",
            VMTypeKind::Enum => "enum",
            VMTypeKind::ErrorSet => "error",
            VMTypeKind::List => "list",
            VMTypeKind::Option => "option",
            VMTypeKind::Result => "result",
            VMTypeKind::Primitive => "primitive",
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

        let key = info.type_key.default_function_key();

        if let Some(function) = env.registry.functions.get(&key).cloned() {
            let function = env.make_runtime_function(function.as_ref());
            let value = env.call_runtime_callable(function, Vec::new(), true)?;

            return Ok(RuntimeValue::Option(Some(ValueSlot::new(value))));
        }

        Ok(match RuntimeValue::init(env, &info) {
            Some(value) => RuntimeValue::Option(Some(ValueSlot::new(value))),
            None => RuntimeValue::Option(None),
        })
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
                .map(RuntimeValue::Str)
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
