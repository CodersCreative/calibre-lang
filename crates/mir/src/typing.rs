use crate::{
    ast::types::{MirDataType, TemplateType, unify::TypeImplKey},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{TypeKey, VariableKey, resolve::ResolutionOptions},
};
use calibre_parser::{
    Location,
    ast::{
        ObjectMap, ObjectType,
        nodes::{
            AstNode,
            misc::StandaloneTag,
            types::{ErrorSetPart, TypeDefType},
        },
    },
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::fmt::Display;
use tracing::{instrument, trace};
use ustr::{Ustr, UstrMap};

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Typing {
    pub objects: FxHashMap<TypeKey, MiddleObject>,
    pub inherent_impls: FxHashMap<TypeImplKey, Vec<MiddleImpl>>,
}

impl Typing {
    pub fn add_inherent_impl(&mut self, imp: MiddleImpl) {
        let key = TypeImplKey::from(&imp.target);
        self.inherent_impls.entry(key).or_default().push(imp);
    }

    #[instrument(skip_all, fields(ty = %ty))]
    pub fn find_inherent_impl_for_type(&self, ty: &TemplateType) -> Option<&MiddleImpl> {
        trace!("finding inherent impl for type");

        let key = TypeImplKey::from(ty);
        let candidates = self.inherent_impls.get(&key)?;
        let mut best: Option<(usize, &MiddleImpl)> = None;
        let mut bindings = FxHashMap::default();

        for imp in candidates {
            bindings.clear();
            if imp.target.can_unify(ty, &imp.generic_params, &mut bindings) {
                let score = imp.target.specificity(&imp.generic_params);
                if best
                    .as_ref()
                    .is_none_or(|(best_score, _)| score > *best_score)
                {
                    best = Some((score, imp));
                }
            }
        }
        best.map(|(_, imp)| imp)
    }

    #[instrument(skip_all, fields(ty = %ty, member = %member.as_ref()))]
    pub fn find_impl_member(
        &self,
        ty: &TemplateType,
        member: impl AsRef<str>,
    ) -> Option<&MiddleImplMember> {
        let member_name = MiddleImpl::normalize_member_name(member);
        let key = TypeImplKey::from(ty);

        let mut best: Option<(usize, &MiddleImplMember)> = None;
        let mut bindings = FxHashMap::default();

        if let Some(candidates) = self.inherent_impls.get(&key) {
            for imp in candidates {
                bindings.clear();
                if imp.target.can_unify(ty, &imp.generic_params, &mut bindings)
                    && let Some(m) = imp.get_member(member_name, &[])
                {
                    let score = imp.target.specificity(&imp.generic_params);
                    if best
                        .as_ref()
                        .is_none_or(|(best_score, _)| score > *best_score)
                    {
                        best = Some((score, m));
                    }
                }
            }

            if best.is_some() {
                return best.map(|(_, m)| m);
            }
        }

        best.map(|(_, m)| m)
    }

    pub fn find_impl_member_with_subst(
        &self,
        ty: &TemplateType,
        member: impl AsRef<str>,
    ) -> Option<(&MiddleImplMember, FxHashMap<String, MirDataType>)> {
        let member_name = MiddleImpl::normalize_member_name(member);
        let key = TypeImplKey::from(ty);

        let mut best: Option<(usize, &MiddleImplMember, FxHashMap<String, MirDataType>)> = None;
        let mut bindings = FxHashMap::default();

        if let Some(candidates) = self.inherent_impls.get(&key) {
            for imp in candidates {
                bindings.clear();
                if imp.target.can_unify(ty, &imp.generic_params, &mut bindings)
                    && let Some(m) = imp.get_member(member_name, &[])
                {
                    let score = imp.target.specificity(&imp.generic_params);
                    if best
                        .as_ref()
                        .is_none_or(|(best_score, _, _)| score > *best_score)
                    {
                        best = Some((score, m, bindings.clone()));
                    }
                }
            }
            if let Some((_, m, b)) = best {
                return Some((m, b));
            }
        }

        best.map(|(_, m, b)| (m, b))
    }

    #[instrument(skip_all)]
    pub fn find_object_from_type(&self, data_type: &MirDataType) -> Option<&MiddleObject> {
        match data_type {
            MirDataType::Struct { identifier, .. } => self.find_object_from_type_key(identifier),
            _ => None,
        }
    }

    #[instrument(skip_all, fields(struct_name = %struct_name))]
    pub fn find_object_from_type_key(&self, struct_name: &TypeKey) -> Option<&MiddleObject> {
        self.objects.get(struct_name)
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MiddleObject {
    pub object_type: MiddleTypeDefType,
    pub variables: UstrMap<(VariableKey, bool)>,
    pub traits: Vec<TypeKey>,
    pub location: Option<Location>,
    pub scope: ScopeId,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MiddleImplMember {
    pub symbol_name: VariableKey,
    pub generic_params: Vec<Ustr>,
    pub dependant: bool,
    pub has_method_generics: bool,
}

impl MiddleImplMember {
    pub fn new(symbol_name: VariableKey, generic_params: Vec<Ustr>, dependant: bool) -> Self {
        Self {
            symbol_name,
            generic_params,
            dependant,
            has_method_generics: false,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MiddleImpl {
    pub target: TemplateType,
    pub generic_params: Vec<Ustr>,
    pub trait_key: Option<TypeKey>,
    pub traits: Vec<TypeKey>,
    pub members: UstrMap<Vec<MiddleImplMember>>,
    pub assoc_types: UstrMap<MirDataType>,
    pub location: Option<Location>,
}

impl MiddleImpl {
    pub fn new_inherent(
        target: TemplateType,
        generic_params: Vec<Ustr>,
        location: Option<Location>,
    ) -> Self {
        Self {
            target,
            generic_params,
            trait_key: None,
            traits: Vec::new(),
            members: UstrMap::default(),
            assoc_types: UstrMap::default(),
            location,
        }
    }

    #[inline]
    pub fn normalize_member_name(name: impl AsRef<str>) -> Ustr {
        let name_str = name.as_ref();
        let short_name = name_str
            .rsplit_once("::")
            .map(|x| x.1)
            .or_else(|| name_str.rsplit_once('.').map(|x| x.1))
            .unwrap_or(name_str);
        Ustr::from(short_name)
    }

    pub fn insert_member(&mut self, name: impl AsRef<str>, member: MiddleImplMember) {
        let entry = self
            .members
            .entry(Self::normalize_member_name(name))
            .or_default();

        if let Some(x) = entry
            .iter_mut()
            .find(|x| x.generic_params == member.generic_params)
        {
            *x = member;
        } else {
            entry.push(member);
        }
    }

    pub fn insert_member_placeholder(
        &mut self,
        name: impl AsRef<str>,
        symbol_name: VariableKey,
        generic_params: Vec<Ustr>,
    ) {
        let entry = self
            .members
            .entry(Self::normalize_member_name(name))
            .or_default();

        if !entry.iter_mut().any(|x| x.generic_params == generic_params) {
            entry.push(MiddleImplMember::new(symbol_name, generic_params, false));
        }
    }

    pub fn get_member(
        &self,
        name: impl AsRef<str>,
        generic_params: &[Ustr],
    ) -> Option<&MiddleImplMember> {
        let members = self.members.get(&Self::normalize_member_name(name))?;

        if !generic_params.is_empty()
            && let Some(x) = members.iter().find(|x| x.generic_params == generic_params)
        {
            return Some(x);
        }

        members.first()
    }

    pub fn get_all_members(&self) -> Vec<(&Ustr, &MiddleImplMember)> {
        let total_count: usize = self.members.values().map(|v| v.len()).sum();
        let mut members = Vec::with_capacity(total_count);

        for (name, member_list) in &self.members {
            for value in member_list {
                members.push((name, value));
            }
        }

        members
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ErrorVariant {
    pub name: Ustr,
    pub payload: Option<MirDataType>,
    pub message: Option<Box<AstNode>>,
    pub tags: Vec<MirFieldTag>,
}

pub(crate) fn qualified_error_variant_name(set_name: &Ustr, variant_name: Ustr) -> Ustr {
    if variant_name.contains('.') {
        variant_name
    } else {
        Ustr::from(&format!("{set_name}.{variant_name}"))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct MirFieldTag {
    pub name: Ustr,
    pub args: Vec<String>,
}

impl MirFieldTag {
    pub fn from_standalone(tags: &[StandaloneTag]) -> Vec<Self> {
        tags.iter()
            .map(|tag| Self {
                name: Ustr::from(tag.tag.text.as_str()),
                args: tag
                    .arguments
                    .iter()
                    .map(|arg| arg.node_type.to_string())
                    .collect(),
            })
            .collect()
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum MiddleTypeDefType {
    ErrorSet {
        variants: Vec<ErrorVariant>,
        members: Vec<TypeKey>,
    },
    Enum {
        variants: Vec<(Ustr, Option<MirDataType>, Vec<MirFieldTag>)>,
        default_variant: Option<usize>,
        default_value: Option<Box<AstNode>>,
    },
    Struct(ObjectMap<(MirDataType, Option<Box<AstNode>>, Vec<MirFieldTag>)>),
    NewType(MirDataType),
}

impl Display for MiddleTypeDefType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            MiddleTypeDefType::ErrorSet { variants, members } => {
                writeln!(f, "error {{")?;

                for variant in variants {
                    write!(f, "\t{}", variant.name)?;

                    if let Some(ty) = &variant.payload {
                        write!(f, " : {}", ty)?;
                    }

                    if let Some(msg) = &variant.message {
                        write!(f, " = {}", msg.node_type)?;
                    }

                    writeln!(f, ",")?;
                }

                for member in members {
                    writeln!(f, "\t|| {}", member)?;
                }

                write!(f, "}}")
            }
            MiddleTypeDefType::Enum {
                variants,
                default_variant,
                default_value,
            } => {
                writeln!(f, "enum {{")?;

                for (i, (name, data_type, _)) in variants.iter().enumerate() {
                    if let Some(idx) = default_variant
                        && i == *idx
                    {
                        writeln!(f, "\t@default")?;
                    }

                    write!(f, "\t{}", name)?;

                    if let Some(dt) = data_type {
                        write!(f, " : {}", dt)?;
                    }

                    if let Some(idx) = default_variant
                        && let Some(v) = default_value
                        && i == *idx
                    {
                        write!(f, " = {}", v)?;
                    }

                    writeln!(f, ",")?;
                }
                write!(f, "}}")
            }
            MiddleTypeDefType::Struct(fields) => {
                let is_tuple = fields
                    .0
                    .iter()
                    .all(|(name, _)| name.chars().all(|c| c.is_ascii_digit()));

                if fields.0.is_empty() {
                    write!(f, "struct")
                } else if is_tuple {
                    write!(f, "(")?;

                    for (i, (_, (data_type, default_val, _))) in fields.0.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }

                        write!(f, "{}", data_type)?;

                        if let Some(val) = default_val {
                            write!(f, " = {:?}", val)?;
                        }
                    }

                    write!(f, ")")
                } else {
                    writeln!(f, "struct {{")?;

                    for (name, (data_type, default_val, _)) in fields.0.iter() {
                        write!(f, "\t{} : {}", name, data_type)?;

                        if let Some(val) = default_val {
                            write!(f, " = {:?}", val)?;
                        }

                        writeln!(f, ",")?;
                    }

                    write!(f, "}}")
                }
            }
            MiddleTypeDefType::NewType(data_type) => {
                write!(f, "type {}", data_type)
            }
        }
    }
}

impl MiddleTypeDefType {
    pub fn find_variant(&self, name: &str) -> Option<(usize, Ustr, Option<MirDataType>)> {
        match self {
            MiddleTypeDefType::Enum { variants, .. } => variants
                .iter()
                .enumerate()
                .find(|(_, (variant_name, ..))| variant_name.eq_ignore_ascii_case(name))
                .map(|(index, (variant_name, payload, _))| (index, *variant_name, payload.clone())),
            MiddleTypeDefType::ErrorSet { variants, .. } => {
                if let Some((index, variant)) = variants
                    .iter()
                    .enumerate()
                    .find(|(_, variant)| variant.name.as_str() == name)
                {
                    return Some((index, variant.name, variant.payload.clone()));
                }

                let mut found = None;

                for (index, variant) in variants.iter().enumerate() {
                    if variant
                        .name
                        .as_str()
                        .rsplit('.')
                        .next()
                        .is_some_and(|x| x == name)
                    {
                        if found.is_some() {
                            return None;
                        }

                        found = Some((index, variant.name, variant.payload.clone()));
                    }
                }

                found
            }
            _ => None,
        }
    }

    pub fn member_type(&self, member: &Ustr) -> Option<MirDataType> {
        match self {
            MiddleTypeDefType::Struct(fields) => fields.get(member).map(|(ty, _, _)| ty.clone()),
            MiddleTypeDefType::ErrorSet { .. } | MiddleTypeDefType::Enum { .. } => self
                .find_variant(member.as_str())
                .and_then(|(_, _, payload)| payload),
            _ => None,
        }
    }

    pub fn from_type_def_type(
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        value: TypeDefType,
    ) -> Result<Self, MiddleErr> {
        Ok(match value {
            TypeDefType::ErrorSet { parts } => {
                let mut variants = Vec::new();
                let mut members = Vec::new();

                for part in parts {
                    match part {
                        ErrorSetPart::Variants(decls) => {
                            for decl in decls {
                                let name = match env.resolve(
                                    scope,
                                    &decl.name,
                                    ResolutionOptions::default().with_dollar(),
                                ) {
                                    Ok(key) => key.unwrap_dollar(),
                                    Err(_) => Ustr::from(decl.name.text()),
                                };

                                let payload = decl
                                    .payload
                                    .map(|p| {
                                        env.resolve_data_type(
                                            scope,
                                            &p,
                                            ResolutionOptions::typing(),
                                        )
                                    })
                                    .transpose()?;

                                variants.push(ErrorVariant {
                                    name,
                                    payload,
                                    message: decl.message,
                                    tags: MirFieldTag::from_standalone(&decl.tags),
                                });
                            }
                        }
                        ErrorSetPart::Member(ty) => {
                            // TODO Create new errors to handle these
                            let MirDataType::Struct { identifier, .. } =
                                env.resolve_data_type(scope, &ty, ResolutionOptions::typing())?
                            else {
                                return Err(MiddleErr::Overload(format!(
                                    "error set member `{ty}` did not resolve to a nominal error set"
                                )));
                            };

                            let Some(obj) = env.typing.objects.get(&identifier) else {
                                return Err(MiddleErr::Object(identifier.to_string()));
                            };

                            let MiddleTypeDefType::ErrorSet {
                                variants: member_variants,
                                ..
                            } = &obj.object_type
                            else {
                                return Err(MiddleErr::Overload(format!(
                                    "error set member `{ty}` is not an error set"
                                )));
                            };

                            if !members.contains(&identifier) {
                                members.push(identifier.clone());

                                for member_variant in member_variants {
                                    let name = qualified_error_variant_name(
                                        identifier.name(),
                                        member_variant.name,
                                    );

                                    if let Some(existing) = variants.iter().find(|v| v.name == name)
                                    {
                                        if existing.payload != member_variant.payload {
                                            return Err(MiddleErr::Overload(format!(
                                                "duplicate error variant `{name}` in merged error set"
                                            )));
                                        }

                                        continue;
                                    }

                                    variants.push(ErrorVariant {
                                        name,
                                        payload: member_variant.payload.clone(),
                                        message: member_variant.message.clone(),
                                        tags: member_variant.tags.clone(),
                                    });
                                }
                            }
                        }
                    }
                }

                MiddleTypeDefType::ErrorSet { variants, members }
            }
            TypeDefType::Enum {
                variants,
                default_variant,
                default_value,
            } => MiddleTypeDefType::Enum {
                variants: {
                    let mut lst = Vec::with_capacity(variants.len());

                    for (tags, k, v) in variants {
                        let name = match env.resolve(
                            scope,
                            &k,
                            ResolutionOptions::default().with_dollar(),
                        ) {
                            Ok(key) => key.unwrap_dollar(),
                            Err(_) => Ustr::from(k.text()),
                        };
                        let ty = v.map(|v| {
                            env.resolve_data_type(scope, &v, ResolutionOptions::typing())
                                .unwrap_or_else(|_| MirDataType::from(v))
                        });
                        lst.push((name, ty, MirFieldTag::from_standalone(&tags)));
                    }
                    lst
                },
                default_variant,
                default_value,
            },
            TypeDefType::Struct { fields } => MiddleTypeDefType::Struct({
                match fields {
                    ObjectType::Map(field_map) => {
                        let mut map = Vec::with_capacity(field_map.len());
                        for (k, (tags, t, v)) in field_map {
                            let resolved_type = env
                                .resolve_data_type(scope, &t, ResolutionOptions::typing())
                                .unwrap_or_else(|_| MirDataType::from(t));
                            map.push((
                                k,
                                (
                                    resolved_type,
                                    v.map(Box::new),
                                    MirFieldTag::from_standalone(&tags),
                                ),
                            ));
                        }
                        ObjectMap(map)
                    }
                    ObjectType::Tuple(types) => {
                        let mut map = Vec::with_capacity(types.len());
                        for (tags, t, v) in types {
                            let resolved_type = env
                                .resolve_data_type(scope, &t, ResolutionOptions::typing())
                                .unwrap_or_else(|_| MirDataType::from(t));
                            let idx_str = map.len().to_string();
                            map.push((
                                Ustr::from(&idx_str),
                                (
                                    resolved_type,
                                    v.map(Box::new),
                                    MirFieldTag::from_standalone(&tags),
                                ),
                            ));
                        }
                        ObjectMap(map)
                    }
                }
            }),
            TypeDefType::NewType(x) => MiddleTypeDefType::NewType(
                env.resolve_data_type(scope, x.as_ref(), ResolutionOptions::typing())
                    .unwrap_or_else(|_| MirDataType::from(*x)),
            ),
        })
    }
}
