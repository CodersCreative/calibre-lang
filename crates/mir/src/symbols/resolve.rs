use crate::{
    ast::types::{MirDataType, TemplateType},
    environment::MiddleEnvironment,
    errors::MiddleErr::{self},
    scoping::{FullyQualifiedPath, ScopeId},
    symbols::{TypeKey, VariableKey},
};
use calibre_parser::ast::{
    binary::BinaryOperator,
    idents::{ParserText, PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
    nodes::{AstNode, AstNodeType, literals::AstDataType},
    types::{ParserDataType, ParserInnerType},
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::{fmt::Display, panic::Location, str::FromStr, sync::Arc, write};
use tracing::{instrument, trace, warn};
use ustr::Ustr;

#[derive(PartialEq)]
pub enum KeyOrAstNode {
    Key(Key),
    Node(Box<AstNode>),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Key {
    TypeKey(TypeKey),
    VariableKey(VariableKey),
}

impl Display for Key {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::TypeKey(k) => write!(f, "{}", k),
            Self::VariableKey(k) => write!(f, "{}", k),
        }
    }
}

impl Key {
    #[track_caller]
    pub fn unwrap_typing(self) -> TypeKey {
        let caller = Location::caller();
        match self {
            Self::TypeKey(x) => x,
            Self::VariableKey(x) => panic!(
                "Called unwrap_typing on variable_key : {} from file '{}' at line {}",
                x,
                caller.file(),
                caller.line()
            ),
        }
    }

    #[track_caller]
    pub fn unwrap_variable(self) -> VariableKey {
        let caller = Location::caller();
        match self {
            Self::VariableKey(x) => x,
            Self::TypeKey(x) => panic!(
                "Called unwrap_variable on type_key : {} from file '{}' at line {}",
                x,
                caller.file(),
                caller.line()
            ),
        }
    }

    #[track_caller]
    pub fn unwrap_typing_ref(&self) -> &TypeKey {
        let caller = Location::caller();
        match self {
            Self::TypeKey(x) => x,
            Self::VariableKey(x) => panic!(
                "Called unwrap_typing on variable_key : {} from file '{}' at line {}",
                x,
                caller.file(),
                caller.line()
            ),
        }
    }

    #[track_caller]
    pub fn unwrap_variable_ref(&self) -> &VariableKey {
        let caller = Location::caller();
        match self {
            Self::VariableKey(x) => x,
            Self::TypeKey(x) => panic!(
                "Called unwrap_variable on type_key : {} from file '{}' at line {}",
                x,
                caller.file(),
                caller.line()
            ),
        }
    }

    pub fn unwrap_dollar(self) -> Ustr {
        match self {
            Self::TypeKey(x) => x.fully_qualified_path.name.unwrap_or_default(),
            Self::VariableKey(x) => x.fully_qualified_path.name.unwrap_or_default(),
        }
    }
}

pub enum IdentifierType<'a> {
    Generic(&'a PotentialGenericTypeIdentifier),
    Dollar(&'a PotentialDollarIdentifier),
    Ident(&'a dyn ToString),
    Ustr(Ustr),
}

impl<'a> Display for IdentifierType<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}",
            match self {
                Self::Generic(x) => x.get_ident().to_string(),
                Self::Dollar(x) => x.to_string(),
                Self::Ident(x) => x.to_string(),
                Self::Ustr(x) => x.to_string(),
            }
        )
    }
}

impl<'a> From<&'a PotentialGenericTypeIdentifier> for IdentifierType<'a> {
    fn from(val: &'a PotentialGenericTypeIdentifier) -> IdentifierType<'a> {
        IdentifierType::Generic(val)
    }
}

impl<'a> From<&'a PotentialDollarIdentifier> for IdentifierType<'a> {
    fn from(val: &'a PotentialDollarIdentifier) -> IdentifierType<'a> {
        IdentifierType::Dollar(val)
    }
}

impl<'a> From<&'a Ustr> for IdentifierType<'a> {
    fn from(val: &'a Ustr) -> IdentifierType<'a> {
        IdentifierType::Ustr(*val)
    }
}

impl<'a> From<Ustr> for IdentifierType<'a> {
    fn from(val: Ustr) -> IdentifierType<'a> {
        IdentifierType::Ustr(val)
    }
}

impl<'a> From<&'a ParserText> for IdentifierType<'a> {
    fn from(val: &'a ParserText) -> IdentifierType<'a> {
        IdentifierType::Ident(&val.text)
    }
}

impl<'a> From<&'a dyn ToString> for IdentifierType<'a> {
    fn from(val: &'a dyn ToString) -> IdentifierType<'a> {
        IdentifierType::Ident(val)
    }
}

impl<'a> From<&'a String> for IdentifierType<'a> {
    fn from(val: &'a String) -> IdentifierType<'a> {
        IdentifierType::Ident(val)
    }
}

impl<'a> From<&'a &'a str> for IdentifierType<'a> {
    fn from(val: &'a &'a str) -> IdentifierType<'a> {
        IdentifierType::Ident(val)
    }
}

#[derive(Default, Clone, Copy)]
pub struct ResolutionOptions {
    pub dollar_resolution: bool,
    pub name_resolution: bool,
    pub type_resolution: bool,
}

impl ResolutionOptions {
    pub fn all() -> Self {
        Self {
            dollar_resolution: true,
            name_resolution: true,
            type_resolution: true,
        }
    }

    pub fn typing() -> Self {
        Self {
            dollar_resolution: true,
            name_resolution: false,
            type_resolution: true,
        }
    }

    pub fn idents() -> Self {
        Self {
            dollar_resolution: true,
            name_resolution: true,
            type_resolution: false,
        }
    }

    pub fn with_dollar(mut self) -> Self {
        self.dollar_resolution = true;
        self
    }
}

impl MiddleEnvironment {
    pub fn resolve_int(&self, scope: ScopeId, node: &AstNode, depth: u8) -> Option<isize> {
        if depth >= 32 {
            return None;
        }

        match &node.node_type {
            AstNodeType::IntLiteral(x) => Some(x.value.value),
            AstNodeType::NegExpression(x) => self
                .resolve_int(scope, &x.value, depth + 1)
                .map(|v| v.wrapping_neg()),
            AstNodeType::BinaryExpression(x) => {
                let left = self.resolve_int(scope, &x.left, depth + 1)?;
                let right = self.resolve_int(scope, &x.right, depth + 1)?;

                Some(match x.operator {
                    BinaryOperator::Add => left.wrapping_add(right),
                    BinaryOperator::Sub => left.wrapping_sub(right),
                    BinaryOperator::Mul => left.wrapping_mul(right),
                    BinaryOperator::Div => left.checked_div(right)?,
                    BinaryOperator::Mod => left.checked_rem(right)?,
                    BinaryOperator::Pow => left.checked_pow(u32::try_from(right).ok()?)?,
                    BinaryOperator::BitAnd => left & right,
                    BinaryOperator::BitOr => left | right,
                    BinaryOperator::BitXor => left ^ right,
                    BinaryOperator::Shl => left.checked_shl(u32::try_from(right).ok()?)?,
                    BinaryOperator::Shr => left.checked_shr(u32::try_from(right).ok()?)?,
                })
            }
            AstNodeType::Identifier(x) => {
                let key = match self
                    .resolve_potential_node(scope, &x.value, ResolutionOptions::idents())
                    .ok()?
                {
                    KeyOrAstNode::Key(Key::VariableKey(key)) => key,
                    _ => return None,
                };

                let node = self.symbols.constants.get(&key)?.clone();
                self.resolve_int(scope, &node, depth + 1)
            }
            _ => None,
        }
    }

    pub fn resolve_array_dimension(
        &self,
        scope: ScopeId,
        dim: &ParserDataType,
        options: ResolutionOptions,
    ) -> Result<MirDataType, MiddleErr> {
        if let ParserInnerType::Struct(name) = &dim.data_type
            && let Ok(Key::VariableKey(key)) =
                self.resolve(scope, name, ResolutionOptions::idents())
            && let Some(node) = self.symbols.constants.get(&key)
            && let Some(value) = self.resolve_int(scope, node, 0)
        {
            return Ok(MirDataType::ConstInt(value));
        }

        self.resolve_data_type(scope, dim, options)
    }

    pub fn resolve_member_fn_type(
        &self,
        ty: &MirDataType,
        member: &impl AsRef<str>,
    ) -> Option<MirDataType> {
        let (member, bindings) = self.find_impl_member_with_subst(ty, member)?;

        let symbol_name = member.symbol_name.clone();
        let data_type = self.symbols.variables.get(&symbol_name)?.data_type.clone();

        data_type
            .unwrap_all_muts()
            .is_callable()
            .then(|| data_type.substitute(&bindings))
    }

    fn generic_member_field_type(
        &self,
        identifier: &TypeKey,
        generic_types: &[MirDataType],
        member: &Ustr,
    ) -> Option<MirDataType> {
        let template_key = MirDataType::Struct {
            identifier: identifier.clone(),
            generic_types: Vec::new(),
        };

        let template = self
            .monomorphizer
            .generic_type_templates
            .get(&template_key)?;

        let field_type = template.object_type.as_ref()?.member_type(member)?;

        let subst = template
            .generic_params
            .iter()
            .zip(generic_types.iter())
            .map(|(param, concrete)| (param.to_string(), concrete.clone()))
            .collect::<FxHashMap<_, _>>();

        Some(field_type.substitute(&subst))
    }

    pub fn resolve_member_field_type(
        &self,
        base: &MirDataType,
        member: &Ustr,
    ) -> Option<MirDataType> {
        let out = match base.unwrap_all_muts() {
            MirDataType::Struct {
                identifier,
                generic_types,
            } if identifier.name() == "gen" && member == "next" => {
                let return_type = MirDataType::Option(Box::new(
                    generic_types
                        .first()
                        .cloned()
                        .unwrap_or(MirDataType::Dynamic),
                ));
                return Some(MirDataType::Function {
                    return_type: Box::new(return_type),
                    parameters: Vec::new(),
                });
            }
            MirDataType::Struct {
                identifier,
                generic_types,
            } => self
                .typing
                .find_object_from_type_key(identifier)
                .and_then(|obj| obj.object_type.member_type(member))
                .or_else(|| self.generic_member_field_type(identifier, generic_types, member)),
            MirDataType::Tuple(values) => member
                .parse::<usize>()
                .ok()
                .and_then(|idx| values.get(idx).cloned()),
            MirDataType::Array {
                element,
                dimensions,
            } => member.parse::<usize>().ok().and_then(|idx| {
                let (first, rest) = dimensions.split_first()?;
                first
                    .get_int()
                    .is_some_and(|len| idx < len)
                    .then(|| MirDataType::array_index_type(element, rest))
            }),
            MirDataType::Ptr(inner) if member == "next" => Some((**inner).clone()),
            MirDataType::Option(inner) if member == "Some" => Some((**inner).clone()),
            MirDataType::Option(inner) if member == "None" => Some(MirDataType::Null),
            MirDataType::Result { ok, err } => {
                if member == "Ok" {
                    Some((**ok).clone())
                } else if member == "Err" {
                    Some((**err).clone())
                } else {
                    None
                }
            }
            _ => None,
        };

        if let Some(out) = out {
            if let MirDataType::Mut(_) = base {
                return Some(MirDataType::Mut(Box::new(out)));
            } else {
                return Some(out);
            }
        }

        if let Some((mapped_member, bindings)) = self.find_impl_member_with_subst(base, member)
            && let Some(var) = self.symbols.variables.get(&mapped_member.symbol_name)
        {
            return Some(var.data_type.clone().substitute(&bindings));
        }

        None
    }

    pub fn resolve_member_fn_name(
        &self,
        ty: &MirDataType,
        member: &impl AsRef<str>,
    ) -> Option<VariableKey> {
        let symbol_name = self.find_impl_member(ty, member)?.symbol_name.clone();

        self.symbols.variables.get(&symbol_name).and_then(|var| {
            if var.data_type.clone().unwrap_all_muts().is_callable() {
                Some(symbol_name)
            } else {
                None
            }
        })
    }

    #[instrument(skip_all)]
    pub fn resolve_type_key<'a>(
        &'a self,
        scope: ScopeId,
        ident: impl Into<IdentifierType<'a>>,
    ) -> Option<TypeKey> {
        match self
            .resolve(scope, ident, ResolutionOptions::typing())
            .ok()?
        {
            Key::TypeKey(key) => Some(key),
            _ => None,
        }
    }

    #[instrument(skip_all)]
    pub fn resolve<'a>(
        &'a self,
        scope: ScopeId,
        ident: impl Into<IdentifierType<'a>>,
        options: ResolutionOptions,
    ) -> Result<Key, MiddleErr> {
        Ok(match self.resolve_potential_node(scope, ident, options)? {
            KeyOrAstNode::Node(x) => {
                return Err(self
                    .context
                    .err_at_current(MiddleErr::UnexpectedMacroArgType(x.to_string())));
            }
            KeyOrAstNode::Key(x) => x,
        })
    }

    #[instrument(skip_all)]
    pub fn resolve_potential_node<'a>(
        &'a self,
        scope: ScopeId,
        ident: impl Into<IdentifierType<'a>>,
        options: ResolutionOptions,
    ) -> Result<KeyOrAstNode, MiddleErr> {
        let ident = ident.into();
        trace!(ident = %ident, "Resolving identifier");

        let ident: Ustr = match ident {
            IdentifierType::Generic(PotentialGenericTypeIdentifier::Generic {
                identifier: PotentialDollarIdentifier::DollarIdentifier(x),
                ..
            })
            | IdentifierType::Generic(PotentialGenericTypeIdentifier::Identifier(
                PotentialDollarIdentifier::DollarIdentifier(x),
            ))
            | IdentifierType::Dollar(PotentialDollarIdentifier::DollarIdentifier(x)) => {
                if !options.dollar_resolution {
                    warn!(
                        "Resolution failed : No dollar resolution allowed but dollar ident provided"
                    );
                    return Err(self
                        .context
                        .err_at_current(MiddleErr::InternalNoDollarResolutionAllowed));
                }
                let resolved = self
                    .scoping
                    .resolve_macro_arg(scope, &Ustr::from(&x.text))
                    .ok_or_else(|| {
                        self.context
                            .err_at_current(MiddleErr::MacroArg(x.to_string()))
                    })?;

                match &resolved.node_type {
                    AstNodeType::Identifier(x) => match x.value.get_ident() {
                        PotentialDollarIdentifier::Identifier(x) => Ustr::from(&x.text),
                        PotentialDollarIdentifier::DollarIdentifier(x) => Ustr::from(&x.text),
                    },
                    _ => {
                        return Ok(KeyOrAstNode::Node(Box::new(resolved.clone())));
                    }
                }
            }
            IdentifierType::Generic(x) => {
                let inner_ident = x.get_ident();
                Ustr::from(&inner_ident.to_string())
            }
            IdentifierType::Dollar(PotentialDollarIdentifier::Identifier(x)) => Ustr::from(&x.text),
            IdentifierType::Ident(x) => Ustr::from(&x.to_string()),
            IdentifierType::Ustr(x) => x,
        };

        if let Some(key) = self.context.convert_ustr_to_key(&ident) {
            return Ok(KeyOrAstNode::Key(key.clone()));
        }

        if options.type_resolution {
            match ParserInnerType::from_str(&ident) {
                Ok(ParserInnerType::Struct(_) | ParserInnerType::StructWithGenerics { .. })
                | Err(_) => {}
                _ => {
                    let type_key = TypeKey {
                        fully_qualified_path: Arc::new(FullyQualifiedPath {
                            name: Some(ident),
                            parent: None,
                        }),
                    };
                    return Ok(KeyOrAstNode::Key(Key::TypeKey(type_key)));
                }
            }
        }

        trace!(ident = %ident, "Identifier resolution complete");

        for current_scope in scope.ancestors(&self.scoping.scopes) {
            if options.type_resolution {
                if let Some(key) = self
                    .typing
                    .objects
                    .keys()
                    .find(|k| k.fully_qualified_path.name.is_some_and(|x| x == ident))
                {
                    return Ok(KeyOrAstNode::Key(Key::TypeKey(key.clone())));
                }

                if let Some(MirDataType::Struct { identifier, .. }) = self
                    .monomorphizer
                    .generic_type_templates
                    .keys()
                    .find(|ty| match ty {
                        MirDataType::Struct { identifier, .. } => identifier
                            .fully_qualified_path
                            .name
                            .is_some_and(|x| x == ident),
                        _ => false,
                    })
                {
                    return Ok(KeyOrAstNode::Key(Key::TypeKey(identifier.clone())));
                }

                let ty = ParserDataType::from(
                    ParserInnerType::from_str(&ident)
                        .unwrap_or(ParserInnerType::Struct(ident.to_string())),
                );

                if ty.clone().is_native() {
                    let type_key = TypeKey {
                        fully_qualified_path: Arc::new(FullyQualifiedPath {
                            name: Some(ident),
                            parent: None,
                        }),
                    };
                    return Ok(KeyOrAstNode::Key(Key::TypeKey(type_key)));
                }

                let scope_ref = self.scoping.scope_or_err(current_scope)?;

                if let Some(x) = scope_ref
                    .type_mappings
                    .get(&Ustr::from(&ty.impl_name()))
                    .cloned()
                {
                    let identifier = match x {
                        MirDataType::Struct { identifier, .. } => identifier,
                        ty => TypeKey {
                            fully_qualified_path: Arc::new(FullyQualifiedPath {
                                name: Some(Ustr::from(&ParserDataType::from(ty).impl_name())),
                                parent: None,
                            }),
                        },
                    };

                    return Ok(KeyOrAstNode::Key(Key::TypeKey(identifier)));
                }

                if options.name_resolution
                    && let Some(x) = scope_ref.mappings.get(&ident).cloned()
                {
                    return Ok(KeyOrAstNode::Key(Key::VariableKey(x)));
                }
            } else if options.name_resolution {
                let scope_ref = self.scoping.scope_or_err(current_scope)?;

                if let Some(x) = scope_ref.mappings.get(&ident).cloned() {
                    return Ok(KeyOrAstNode::Key(Key::VariableKey(x)));
                }
            } else {
                break;
            }
        }

        if options.type_resolution {
            for key in self.typing.objects.keys() {
                if key.fully_qualified_path.name.is_some_and(|x| x == ident) {
                    return Ok(KeyOrAstNode::Key(Key::TypeKey(key.clone())));
                }
            }

            if self.scoping.all_time_generics.contains(&ident) {
                let type_key = TypeKey {
                    fully_qualified_path: Arc::new(FullyQualifiedPath {
                        name: Some(ident),
                        parent: None,
                    }),
                };
                return Ok(KeyOrAstNode::Key(Key::TypeKey(type_key)));
            }

            if options.name_resolution {
                for key in self.symbols.variables.keys() {
                    if key.name() == &ident {
                        return Ok(KeyOrAstNode::Key(Key::VariableKey(key.clone())));
                    }
                }
            }

            match ParserInnerType::from_str(&ident) {
                Ok(ParserInnerType::Struct(_) | ParserInnerType::StructWithGenerics { .. })
                | Err(_) => {}
                _ => {
                    let type_key = TypeKey {
                        fully_qualified_path: Arc::new(FullyQualifiedPath {
                            name: Some(ident),
                            parent: None,
                        }),
                    };
                    return Ok(KeyOrAstNode::Key(Key::TypeKey(type_key)));
                }
            }

            return Err(self
                .context
                .err_at_current(MiddleErr::Object(ident.to_string())));
        }

        if !options.name_resolution {
            let var_key = VariableKey {
                fully_qualified_path: Arc::new(FullyQualifiedPath {
                    name: Some(ident),
                    parent: None,
                }),
                shadow_counter: None,
            };

            return Ok(KeyOrAstNode::Key(Key::VariableKey(var_key)));
        }

        for key in self.symbols.variables.keys() {
            if key.name() == &ident {
                return Ok(KeyOrAstNode::Key(Key::VariableKey(key.clone())));
            }
        }

        Err(self
            .context
            .err_at_current(MiddleErr::Variable(ident.to_string())))
    }

    fn find_type_mapping(&self, scope: ScopeId, name: &Ustr) -> Option<(ScopeId, MirDataType)> {
        scope.ancestors(&self.scoping.scopes).find_map(|s| {
            let scope_ref = self.scoping.scope_or_err(s).ok()?;
            scope_ref.type_mappings.get(name).cloned().map(|ty| (s, ty))
        })
    }

    fn module_path_segments(&self, types: &[ParserDataType]) -> Result<Vec<Ustr>, MiddleErr> {
        types
            .iter()
            .map(|segment| match &segment.data_type {
                ParserInnerType::Struct(name) | ParserInnerType::DollarIdentifier(name) => {
                    Ok(Ustr::from(name.as_str()))
                }
                _ => Err(self
                    .context
                    .err_at_current(MiddleErr::Scope(segment.to_string()))),
            })
            .collect()
    }

    pub fn is_type_alias(&self, scope: ScopeId, data_type: &ParserDataType) -> bool {
        match &data_type.data_type {
            ParserInnerType::Mut(inner) => self.is_type_alias(scope, inner),
            ParserInnerType::Struct(name) => {
                self.scope_type_alias(scope, &Ustr::from(name.as_str()))
            }
            ParserInnerType::StructWithGenerics { identifier, .. } => {
                self.scope_type_alias(scope, &Ustr::from(identifier.as_str()))
            }
            ParserInnerType::Scope(types) => {
                let Some((last, prefix)) = types.split_last() else {
                    return false;
                };

                if prefix.is_empty() {
                    return self.is_type_alias(scope, last);
                }

                let Ok(path) = self.module_path_segments(prefix) else {
                    return false;
                };

                self.resolve_module_scope(scope, &path)
                    .map(|module_scope| self.is_type_alias(module_scope, last))
                    .unwrap_or(false)
            }
            _ => false,
        }
    }

    fn scope_type_alias(&self, scope: ScopeId, name: &Ustr) -> bool {
        self.find_type_mapping(scope, name).is_some_and(|(s, _)| {
            self.scoping
                .scope_or_err(s)
                .is_ok_and(|scope_ref| scope_ref.type_aliases.contains(name))
        })
    }

    #[instrument(skip_all)]
    pub fn resolve_to_data_type<'a, 'b>(
        &'a mut self,
        scope: ScopeId,
        ident: impl Into<IdentifierType<'b>>,
    ) -> Result<MirDataType, MiddleErr> {
        let from_str = |env: &Self, name: &str| {
            let parser_ty = ParserInnerType::from_str(name)
                .unwrap_or(ParserInnerType::Struct(name.to_string()));

            env.resolve_data_type(scope, &parser_ty, ResolutionOptions::typing())
        };

        let ident = ident.into();
        trace!(ident = %ident, "Resolving identifier");

        let resolved = match ident {
            IdentifierType::Ident(x) => from_str(self, &x.to_string())?,
            IdentifierType::Ustr(x) => from_str(self, x.as_str())?,
            IdentifierType::Generic(PotentialGenericTypeIdentifier::Identifier(x))
            | IdentifierType::Dollar(x) => {
                let resolved = self
                    .resolve(scope, x, ResolutionOptions::default().with_dollar())?
                    .unwrap_dollar();

                from_str(self, resolved.as_str())?
            }
            IdentifierType::Generic(PotentialGenericTypeIdentifier::Generic {
                identifier,
                generic_types,
            }) => {
                let resolved_gens: Vec<MirDataType> = generic_types
                    .iter()
                    .map(|x| self.resolve_data_type(scope, x, ResolutionOptions::typing()))
                    .collect::<Result<Vec<_>, _>>()?;

                let name_str = self
                    .resolve(
                        scope,
                        identifier,
                        ResolutionOptions::default().with_dollar(),
                    )?
                    .unwrap_dollar();

                match name_str.as_str() {
                    "ptr" if resolved_gens.len() == 1 => MirDataType::Ptr(Box::new(
                        resolved_gens
                            .into_iter()
                            .next()
                            .expect("Length already checked, unreachable"),
                    )),
                    "list" if resolved_gens.len() == 1 => MirDataType::List(Box::new(
                        resolved_gens
                            .into_iter()
                            .next()
                            .expect("Length already checked, unreachable"),
                    )),
                    _ => {
                        let resolved = self
                            .resolve(scope, name_str, ResolutionOptions::typing())?
                            .unwrap_typing();

                        MirDataType::Struct {
                            identifier: resolved,
                            generic_types: resolved_gens,
                        }
                    }
                }
            }
        };

        self.monomorphize_annotation(scope, resolved)
    }

    pub fn resolve_type_annotation(
        &mut self,
        scope: ScopeId,
        data_type: &ParserDataType,
        options: ResolutionOptions,
    ) -> Result<MirDataType, MiddleErr> {
        let resolved = self.resolve_data_type(scope, &data_type.data_type, options)?;
        self.monomorphize_annotation(scope, resolved)
    }

    pub(crate) fn type_has_generic_param(&self, ty: &MirDataType) -> bool {
        fn inner(env: &MiddleEnvironment, ty: &MirDataType) -> bool {
            match ty {
                MirDataType::Struct {
                    identifier,
                    generic_types,
                } => {
                    if generic_types.is_empty()
                        && identifier.fully_qualified_path.parent.is_none()
                        && identifier
                            .fully_qualified_path
                            .name
                            .is_some_and(|n| env.scoping.all_time_generics.contains(&n))
                    {
                        return true;
                    }

                    generic_types.iter().any(|g| inner(env, g))
                }
                MirDataType::List(x)
                | MirDataType::Ptr(x)
                | MirDataType::Option(x)
                | MirDataType::Mut(x) => inner(env, x),
                MirDataType::Tuple(xs) => xs.iter().any(|x| inner(env, x)),
                MirDataType::Result { ok, err } => inner(env, ok) || inner(env, err),
                MirDataType::Array {
                    element,
                    dimensions,
                } => inner(env, element) || dimensions.iter().any(|d| inner(env, d)),
                MirDataType::Function {
                    return_type,
                    parameters,
                }
                | MirDataType::NativeFunction {
                    return_type,
                    parameters,
                } => inner(env, return_type) || parameters.iter().any(|p| inner(env, p)),
                _ => false,
            }
        }

        inner(self, ty)
    }

    fn monomorphize_annotation(
        &mut self,
        scope: ScopeId,
        ty: MirDataType,
    ) -> Result<MirDataType, MiddleErr> {
        let is_native = matches!(ty, MirDataType::NativeFunction { .. });

        Ok(match ty {
            MirDataType::Struct {
                identifier,
                generic_types,
            } if !generic_types.is_empty() => {
                let generic_types = generic_types
                    .into_iter()
                    .map(|g| self.monomorphize_annotation(scope, g))
                    .collect::<Result<Vec<_>, _>>()?;

                let candidate = MirDataType::Struct {
                    identifier: identifier.clone(),
                    generic_types: generic_types.clone(),
                };

                if candidate.is_gen() || self.type_has_generic_param(&candidate) {
                    return Ok(candidate);
                }

                let base = MirDataType::Struct {
                    identifier,
                    generic_types: Vec::new(),
                };

                let matches_template = self
                    .monomorphizer
                    .generic_type_templates
                    .get(&base)
                    .is_some_and(|t| t.generic_params.len() == generic_types.len());

                if matches_template {
                    self.monomorphize_type(scope, base, generic_types)?
                } else {
                    candidate
                }
            }
            MirDataType::List(x) => {
                MirDataType::List(Box::new(self.monomorphize_annotation(scope, *x)?))
            }
            MirDataType::Ptr(x) => {
                MirDataType::Ptr(Box::new(self.monomorphize_annotation(scope, *x)?))
            }
            MirDataType::Option(x) => {
                MirDataType::Option(Box::new(self.monomorphize_annotation(scope, *x)?))
            }
            MirDataType::Mut(x) => {
                MirDataType::Mut(Box::new(self.monomorphize_annotation(scope, *x)?))
            }
            MirDataType::Tuple(xs) => MirDataType::Tuple(
                xs.into_iter()
                    .map(|x| self.monomorphize_annotation(scope, x))
                    .collect::<Result<_, _>>()?,
            ),
            MirDataType::Array {
                element,
                dimensions,
            } => MirDataType::Array {
                element: Box::new(self.monomorphize_annotation(scope, *element)?),
                dimensions: dimensions
                    .into_iter()
                    .map(|d| self.monomorphize_annotation(scope, d))
                    .collect::<Result<_, _>>()?,
            },
            MirDataType::Result { ok, err } => MirDataType::Result {
                ok: Box::new(self.monomorphize_annotation(scope, *ok)?),
                err: Box::new(self.monomorphize_annotation(scope, *err)?),
            },
            MirDataType::Function {
                return_type,
                parameters,
            }
            | MirDataType::NativeFunction {
                return_type,
                parameters,
            } => {
                let return_type = Box::new(self.monomorphize_annotation(scope, *return_type)?);
                let parameters = parameters
                    .into_iter()
                    .map(|p| self.monomorphize_annotation(scope, p))
                    .collect::<Result<_, _>>()?;

                if is_native {
                    MirDataType::NativeFunction {
                        return_type,
                        parameters,
                    }
                } else {
                    MirDataType::Function {
                        return_type,
                        parameters,
                    }
                }
            }
            other => other,
        })
    }

    pub fn resolve_template_type(
        &self,
        scope: ScopeId,
        data_type: &ParserDataType,
        options: ResolutionOptions,
    ) -> Result<TemplateType, MiddleErr> {
        Ok(TemplateType::from(
            &self.resolve_data_type(scope, data_type, options)?,
        ))
    }

    #[instrument(skip_all)]
    pub fn resolve_data_type_with_generics(
        &self,
        scope: ScopeId,
        data_type: &ParserDataType,
        options: ResolutionOptions,
        generic_params: &[Ustr],
    ) -> Result<MirDataType, MiddleErr> {
        if let ParserInnerType::Array {
            element,
            dimensions,
        } = &data_type.data_type
        {
            let element =
                self.resolve_data_type_with_generics(scope, element, options, generic_params)?;

            let dimensions = dimensions
                .iter()
                .map(|x| match &x.data_type {
                    ParserInnerType::Struct(name)
                        if generic_params.iter().any(|p| p.as_str() == name.as_str()) =>
                    {
                        Ok(MirDataType::Struct {
                            identifier: TypeKey {
                                fully_qualified_path: Arc::new(FullyQualifiedPath {
                                    name: Some(Ustr::from(name.as_str())),
                                    parent: None,
                                }),
                            },
                            generic_types: Vec::new(),
                        })
                    }
                    _ => self.resolve_array_dimension(scope, x, options),
                })
                .collect::<Result<_, MiddleErr>>()?;

            return Ok(MirDataType::Array {
                element: Box::new(element),
                dimensions,
            });
        }

        self.resolve_data_type(scope, &data_type.data_type, options)
    }

    pub fn resolve_data_type<'a>(
        &'a self,
        scope: ScopeId,
        data_type: impl Into<&'a ParserInnerType>,
        options: ResolutionOptions,
    ) -> Result<MirDataType, MiddleErr> {
        let data_type = data_type.into();
        trace!(data_type = %data_type, "Resolving type");

        Ok(match data_type {
            ParserInnerType::Struct(identifier) => {
                if options.type_resolution
                    && let Some((_, mapped)) =
                        self.find_type_mapping(scope, &Ustr::from(identifier.as_str()))
                {
                    return Ok(mapped);
                }

                MirDataType::Struct {
                    identifier: match self.resolve(scope, identifier, options)? {
                        Key::TypeKey(x) => x,
                        Key::VariableKey(x)
                            if options.dollar_resolution && !options.type_resolution =>
                        {
                            TypeKey {
                                fully_qualified_path: x.fully_qualified_path,
                            }
                        }
                        _ => return Err(MiddleErr::Object(identifier.to_string())),
                    },
                    generic_types: Vec::new(),
                }
            }
            ParserInnerType::StructWithGenerics {
                identifier,
                generic_types,
            } => {
                let mut resolved_gens: Vec<MirDataType> = Vec::new();

                for gen_type in generic_types {
                    resolved_gens.push(self.resolve_data_type(scope, gen_type, options)?);
                }

                let key = match self.resolve(scope, identifier, options)? {
                    Key::TypeKey(x) => x,
                    Key::VariableKey(x)
                        if options.dollar_resolution && !options.type_resolution =>
                    {
                        TypeKey {
                            fully_qualified_path: x.fully_qualified_path,
                        }
                    }
                    _ => return Err(MiddleErr::Object(identifier.to_string())),
                };

                let base_is_param = {
                    let plain = Ustr::from(identifier.as_str());
                    self.scoping.all_time_generics.contains(&plain)
                        || self
                            .scoping
                            .all_time_generics
                            .contains(&Ustr::from(format!("${identifier}").as_str()))
                };

                let dimensions_like = resolved_gens.iter().all(|g| match g {
                    MirDataType::ConstInt(_) => true,
                    MirDataType::Struct {
                        identifier,
                        generic_types,
                    } => {
                        generic_types.is_empty()
                            && identifier
                                .fully_qualified_path
                                .name
                                .is_some_and(|n| self.scoping.all_time_generics.contains(&n))
                    }
                    _ => false,
                });

                if base_is_param && dimensions_like && !resolved_gens.is_empty() {
                    return Ok(MirDataType::Array {
                        element: Box::new(MirDataType::Struct {
                            identifier: key,
                            generic_types: Vec::new(),
                        }),
                        dimensions: resolved_gens,
                    });
                }

                MirDataType::Struct {
                    identifier: key,
                    generic_types: resolved_gens,
                }
            }
            ParserInnerType::Tuple(x) => {
                let mut lst = Vec::new();

                for x in x {
                    lst.push(self.resolve_data_type(scope, x, options)?);
                }

                MirDataType::Tuple(lst)
            }
            ParserInnerType::NativeFunction {
                return_type,
                parameters,
            } => MirDataType::NativeFunction {
                return_type: Box::new(self.resolve_data_type(
                    scope,
                    return_type.as_ref(),
                    options,
                )?),
                parameters: {
                    let mut params = Vec::new();

                    for param in parameters {
                        params.push(self.resolve_data_type(scope, param, options)?);
                    }

                    params
                },
            },
            ParserInnerType::Function {
                return_type,
                parameters,
            } => MirDataType::Function {
                return_type: Box::new(self.resolve_data_type(
                    scope,
                    return_type.as_ref(),
                    options,
                )?),
                parameters: {
                    let mut params = Vec::new();

                    for param in parameters {
                        params.push(self.resolve_data_type(scope, param, options)?);
                    }

                    params
                },
            },
            ParserInnerType::Mut(x) => MirDataType::Mut(Box::new(self.resolve_data_type(
                scope,
                x.as_ref(),
                options,
            )?)),
            ParserInnerType::Paren(x) => self.resolve_data_type(scope, x.as_ref(), options)?,
            ParserInnerType::List(x) => MirDataType::List(Box::new(self.resolve_data_type(
                scope,
                x.as_ref(),
                options,
            )?)),
            ParserInnerType::Array {
                element,
                dimensions,
            } => MirDataType::Array {
                element: Box::new(self.resolve_data_type(scope, element.as_ref(), options)?),
                dimensions: dimensions
                    .iter()
                    .map(|d| self.resolve_array_dimension(scope, d, options))
                    .collect::<Result<Vec<_>, _>>()?,
            },
            ParserInnerType::Ptr(x) => MirDataType::Ptr(Box::new(self.resolve_data_type(
                scope,
                x.as_ref(),
                options,
            )?)),
            ParserInnerType::Option(x) => MirDataType::Option(Box::new(self.resolve_data_type(
                scope,
                x.as_ref(),
                options,
            )?)),
            ParserInnerType::Result { ok, err } => MirDataType::Result {
                err: Box::new(self.resolve_data_type(scope, err.as_ref(), options)?),
                ok: Box::new(self.resolve_data_type(scope, ok.as_ref(), options)?),
            },
            ParserInnerType::Scope(types) => {
                let Some((last, prefix)) = types.split_last() else {
                    return Ok(MirDataType::Null);
                };

                if prefix.is_empty() {
                    return self.resolve_data_type(scope, &last.data_type, options);
                }

                let path = self.module_path_segments(prefix)?;

                match self.resolve_module_scope(scope, &path) {
                    Ok(module_scope) => {
                        self.resolve_data_type(module_scope, &last.data_type, options)?
                    }
                    Err(MiddleErr::ScopeNotImported(_)) => {
                        self.resolve_data_type(scope, &last.data_type, options)?
                    }
                    Err(err) => return Err(err),
                }
            }
            ParserInnerType::DollarIdentifier(x) => {
                if let Some(node) = self.scoping.resolve_macro_arg(scope, &Ustr::from(x)) {
                    let AstNodeType::DataType(AstDataType { data_type }) = node.node_type.clone()
                    else {
                        return Err(self.context.err_at_current(
                            MiddleErr::CannotInferFromExpression(node.to_string()),
                        ));
                    };

                    self.resolve_data_type(scope, &data_type, options)?
                } else {
                    return Err(self.context.err_at_current(MiddleErr::MacroArg(x.clone())));
                }
            }
            x => x.into(),
        })
    }
}
