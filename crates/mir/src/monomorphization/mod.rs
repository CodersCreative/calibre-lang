use crate::{
    MirRenamable, MirRenameState,
    ast::types::{MirDataType, TemplateType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::{FullyQualifiedPath, ScopeId},
    symbols::{
        MiddleOverload, TypeKey, VariableKey,
        resolve::{Key, ResolutionOptions},
    },
    translate::MirLowering,
    typing::{MiddleImplMember, MiddleTypeDefType},
};
use calibre_parser::{
    Span,
    ast::{
        Substitutable,
        idents::{PotentialDollarIdentifier, PotentialGenericTypeIdentifier},
        nodes::{
            AstNode, AstNodeType, VarType,
            declaration::AstDeclaration,
            functions::{AstCall, AstFunction, FunctionHeader},
            scopes::AstScopeDef,
            types::{AstType, TypeDefType},
        },
        types::ParserDataType,
    },
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::{str::FromStr, sync::Arc};
use ustr::{Ustr, UstrSet};

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TypeTemplate {
    pub generic_params: Vec<Ustr>,
    pub type_def: TypeDefType,
    pub object_type: Option<MiddleTypeDefType>,
    pub impls: Vec<AstNode>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Monomorphizer {
    pub generic_type_templates: FxHashMap<MirDataType, TypeTemplate>,
    pub generic_fn_templates: FxHashMap<VariableKey, (Vec<Ustr>, FunctionHeader, AstNode)>,

    pub functions: FxHashMap<(VariableKey, Vec<MirDataType>), VariableKey>,
    pub types: FxHashMap<(MirDataType, Vec<MirDataType>), MirDataType>,
    pub type_origins: FxHashMap<TypeKey, (MirDataType, Vec<MirDataType>)>,

    #[serde(skip)]
    pub awaiting_lowering: Vec<(AstNode, ScopeId)>,
}

impl Monomorphizer {
    pub fn function_template_key(&self, key: &VariableKey) -> Option<&VariableKey> {
        self.generic_fn_templates
            .get_key_value(key)
            .map(|(key, _)| key)
            .or_else(|| {
                self.generic_fn_templates
                    .keys()
                    .find(|candidate| candidate.fully_qualified_path == key.fully_qualified_path)
            })
    }

    pub fn function_template(
        &self,
        key: &VariableKey,
    ) -> Option<&(Vec<Ustr>, FunctionHeader, AstNode)> {
        let template_key = self.function_template_key(key)?;
        self.generic_fn_templates.get(template_key)
    }

    pub fn rename(&mut self, state: &mut MirRenameState) {
        let generic_fn_templates = std::mem::take(&mut self.generic_fn_templates);
        for (mut key, template) in generic_fn_templates {
            key.rename(state);
            self.generic_fn_templates.entry(key).or_insert(template);
        }

        let generic_type_templates = std::mem::take(&mut self.generic_type_templates);
        for (mut key, mut template) in generic_type_templates {
            key.rename(state);

            if let Some(object_type) = &mut template.object_type {
                object_type.rename(state);
            }

            self.generic_type_templates.entry(key).or_insert(template);
        }

        let functions = std::mem::take(&mut self.functions);
        for ((mut key, mut args), mut value) in functions {
            key.rename(state);
            for arg in &mut args {
                arg.rename(state);
            }
            value.rename(state);
            self.functions.entry((key, args)).or_insert(value);
        }

        let types = std::mem::take(&mut self.types);
        for ((mut key, mut args), mut value) in types {
            key.rename(state);
            for arg in &mut args {
                arg.rename(state);
            }
            value.rename(state);
            self.types.entry((key, args)).or_insert(value);
        }

        let type_origins = std::mem::take(&mut self.type_origins);
        for (mut key, (mut original, mut args)) in type_origins {
            key.rename(state);
            original.rename(state);
            for arg in &mut args {
                arg.rename(state);
            }
            self.type_origins.entry(key).or_insert((original, args));
        }
    }

    pub fn append(&mut self, other: Self) {
        for (key, value) in other.generic_fn_templates {
            self.generic_fn_templates.entry(key).or_insert(value);
        }

        for (key, value) in other.generic_type_templates {
            self.generic_type_templates.entry(key).or_insert(value);
        }

        for (key, value) in other.functions {
            self.functions.entry(key).or_insert(value);
        }

        for (key, value) in other.types {
            self.types.entry(key).or_insert(value);
        }

        for (key, value) in other.type_origins {
            self.type_origins.entry(key).or_insert(value);
        }

        self.awaiting_lowering.extend(other.awaiting_lowering);
    }
}

fn mangle_name(base: &str, concrete_args: &[MirDataType]) -> String {
    format!(
        "{}_{}",
        base,
        concrete_args
            .iter()
            .map(|x| x.to_string())
            .collect::<Vec<String>>()
            .join("_")
    )
}

pub fn monomorphized_type_key(
    original_type: &MirDataType,
    concrete_args: &[MirDataType],
) -> MirDataType {
    let name = mangle_name(&original_type.impl_name(), concrete_args);

    let parent = original_type
        .get_struct()
        .and_then(|(identifier, _)| identifier.fully_qualified_path.parent.clone());

    MirDataType::Struct {
        identifier: TypeKey {
            fully_qualified_path: Arc::new(FullyQualifiedPath {
                name: Some(Ustr::from(&name)),
                parent,
            }),
        },
    }
}

fn is_function_impl_member(node: &AstNode) -> bool {
    match &node.node_type {
        AstNodeType::VariableDeclaration(AstDeclaration { value, .. }) => value.is_callable(),
        AstNodeType::Tag(tag) => tag.nodes.iter().any(is_function_impl_member),
        _ => false,
    }
}

impl MiddleEnvironment {
    pub fn generic_form(&self, ty: &MirDataType) -> MirDataType {
        MirDataType::from(&self.generic_form_template(&TemplateType::from(ty)))
    }

    fn generic_form_template(&self, ty: &TemplateType) -> TemplateType {
        match ty {
            TemplateType::Struct {
                identifier,
                generic_types,
            } if generic_types.is_empty() => {
                if let Some((
                    MirDataType::Struct {
                        identifier: original_id,
                        ..
                    },
                    args,
                )) = self.monomorphizer.type_origins.get(identifier)
                {
                    return TemplateType::Struct {
                        identifier: original_id.clone(),
                        generic_types: args
                            .iter()
                            .map(|arg| TemplateType::from(&self.generic_form(arg)))
                            .collect(),
                    };
                }

                ty.clone()
            }
            TemplateType::Struct {
                identifier,
                generic_types,
            } => TemplateType::Struct {
                identifier: identifier.clone(),
                generic_types: generic_types
                    .iter()
                    .map(|x| self.generic_form_template(x))
                    .collect(),
            },
            TemplateType::Tuple(items) => TemplateType::Tuple(
                items
                    .iter()
                    .map(|x| self.generic_form_template(x))
                    .collect(),
            ),
            TemplateType::List(inner) => {
                TemplateType::List(Box::new(self.generic_form_template(inner)))
            }
            TemplateType::Array {
                element,
                dimensions,
            } => TemplateType::Array {
                element: Box::new(self.generic_form_template(element)),
                dimensions: dimensions
                    .iter()
                    .map(|x| self.generic_form_template(x))
                    .collect(),
            },
            TemplateType::ConstInt(v) => TemplateType::ConstInt(*v),
            TemplateType::Ptr(inner) => {
                TemplateType::Ptr(Box::new(self.generic_form_template(inner)))
            }
            TemplateType::Option(inner) => {
                TemplateType::Option(Box::new(self.generic_form_template(inner)))
            }
            TemplateType::Result { ok, err } => TemplateType::Result {
                ok: Box::new(self.generic_form_template(ok)),
                err: Box::new(self.generic_form_template(err)),
            },
            TemplateType::Function {
                return_type,
                parameters,
            }
            | TemplateType::NativeFunction {
                return_type,
                parameters,
            } => {
                let return_type = Box::new(self.generic_form_template(return_type));
                let parameters = parameters
                    .iter()
                    .map(|x| self.generic_form_template(x))
                    .collect();

                if matches!(ty, TemplateType::NativeFunction { .. }) {
                    TemplateType::NativeFunction {
                        return_type,
                        parameters,
                    }
                } else {
                    TemplateType::Function {
                        return_type,
                        parameters,
                    }
                }
            }
            TemplateType::Mut(inner) => {
                TemplateType::Mut(Box::new(self.generic_form_template(inner)))
            }
            other => other.clone(),
        }
    }

    pub fn loose_eq(&self, a: &MirDataType, b: &MirDataType) -> bool {
        let generics = &self.scoping.all_time_generics;
        self.generic_form(a)
            .loose_eq_with_generics(&self.generic_form(b), generics)
    }

    pub fn template_form(&self, ty: &MirDataType) -> TemplateType {
        TemplateType::from(&self.generic_form(ty))
    }

    pub fn find_impl_member(
        &self,
        ty: &MirDataType,
        member: impl AsRef<str>,
    ) -> Option<&MiddleImplMember> {
        self.typing
            .find_impl_member(&self.template_form(ty), member.as_ref())
    }

    pub fn find_impl_member_with_subst(
        &self,
        ty: &MirDataType,
        member: impl AsRef<str>,
    ) -> Option<(&MiddleImplMember, FxHashMap<String, MirDataType>)> {
        self.typing
            .find_impl_member_with_subst(&self.template_form(ty), member.as_ref())
    }

    pub fn monomorphize_overload(
        &mut self,
        scope: ScopeId,
        overload: &MiddleOverload,
        arg_types: Vec<MirDataType>,
        expected_return: Option<&MirDataType>,
    ) -> Result<VariableKey, MiddleErr> {
        let concrete_args = self.infer_concrete_type_args_template(
            &overload.generic_params,
            &overload.parameters,
            &overload.return_type,
            &arg_types,
            expected_return,
        )?;

        let key = self.monomorphize_function(scope, overload.func.clone(), concrete_args)?;
        Ok(key)
    }

    pub fn infer_concrete_type_args(
        &mut self,
        scope: ScopeId,
        generic_params: &[Ustr],
        param_types: &[MirDataType],
        return_type: &MirDataType,
        arg_types: &[MirDataType],
        expected_return: Option<&MirDataType>,
    ) -> Result<Vec<MirDataType>, MiddleErr> {
        let mut subst = FxHashMap::default();

        for (param, arg) in param_types.iter().zip(arg_types.iter()) {
            self.unify_types(scope, param, arg, generic_params, &mut subst)?;
        }

        if let Some(expected) = expected_return {
            let mut expected_subst = subst.clone();

            if self
                .unify_types(
                    scope,
                    return_type,
                    expected,
                    generic_params,
                    &mut expected_subst,
                )
                .is_ok()
            {
                subst = expected_subst;
            }
        }

        Ok(generic_params
            .iter()
            .map(|param| {
                subst
                    .get(param.as_str())
                    .cloned()
                    .unwrap_or(MirDataType::Dynamic)
            })
            .collect())
    }

    pub fn infer_concrete_type_args_template(
        &mut self,
        generic_params: &[Ustr],
        param_types: &[TemplateType],
        return_type: &TemplateType,
        arg_types: &[MirDataType],
        expected_return: Option<&MirDataType>,
    ) -> Result<Vec<MirDataType>, MiddleErr> {
        let mut subst = FxHashMap::default();

        for (param, arg) in param_types.iter().zip(arg_types.iter()) {
            let concrete = self.template_form(arg);
            param
                .unify(&concrete, generic_params, &mut subst)
                .map_err(MiddleErr::Object)?;
        }

        if let Some(expected) = expected_return {
            let expected = self.template_form(expected);
            let mut expected_subst = subst.clone();

            if return_type
                .unify(&expected, generic_params, &mut expected_subst)
                .is_ok()
            {
                subst = expected_subst;
            }
        }

        Ok(generic_params
            .iter()
            .map(|param| {
                subst
                    .get(param.as_str())
                    .cloned()
                    .unwrap_or(MirDataType::Dynamic)
            })
            .collect())
    }

    pub(crate) fn unify_types(
        &mut self,
        _scope: ScopeId,
        pattern: &MirDataType,
        concrete: &MirDataType,
        generic_params: &[Ustr],
        subst: &mut FxHashMap<String, MirDataType>,
    ) -> Result<(), MiddleErr> {
        let generic_param_set: UstrSet = generic_params.iter().cloned().collect();

        match pattern {
            MirDataType::Struct { identifier } => {
                let name = identifier.fully_qualified_path.name.unwrap_or_default();

                if generic_param_set.contains(&name) {
                    if concrete.is_dyn() {
                        return Ok(());
                    }

                    if let Some(existing) = subst.get(name.as_str()) {
                        if existing != concrete {
                            return Err(MiddleErr::Object(format!(
                                "Type parameter {} has conflicting types: {} and {}",
                                name, existing, concrete
                            )));
                        }
                    } else {
                        subst.insert(name.to_string(), concrete.clone());
                    }

                    return Ok(());
                }
            }
            MirDataType::Template(template) => {
                if let TemplateType::Struct {
                    identifier,
                    generic_types,
                } = template.as_ref()
                {
                    let concrete_args: Vec<MirDataType> = match concrete {
                        MirDataType::Template(concrete_template) => {
                            match concrete_template.as_ref() {
                                TemplateType::Struct {
                                    identifier: concrete_id,
                                    generic_types: concrete_gens,
                                } if concrete_id == identifier => {
                                    concrete_gens.iter().map(MirDataType::from).collect()
                                }
                                _ => Vec::new(),
                            }
                        }
                        MirDataType::Struct {
                            identifier: concrete_id,
                        } if concrete_id == identifier => Vec::new(),
                        _ => Vec::new(),
                    };

                    for (g1, g2) in generic_types.iter().zip(concrete_args.iter()) {
                        self.unify_types(
                            _scope,
                            &MirDataType::from(g1),
                            g2,
                            generic_params,
                            subst,
                        )?;
                    }
                }
            }
            MirDataType::List(inner) => {
                if let MirDataType::List(concrete_inner) = concrete {
                    self.unify_types(_scope, inner, concrete_inner, generic_params, subst)?;
                }
            }
            MirDataType::Tuple(items) => {
                if let MirDataType::Tuple(concrete_items) = concrete {
                    for (i1, i2) in items.iter().zip(concrete_items.iter()) {
                        self.unify_types(_scope, i1, i2, generic_params, subst)?;
                    }
                }
            }
            MirDataType::Function {
                return_type,
                parameters,
            } => {
                if let MirDataType::Function {
                    return_type: concrete_ret,
                    parameters: concrete_params,
                } = concrete
                {
                    self.unify_types(_scope, return_type, concrete_ret, generic_params, subst)?;
                    for (p1, p2) in parameters.iter().zip(concrete_params.iter()) {
                        self.unify_types(_scope, p1, p2, generic_params, subst)?;
                    }
                }
            }
            MirDataType::Option(inner) => {
                if let MirDataType::Option(concrete_inner) = concrete {
                    self.unify_types(_scope, inner, concrete_inner, generic_params, subst)?;
                }
            }
            MirDataType::Result { ok, err } => {
                if let MirDataType::Result {
                    ok: concrete_ok,
                    err: concrete_err,
                } = concrete
                {
                    self.unify_types(_scope, ok, concrete_ok, generic_params, subst)?;
                    self.unify_types(_scope, err, concrete_err, generic_params, subst)?;
                }
            }
            MirDataType::Mut(inner) => {
                if let MirDataType::Mut(concrete_inner) = concrete {
                    self.unify_types(_scope, inner, concrete_inner, generic_params, subst)?;
                }
            }
            MirDataType::Array {
                element,
                dimensions,
            } => {
                if let MirDataType::Array {
                    element: concrete_element,
                    dimensions: concrete_dimensions,
                } = concrete
                {
                    self.unify_types(_scope, element, concrete_element, generic_params, subst)?;

                    for (d1, d2) in dimensions.iter().zip(concrete_dimensions.iter()) {
                        self.unify_types(_scope, d1, d2, generic_params, subst)?;
                    }
                }
            }
            MirDataType::ConstInt(a) => {
                if concrete != &MirDataType::ConstInt(*a) {
                    return Err(MiddleErr::Object(format!(
                        "Array dimension mismatch: expected {}, found {}",
                        a, concrete
                    )));
                }
            }
            MirDataType::Ptr(inner) => {
                if let MirDataType::Ptr(concrete_inner) = concrete {
                    self.unify_types(_scope, inner, concrete_inner, generic_params, subst)?;
                }
            }
            MirDataType::NativeFunction {
                return_type,
                parameters,
            } => {
                if let MirDataType::NativeFunction {
                    return_type: concrete_ret,
                    parameters: concrete_params,
                } = concrete
                {
                    self.unify_types(_scope, return_type, concrete_ret, generic_params, subst)?;
                    for (p1, p2) in parameters.iter().zip(concrete_params.iter()) {
                        self.unify_types(_scope, p1, p2, generic_params, subst)?;
                    }
                }
            }
            _ => {
                if pattern != concrete {
                    // TODO Handle types not matching
                }
            }
        }

        Ok(())
    }

    pub fn monomorphize_native_call(
        &mut self,
        call: &AstCall,
        scope: ScopeId,
        span: Span,
        caller_name: VariableKey,
        expected_return: Option<&MirDataType>,
    ) -> Result<Option<VariableKey>, MiddleErr> {
        let Some(native_name) = self.symbols.native_name_for(&caller_name) else {
            return Ok(None);
        };

        let Ok(function) = GenericNativeSpec::from_str(native_name.as_str()) else {
            return Ok(None);
        };

        let explicit_types: Vec<&ParserDataType> = match &call.caller.node_type {
            AstNodeType::Identifier(ident) => match &ident.value {
                PotentialGenericTypeIdentifier::Generic { generic_types, .. } => {
                    generic_types.iter().collect()
                }
                _ => call.generic_types.iter().collect(),
            },
            _ => call.generic_types.iter().collect(),
        };

        let concrete_args = if !explicit_types.is_empty() {
            let types = explicit_types
                .iter()
                .map(|ty| self.resolve_data_type(scope, *ty, ResolutionOptions::typing()))
                .collect::<Result<Vec<_>, _>>()?;

            if types.len() != function.generics.len() {
                return Err(MiddleErr::NativeGenericSignature {
                    name: native_name.to_string(),
                    expected: function.generics.len(),
                    found: types.len(),
                });
            }

            types
        } else {
            let types = call
                .args
                .iter()
                .map(|arg| {
                    arg.get_node()
                        .type_of(self, scope, span)
                        .unwrap_or(MirDataType::Dynamic)
                })
                .collect::<Vec<_>>();

            self.infer_concrete_type_args(
                scope,
                &function.generics,
                &function.parameters,
                &function.return_type,
                &types,
                expected_return,
            )?
            .into_iter()
            .enumerate()
            .map(|(i, ty)| {
                if matches!(&ty, MirDataType::Struct { identifier }
                    if identifier.fully_qualified_path.name.is_some_and(|x| x == function.generics[i]))
                {
                    MirDataType::Dynamic
                } else {
                    ty
                }
            })
            .collect::<Vec<_>>()
        };

        if concrete_args
            .iter()
            .all(|ty| matches!(ty, MirDataType::Dynamic))
            || concrete_args
                .iter()
                .any(|ty| ty.contains_generic(&self.scoping))
        {
            return Ok(None);
        }

        self.monomorphize_native(
            scope,
            caller_name,
            native_name.as_str(),
            &function,
            concrete_args,
        )
        .map(Some)
    }

    pub fn monomorphize_native(
        &mut self,
        scope: ScopeId,
        original_key: VariableKey,
        native_name: &str,
        spec: &GenericNativeSpec,
        concrete_args: Vec<MirDataType>,
    ) -> Result<VariableKey, MiddleErr> {
        let cache_key: (VariableKey, Vec<MirDataType>) =
            (original_key.clone(), concrete_args.clone());

        if let Some(cached) = self.monomorphizer.functions.get(&cache_key) {
            return Ok(cached.clone());
        }

        let subst: FxHashMap<String, MirDataType> = spec
            .generics
            .iter()
            .zip(concrete_args.iter())
            .map(|(param, concrete)| (param.to_string(), concrete.clone()))
            .collect();

        let parameters = spec
            .parameters
            .iter()
            .map(|p| p.substitute(&subst))
            .collect::<Vec<_>>();

        let return_type = spec.return_type.substitute(&subst);

        let base_name = original_key.name();
        let name = Ustr::from(&mangle_name(base_name.as_str(), &concrete_args));

        let original_scope = self
            .symbols
            .variables
            .get(&original_key)
            .map(|x| x.scope)
            .unwrap_or(scope);

        let data_type = MirDataType::NativeFunction {
            return_type: Box::new(return_type),
            parameters,
        };

        let key = self.register_variable(original_scope, name, data_type, VarType::Constant)?;

        let mangled = Ustr::from(key.name().as_str());

        self.symbols
            .native_mappings
            .insert(mangled, Key::VariableKey(key.clone()));

        self.symbols
            .native_aliases
            .insert(mangled, Ustr::from(native_name));

        self.monomorphizer.functions.insert(cache_key, key.clone());

        Ok(key)
    }

    pub fn monomorphize_function(
        &mut self,
        scope: ScopeId,
        original_key: VariableKey,
        concrete_args: Vec<MirDataType>,
    ) -> Result<VariableKey, MiddleErr> {
        let cache_key: (VariableKey, Vec<MirDataType>) =
            (original_key.clone(), concrete_args.clone());

        if let Some(cached) = self.monomorphizer.functions.get(&cache_key) {
            return Ok(cached.clone());
        }

        let mono_key = self.instantiate_function(scope, original_key, &concrete_args)?;
        self.monomorphizer
            .functions
            .insert(cache_key, mono_key.clone());

        Ok(mono_key)
    }

    fn instantiate_function(
        &mut self,
        scope: ScopeId,
        original_key: VariableKey,
        concrete_args: &[MirDataType],
    ) -> Result<VariableKey, MiddleErr> {
        let template_key = self
            .monomorphizer
            .function_template_key(&original_key)
            .cloned()
            .ok_or_else(|| MiddleErr::Variable("Generic function not found".to_string()))?;

        let (generic_params, header, body) = self
            .monomorphizer
            .generic_fn_templates
            .get(&template_key)
            .cloned()
            .ok_or_else(|| MiddleErr::Variable("Generic function not found".to_string()))?;

        let subst = generic_params
            .iter()
            .zip(concrete_args.iter())
            .map(|(param, concrete)| {
                (
                    param.as_str().to_string(),
                    ParserDataType::from(concrete.clone()),
                )
            })
            .collect();

        let base_name = original_key.name();
        let name = Ustr::from(&mangle_name(base_name.as_str(), concrete_args));

        let span = body.span;

        let original_scope = self
            .symbols
            .variables
            .get(&template_key)
            .map(|x| x.scope)
            .unwrap_or(scope);

        let header = header.substitute(&subst);

        let data_type = header.type_of(self, original_scope, span).ok_or_else(|| {
            self.context
                .err_at_span(span, MiddleErr::CannotInferFromExpression(body.to_string()))
        })?;

        let key =
            self.register_variable(original_scope, name, data_type.clone(), VarType::Constant)?;

        let substituted_body = body.substitute(&subst);

        let const_decls: Vec<AstNode> = generic_params
            .iter()
            .zip(concrete_args.iter())
            .filter_map(|(param, concrete)| match concrete {
                MirDataType::ConstInt(v) => Some(AstNode::var_decl(
                    span,
                    PotentialDollarIdentifier::new(span, param.as_str()),
                    VarType::Constant,
                    AstNode::int(span, v.to_string()),
                    ParserDataType::auto(span),
                )),
                _ => None,
            })
            .collect();

        let substituted_body = if const_decls.is_empty() {
            substituted_body
        } else {
            match substituted_body.node_type {
                AstNodeType::ScopeDeclaration(mut scope) => {
                    scope.body = const_decls.into_iter().chain(scope.body).collect();
                    AstNode::new(substituted_body.span, AstNodeType::ScopeDeclaration(scope))
                }
                _ => AstNode::new(
                    substituted_body.span,
                    AstNodeType::ScopeDeclaration(AstScopeDef {
                        body: {
                            let mut stmts = const_decls;
                            stmts.push(substituted_body);
                            stmts
                        },
                        named: None,
                        create_new_scope: true,
                        is_temp: false,
                        is_function_body: true,
                        define: false,
                    }),
                ),
            }
        };

        self.process_parameter_defaults(scope, &header, key.clone());

        let func = AstFunction {
            header,
            body: Box::new(substituted_body),
        };

        let node = AstNode::new(
            span,
            AstNodeType::VariableDeclaration(AstDeclaration {
                var_type: VarType::Constant,
                identifier: PotentialDollarIdentifier::new(span, name),
                value: Box::new(AstNode::new(span, AstNodeType::FunctionDeclaration(func))),
                data_type: ParserDataType::from(data_type),
                declared: true,
            }),
        );

        self.monomorphizer
            .awaiting_lowering
            .push((node, original_scope));

        Ok(key)
    }

    pub(crate) fn add_type_template(
        &mut self,
        name: MirDataType,
        generic_params: Vec<Ustr>,
        type_def: TypeDefType,
    ) -> bool {
        if generic_params.is_empty() {
            return false;
        }

        self.monomorphizer
            .generic_type_templates
            .entry(name)
            .or_insert(TypeTemplate {
                generic_params,
                type_def,
                object_type: None,
                impls: Vec::new(),
            });

        true
    }

    pub(crate) fn set_type_template_object(
        &mut self,
        name: &MirDataType,
        object_type: MiddleTypeDefType,
    ) {
        if let Some(template) = self.monomorphizer.generic_type_templates.get_mut(name) {
            template.object_type = Some(object_type);
        }
    }

    pub(crate) fn add_function_template(
        &mut self,
        scope: ScopeId,
        name: VariableKey,
        header: &AstFunction,
        mut generic_params: Vec<Ustr>,
    ) -> bool {
        for param in self.scoping.generic_param_stack.iter().flatten() {
            if !generic_params.contains(param) {
                generic_params.push(*param);
            }
        }

        let generics: Vec<Ustr> = header
            .header
            .generics
            .0
            .iter()
            .filter_map(|generic| {
                self.resolve(scope, generic, ResolutionOptions::default().with_dollar())
                    .ok()
                    .map(|key| key.unwrap_dollar())
            })
            .collect();

        for param in generics {
            if !generic_params.contains(&param) {
                generic_params.push(param);
            }
        }

        if generic_params.is_empty() {
            return false;
        }

        self.monomorphizer
            .generic_fn_templates
            .entry(name)
            .and_modify(|(existing_params, _, _)| {
                for param in &generic_params {
                    if !existing_params.contains(param) {
                        existing_params.push(*param);
                    }
                }
            })
            .or_insert((
                generic_params,
                header.header.clone(),
                (*header.body).clone(),
            ));

        true
    }
}

impl MiddleEnvironment {
    pub fn monomorphize_type_impls(
        &mut self,
        scope: ScopeId,
        original_type: MirDataType,
        concrete_args: Vec<MirDataType>,
    ) -> Result<(), MiddleErr> {
        let (generic_params, impls) = {
            let template = self
                .monomorphizer
                .generic_type_templates
                .get(&original_type)
                .ok_or_else(|| MiddleErr::Variable("Type template not found".to_string()))?;
            (template.generic_params.clone(), template.impls.clone())
        };

        let subst = generic_params
            .iter()
            .zip(concrete_args.iter())
            .map(|(param, concrete)| {
                (
                    param.as_str().to_string(),
                    ParserDataType::from(concrete.clone()),
                )
            })
            .collect();

        let scope = match &original_type {
            MirDataType::Struct { identifier } => {
                self.typing.objects.get(identifier).map(|x| x.scope)
            }
            _ => None,
        }
        .unwrap_or(scope);

        for node in impls {
            let span = node.span;
            let AstNodeType::ImplDeclaration(mut implementation) =
                node.substitute(&subst).node_type
            else {
                continue;
            };

            implementation
                .variables
                .retain(|member| !is_function_impl_member(member));

            if !implementation.variables.is_empty() {
                self.monomorphizer.awaiting_lowering.push((
                    AstNode::new(span, AstNodeType::ImplDeclaration(implementation)),
                    scope,
                ));
            }
        }

        Ok(())
    }

    pub fn monomorphize_type(
        &mut self,
        scope: ScopeId,
        original_type: MirDataType,
        concrete_args: Vec<MirDataType>,
    ) -> Result<MirDataType, MiddleErr> {
        let cache_key = (original_type.clone(), concrete_args.clone());

        if let Some(cached) = self.monomorphizer.types.get(&cache_key) {
            return Ok(cached.clone());
        }

        let template = self
            .monomorphizer
            .generic_type_templates
            .get(&original_type)
            .ok_or_else(|| MiddleErr::Variable("Type template not found".to_string()))?;

        let subst = template
            .generic_params
            .iter()
            .zip(concrete_args.iter())
            .map(|(param, concrete)| {
                (
                    param.as_str().to_string(),
                    ParserDataType::from(concrete.clone()),
                )
            })
            .collect();

        let type_key = monomorphized_type_key(&original_type, &concrete_args);

        let mono_name = match &type_key {
            MirDataType::Struct { identifier } => identifier
                .fully_qualified_path
                .name
                .map(|x| x.to_string())
                .unwrap_or_default(),
            _ => String::new(),
        };

        // TODO Find a way to get the original type span
        let span = self.context.current_span();

        let type_node = AstNode::new(
            span,
            AstNodeType::TypeDeclaration(AstType {
                identifier: PotentialGenericTypeIdentifier::Identifier(
                    PotentialDollarIdentifier::new(span, Ustr::from(&mono_name)),
                ),
                object: template.type_def.clone().substitute(&subst),
            }),
        );

        let type_scope = match &original_type {
            MirDataType::Struct { identifier } => {
                self.typing.objects.get(identifier).map(|x| x.scope)
            }
            _ => None,
        }
        .unwrap_or(scope);

        self.monomorphizer
            .awaiting_lowering
            .push((type_node, type_scope));

        if let MirDataType::Struct {
            identifier: instantiated_id,
            ..
        } = &type_key
        {
            self.monomorphizer.type_origins.insert(
                instantiated_id.clone(),
                (original_type.clone(), concrete_args.clone()),
            );
        }

        self.monomorphizer.types.insert(cache_key, type_key.clone());

        self.monomorphize_type_impls(scope, original_type, concrete_args)?;

        Ok(type_key)
    }
}

#[derive(Debug, Clone)]
pub struct GenericNativeSpec {
    pub generics: Vec<Ustr>,
    pub parameters: Vec<MirDataType>,
    pub return_type: MirDataType,
}

impl FromStr for GenericNativeSpec {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        fn generic(name: &str) -> MirDataType {
            MirDataType::Struct {
                identifier: TypeKey {
                    fully_qualified_path: FullyQualifiedPath::combine(None, Ustr::from(name)),
                },
            }
        }

        fn function(
            generics: &[&str],
            parameters: Vec<MirDataType>,
            return_type: MirDataType,
        ) -> Result<GenericNativeSpec, ()> {
            Ok(GenericNativeSpec {
                generics: generics.iter().map(|x| Ustr::from(x)).collect(),
                parameters,
                return_type,
            })
        }

        match s {
            "ok" => function(
                &["E", "O"],
                vec![generic("O")],
                MirDataType::result(generic("O"), generic("E")),
            ),
            "err" => function(
                &["E", "O"],
                vec![generic("E")],
                MirDataType::result(generic("O"), generic("E")),
            ),
            "some" => function(
                &["T"],
                vec![generic("T")],
                MirDataType::option(generic("T")),
            ),

            "list.raw_remove" => function(
                &["T"],
                vec![
                    MirDataType::mutable(MirDataType::list(generic("T"))),
                    MirDataType::UInt,
                ],
                MirDataType::option(generic("T")),
            ),
            "list.raw_insert" => function(
                &["T"],
                vec![
                    MirDataType::mutable(MirDataType::list(generic("T"))),
                    MirDataType::Int,
                    generic("T"),
                ],
                MirDataType::Bool,
            ),
            "list.raw_push" => function(
                &["T"],
                vec![
                    MirDataType::mutable(MirDataType::list(generic("T"))),
                    generic("T"),
                ],
                MirDataType::Null,
            ),
            "list.raw_push_front" => function(
                &["T"],
                vec![
                    MirDataType::mutable(MirDataType::list(generic("T"))),
                    generic("T"),
                ],
                MirDataType::Null,
            ),
            "list.raw_pop_front" => function(
                &["T"],
                vec![MirDataType::mutable(MirDataType::list(generic("T")))],
                MirDataType::option(generic("T")),
            ),
            "array.matmul" => function(
                &["T", "R", "K", "C"],
                vec![
                    MirDataType::Array {
                        element: Box::new(generic("T")),
                        dimensions: vec![generic("R"), generic("K")],
                    },
                    MirDataType::Array {
                        element: Box::new(generic("T")),
                        dimensions: vec![generic("K"), generic("C")],
                    },
                ],
                MirDataType::Array {
                    element: Box::new(generic("T")),
                    dimensions: vec![generic("R"), generic("C")],
                },
            ),
            "array.transpose" => function(
                &["T", "R", "C"],
                vec![MirDataType::Array {
                    element: Box::new(generic("T")),
                    dimensions: vec![generic("R"), generic("C")],
                }],
                MirDataType::Array {
                    element: Box::new(generic("T")),
                    dimensions: vec![generic("C"), generic("R")],
                },
            ),

            "async.mutex_new" => function(&["T"], vec![generic("T")], MirDataType::Host),
            "async.mutex_set" => function(
                &["T"],
                vec![MirDataType::Host, generic("T")],
                MirDataType::Null,
            ),
            "async.mutex_with" => function(
                &["T", "U"],
                vec![
                    MirDataType::Host,
                    MirDataType::Function {
                        return_type: Box::new(generic("U")),
                        parameters: vec![generic("T")],
                    },
                ],
                generic("U"),
            ),
            "async.channel_send" => function(
                &["T"],
                vec![MirDataType::Host, generic("T")],
                MirDataType::Bool,
            ),
            "async.channel_get" => function(
                &["T"],
                vec![MirDataType::Host, MirDataType::UInt],
                MirDataType::option(generic("T")),
            ),

            "context.raw_with_value" => function(
                &["T"],
                vec![MirDataType::Host, MirDataType::Str, generic("T")],
                MirDataType::Host,
            ),
            "context.raw_value" => function(
                &["T"],
                vec![MirDataType::Host, MirDataType::Str],
                MirDataType::option(generic("T")),
            ),

            "collections.hashmap_new" => function(
                &["T"],
                vec![MirDataType::list(generic("T"))],
                MirDataType::Host,
            ),
            "collections.hashmap_set" => function(
                &["K", "V"],
                vec![MirDataType::Host, generic("K"), generic("V")],
                MirDataType::Null,
            ),
            "collections.hashmap_get" => function(
                &["K", "V"],
                vec![MirDataType::Host, generic("K")],
                MirDataType::option(generic("V")),
            ),
            "collections.hashmap_remove" => function(
                &["K", "V"],
                vec![MirDataType::Host, generic("K")],
                MirDataType::option(generic("V")),
            ),
            "collections.hashmap_contains" => function(
                &["K"],
                vec![MirDataType::Host, generic("K")],
                MirDataType::Bool,
            ),
            "collections.hashmap_keys" => function(
                &["K"],
                vec![MirDataType::Host],
                MirDataType::list(generic("K")),
            ),
            "collections.hashmap_values" => function(
                &["V"],
                vec![MirDataType::Host],
                MirDataType::list(generic("V")),
            ),
            "collections.hashmap_entries" => function(
                &["K", "V"],
                vec![MirDataType::Host],
                MirDataType::list(MirDataType::Tuple(vec![generic("K"), generic("V")])),
            ),
            "collections.hashset_new" => function(
                &["T"],
                vec![MirDataType::list(generic("T"))],
                MirDataType::Host,
            ),
            "collections.hashset_add" => function(
                &["T"],
                vec![MirDataType::Host, generic("T")],
                MirDataType::Bool,
            ),
            "collections.hashset_remove" => function(
                &["T"],
                vec![MirDataType::Host, generic("T")],
                MirDataType::Bool,
            ),
            "collections.hashset_contains" => function(
                &["T"],
                vec![MirDataType::Host, generic("T")],
                MirDataType::Bool,
            ),
            "collections.hashset_values" => function(
                &["T"],
                vec![MirDataType::Host],
                MirDataType::list(generic("T")),
            ),

            "process.raw_exec" => function(
                &["T"],
                vec![MirDataType::Dynamic.clone()],
                MirDataType::result(generic("T"), MirDataType::Str),
            ),
            "fs.path_file_type" => function(&["T"], vec![MirDataType::Host], generic("T")),
            "fs.metadata_file_type" => function(&["T"], vec![MirDataType::Host], generic("T")),
            "fs.direntry_file_type" => function(
                &["T"],
                vec![MirDataType::Host],
                MirDataType::result(generic("T"), MirDataType::Str),
            ),

            _ => Err(()),
        }
    }
}
