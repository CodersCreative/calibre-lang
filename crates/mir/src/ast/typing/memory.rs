use crate::{
    ast::{MirClone, MirDrop, MirMove, MirMut, MirSpawn, types::MirDataType, typing::MirTypable},
    environment::MiddleEnvironment,
    scoping::ScopeId,
    symbols::resolve::ResolutionOptions,
};
use calibre_parser::Span;

impl MirTypable for MirMove {
    fn mir_type_of(
        &self,
        env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        env.symbols
            .variables
            .get(&self.identifier)
            .map(|x| x.data_type.unwrap_all_muts().clone())
    }
}

impl MirTypable for MirClone {
    fn mir_type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        Some(
            self.value
                .mir_type_of(env, scope, span)?
                .unwrap_all_muts()
                .clone(),
        )
    }
}

impl MirTypable for MirSpawn {
    fn mir_type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        Some(MirDataType::Struct {
            identifier: env
                .resolve(scope, &"WaitGroup", ResolutionOptions::typing())
                .ok()?
                .unwrap_typing(),
            generic_types: Vec::new(),
        })
    }
}

impl MirTypable for MirMut {
    fn mir_type_of(
        &self,
        env: &mut MiddleEnvironment,
        scope: ScopeId,
        span: Span,
    ) -> Option<MirDataType> {
        Some(MirDataType::Mut(Box::new(
            self.value
                .mir_type_of(env, scope, span)?
                .unwrap_all_muts()
                .clone(),
        )))
    }
}

impl MirTypable for MirDrop {
    fn mir_type_of(
        &self,
        _env: &mut MiddleEnvironment,
        _scope: ScopeId,
        _span: Span,
    ) -> Option<MirDataType> {
        None
    }
}
