use crate::{
    VM,
    error::RuntimeError,
    evaluate::instruction::VMEvaluation,
    value::{RuntimeValue, TerminateValue},
};
use calibre_bytecode::{
    VMBlock,
    instructions::termination::{VMBranch, VMJump, VMReturn},
};
use calibre_lir::ast::BlockId;
use tracing::instrument;

impl VMEvaluation for VMJump {
    #[instrument(skip_all)]
    fn run(
        &self,
        _vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        Ok(TerminateValue::Jump(self.target))
    }
}

impl VMEvaluation for VMBranch {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let is_true = match vm.resolve_value_from_ref(vm.get_reg_value(self.cond))? {
            RuntimeValue::Bool(x) => x,
            other => {
                return Err(RuntimeError::ExpectedBoolFound {
                    found: Box::new(other),
                });
            }
        };

        if is_true {
            Ok(TerminateValue::Jump(self.then_block))
        } else {
            Ok(TerminateValue::None)
        }
    }
}

impl VMEvaluation for VMReturn {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        if let Some(reg) = &self.value {
            Ok(TerminateValue::Return(vm.get_reg_value(*reg).clone()))
        } else {
            Ok(TerminateValue::Return(RuntimeValue::Null))
        }
    }
}
