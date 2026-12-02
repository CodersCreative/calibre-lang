use crate::{VM, error::RuntimeError, evaluate::instruction::VMEvaluation, value::TerminateValue};
use calibre_bytecode::{VMBlock, instructions::registers::VMCopy};
use calibre_lir::ast::BlockId;
use tracing::instrument;

impl VMEvaluation for VMCopy {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        self.run_inner(vm);
        Ok(TerminateValue::None)
    }

    fn run_inner(&self, vm: &mut VM) {
        if self.src == self.dst {
            return;
        }

        let value = vm.get_reg_value(self.src).clone();
        vm.set_reg_value(self.dst, value);
    }
}
