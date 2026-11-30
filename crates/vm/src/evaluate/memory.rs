use crate::{
    VM,
    error::RuntimeError,
    evaluate::instruction::VMEvaluation,
    value::{DeepClone, RuntimeValue, TerminateValue, ValueSlot},
};
use calibre_bytecode::{
    VMBlock,
    instructions::{
        memory::{VMDeref, VMRef, VMSetRef},
        variables::VMClone,
    },
};
use calibre_lir::ast::BlockId;
use tracing::instrument;

impl VMEvaluation for VMRef {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let out = match vm.get_reg_value(self.value).clone() {
            RuntimeValue::Ref(name) => RuntimeValue::Ref(name),
            RuntimeValue::RegRef { frame, reg } => RuntimeValue::RegRef { frame, reg },
            RuntimeValue::GcRef(x) => RuntimeValue::GcRef(x),
            other => RuntimeValue::GcRef(ValueSlot::new(other)),
        };

        vm.set_reg_value(self.dst, out);
        Ok(TerminateValue::None)
    }
}

impl VMEvaluation for VMDeref {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let out = vm.resolve_value_from_ref(vm.get_reg_value(self.value))?;

        vm.set_reg_value(self.dst, out);
        Ok(TerminateValue::None)
    }
}

impl VMEvaluation for VMClone {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let out = vm
            .resolve_value_from_ref(vm.get_reg_value(self.value))?
            .deep_clone(vm);

        vm.set_reg_value(self.dst, out);
        Ok(TerminateValue::None)
    }
}

impl VMEvaluation for VMSetRef {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        _block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let target = vm.get_reg_value(self.target).clone();
        let value = vm.get_reg_value(self.value).clone();

        match target {
            RuntimeValue::Ref(name) => {
                if let Some(old) = vm.variables.insert(name, value) {
                    let _ = vm.set_reg_value(self.dst, old);
                }
            }
            RuntimeValue::RegRef { frame, reg } => {
                let old = vm
                    .resolve_frame_slot(frame, reg)
                    .map(|pos| std::mem::replace(&mut vm.reg_arena[pos], value));

                if let Some(old) = old {
                    let _ = vm.set_reg_value(self.dst, old);
                }
            }
            RuntimeValue::MutexGuard(guard) => {
                let old = guard.set_value(value);
                let _ = vm.set_reg_value(self.dst, old);
            }
            RuntimeValue::GcRef(x) => {
                let old = x.replace(value);
                let _ = vm.set_reg_value(self.dst, old);
            }
            RuntimeValue::Option(Some(x)) => {
                let old = x.replace(value);
                let _ = vm.set_reg_value(self.dst, old);
            }
            x => return Err(RuntimeError::InvalidBytecode(format!("invalid ref {}", x))),
        }

        Ok(TerminateValue::None)
    }
}
