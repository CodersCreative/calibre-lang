use crate::{
    VM,
    error::RuntimeError,
    evaluate::instruction::VMEvaluation,
    value::{RuntimeValue, TerminateValue},
};
use calibre_bytecode::{
    VMBlock,
    instructions::variables::{VMDropVar, VMLoadVar, VMLoadVarRef, VMMoveVar, VMStoreVar},
};
use calibre_lir::ast::BlockId;
use tracing::instrument;

impl VMEvaluation for VMDropVar {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let name = vm.local_variable(block, self.name)?;

        if let Some(reg) = vm.current_var_slot(name) {
            let val = vm.take_reg_value(reg);
            vm.drop_runtime_value(val);
        } else if let Some(val) = vm.variables.remove(name) {
            vm.drop_runtime_value(val);
        }

        Ok(TerminateValue::None)
    }
}

impl VMEvaluation for VMLoadVar {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let name = vm.local_variable(block, self.name)?;

        if let Some(reg) = vm.current_var_slot(name) {
            let value = vm.get_reg_value(reg).clone();
            vm.set_reg_value(self.dst, value);
        } else if let Some(value) = vm.get_value(name) {
            vm.set_reg_value(self.dst, value);
        }

        Ok(TerminateValue::None)
    }
}

impl VMEvaluation for VMMoveVar {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let name = vm.local_variable(block, self.name)?;

        if let Some(reg) = vm.current_var_slot(name) {
            let value = vm.take_reg_value(reg);
            vm.set_reg_value(self.dst, value);
        } else if let Some(value) = vm.remove_value(name) {
            vm.set_reg_value(self.dst, value);
        }

        Ok(TerminateValue::None)
    }
}

impl VMEvaluation for VMStoreVar {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let name = vm.local_variable(block, self.name)?.clone();
        let stored = vm.get_reg_value(self.src).clone();

        if let Some(reg) = vm.current_var_slot(&name) {
            let current = vm.get_reg_value(reg).clone();

            let frame = vm.current_frame();

            let is_alias = (frame.alias_slots.contains(&reg) || frame.mut_slots.contains(&reg))
                && !stored.is_ref_like()
                && matches!(
                    current,
                    RuntimeValue::RegRef { .. } | RuntimeValue::Ref(_) | RuntimeValue::GcRef(_)
                );

            let old = if is_alias {
                vm.write_alias_target(&current, stored)
            } else {
                Some(vm.replace_reg_value(reg, stored))
            };

            if let Some(old) = old
                && let Some(dst) = &self.dst
            {
                vm.set_reg_value(*dst, old);
            }
        } else {
            let old = vm.variables.insert(name, stored);

            if let Some(old) = old
                && let Some(dst) = &self.dst
            {
                vm.set_reg_value(*dst, old);
            }
        }

        Ok(TerminateValue::None)
    }
}

impl VMEvaluation for VMLoadVarRef {
    #[instrument(skip_all)]
    fn run(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        _ip: u32,
        _prev_block: Option<BlockId>,
    ) -> Result<TerminateValue, RuntimeError> {
        let name = vm.local_variable(block, self.name)?;

        if let Some(reg) = vm.current_var_slot(name) {
            match vm.get_reg_value(reg) {
                RuntimeValue::RegRef { frame, reg: inner } => {
                    vm.set_reg_value(
                        self.dst,
                        RuntimeValue::RegRef {
                            frame: *frame,
                            reg: *inner,
                        },
                    );
                }
                RuntimeValue::Ref(inner) => {
                    vm.set_reg_value(self.dst, RuntimeValue::Ref(inner.clone()));
                }
                _ => {
                    let frame = vm.current_frame().id;
                    vm.pin_frame(frame);
                    vm.set_reg_value(self.dst, RuntimeValue::RegRef { frame, reg });
                }
            }
        } else if let Some(RuntimeValue::RegRef { frame, reg }) = vm.variables.get(name) {
            vm.set_reg_value(
                self.dst,
                RuntimeValue::RegRef {
                    frame: *frame,
                    reg: *reg,
                },
            );
        } else {
            vm.set_reg_value(self.dst, RuntimeValue::Ref(name.clone()));
        }

        Ok(TerminateValue::None)
    }
}
