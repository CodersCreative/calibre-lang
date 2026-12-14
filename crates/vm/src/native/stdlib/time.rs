use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, now_unix_ms},
    },
    value::RuntimeValue,
};

pub struct UnixNow;

impl NativeFunction for UnixNow {
    fn name(&self) -> String {
        String::from("time.unix_now")
    }

    fn run(&self, _env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[0])?;

        let time = now_unix_ms();

        Ok(RuntimeValue::UInt(time as usize))
    }
}
