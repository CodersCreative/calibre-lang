use crate::{
    VM,
    error::RuntimeError,
    native::{NativeFunction, utils::expect_num_args},
    value::RuntimeValue,
};
use ustr::Ustr;

pub struct TargetTriple;

impl NativeFunction for TargetTriple {
    fn name(&self) -> String {
        "build.target_triple".to_string()
    }

    // TODO Eventually keep a proper target triple, right now it just returns the host's triple
    fn run(&self, _env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[0])?;

        let output = std::process::Command::new("rustc")
            .arg("-vV")
            .output()
            .map_err(|error| RuntimeError::Io(error.to_string()))?;

        if !output.status.success() {
            return Err(RuntimeError::Io(
                String::from_utf8_lossy(&output.stderr).trim().to_string(),
            ));
        }

        let stdout = String::from_utf8_lossy(&output.stdout);

        let target = stdout
            .lines()
            .find_map(|line| line.strip_prefix("host: "))
            .ok_or_else(|| RuntimeError::Io("rustc output is missing the host triple".into()))?;

        Ok(RuntimeValue::Str(Ustr::from(target)))
    }
}
