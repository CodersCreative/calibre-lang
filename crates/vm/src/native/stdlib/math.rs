use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_float},
    },
    value::RuntimeValue,
};

macro_rules! unary_math_fn {
    ($name:ident, $native:literal, $method:ident) => {
        pub struct $name;

        impl NativeFunction for $name {
            fn name(&self) -> String {
                String::from($native)
            }

            fn run(
                &self,
                env: &mut VM,
                mut args: Vec<RuntimeValue>,
            ) -> Result<RuntimeValue, RuntimeError> {
                expect_num_args(&args, &[1])?;
                let x = resolve_float(env, pop_or_null(&mut args))?;
                Ok(RuntimeValue::Float(x.$method()))
            }
        }
    };
}

unary_math_fn!(Sin, "math.sin", sin);
unary_math_fn!(Cos, "math.cos", cos);
unary_math_fn!(Tan, "math.tan", tan);
unary_math_fn!(Asin, "math.asin", asin);
unary_math_fn!(Acos, "math.acos", acos);
unary_math_fn!(Atan, "math.atan", atan);
unary_math_fn!(Exp, "math.exp", exp);
unary_math_fn!(Ln, "math.ln", ln);
unary_math_fn!(Cbrt, "math.cbrt", cbrt);

pub struct Atan2;

impl NativeFunction for Atan2 {
    fn name(&self) -> String {
        String::from("math.atan2")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;
        let x = resolve_float(env, pop_or_null(&mut args))?;
        let y = resolve_float(env, pop_or_null(&mut args))?;
        Ok(RuntimeValue::Float(y.atan2(x)))
    }
}
