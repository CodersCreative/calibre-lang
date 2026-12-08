use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_list},
    },
    value::{GcVec, RuntimeValue},
};

#[derive(Clone, Copy)]
enum Num {
    Int(i128),
    Float(f64),
}

impl Default for Num {
    fn default() -> Self {
        Num::Int(0)
    }
}

impl From<Num> for f64 {
    fn from(value: Num) -> Self {
        match value {
            Num::Int(x) => x as f64,
            Num::Float(x) => x,
        }
    }
}

impl Num {
    fn from_value(value: &RuntimeValue) -> Option<Num> {
        match value {
            RuntimeValue::Int(x) => Some(Num::Int(*x as i128)),
            RuntimeValue::UInt(x) => Some(Num::Int(*x as i128)),
            RuntimeValue::Byte(x) => Some(Num::Int(*x as i128)),
            RuntimeValue::Float(x) => Some(Num::Float(*x)),
            _ => None,
        }
    }
}

fn matrix_rows(env: &VM, matrix: &GcVec) -> Result<Vec<Vec<RuntimeValue>>, RuntimeError> {
    let mut rows = Vec::with_capacity(matrix.len());

    for row in matrix.iter() {
        let resolved = env.resolve_value(RuntimeValue::from(row))?;

        match resolved {
            RuntimeValue::List(inner) => {
                let mut values = Vec::with_capacity(inner.len());

                for item in inner.iter() {
                    values.push(env.resolve_value(RuntimeValue::from(item))?);
                }

                rows.push(values);
            }
            other => {
                return Err(RuntimeError::ExpectedNumericFound {
                    found: Box::new(other),
                });
            }
        }
    }

    Ok(rows)
}

fn check_numeric(rows: &[Vec<RuntimeValue>]) -> Result<(), RuntimeError> {
    for row in rows {
        for item in row {
            if Num::from_value(item).is_none() {
                return Err(RuntimeError::ExpectedNumericFound {
                    found: Box::new(item.clone()),
                });
            }
        }
    }

    Ok(())
}

fn uses_float(rows: &[Vec<RuntimeValue>]) -> bool {
    rows.iter().any(|row| {
        row.iter()
            .any(|item| matches!(item, RuntimeValue::Float(_)))
    })
}

fn list_to_value(rows: Vec<Vec<RuntimeValue>>) -> RuntimeValue {
    RuntimeValue::List(GcVec::new(
        rows.into_iter()
            .map(|row| RuntimeValue::List(GcVec::new(row)))
            .collect(),
    ))
}

pub struct ArrayMatmul;

impl NativeFunction for ArrayMatmul {
    fn name(&self) -> String {
        String::from("array.matmul")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let b = resolve_list(env, pop_or_null(&mut args))?;
        let a = resolve_list(env, pop_or_null(&mut args))?;

        let a_rows = matrix_rows(env, &a)?;
        let b_rows = matrix_rows(env, &b)?;

        check_numeric(&a_rows)?;
        check_numeric(&b_rows)?;

        let rows = a_rows.len();
        let inner = if rows > 0 { a_rows[0].len() } else { 0 };
        let cols = if !b_rows.is_empty() {
            b_rows[0].len()
        } else {
            0
        };

        if b_rows.len() != inner
            || a_rows.iter().any(|row| row.len() != inner)
            || b_rows.iter().any(|row| row.len() != cols)
        {
            return Err(RuntimeError::InvalidNativeFunctionCall(
                "array.matmul dimension mismatch".to_string(),
            ));
        }

        let float_mode = uses_float(&a_rows) || uses_float(&b_rows);
        let mut result: Vec<Vec<RuntimeValue>> = Vec::with_capacity(rows);

        for a_row in a_rows.iter() {
            let mut out_row = Vec::with_capacity(cols);

            for j in 0..cols {
                if float_mode {
                    let mut sum = 0.0f64;

                    for k in 0..inner {
                        let av = Num::from_value(&a_row[k]).unwrap_or_default();
                        let bv = Num::from_value(&b_rows[k][j]).unwrap_or_default();

                        sum += f64::from(av) * f64::from(bv);
                    }

                    out_row.push(RuntimeValue::Float(sum));
                } else {
                    let mut sum = 0i128;

                    for k in 0..inner {
                        let av = Num::from_value(&a_row[k]).unwrap_or_default();
                        let bv = Num::from_value(&b_rows[k][j]).unwrap_or_default();

                        match (av, bv) {
                            (Num::Int(x), Num::Int(y)) => sum += x * y,
                            _ => sum += (f64::from(av) * f64::from(bv)) as i128,
                        }
                    }

                    out_row.push(RuntimeValue::Int(sum as isize));
                }
            }

            result.push(out_row);
        }

        Ok(list_to_value(result))
    }
}

pub struct ArrayTranspose;

impl NativeFunction for ArrayTranspose {
    fn name(&self) -> String {
        String::from("array.transpose")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let matrix = resolve_list(env, pop_or_null(&mut args))?;
        let rows = matrix_rows(env, &matrix)?;

        let n_rows = rows.len();
        let n_cols = if n_rows > 0 { rows[0].len() } else { 0 };

        if rows.iter().any(|row| row.len() != n_cols) {
            return Err(RuntimeError::InvalidNativeFunctionCall(
                "array.transpose expected a rectangular matrix".to_string(),
            ));
        }

        let mut out: Vec<Vec<RuntimeValue>> =
            (0..n_cols).map(|_| Vec::with_capacity(n_rows)).collect();

        rows.into_iter().for_each(|row| {
            for j in 0..n_cols {
                out[j].push(row[j].clone());
            }
        });

        Ok(list_to_value(out))
    }
}
