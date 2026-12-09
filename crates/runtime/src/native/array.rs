use crate::{
    panic_with,
    values::{Value, list::GcList},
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
    fn from_value(value: &Value) -> Option<Num> {
        match value.clone().resolve_key().unbox_dyn() {
            Value::Int(x) => Some(Num::Int(x as i128)),
            Value::UInt(x) => Some(Num::Int(x as i128)),
            Value::Byte(x) => Some(Num::Int(x as i128)),
            Value::Float(x) => Some(Num::Float(x)),
            _ => None,
        }
    }
}

fn matrix_rows(matrix: &GcList) -> Vec<&GcList> {
    matrix
        .data
        .iter()
        .map(|row| match row.to_list() {
            Some(x) => x,
            None => panic_with("array operation expected a list of lists"),
        })
        .collect()
}

fn check_numeric(matrix: &GcList) {
    for value in matrix.data.iter() {
        let Some(row) = value.to_list() else {
            panic_with("array operation expected a list of lists");
        };

        for item in row.data.iter() {
            if Num::from_value(item).is_none() {
                panic_with("array operation expected numeric elements");
            }
        }
    }
}

fn uses_float(a: &GcList, b: &GcList) -> bool {
    let has_float = |matrix: &GcList| {
        matrix.data.iter().any(|row| {
            row.to_list().is_some_and(|row| {
                row.data
                    .iter()
                    .any(|item| matches!(item.clone().resolve_key().unbox_dyn(), Value::Float(_)))
            })
        })
    };

    has_float(a) || has_float(b)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_array_matmul(a: *mut GcList, b: *mut GcList) -> *mut GcList {
    if a.is_null() || b.is_null() {
        panic_with("array.matmul received a null matrix");
    }

    unsafe {
        let a = &*a;
        let b = &*b;

        check_numeric(a);
        check_numeric(b);

        let a_rows = matrix_rows(a);
        let b_rows = matrix_rows(b);

        let rows = a_rows.len();
        let inner = if rows > 0 { a_rows[0].data.len() } else { 0 };
        let cols = if !b_rows.is_empty() {
            b_rows[0].data.len()
        } else {
            0
        };

        if b_rows.len() != inner {
            panic_with("array.matmul dimension mismatch: a.cols != b.rows");
        }

        if a_rows.iter().any(|row| row.data.len() != inner)
            || b_rows.iter().any(|row| row.data.len() != cols)
        {
            panic_with("array.matmul expected rectangular matrices");
        }

        let float_mode = uses_float(a, b);
        let mut result: Vec<Vec<Value>> = Vec::with_capacity(rows);

        for a_row in a_rows {
            let mut out_row = Vec::with_capacity(cols);

            for j in 0..cols {
                if float_mode {
                    let mut sum = 0.0f64;

                    for k in 0..inner {
                        let av = Num::from_value(&a_row.data[k]).unwrap_or_default();
                        let bv = Num::from_value(&b_rows[k].data[j]).unwrap_or_default();

                        sum += f64::from(av) * f64::from(bv);
                    }

                    out_row.push(Value::Float(sum));
                } else {
                    let mut sum = 0i128;

                    for k in 0..inner {
                        let av = Num::from_value(&a_row.data[k]).unwrap_or_default();
                        let bv = Num::from_value(&b_rows[k].data[j]).unwrap_or_default();

                        match (av, bv) {
                            (Num::Int(x), Num::Int(y)) => sum += x * y,
                            _ => {
                                sum += (f64::from(av) * f64::from(bv)) as i128;
                            }
                        }
                    }

                    out_row.push(Value::Int(sum as i64));
                }
            }

            result.push(out_row);
        }

        let rows: Vec<Value> = result
            .into_iter()
            .map(|row| Value::List(GcList { data: row.into() }.alloc()))
            .collect();

        GcList { data: rows.into() }.alloc()
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_array_transpose(matrix: *mut GcList) -> *mut GcList {
    if matrix.is_null() {
        panic_with("array.transpose received a null matrix");
    }

    unsafe {
        let matrix = &*matrix;
        let rows = matrix_rows(matrix);
        let n_rows = rows.len();
        let n_cols = if n_rows > 0 { rows[0].data.len() } else { 0 };

        if rows.iter().any(|row| row.data.len() != n_cols) {
            panic_with("array.transpose expected a rectangular matrix");
        }

        let mut out: Vec<Vec<Value>> = (0..n_cols).map(|_| Vec::with_capacity(n_rows)).collect();

        rows.into_iter().for_each(|row| {
            for j in 0..n_cols {
                out[j].push(row.data[j].clone());
            }
        });

        let data = out
            .into_iter()
            .map(|row| Value::List(GcList { data: row.into() }.alloc()))
            .collect();

        GcList { data }.alloc()
    }
}
