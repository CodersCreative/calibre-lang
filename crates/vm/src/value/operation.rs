use crate::{
    VM,
    error::RuntimeError,
    value::{BIG_PRECISION, BIG_ROUNDING, RuntimeValue},
};
use calibre_parser::ast::{binary::BinaryOperator, comparison::ComparisonOperator};
use dumpster::sync::Gc;
use std::ops::{Add, BitAnd, BitOr, BitXor, Div, Mul, Shl, Shr, Sub};
use ustr::Ustr;

fn comparison_value_handle<T: PartialEq + PartialOrd>(
    op: &ComparisonOperator,
    left: T,
    right: T,
) -> bool {
    match op {
        ComparisonOperator::NotEqual => left != right,
        ComparisonOperator::Equal => left == right,
        ComparisonOperator::Lesser => left < right,
        ComparisonOperator::LesserEqual => left <= right,
        ComparisonOperator::Greater => left > right,
        ComparisonOperator::GreaterEqual => left >= right,
        ComparisonOperator::Spaceship => {
            unreachable!("spaceship comparisons are desugared during MIR lowering")
        }
    }
}

fn range_int_comparison(
    op: &ComparisonOperator,
    bounds: (isize, isize),
    scalar: isize,
    range_on_left: bool,
) -> RuntimeValue {
    let bound = if range_on_left {
        match op {
            ComparisonOperator::Greater | ComparisonOperator::GreaterEqual => bounds.0,
            _ => bounds.1,
        }
    } else {
        match op {
            ComparisonOperator::Lesser | ComparisonOperator::LesserEqual => bounds.0,
            _ => bounds.1,
        }
    };

    let (left, right) = if range_on_left {
        (bound, scalar)
    } else {
        (scalar, bound)
    };

    RuntimeValue::Bool(comparison_value_handle(op, left, right))
}

pub fn comparison(
    op: &ComparisonOperator,
    left: RuntimeValue,
    right: RuntimeValue,
) -> Result<RuntimeValue, RuntimeError> {
    fn eq_value(left: &RuntimeValue, right: &RuntimeValue) -> Option<bool> {
        match (left, right) {
            (RuntimeValue::Null, RuntimeValue::Null) => Some(true),
            (RuntimeValue::Bool(a), RuntimeValue::Bool(b)) => Some(a == b),
            (RuntimeValue::Big(a), RuntimeValue::Big(b)) => Some(a == b),
            (RuntimeValue::Int(a), RuntimeValue::Int(b)) => Some(a == b),
            (RuntimeValue::UInt(a), RuntimeValue::UInt(b)) => Some(a == b),
            (RuntimeValue::Byte(a), RuntimeValue::Byte(b)) => Some(a == b),
            (RuntimeValue::Int(a), RuntimeValue::UInt(b)) => {
                Some(*a >= 0 && a.cast_unsigned() == *b)
            }
            (RuntimeValue::UInt(a), RuntimeValue::Int(b)) => {
                Some(*b >= 0 && *a == b.cast_unsigned())
            }
            (RuntimeValue::UInt(a), RuntimeValue::Byte(b)) => Some(*a == *b as usize),
            (RuntimeValue::Byte(a), RuntimeValue::UInt(b)) => Some(*a as usize == *b),
            (RuntimeValue::Int(a), RuntimeValue::Byte(b)) => {
                Some(*a >= 0 && (a.cast_unsigned() as u8) == *b)
            }
            (RuntimeValue::Byte(a), RuntimeValue::Int(b)) => {
                Some(*b >= 0 && *a == (b.cast_unsigned() as u8))
            }
            (RuntimeValue::Float(a), RuntimeValue::Float(b)) => Some(a == b),
            (RuntimeValue::Char(a), RuntimeValue::Char(b)) => Some(a == b),
            (RuntimeValue::Str(a), RuntimeValue::Str(b)) => Some(a == b),
            (RuntimeValue::Enum(a_name, a_idx, _), RuntimeValue::Enum(b_name, b_idx, _)) => {
                Some(a_name == b_name && a_idx == b_idx)
            }
            (RuntimeValue::Option(a), RuntimeValue::Option(b)) => match (a, b) {
                (None, None) => Some(true),
                (Some(_), None) | (None, Some(_)) => Some(false),
                (Some(a), Some(b)) => eq_value(&a.get(), &b.get()),
            },
            (RuntimeValue::List(a), RuntimeValue::List(b)) => {
                if a.len() != b.len() {
                    return Some(false);
                }
                for (left, right) in a.iter().zip(b.iter()) {
                    if !eq_value(&left.get(), &right.get()).unwrap_or(false) {
                        return Some(false);
                    }
                }
                Some(true)
            }
            _ => None,
        }
    }

    match (left, right, op) {
        (RuntimeValue::Null, right, op) | (right, RuntimeValue::Null, op) => match op {
            ComparisonOperator::Equal => {
                Ok(RuntimeValue::Bool(matches!(right, RuntimeValue::Null)))
            }
            ComparisonOperator::NotEqual => {
                Ok(RuntimeValue::Bool(!matches!(right, RuntimeValue::Null)))
            }
            ComparisonOperator::Lesser
            | ComparisonOperator::LesserEqual
            | ComparisonOperator::Greater
            | ComparisonOperator::GreaterEqual => Ok(RuntimeValue::Bool(false)),
            ComparisonOperator::Spaceship => {
                unreachable!("spaceship comparisons are desugared during MIR lowering")
            }
        },
        (RuntimeValue::Option(a), RuntimeValue::Option(b), op) => match op {
            ComparisonOperator::Equal | ComparisonOperator::NotEqual => {
                let eq = match (a, b) {
                    (None, None) => true,
                    (Some(_), None) | (None, Some(_)) => false,
                    (Some(a), Some(b)) => eq_value(&a.get(), &b.get()).unwrap_or(false),
                };
                Ok(RuntimeValue::Bool(
                    if matches!(op, ComparisonOperator::Equal) {
                        eq
                    } else {
                        !eq
                    },
                ))
            }
            _ => Err(RuntimeError::Comparison(
                Box::new(RuntimeValue::Option(a)),
                Box::new(RuntimeValue::Option(b)),
                *op,
            )),
        },
        (RuntimeValue::Enum(a_name, a_idx, _), RuntimeValue::Enum(b_name, b_idx, _), op) => {
            match op {
                ComparisonOperator::Equal => {
                    Ok(RuntimeValue::Bool(a_name == b_name && a_idx == b_idx))
                }
                ComparisonOperator::NotEqual => {
                    Ok(RuntimeValue::Bool(a_name != b_name || a_idx != b_idx))
                }
                _ => Err(RuntimeError::Comparison(
                    Box::new(RuntimeValue::Enum(a_name, a_idx, None)),
                    Box::new(RuntimeValue::Enum(b_name, b_idx, None)),
                    *op,
                )),
            }
        }
        (RuntimeValue::List(a), RuntimeValue::List(b), op) => match op {
            ComparisonOperator::Equal => Ok(RuntimeValue::Bool(
                a.len() == b.len()
                    && a.iter()
                        .zip(b.iter())
                        .all(|(left, right)| eq_value(&left.get(), &right.get()).unwrap_or(false)),
            )),
            ComparisonOperator::NotEqual => Ok(RuntimeValue::Bool(
                a.len() != b.len()
                    || a.iter()
                        .zip(b.iter())
                        .any(|(left, right)| !eq_value(&left.get(), &right.get()).unwrap_or(false)),
            )),
            _ => Err(RuntimeError::Comparison(
                Box::new(RuntimeValue::List(a)),
                Box::new(RuntimeValue::List(b)),
                *op,
            )),
        },
        (RuntimeValue::List(a), other, op) | (other, RuntimeValue::List(a), op) => match op {
            ComparisonOperator::Equal => {
                Ok(RuntimeValue::Bool(matches!(other, RuntimeValue::List(_))))
            }
            ComparisonOperator::NotEqual => {
                Ok(RuntimeValue::Bool(!matches!(other, RuntimeValue::List(_))))
            }
            _ => Err(RuntimeError::Comparison(
                Box::new(RuntimeValue::List(a)),
                Box::new(other),
                *op,
            )),
        },
        (RuntimeValue::Range(a_from, a_to), RuntimeValue::Range(b_from, b_to), op) => Ok(
            RuntimeValue::Bool(comparison_value_handle(op, (a_from, a_to), (b_from, b_to))),
        ),
        (RuntimeValue::Range(from, to), RuntimeValue::Int(x), op) => {
            Ok(range_int_comparison(op, (from, to), x, true))
        }
        (RuntimeValue::Int(x), RuntimeValue::Range(from, to), op) => {
            Ok(range_int_comparison(op, (from, to), x, false))
        }
        (RuntimeValue::Range(from, to), RuntimeValue::UInt(x), op) => {
            Ok(range_int_comparison(op, (from, to), x as isize, true))
        }
        (RuntimeValue::UInt(x), RuntimeValue::Range(from, to), op) => {
            Ok(range_int_comparison(op, (from, to), x as isize, false))
        }
        (RuntimeValue::Range(from, to), RuntimeValue::Byte(x), op) => {
            Ok(range_int_comparison(op, (from, to), x as isize, true))
        }
        (RuntimeValue::Byte(x), RuntimeValue::Range(from, to), op) => {
            Ok(range_int_comparison(op, (from, to), x as isize, false))
        }
        (RuntimeValue::Big(x), RuntimeValue::Big(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::Int(x), RuntimeValue::Int(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::UInt(x), RuntimeValue::UInt(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::Byte(x), RuntimeValue::Byte(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::Byte(x), RuntimeValue::UInt(y), op) => Ok(RuntimeValue::Bool(
            comparison_value_handle(op, x as usize, y),
        )),
        (RuntimeValue::UInt(x), RuntimeValue::Byte(y), op) => Ok(RuntimeValue::Bool(
            comparison_value_handle(op, x, y as usize),
        )),
        (RuntimeValue::Byte(x), RuntimeValue::Int(y), op) => {
            if y < 0 {
                Ok(RuntimeValue::Bool(matches!(
                    op,
                    ComparisonOperator::Greater
                        | ComparisonOperator::GreaterEqual
                        | ComparisonOperator::NotEqual
                )))
            } else {
                Ok(RuntimeValue::Bool(comparison_value_handle(
                    op, x as isize, y,
                )))
            }
        }
        (RuntimeValue::Int(x), RuntimeValue::Byte(y), op) => {
            if x < 0 {
                Ok(RuntimeValue::Bool(matches!(
                    op,
                    ComparisonOperator::Lesser
                        | ComparisonOperator::LesserEqual
                        | ComparisonOperator::NotEqual
                )))
            } else {
                Ok(RuntimeValue::Bool(comparison_value_handle(
                    op, x, y as isize,
                )))
            }
        }
        (RuntimeValue::Int(x), RuntimeValue::UInt(y), op) => {
            if x < 0 {
                Ok(RuntimeValue::Bool(matches!(
                    op,
                    ComparisonOperator::Lesser
                        | ComparisonOperator::LesserEqual
                        | ComparisonOperator::NotEqual
                )))
            } else {
                Ok(RuntimeValue::Bool(comparison_value_handle(
                    op,
                    x.cast_unsigned(),
                    y,
                )))
            }
        }
        (RuntimeValue::UInt(x), RuntimeValue::Int(y), op) => {
            if y < 0 {
                Ok(RuntimeValue::Bool(matches!(
                    op,
                    ComparisonOperator::Greater
                        | ComparisonOperator::GreaterEqual
                        | ComparisonOperator::NotEqual
                )))
            } else {
                Ok(RuntimeValue::Bool(comparison_value_handle(
                    op,
                    x,
                    y.cast_unsigned(),
                )))
            }
        }
        (RuntimeValue::Float(x), RuntimeValue::Float(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::Bool(x), RuntimeValue::Bool(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::Char(x), RuntimeValue::Char(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::Char(x), RuntimeValue::Str(y), op) => Ok(RuntimeValue::Bool(
            comparison_value_handle(op, String::from(x), y),
        )),
        (RuntimeValue::Str(x), RuntimeValue::Str(y), op) => {
            Ok(RuntimeValue::Bool(comparison_value_handle(op, x, y)))
        }
        (RuntimeValue::Str(x), RuntimeValue::Char(y), op) => Ok(RuntimeValue::Bool(
            comparison_value_handle(op, x, String::from(y)),
        )),
        (left, right, ComparisonOperator::Equal) => Ok(RuntimeValue::Bool(matches!(
            eq_value(&left, &right),
            Some(true)
        ))),
        (left, right, ComparisonOperator::NotEqual) => Ok(RuntimeValue::Bool(!matches!(
            eq_value(&left, &right),
            Some(true)
        ))),
        (left, right, op) => Err(RuntimeError::Comparison(
            Box::new(left),
            Box::new(right),
            *op,
        )),
    }
}

macro_rules! handle_bitwise {
    ($op_trait:ident, $op:tt, $rhs:ident, $self:ident) => {
        match $self {
            RuntimeValue::Int(x) => match $rhs{
                RuntimeValue::Int(y) => Ok(RuntimeValue::Int(x $op y)),
                RuntimeValue::UInt(y) => Ok(RuntimeValue::Int(x $op (y as isize))),
                RuntimeValue::Byte(y) => Ok(RuntimeValue::Int(x $op (y as isize))),
                RuntimeValue::Bool(y) => Ok(RuntimeValue::Int(x $op y as isize)),
                _ => $self.panic_operator(&$rhs, &BinaryOperator::$op_trait),
            },
            RuntimeValue::UInt(x) => match $rhs{
                RuntimeValue::UInt(y) => Ok(RuntimeValue::UInt(x $op y)),
                RuntimeValue::Byte(y) => Ok(RuntimeValue::UInt(x $op y as usize)),
                RuntimeValue::Int(y) => Ok(RuntimeValue::Int((x as isize) $op y)),
                RuntimeValue::Bool(y) => Ok(RuntimeValue::UInt(x $op y as usize)),
                _ => $self.panic_operator(&$rhs, &BinaryOperator::$op_trait),
            },
            RuntimeValue::Byte(x) => match $rhs{
                RuntimeValue::Byte(y) => Ok(RuntimeValue::Byte(x $op y)),
                RuntimeValue::UInt(y) => Ok(RuntimeValue::UInt((x as usize) $op y)),
                RuntimeValue::Int(y) => Ok(RuntimeValue::Int((x as isize) $op y)),
                RuntimeValue::Bool(y) => Ok(RuntimeValue::UInt((x as usize) $op y as usize)),
                _ => $self.panic_operator(&$rhs, &BinaryOperator::$op_trait),
            },
            RuntimeValue::Bool(x) => match $rhs{
                RuntimeValue::Int(y) => Ok(RuntimeValue::Int((x as isize) $op y)),
                RuntimeValue::UInt(y) => Ok(RuntimeValue::UInt((x as usize) $op y)),
                RuntimeValue::Byte(y) => Ok(RuntimeValue::UInt((x as usize) $op y as usize)),
                RuntimeValue::Bool(y) => Ok(RuntimeValue::Int((x as isize) $op y as isize)),
                _ => $self.panic_operator(&$rhs, &BinaryOperator::$op_trait),
            },
            _ => $self.panic_operator(&$rhs, &BinaryOperator::$op_trait),
        }
    };
}

macro_rules! impl_bitwise {
    ($op_trait:ident, $op_fn:ident, $op:tt) => {
        impl $op_trait for RuntimeValue {
            type Output = Result<RuntimeValue, RuntimeError>;
            fn $op_fn(self, rhs: Self) -> Self::Output {
                handle_bitwise!($op_trait, $op, rhs, self)
            }
        }
    };
}

impl_bitwise!(BitXor, bitxor, ^);
impl_bitwise!(BitAnd, bitand, &);
impl_bitwise!(BitOr, bitor, |);
impl_bitwise!(Shl, shl, <<);
impl_bitwise!(Shr, shr, >>);

pub fn binary(
    vm: &mut VM,
    op: &BinaryOperator,
    left: RuntimeValue,
    right: RuntimeValue,
) -> Result<RuntimeValue, RuntimeError> {
    match (left, right) {
        (RuntimeValue::Big(x), RuntimeValue::Big(y)) => Ok(match op {
            BinaryOperator::Add => RuntimeValue::Big(x.add(&y, BIG_PRECISION, BIG_ROUNDING)),
            BinaryOperator::Sub => RuntimeValue::Big(x.sub(&y, BIG_PRECISION, BIG_ROUNDING)),
            BinaryOperator::Mul => RuntimeValue::Big(x.mul(&y, BIG_PRECISION, BIG_ROUNDING)),
            BinaryOperator::Div => RuntimeValue::Big(x.div(&y, BIG_PRECISION, BIG_ROUNDING)),
            BinaryOperator::Pow => {
                RuntimeValue::Big(x.pow(&y, BIG_PRECISION, BIG_ROUNDING, &mut vm.big_consts))
            }
            _ => return RuntimeValue::Big(x).panic_operator(&RuntimeValue::Big(y), op),
        }),
        (left, right) => Ok(match op {
            BinaryOperator::Add => left + right,
            BinaryOperator::Sub => left - right,
            BinaryOperator::Mul => left * right,
            BinaryOperator::Div => left / right,
            BinaryOperator::Pow => left.pow(right),
            BinaryOperator::Mod => left.modulus(right),
            BinaryOperator::BitXor => left ^ right,
            BinaryOperator::BitOr => left | right,
            BinaryOperator::BitAnd => match left.special_and(vm, right) {
                Ok(x) => Ok(x),
                Err((l, r)) => l & r,
            },
            BinaryOperator::Shl => match left.special_shl(vm, right) {
                Ok(x) => Ok(x),
                Err((l, r)) => l << r,
            },
            BinaryOperator::Shr => match left.special_shr(vm, right) {
                Ok(x) => Ok(x),
                Err((l, r)) => l >> r,
            },
        }?),
    }
}

impl RuntimeValue {
    pub fn panic_operator(
        &self,
        rhs: &Self,
        operator: &BinaryOperator,
    ) -> Result<RuntimeValue, RuntimeError> {
        Err(RuntimeError::Binary(
            Box::new(self.clone()),
            Box::new(rhs.clone()),
            *operator,
        ))
    }
}

macro_rules! handle_binop_numeric {
    ($op_trait:ident, $op:tt, $rhs:ident, $self:ident) => {
        match ($self, $rhs) {
            (RuntimeValue::Float(x), RuntimeValue::Float(y)) => Ok(RuntimeValue::Float(x $op y)),
            (RuntimeValue::Float(x), RuntimeValue::Int(y)) => {
                Ok(RuntimeValue::Float(x $op y as f64))
            }
            (RuntimeValue::Int(x), RuntimeValue::Float(y)) => {
                Ok(RuntimeValue::Float((x as f64) $op y))
            }
            (RuntimeValue::Float(x), RuntimeValue::UInt(y)) => {
                Ok(RuntimeValue::Float(x $op y as f64))
            }
            (RuntimeValue::Float(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::Float(x $op y as f64))
            }
            (RuntimeValue::UInt(x), RuntimeValue::Float(y)) => {
                Ok(RuntimeValue::Float((x as f64) $op y))
            }
            (RuntimeValue::Byte(x), RuntimeValue::Float(y)) => {
                Ok(RuntimeValue::Float((x as f64) $op y))
            }
            (RuntimeValue::Int(x), RuntimeValue::Int(y)) => Ok(RuntimeValue::Int(x $op y)),
            (RuntimeValue::UInt(x), RuntimeValue::UInt(y)) => Ok(RuntimeValue::UInt(x $op y)),
            (RuntimeValue::Byte(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::Byte(x $op y))
            }
            (RuntimeValue::Int(x), RuntimeValue::UInt(y)) => {
                Ok(RuntimeValue::Int(x $op y as isize))
            }
            (RuntimeValue::Int(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::Int(x $op y as isize))
            }
            (RuntimeValue::UInt(x), RuntimeValue::Int(y)) => {
                Ok(RuntimeValue::Int(x as isize $op y))
            }
            (RuntimeValue::UInt(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::UInt(x $op y as usize))
            }
            (RuntimeValue::Byte(x), RuntimeValue::UInt(y)) => {
                Ok(RuntimeValue::UInt((x as usize) $op y))
            }
            (RuntimeValue::Byte(x), RuntimeValue::Int(y)) => {
                Ok(RuntimeValue::Int(x as isize $op y))
            }
            (x, y) => x.panic_operator(&y, &BinaryOperator::$op_trait),
        }
    };
}

macro_rules! impl_binop_numeric {
    ($op_trait:ident, $op_fn:ident, $op:tt) => {
        impl $op_trait for RuntimeValue {
            type Output = Result<RuntimeValue, RuntimeError>;
            fn $op_fn(self, rhs: Self) -> Self::Output {
                handle_binop_numeric!($op_trait, $op, rhs, self)
            }
        }
    };
}

impl_binop_numeric!(Add, add, +);
impl_binop_numeric!(Sub, sub, -);
impl_binop_numeric!(Mul, mul, *);
impl_binop_numeric!(Div, div, /);

impl RuntimeValue {
    fn modulus(self, rhs: Self) -> Result<RuntimeValue, RuntimeError> {
        handle_binop_numeric!(Mul, %, rhs, self)
    }

    fn special_and(
        self,
        vm: &mut VM,
        rhs: Self,
    ) -> Result<RuntimeValue, (RuntimeValue, RuntimeValue)> {
        match self {
            Self::Char(x) => {
                let rhs_str = rhs.display(vm);
                let mut s = String::with_capacity(x.len_utf8() + rhs_str.len());
                s.push(x);
                s.push_str(&rhs_str);
                Ok(Self::Str(s))
            }
            Self::Str(x) => {
                let rhs_str = rhs.display(vm);
                let mut value = String::with_capacity(x.len() + rhs_str.len());
                value.push_str(x.as_str());
                value.push_str(&rhs_str);
                Ok(Self::Str(value))
            }
            lhs => match rhs {
                Self::Char(x) => {
                    let lhs_str = lhs.display(vm);
                    let mut s = String::with_capacity(lhs_str.len() + x.len_utf8());
                    s.push_str(&lhs_str);
                    s.push(x);
                    Ok(Self::Str(s))
                }
                Self::Str(x) => {
                    let lhs_str = lhs.display(vm);
                    let mut value = String::with_capacity(lhs_str.len() + x.len());
                    value.push_str(&lhs_str);
                    value.push_str(x.as_str());
                    Ok(Self::Str(value))
                }
                _ => Err((lhs, rhs)),
            },
        }
    }

    fn special_shr(
        self,
        _vm: &mut VM,
        rhs: Self,
    ) -> Result<RuntimeValue, (RuntimeValue, RuntimeValue)> {
        if let Self::List(data) = self {
            let mut data = data.clone();
            data.push_front(rhs.into());
            return Ok(Self::List(data));
        }

        match rhs {
            Self::Aggregate(None, data) => {
                let mut data = data.clone();
                let entries = &mut Gc::make_mut(&mut data);
                let key = Ustr::from(&entries.len().to_string());
                entries.push((key, self.into()));
                Ok(Self::Aggregate(None, data))
            }
            Self::List(data) => {
                let mut data = data.clone();
                data.push_front(self.into());
                Ok(Self::List(data))
            }
            _ => Err((self, rhs)),
        }
    }

    fn special_shl(
        self,
        _vm: &mut VM,
        rhs: Self,
    ) -> Result<RuntimeValue, (RuntimeValue, RuntimeValue)> {
        match self {
            Self::Aggregate(None, data) => {
                let mut data = data.clone();
                let entries = &mut Gc::make_mut(&mut data);
                let key = Ustr::from(&entries.len().to_string());
                entries.push((key, rhs.into()));
                Ok(Self::Aggregate(None, data))
            }
            Self::List(data) => {
                let mut data = data.clone();
                data.push_back(rhs.into());
                Ok(Self::List(data))
            }
            _ => Err((self, rhs)),
        }
    }

    fn pow(self, rhs: Self) -> Result<RuntimeValue, RuntimeError> {
        match (self, rhs) {
            (RuntimeValue::Int(x), RuntimeValue::Int(y)) => {
                if y < 0 {
                    Ok(RuntimeValue::Float((x as f64).powf(y as f64)))
                } else {
                    Ok(RuntimeValue::Int(
                        x.saturating_pow(y.cast_unsigned() as u32),
                    ))
                }
            }
            (RuntimeValue::Int(x), RuntimeValue::UInt(y)) => {
                Ok(RuntimeValue::Int(x.saturating_pow(y as u32)))
            }
            (RuntimeValue::Int(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::Int(x.saturating_pow(y as u32)))
            }
            (RuntimeValue::Int(x), RuntimeValue::Float(y)) => {
                Ok(RuntimeValue::Int((x as f64).powf(y) as isize))
            }
            (RuntimeValue::UInt(x), RuntimeValue::UInt(y)) => {
                Ok(RuntimeValue::UInt(x.saturating_pow(y as u32)))
            }
            (RuntimeValue::UInt(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::UInt(x.saturating_pow(y as u32)))
            }
            (RuntimeValue::UInt(x), RuntimeValue::Int(y)) => {
                if y < 0 {
                    Ok(RuntimeValue::Float((x as f64).powf(y as f64)))
                } else {
                    Ok(RuntimeValue::UInt(
                        x.saturating_pow(y.cast_unsigned() as u32),
                    ))
                }
            }
            (RuntimeValue::UInt(x), RuntimeValue::Float(y)) => {
                Ok(RuntimeValue::UInt((x as f64).powf(y) as usize))
            }
            (RuntimeValue::Float(x), RuntimeValue::Float(y)) => Ok(RuntimeValue::Float(x.powf(y))),
            (RuntimeValue::Float(x), RuntimeValue::Int(y)) => {
                Ok(RuntimeValue::Float(x.powf(y as f64)))
            }
            (RuntimeValue::Float(x), RuntimeValue::UInt(y)) => {
                Ok(RuntimeValue::Float(x.powf(y as f64)))
            }
            (RuntimeValue::Float(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::Float(x.powf(y as f64)))
            }
            (RuntimeValue::Byte(x), RuntimeValue::Byte(y)) => {
                Ok(RuntimeValue::Byte(x.pow(y as u32)))
            }
            (RuntimeValue::Byte(x), RuntimeValue::UInt(y)) => {
                Ok(RuntimeValue::UInt((x as usize).pow(y as u32)))
            }
            (RuntimeValue::Byte(x), RuntimeValue::Int(y)) => {
                if y < 0 {
                    Ok(RuntimeValue::Float((x as f64).powf(y as f64)))
                } else {
                    Ok(RuntimeValue::UInt(
                        (x as usize).pow(y.cast_unsigned() as u32),
                    ))
                }
            }
            (RuntimeValue::Byte(x), RuntimeValue::Float(y)) => {
                Ok(RuntimeValue::Float((x as f64).powf(y)))
            }
            (lhs, rhs) => lhs.panic_operator(&rhs, &BinaryOperator::Pow),
        }
    }
}
