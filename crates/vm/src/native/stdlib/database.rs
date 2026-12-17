use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_host, resolve_str},
    },
    value::{GcMap, GcVec, RuntimeValue, ValueSlot},
};
use calibre_lir::TypeKey;
use calibre_parser::ast::{
    ObjectMap,
    types::{ParserDataType, ParserInnerType},
};
use rusqlite::{Connection, params_from_iter, types::Value as SqliteValue};
use std::sync::Arc;
use ustr::Ustr;
use wasm_sync::Mutex;

const VARIANT_NULL: usize = 0;
const VARIANT_BOOL: usize = 1;
const VARIANT_INT: usize = 2;
const VARIANT_UINT: usize = 3;
const VARIANT_FLOAT: usize = 4;
const VARIANT_STR: usize = 5;
const VARIANT_BYTES: usize = 6;

#[derive(Debug)]
pub struct SqliteConnection(pub Option<Connection>);

impl std::hash::Hash for SqliteConnection {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        match self.0.as_ref().and_then(|conn| conn.path()) {
            Some(path) => path.hash(state),
            None => 0.hash(state),
        }
    }
}

impl RuntimeValue {
    pub fn from_sqlite(key: TypeKey, value: SqliteValue) -> RuntimeValue {
        match value {
            SqliteValue::Null => RuntimeValue::enum_value(key, VARIANT_NULL, None),
            SqliteValue::Integer(value) => {
                RuntimeValue::enum_value(key, VARIANT_INT, Some(RuntimeValue::Int(value as isize)))
            }
            SqliteValue::Real(value) => {
                RuntimeValue::enum_value(key, VARIANT_FLOAT, Some(RuntimeValue::Float(value)))
            }
            SqliteValue::Text(value) => RuntimeValue::enum_value(
                key,
                VARIANT_STR,
                Some(RuntimeValue::Str(Ustr::from(&value))),
            ),
            SqliteValue::Blob(value) => RuntimeValue::enum_value(
                key,
                VARIANT_BYTES,
                Some(RuntimeValue::List(GcVec::new(
                    value.into_iter().map(RuntimeValue::Byte).collect(),
                ))),
            ),
        }
    }

    pub fn to_sqlite(self, env: &VM) -> Result<SqliteValue, RuntimeError> {
        let value = env.resolve_value(self)?;

        if let RuntimeValue::Enum(_, variant, payload) = value {
            let payload = payload.map(|slot| slot.get().clone());

            return Ok(match variant {
                VARIANT_NULL => SqliteValue::Null,
                VARIANT_BOOL => match payload {
                    Some(RuntimeValue::Bool(value)) => {
                        SqliteValue::Integer(if value { 1 } else { 0 })
                    }
                    _ => return Err(sql_param_error()),
                },
                VARIANT_INT => match payload {
                    Some(RuntimeValue::Int(value)) => SqliteValue::Integer(value as i64),
                    _ => return Err(sql_param_error()),
                },
                VARIANT_UINT => match payload {
                    Some(RuntimeValue::UInt(value)) => {
                        SqliteValue::Integer(value.min(i64::MAX as usize) as i64)
                    }
                    _ => return Err(sql_param_error()),
                },
                VARIANT_FLOAT => match payload {
                    Some(RuntimeValue::Float(value)) => SqliteValue::Real(value),
                    _ => return Err(sql_param_error()),
                },
                VARIANT_STR => match payload {
                    Some(RuntimeValue::Str(value)) => SqliteValue::Text(value.to_string()),
                    _ => return Err(sql_param_error()),
                },
                VARIANT_BYTES => match payload {
                    Some(RuntimeValue::List(bytes)) => match bytes.get_bytes() {
                        Ok(bytes) => SqliteValue::Blob(bytes),
                        Err(_) => return Err(sql_param_error()),
                    },
                    _ => return Err(sql_param_error()),
                },
                _ => return Err(sql_param_error()),
            });
        }

        Ok(match value {
            RuntimeValue::Null => SqliteValue::Null,
            RuntimeValue::Bool(value) => SqliteValue::Integer(if value { 1 } else { 0 }),
            RuntimeValue::Int(value) => SqliteValue::Integer(value as i64),
            RuntimeValue::UInt(value) => SqliteValue::Integer(value.min(i64::MAX as usize) as i64),
            RuntimeValue::Byte(value) => SqliteValue::Integer(value as i64),
            RuntimeValue::Float(value) => SqliteValue::Real(value),
            RuntimeValue::Char(value) => SqliteValue::Text(value.to_string()),
            RuntimeValue::Str(value) => SqliteValue::Text(value.to_string()),
            _ => return Err(sql_param_error()),
        })
    }
}

fn sql_param_error() -> RuntimeError {
    RuntimeError::InvalidNativeFunctionCall(
        "expected a std::database::sql SqlValue parameter".to_string(),
    )
}

fn resolve_params(env: &VM, value: RuntimeValue) -> Result<Vec<SqliteValue>, RuntimeError> {
    let value = env.resolve_value(value)?;

    let RuntimeValue::List(params) = value else {
        return Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::List(Box::new(ParserDataType::auto(
                calibre_parser::Span::default(),
            ))),
        });
    };

    params
        .0
        .iter()
        .map(|x| RuntimeValue::from(x).to_sqlite(env))
        .collect::<Result<_, RuntimeError>>()
}

fn resolve_sql_value(
    env: &VM,
    proto: RuntimeValue,
    params: &RuntimeValue,
) -> Result<TypeKey, RuntimeError> {
    if let Some(key) = proto.get_enum_type_key(env) {
        return Ok(key);
    }

    if let Ok(RuntimeValue::List(list)) = env.resolve_value(params.clone()) {
        for param in list.0.iter() {
            if let Some(key) = RuntimeValue::from(param).get_enum_type_key(env) {
                return Ok(key);
            }
        }
    }

    Err(RuntimeError::InvalidNativeFunctionCall(
        "sqlite driver requires a SqlValue prototype argument".to_string(),
    ))
}

fn sql_cell_value(env: &VM, value: RuntimeValue) -> Result<RuntimeValue, RuntimeError> {
    let value = env.resolve_value(value)?;

    if let RuntimeValue::Enum(_, variant, payload) = value {
        return Ok(match (variant, payload) {
            (VARIANT_NULL, _) => RuntimeValue::Null,
            (_, Some(payload)) => RuntimeValue::from(payload),
            _ => RuntimeValue::Null,
        });
    }

    Ok(value)
}

fn sql_list_values(env: &VM, value: RuntimeValue) -> Result<Vec<RuntimeValue>, RuntimeError> {
    match env.resolve_value(value)? {
        RuntimeValue::List(list) => Ok(list
            .0
            .iter()
            .map(RuntimeValue::from)
            .collect()),
        _ => Ok(Vec::new()),
    }
}

fn sql_row_object(
    env: &VM,
    names: RuntimeValue,
    row: RuntimeValue,
) -> Result<RuntimeValue, RuntimeError> {
    let names = sql_list_values(env, names)?;
    let cells = sql_list_values(env, row)?;
    
    let len = names.len().min(cells.len());
    let mut fields = Vec::with_capacity(len);

    for index in 0..len {
        let name = match names[index].clone() {
            RuntimeValue::Str(name) => name,
            _ => Ustr::from(&format!("column_{index}")),
        };

        fields.push((name, sql_cell_value(env, cells[index].clone())?));
    }

    Ok(RuntimeValue::Aggregate(
        None,
        Arc::new(GcMap::new(ObjectMap(fields))),
    ))
}

pub struct SqlRowValue;

impl NativeFunction for SqlRowValue {
    fn name(&self) -> String {
        String::from("database.sql_row_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let row = pop_or_null(&mut args);
        let names = pop_or_null(&mut args);

        sql_row_object(env, names, row)
    }
}

fn sql_column(name: String, type_name: String) -> RuntimeValue {
    RuntimeValue::Aggregate(
        None,
        Arc::new(GcMap::new(ObjectMap(vec![
            (Ustr::from("name"), RuntimeValue::Str(Ustr::from(&name))),
            (
                Ustr::from("type_name"),
                RuntimeValue::Str(Ustr::from(&type_name)),
            ),
        ]))),
    )
}

fn sql_result(
    key: TypeKey,
    columns: Vec<(String, String)>,
    rows: Vec<Vec<RuntimeValue>>,
    affected_rows: u64,
    last_insert_id: i64,
) -> RuntimeValue {
    let last_insert_id = if last_insert_id == 0 {
        RuntimeValue::Option(None)
    } else {
        RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::enum_value(
            key,
            VARIANT_INT,
            Some(RuntimeValue::Int(last_insert_id as isize)),
        ))))
    };

    RuntimeValue::Aggregate(
        None,
        Arc::new(GcMap::new(ObjectMap(vec![
            (
                Ustr::from("columns"),
                RuntimeValue::List(GcVec::new(
                    columns
                        .into_iter()
                        .map(|(name, type_name)| sql_column(name, type_name))
                        .collect(),
                )),
            ),
            (
                Ustr::from("rows"),
                RuntimeValue::List(GcVec::new(
                    rows.into_iter()
                        .map(|row| RuntimeValue::List(GcVec::new(row)))
                        .collect(),
                )),
            ),
            (
                Ustr::from("affected_rows"),
                RuntimeValue::UInt(affected_rows as usize),
            ),
            (Ustr::from("last_insert_id"), last_insert_id),
        ]))),
    )
}

fn with_sqlite_connection<R>(
    host: crate::value::Host,
    f: impl FnOnce(&mut Connection) -> Result<R, RuntimeError>,
) -> Result<R, RuntimeError> {
    let mut guard = host.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

    let conn = guard
        .as_any_mut()
        .downcast_mut::<SqliteConnection>()
        .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(RuntimeValue::Null),
            target_type: ParserInnerType::Host,
        })?
        .0
        .as_mut()
        .ok_or_else(|| {
            RuntimeError::InvalidNativeFunctionCall("sqlite connection is closed".to_string())
        })?;

    f(conn)
}

pub struct SqliteConnect;

impl NativeFunction for SqliteConnect {
    fn name(&self) -> String {
        String::from("database.sqlite_connect")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_str(env, pop_or_null(&mut args))?;

        match Connection::open(value.as_str()) {
            Ok(conn) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::Host(Arc::new(Mutex::new(SqliteConnection(Some(conn))))),
            )))),
            Err(e) => Ok(RuntimeValue::err(e.to_string())),
        }
    }
}

pub struct SqliteClose;

impl NativeFunction for SqliteClose {
    fn name(&self) -> String {
        String::from("database.sqlite_close")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let host = resolve_host(env, pop_or_null(&mut args))?;

        let mut guard = host.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

        let conn = guard
            .as_any_mut()
            .downcast_mut::<SqliteConnection>()
            .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(RuntimeValue::Null),
                target_type: ParserInnerType::Host,
            })?
            .0
            .take();

        match conn {
            Some(conn) => match conn.close() {
                Ok(()) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
                Err((_, e)) => Ok(RuntimeValue::err(e.to_string())),
            },
            None => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
        }
    }
}

pub struct SqliteExecute;

impl NativeFunction for SqliteExecute {
    fn name(&self) -> String {
        String::from("database.sqlite_execute")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[4])?;

        let proto = pop_or_null(&mut args);
        let params = pop_or_null(&mut args);
        let sql = resolve_str(env, pop_or_null(&mut args))?;
        let host = resolve_host(env, pop_or_null(&mut args))?;

        let key = resolve_sql_value(env, proto, &params)?;
        let values = resolve_params(env, params)?;

        let result = with_sqlite_connection(host, |conn| {
            match conn.execute(sql.as_str(), params_from_iter(values)) {
                Ok(affected) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(sql_result(
                    key,
                    Vec::new(),
                    Vec::new(),
                    affected as u64,
                    conn.last_insert_rowid(),
                ))))),
                Err(e) => Ok(RuntimeValue::err(e.to_string())),
            }
        })?;

        Ok(result)
    }
}

pub struct SqliteQuery;

impl NativeFunction for SqliteQuery {
    fn name(&self) -> String {
        String::from("database.sqlite_query")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[4])?;

        let proto = pop_or_null(&mut args);
        let params = pop_or_null(&mut args);
        let sql = resolve_str(env, pop_or_null(&mut args))?;
        let host = resolve_host(env, pop_or_null(&mut args))?;

        let key = resolve_sql_value(env, proto, &params)?;
        let values = resolve_params(env, params)?;

        with_sqlite_connection(host, |conn| {
            let mut stmt = match conn.prepare(sql.as_str()) {
                Ok(stmt) => stmt,
                Err(e) => return Ok(RuntimeValue::err(e.to_string())),
            };

            let columns: Vec<(String, String)> = stmt
                .columns()
                .map(|col| {
                    (
                        col.name().to_string(),
                        col.decl_type().unwrap_or("").to_string(),
                    )
                })
                .collect();

            let mut rows = Vec::new();

            let iter = match stmt.query_map(params_from_iter(values), |row| {
                let mut cells = Vec::with_capacity(columns.len());

                for i in 0..columns.len() {
                    cells.push(RuntimeValue::from_sqlite(
                        key.clone(),
                        row.get::<_, SqliteValue>(i)?,
                    ));
                }

                Ok(cells)
            }) {
                Ok(iter) => iter,
                Err(e) => return Ok(RuntimeValue::err(e.to_string())),
            };

            for row in iter {
                match row {
                    Ok(cells) => rows.push(cells),
                    Err(e) => return Ok(RuntimeValue::err(e.to_string())),
                }
            }

            drop(stmt);

            Ok(RuntimeValue::Result(Ok(ValueSlot::new(sql_result(
                key,
                columns,
                rows,
                0,
                conn.last_insert_rowid(),
            )))))
        })
    }
}
