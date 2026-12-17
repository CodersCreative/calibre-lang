use crate::{
    registry::{self, RuntimeFieldInfo, RuntimeTypeInfo, RuntimeTypeKind},
    values::{
        Value, ValueTag, aggregate::GcAggregate, enums::calibre_option_none, host::GcHost,
        json::typed_aggregate, string::GcString,
    },
};
use rusqlite::{Connection, params_from_iter, types::Value as SqliteValue};
use std::hash::{Hash, Hasher};

const VARIANT_NULL: i64 = 0;
const VARIANT_BOOL: i64 = 1;
const VARIANT_INT: i64 = 2;
const VARIANT_UINT: i64 = 3;
const VARIANT_FLOAT: i64 = 4;
const VARIANT_STR: i64 = 5;
const VARIANT_BYTES: i64 = 6;

#[derive(Debug)]
pub struct SqliteConnection(pub Option<Connection>);

impl Hash for SqliteConnection {
    fn hash<H: Hasher>(&self, state: &mut H) {
        match self.0.as_ref().and_then(|conn| conn.path()) {
            Some(path) => path.hash(state),
            None => 0u64.hash(state),
        }
    }
}

impl From<SqliteValue> for Value {
    fn from(value: SqliteValue) -> Self {
        match value {
            SqliteValue::Null => Value::enum_value(VARIANT_NULL, Value::Null),
            SqliteValue::Integer(v) => Value::enum_value(VARIANT_INT, Value::Int(v)),
            SqliteValue::Real(v) => Value::enum_value(VARIANT_FLOAT, Value::Float(v)),
            SqliteValue::Text(v) => Value::enum_value(VARIANT_STR, Value::string(v)),
            SqliteValue::Blob(v) => Value::enum_value(
                VARIANT_BYTES,
                Value::list(v.into_iter().map(Value::Byte).collect()),
            ),
        }
    }
}

impl Value {
    fn enum_to_sqlite(&self, variant: i64) -> Option<SqliteValue> {
        Some(match variant {
            VARIANT_NULL => SqliteValue::Null,
            VARIANT_BOOL => match self {
                Value::Bool(b) => SqliteValue::Integer(if *b { 1 } else { 0 }),
                _ => return None,
            },
            VARIANT_INT => match self {
                Value::Int(i) => SqliteValue::Integer(*i),
                _ => return None,
            },
            VARIANT_UINT => match self {
                Value::UInt(u) => SqliteValue::Integer((*u).min(i64::MAX as u64) as i64),
                _ => return None,
            },
            VARIANT_FLOAT => match self {
                Value::Float(f) => SqliteValue::Real(*f),
                _ => return None,
            },
            VARIANT_STR => SqliteValue::Text(self.get_string()?),
            VARIANT_BYTES => SqliteValue::Blob(self.get_bytes()?),
            _ => return None,
        })
    }

    pub fn to_sqlite(self) -> Option<SqliteValue> {
        let value = self.unbox_dyn().resolve_key();

        if let Value::Enum(agg) = value
            && !agg.is_null()
        {
            let data = unsafe { &(*agg).data };
            let variant = match data.first() {
                Some(Value::Int(i)) => *i,
                Some(Value::UInt(u)) => *u as i64,
                _ => return None,
            };
            let payload = data.get(1).cloned().unwrap_or(Value::Null);
            return payload.enum_to_sqlite(variant);
        }

        Some(match value {
            Value::Null => SqliteValue::Null,
            Value::Bool(b) => SqliteValue::Integer(if b { 1 } else { 0 }),
            Value::Int(i) => SqliteValue::Integer(i),
            Value::UInt(u) => SqliteValue::Integer((u).min(i64::MAX as u64) as i64),
            Value::Byte(b) => SqliteValue::Integer(b as i64),
            Value::Float(f) => SqliteValue::Real(f),
            Value::Char(c) => {
                SqliteValue::Text(char::from_u32(c).unwrap_or('\u{FFFD}').to_string())
            }
            Value::String(_) => SqliteValue::Text(value.get_string()?),
            _ => return None,
        })
    }
}

fn resolve_params(value: Value) -> Option<Vec<SqliteValue>> {
    let value = value.unbox_dyn().resolve_key();

    let Value::List(list) = value else {
        return None;
    };

    if list.is_null() {
        return Some(Vec::new());
    }

    unsafe { &(*list).data }
        .iter()
        .map(|x| x.clone().to_sqlite())
        .collect::<Option<_>>()
}

fn sql_cell_value(value: Value) -> Value {
    let value = value.resolve_key();

    if let Value::Enum(agg) = value
        && !agg.is_null()
    {
        let data = unsafe { &(*agg).data };

        match data.first() {
            Some(Value::Int(_)) | Some(Value::UInt(_)) => {}
            _ => return value,
        }

        return data.get(1).cloned().unwrap_or(Value::Null).resolve_key();
    }

    value
}

fn sql_list_values(value: Value) -> Vec<Value> {
    match value.resolve_key() {
        Value::List(list) if !list.is_null() => unsafe { &(*list).data }.iter().cloned().collect(),
        _ => Vec::new(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_database_sql_row_value(
    names_tag: ValueTag,
    names_payload: i64,
    row_tag: ValueTag,
    row_payload: i64,
) -> i64 {
    let names = Value::from_tag(names_tag, names_payload);
    let row = Value::from_tag(row_tag, row_payload);

    let names = sql_list_values(names);
    let cells = sql_list_values(row);

    let len = names.len().min(cells.len());
    let mut members = Vec::with_capacity(len);
    let mut fields = Vec::with_capacity(len);

    for index in 0..len {
        let name = match names[index].clone().resolve_key() {
            Value::String(name) if !name.is_null() => unsafe { &(*name).data }.clone(),
            _ => format!("column_{index}"),
        };

        members.push(RuntimeFieldInfo {
            name: name.clone(),
            type_name: "dyn".to_string(),
            tags: Vec::new(),
        });

        fields.push(sql_cell_value(cells[index].clone()));
    }

    let id = registry::register_synthetic_type(RuntimeTypeInfo {
        name: "sql::row".to_string(),
        kind: RuntimeTypeKind::Struct,
        members,
        type_args: Vec::new(),
    });

    i64::from(typed_aggregate(id, ValueTag::Struct, fields))
}

fn sql_result(
    columns: Vec<(String, String)>,
    rows: Vec<Vec<Value>>,
    affected_rows: u64,
    last_insert_id: i64,
) -> Value {
    let last_insert_id = if last_insert_id == 0 {
        Value::Option(calibre_option_none())
    } else {
        Value::Option(Value::enum_value(VARIANT_INT, Value::Int(last_insert_id)).some())
    };

    Value::Struct(
        GcAggregate::new(vec![
            Value::list(
                columns
                    .iter()
                    .map(|(n, t)| {
                        Value::Struct(
                            GcAggregate::new(vec![Value::string(n), Value::string(t)]).alloc(),
                        )
                    })
                    .collect(),
            ),
            Value::list(rows.into_iter().map(Value::list).collect()),
            Value::UInt(affected_rows),
            last_insert_id,
        ])
        .alloc(),
    )
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_database_sqlite_connect(value: *mut GcString) -> *mut GcAggregate {
    if value.is_null() {
        return Value::string("invalid dsn").err();
    }

    match Connection::open(unsafe { &(*value).data }.as_str()) {
        Ok(conn) => Value::Host(GcHost::new(SqliteConnection(Some(conn))).alloc()).ok(),
        Err(e) => Value::string(e.to_string()).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_database_sqlite_close(host: *mut GcHost) -> *mut GcAggregate {
    let Some(conn) = GcHost::downcast_mut::<SqliteConnection>(host) else {
        return Value::string("invalid sqlite host").err();
    };

    match conn.0.take() {
        Some(c) => match c.close() {
            Ok(()) => Value::Null.ok(),
            Err((_, e)) => Value::string(e.to_string()).err(),
        },
        None => Value::Null.ok(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_database_sqlite_execute(
    host: *mut GcHost,
    sql: *mut GcString,
    params_tag: ValueTag,
    params_payload: i64,
    _proto_tag: ValueTag,
    _proto_payload: i64,
) -> *mut GcAggregate {
    if sql.is_null() {
        return Value::string("invalid sql").err();
    }

    let values = match resolve_params(Value::from_tag(params_tag, params_payload)) {
        Some(v) => v,
        _ => {
            return Value::string("expected a std::database::sql SqlValue parameter").err();
        }
    };

    let Some(conn) = GcHost::downcast_mut::<SqliteConnection>(host) else {
        return Value::string("invalid sqlite host").err();
    };

    let Some(conn) = conn.0.as_ref() else {
        return Value::string("sqlite connection is closed").err();
    };

    let sql_text = unsafe { &(*sql).data }.clone();

    match conn.execute(sql_text.as_str(), params_from_iter(values)) {
        Ok(affected) => sql_result(
            Vec::new(),
            Vec::new(),
            affected as u64,
            conn.last_insert_rowid(),
        )
        .ok(),
        Err(e) => Value::string(e.to_string()).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_database_sqlite_query(
    host: *mut GcHost,
    sql: *mut GcString,
    params_tag: ValueTag,
    params_payload: i64,
    _proto_tag: ValueTag,
    _proto_payload: i64,
) -> *mut GcAggregate {
    if sql.is_null() {
        return Value::string("invalid sql").err();
    }

    let values = match resolve_params(Value::from_tag(params_tag, params_payload)) {
        Some(v) => v,
        _ => {
            return Value::string("expected a std::database::sql SqlValue parameter").err();
        }
    };

    let Some(conn) = GcHost::downcast_mut::<SqliteConnection>(host) else {
        return Value::string("invalid sqlite host").err();
    };

    let Some(conn) = conn.0.as_ref() else {
        return Value::string("sqlite connection is closed").err();
    };

    let sql = unsafe { &(*sql).data }.clone();

    let mut stmt = match conn.prepare(sql.as_str()) {
        Ok(s) => s,
        Err(e) => return Value::string(e.to_string()).err(),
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

    let iter = match stmt.query_map(params_from_iter(values), |row| {
        let mut cells = Vec::with_capacity(columns.len());
        for i in 0..columns.len() {
            cells.push(Value::from(row.get::<_, SqliteValue>(i)?));
        }
        Ok(cells)
    }) {
        Ok(iter) => iter,
        Err(e) => return Value::string(e.to_string()).err(),
    };

    let mut rows = Vec::new();
    for row in iter {
        match row {
            Ok(cells) => rows.push(cells),
            Err(e) => return Value::string(e.to_string()).err(),
        }
    }

    drop(stmt);

    sql_result(columns, rows, 0, conn.last_insert_rowid()).ok()
}
