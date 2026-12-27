use std::sync::OnceLock;

use crate::{
    Span,
    ast::types::{ParserDataType, ParserInnerType},
};
use rustc_hash::FxHashMap;

impl ParserDataType {
    fn native_type(inner: ParserInnerType) -> ParserDataType {
        ParserDataType::new(Span::default(), inner)
    }

    pub fn constants() -> &'static FxHashMap<String, Self> {
        static CONSTANTS: OnceLock<FxHashMap<String, ParserDataType>> = OnceLock::new();

        CONSTANTS.get_or_init(|| {
            let lst = [
                ("true", ParserInnerType::Bool),
                ("false", ParserInnerType::Bool),
                (
                    "none",
                    ParserInnerType::Option(Box::new(ParserDataType::native_type(
                        ParserInnerType::Dynamic,
                    ))),
                ),
                ("INT_MIN", ParserInnerType::Int),
                ("INT_MAX", ParserInnerType::Int),
            ];

            lst.into_iter()
                .map(|(name, inner)| (name.to_string(), Self::native_type(inner)))
                .collect()
        })
    }

    pub fn natives_no_std() -> &'static FxHashMap<String, ParserDataType> {
        static NATIVES: OnceLock<FxHashMap<String, ParserDataType>> = OnceLock::new();

        NATIVES.get_or_init(|| {
            let lst: Vec<(&str, Vec<ParserInnerType>, ParserInnerType)> = vec![
                ("exit", vec![ParserInnerType::UInt], ParserInnerType::Never),
                (
                    "console_output",
                    vec![ParserInnerType::Int, ParserInnerType::Str],
                    ParserInnerType::Null,
                ),
                ("len", vec![ParserInnerType::Dynamic], ParserInnerType::UInt),
                (
                    "ok",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        ok: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    },
                ),
                (
                    "err",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        ok: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    },
                ),
                (
                    "some",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "min_or_zero",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Int,
                ),
                (
                    "tuple",
                    vec![ParserInnerType::List(Box::new(Self::native_type(
                        ParserInnerType::Dynamic,
                    )))],
                    ParserInnerType::Dynamic,
                ),
                (
                    "console_panic",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Never,
                ),
            ];

            lst.into_iter()
                .map(|(name, parameters, return_type)| {
                    (
                        name.to_string(),
                        Self::native_type(ParserInnerType::NativeFunction {
                            parameters: parameters.into_iter().map(Self::native_type).collect(),
                            return_type: Box::new(Self::native_type(return_type)),
                        }),
                    )
                })
                .collect()
        })
    }

    pub fn natives() -> &'static FxHashMap<String, ParserDataType> {
        static NATIVES: OnceLock<FxHashMap<String, ParserDataType>> = OnceLock::new();

        NATIVES.get_or_init(|| {
            let lst: Vec<(&str, Vec<ParserInnerType>, ParserInnerType)> = vec![
                ("console_input", Vec::new(), ParserInnerType::Str),
                ("console.input_stream", Vec::new(), ParserInnerType::Host),
                ("build.target_triple", Vec::new(), ParserInnerType::Str),
                #[cfg(not(target_arch = "wasm32"))]
                ("libc.get_c_errno", Vec::new(), ParserInnerType::Int),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "libc.set_c_errno",
                    vec![ParserInnerType::Int],
                    ParserInnerType::Null,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "libc.get_c_errno_description",
                    Vec::new(),
                    ParserInnerType::Str,
                ),
                (
                    "random.rand",
                    vec![ParserInnerType::Range],
                    ParserInnerType::Float,
                ),
                (
                    "random.seed",
                    vec![ParserInnerType::Int],
                    ParserInnerType::Null,
                ),
                ("time.unix_now", Vec::new(), ParserInnerType::UInt),
                (
                    "math.sin",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.cos",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.tan",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.asin",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.acos",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.atan",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.atan2",
                    vec![ParserInnerType::Float, ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.exp",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.ln",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                (
                    "math.cbrt",
                    vec![ParserInnerType::Float],
                    ParserInnerType::Float,
                ),
                ("wait", vec![ParserInnerType::UInt], ParserInnerType::Null),
                (
                    "select_wait",
                    vec![
                        ParserInnerType::List(Box::new(Self::native_type(
                            ParserInnerType::Dynamic,
                        ))),
                        ParserInnerType::Bool,
                    ],
                    ParserInnerType::Int,
                ),
                ("assert", vec![ParserInnerType::Bool], ParserInnerType::Null),
                ("gen_suspend", Vec::new(), ParserInnerType::Dynamic),
                ("trim", vec![ParserInnerType::Str], ParserInnerType::Str),
                (
                    "str.split",
                    vec![ParserInnerType::Str, ParserInnerType::Str],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "str.contains",
                    vec![ParserInnerType::Str, ParserInnerType::Str],
                    ParserInnerType::Bool,
                ),
                (
                    "str.starts_with",
                    vec![ParserInnerType::Str, ParserInnerType::Str],
                    ParserInnerType::Bool,
                ),
                (
                    "str.ends_with",
                    vec![ParserInnerType::Str, ParserInnerType::Str],
                    ParserInnerType::Bool,
                ),
                (
                    "str.percent_decode",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Str,
                ),
                (
                    "str.to_bytes",
                    vec![ParserInnerType::Str],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Byte))),
                ),
                (
                    "str.from_bytes",
                    vec![ParserInnerType::List(Box::new(Self::native_type(
                        ParserInnerType::Byte,
                    )))],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                (
                    "str.char_lowercase",
                    vec![ParserInnerType::Char],
                    ParserInnerType::Char,
                ),
                (
                    "str.char_uppercase",
                    vec![ParserInnerType::Char],
                    ParserInnerType::Char,
                ),
                (
                    "env.get_all",
                    vec![],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "env.get",
                    vec![ParserInnerType::UInt],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "env.var",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "env.set_var",
                    vec![ParserInnerType::Str, ParserInnerType::Str],
                    ParserInnerType::Null,
                ),
                (
                    "env.remove_var",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Null,
                ),
                (
                    "env.vars",
                    Vec::new(),
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Tuple(
                        vec![
                            Self::native_type(ParserInnerType::Str),
                            Self::native_type(ParserInnerType::Str),
                        ],
                    )))),
                ),
                (
                    "env.load_all",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                (
                    "env.terminal_size",
                    vec![],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Array {
                        element: Box::new(Self::native_type(ParserInnerType::UInt)),
                        dimensions: vec![Self::native_type(ParserInnerType::ConstInt(2))],
                    }))),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.dir_create",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.dir_create_all",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.dir_remove",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.dir_remove_all",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_new",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Host,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_as_str",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Str,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_exists",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_file_type",
                    vec![ParserInnerType::Host],
                    // FileType
                    ParserInnerType::Dynamic,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_canonicalize",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_parent",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Host))),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_file_name",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_extension",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_stem",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_join",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Null,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_with_extension",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Host,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_with_file_name",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Host,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_metadata",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_read_dir",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::List(Box::new(
                            Self::native_type(ParserInnerType::Host),
                        )))),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.direntry_path",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Host,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.direntry_file_name",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Str,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.direntry_file_type",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        // FileType
                        ok: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.direntry_metadata",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_file_type",
                    vec![ParserInnerType::Host],
                    // FileType
                    ParserInnerType::Dynamic,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_is_dir",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_len",
                    vec![ParserInnerType::Host],
                    ParserInnerType::UInt,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_modified",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_created",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_accessed",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_is_readonly",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_open",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_close",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_write",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_write_line",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_read_all",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_read_bytes",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::List(Box::new(
                            Self::native_type(ParserInnerType::Byte),
                        )))),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_stream_lines",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Host,
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_flush",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                ("async.channel_new", Vec::new(), ParserInnerType::Host),
                (
                    "async.channel_send",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Bool,
                ),
                (
                    "async.channel_get",
                    vec![ParserInnerType::Host, ParserInnerType::UInt],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "async.channel_close",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.channel_closed",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                ("async.waitgroup_new", Vec::new(), ParserInnerType::Host),
                (
                    "async.waitgroup_raw_add",
                    vec![ParserInnerType::Host, ParserInnerType::Int],
                    ParserInnerType::Null,
                ),
                (
                    "async.waitgroup_raw_done",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.waitgroup_join",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Null,
                ),
                (
                    "async.waitgroup_wait",
                    vec![ParserInnerType::Host, ParserInnerType::UInt],
                    ParserInnerType::Bool,
                ),
                (
                    "async.waitgroup_count",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Int,
                ),
                (
                    "async.task_wait",
                    vec![ParserInnerType::Host, ParserInnerType::UInt],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                ("async.cond_new", Vec::new(), ParserInnerType::Host),
                (
                    "async.cond_lock",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.cond_unlock",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.cond_try_lock",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                (
                    "async.cond_is_locked",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                (
                    "async.cond_wait",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.cond_signal",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.cond_broadcast",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.cond_subscribe",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Null,
                ),
                (
                    "async.mutex_new",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Host,
                ),
                (
                    "async.mutex_lock",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.mutex_unlock",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.mutex_try_lock",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                (
                    "async.mutex_locked",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                (
                    "async.mutex_get",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Mut(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "async.mutex_peek",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Mut(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "async.mutex_store",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Null,
                ),
                ("context.raw_default", Vec::new(), ParserInnerType::Host),
                (
                    "context.raw_with_cancel",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Host,
                ),
                (
                    "context.raw_with_timeout",
                    vec![ParserInnerType::Host, ParserInnerType::UInt],
                    ParserInnerType::Host,
                ),
                (
                    "context.raw_with_deadline",
                    vec![ParserInnerType::Host, ParserInnerType::UInt],
                    ParserInnerType::Host,
                ),
                (
                    "context.raw_with_value",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::Str,
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Host,
                ),
                (
                    "context.raw_cancel",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "context.raw_done",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Host,
                ),
                (
                    "context.raw_err",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "context.raw_value",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "context.raw_deadline",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::UInt))),
                ),
                (
                    "context.raw_has_deadline",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                ("crypto.sha256", Vec::new(), ParserInnerType::Str),
                ("crypto.sha512", Vec::new(), ParserInnerType::Str),
                ("crypto.blake3", Vec::new(), ParserInnerType::Str),
                (
                    "regex.is_match",
                    vec![ParserInnerType::Str, ParserInnerType::Str],
                    ParserInnerType::Bool,
                ),
                (
                    "regex.find",
                    vec![ParserInnerType::Str, ParserInnerType::Str],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "regex.replace",
                    vec![
                        ParserInnerType::Str,
                        ParserInnerType::Str,
                        ParserInnerType::Str,
                    ],
                    ParserInnerType::Str,
                ),
                (
                    "process.raw_exec",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        // ProcessResult
                        ok: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    },
                ),
                (
                    "collections.hashmap_new",
                    vec![ParserInnerType::List(Box::new(Self::native_type(
                        ParserInnerType::Dynamic,
                    )))],
                    ParserInnerType::Host,
                ),
                (
                    "collections.hashmap_set",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::Dynamic,
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Null,
                ),
                (
                    "collections.hashmap_get",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "collections.hashmap_remove",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "collections.hashmap_contains",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Bool,
                ),
                (
                    "collections.hashmap_len",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Int,
                ),
                (
                    "collections.hashmap_keys",
                    vec![ParserInnerType::Host],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "collections.hashmap_values",
                    vec![ParserInnerType::Host],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "collections.hashmap_entries",
                    vec![ParserInnerType::Host],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "collections.hashmap_clear",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "collections.hashset_new",
                    vec![ParserInnerType::List(Box::new(Self::native_type(
                        ParserInnerType::Dynamic,
                    )))],
                    ParserInnerType::Host,
                ),
                (
                    "collections.hashset_add",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Bool,
                ),
                (
                    "collections.hashset_remove",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Bool,
                ),
                (
                    "collections.hashset_contains",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Bool,
                ),
                (
                    "collections.hashset_len",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Int,
                ),
                (
                    "collections.hashset_values",
                    vec![ParserInnerType::Host],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "collections.hashset_clear",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "list.binary_search_by",
                    vec![ParserInnerType::List(Box::new(Self::native_type(
                        ParserInnerType::Dynamic,
                    )))],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Int))),
                ),
                (
                    "array.matmul",
                    vec![ParserInnerType::Dynamic, ParserInnerType::Dynamic],
                    ParserInnerType::Dynamic,
                ),
                (
                    "array.transpose",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Dynamic,
                ),
                (
                    "list.raw_remove",
                    vec![
                        ParserInnerType::Mut(Box::new(Self::native_type(ParserInnerType::List(
                            Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        )))),
                        ParserInnerType::UInt,
                    ],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "list.raw_insert",
                    vec![
                        ParserInnerType::Mut(Box::new(Self::native_type(ParserInnerType::List(
                            Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        )))),
                        ParserInnerType::Int,
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Bool,
                ),
                (
                    "list.raw_push",
                    vec![
                        ParserInnerType::Mut(Box::new(Self::native_type(ParserInnerType::List(
                            Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        )))),
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Null,
                ),
                (
                    "list.raw_push_front",
                    vec![
                        ParserInnerType::Mut(Box::new(Self::native_type(ParserInnerType::List(
                            Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        )))),
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Null,
                ),
                (
                    "list.raw_pop_front",
                    vec![ParserInnerType::Mut(Box::new(Self::native_type(
                        ParserInnerType::List(Box::new(Self::native_type(
                            ParserInnerType::Dynamic,
                        ))),
                    )))],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_connect",
                    vec![ParserInnerType::Str, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_listen",
                    vec![ParserInnerType::Str, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_accept",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_read",
                    vec![ParserInnerType::Host, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_read_exact",
                    vec![ParserInnerType::Host, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_read_line",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_write",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_close",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_set_timeout",
                    vec![ParserInnerType::Host, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_connect_timeout",
                    vec![
                        ParserInnerType::Str,
                        ParserInnerType::Int,
                        ParserInnerType::Int,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "compression.compress",
                    vec![
                        ParserInnerType::Int,
                        ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Byte))),
                        ParserInnerType::Int,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::List(Box::new(
                            Self::native_type(ParserInnerType::Byte),
                        )))),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "compression.decompress",
                    vec![
                        ParserInnerType::Int,
                        ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Byte))),
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::List(Box::new(
                            Self::native_type(ParserInnerType::Byte),
                        )))),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_write_bytes",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Byte))),
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_read_bytes",
                    vec![ParserInnerType::Host, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::List(Box::new(
                            Self::native_type(ParserInnerType::Byte),
                        )))),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tls_connect",
                    vec![ParserInnerType::Str, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tls_connect_timeout",
                    vec![
                        ParserInnerType::Str,
                        ParserInnerType::Int,
                        ParserInnerType::Int,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tls_accept",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::Str,
                        ParserInnerType::Str,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                (
                    "json.parse_value",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                (
                    "json.stringify_value",
                    vec![ParserInnerType::Host, ParserInnerType::Bool],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                (
                    "json.kind_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Str,
                ),
                (
                    "json.get_value",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Host))),
                ),
                (
                    "json.get_index_value",
                    vec![ParserInnerType::Host, ParserInnerType::Int],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Host))),
                ),
                (
                    "json.len_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Int))),
                ),
                (
                    "json.as_bool_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Bool))),
                ),
                (
                    "json.as_number_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Float))),
                ),
                (
                    "json.as_string_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "json.keys_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::List(
                        Box::new(Self::native_type(ParserInnerType::Str)),
                    )))),
                ),
                (
                    "json.values_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::List(
                        Box::new(Self::native_type(ParserInnerType::Host)),
                    )))),
                ),
                (
                    "json.as_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Dynamic,
                ),
                (
                    "json.value_from",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                ("json.object_new", Vec::new(), ParserInnerType::Host),
                (
                    "json.object_set",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::Str,
                        ParserInnerType::Host,
                    ],
                    ParserInnerType::Null,
                ),
                ("json.array_new", Vec::new(), ParserInnerType::Host),
                (
                    "json.array_push",
                    vec![ParserInnerType::Host, ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "json.array_set",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::Int,
                        ParserInnerType::Host,
                    ],
                    ParserInnerType::Null,
                ),
                (
                    "reflect.type_of_value",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Host,
                ),
                (
                    "reflect.type_named_value",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Host))),
                ),
                (
                    "reflect.type_name_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Str,
                ),
                (
                    "reflect.type_kind_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Str,
                ),
                (
                    "reflect.type_fields_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::List(
                        Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    )))),
                ),
                (
                    "reflect.type_field_value",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "reflect.type_variants_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::List(
                        Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    )))),
                ),
                (
                    "reflect.type_new_value",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "reflect.field_get_value",
                    vec![ParserInnerType::Dynamic, ParserInnerType::Str],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "reflect.field_set_value",
                    vec![
                        ParserInnerType::Mut(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                        ParserInnerType::Str,
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Bool,
                ),
                (
                    "reflect.enum_variant_value",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                (
                    "reflect.enum_payload_value",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_connect",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_close",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_execute",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::Str,
                        ParserInnerType::Dynamic,
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_query",
                    vec![
                        ParserInnerType::Host,
                        ParserInnerType::Str,
                        ParserInnerType::Dynamic,
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    },
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sql_row_value",
                    vec![ParserInnerType::Dynamic, ParserInnerType::Dynamic],
                    ParserInnerType::Dynamic,
                ),
            ];

            lst.into_iter()
                .map(|(name, parameters, return_type)| {
                    (
                        name.to_string(),
                        Self::native_type(ParserInnerType::NativeFunction {
                            parameters: parameters.into_iter().map(Self::native_type).collect(),
                            return_type: Box::new(Self::native_type(return_type)),
                        }),
                    )
                })
                .collect()
        })
    }
}
