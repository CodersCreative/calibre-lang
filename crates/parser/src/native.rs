use std::sync::OnceLock;

use crate::{
    Span,
    ast::{
        RefMutability,
        types::{ParserDataType, ParserInnerType},
    },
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
                #[cfg(feature = "native")]
                ("libc.get_c_errno", Vec::new(), ParserInnerType::Int),
                #[cfg(feature = "native")]
                (
                    "libc.set_c_errno",
                    vec![ParserInnerType::Int],
                    ParserInnerType::Null,
                ),
                #[cfg(feature = "native")]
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
                ("wait", vec![ParserInnerType::UInt], ParserInnerType::Null),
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
                #[cfg(feature = "native")]
                (
                    "fs.dir_create",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.dir_create_all",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.dir_remove",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.dir_remove_all",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_new",
                    vec![ParserInnerType::Str],
                    ParserInnerType::Host,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_as_str",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Str,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_exists",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_file_type",
                    vec![ParserInnerType::Host],
                    // FileType
                    ParserInnerType::Dynamic,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_canonicalize",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_parent",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Host))),
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_file_name",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_extension",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_stem",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Str))),
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_join",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Null,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_with_extension",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Host,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.path_with_file_name",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Host,
                ),
                #[cfg(feature = "native")]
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
                #[cfg(feature = "native")]
                (
                    "fs.direntry_path",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Host,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.direntry_file_name",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Str,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.direntry_file_type",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        // FileType
                        ok: Box::new(Self::native_type(ParserInnerType::Dynamic)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.direntry_metadata",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.metadata_file_type",
                    vec![ParserInnerType::Host],
                    // FileType
                    ParserInnerType::Dynamic,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.metadata_is_dir",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.metadata_len",
                    vec![ParserInnerType::Host],
                    ParserInnerType::UInt,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.metadata_modified",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.metadata_created",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.metadata_accessed",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.metadata_is_readonly",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Bool,
                ),
                #[cfg(feature = "native")]
                (
                    "fs.file_open",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.file_close",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.file_write",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.file_write_line",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.file_read_all",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "fs.file_stream_lines",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Host,
                ),
                #[cfg(feature = "native")]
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
                    vec![ParserInnerType::Host],
                    ParserInnerType::Null,
                ),
                (
                    "async.waitgroup_count",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Int,
                ),
                (
                    "async.mutex_new",
                    vec![ParserInnerType::Dynamic],
                    ParserInnerType::Host,
                ),
                (
                    "async.mutex_get",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Ref(
                        Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        RefMutability::MutRef,
                    ),
                ),
                (
                    "async.mutex_set",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Null,
                ),
                (
                    "async.mutex_with",
                    vec![ParserInnerType::Host, ParserInnerType::Dynamic],
                    ParserInnerType::Dynamic,
                ),
                (
                    "async.mutex_write",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Ref(
                        Box::new(Self::native_type(ParserInnerType::Dynamic)),
                        RefMutability::MutRef,
                    ),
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
                    "list.sort_by",
                    vec![ParserInnerType::List(Box::new(Self::native_type(
                        ParserInnerType::Dynamic,
                    )))],
                    ParserInnerType::List(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "list.binary_search_by",
                    vec![ParserInnerType::Ref(
                        Box::new(Self::native_type(ParserInnerType::List(Box::new(
                            Self::native_type(ParserInnerType::Dynamic),
                        )))),
                        RefMutability::Ref,
                    )],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Int))),
                ),
                (
                    "list.raw_remove",
                    vec![
                        ParserInnerType::Ref(
                            Box::new(Self::native_type(ParserInnerType::List(Box::new(
                                Self::native_type(ParserInnerType::Dynamic),
                            )))),
                            RefMutability::MutRef,
                        ),
                        ParserInnerType::UInt,
                    ],
                    ParserInnerType::Option(Box::new(Self::native_type(ParserInnerType::Dynamic))),
                ),
                (
                    "list.raw_insert",
                    vec![
                        ParserInnerType::Ref(
                            Box::new(Self::native_type(ParserInnerType::List(Box::new(
                                Self::native_type(ParserInnerType::Dynamic),
                            )))),
                            RefMutability::MutRef,
                        ),
                        ParserInnerType::Int,
                        ParserInnerType::Dynamic,
                    ],
                    ParserInnerType::Bool,
                ),
                #[cfg(feature = "native")]
                (
                    "net.http_request_raw",
                    vec![
                        ParserInnerType::Str,
                        ParserInnerType::Str,
                        ParserInnerType::Str,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "net.http_request_try",
                    vec![
                        ParserInnerType::Str,
                        ParserInnerType::Str,
                        ParserInnerType::Str,
                    ],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "net.tcp_connect",
                    vec![ParserInnerType::Str, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "net.tcp_listen",
                    vec![ParserInnerType::Str, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "net.tcp_accept",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Host)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "net.tcp_read",
                    vec![ParserInnerType::Host, ParserInnerType::Int],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Str)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "net.tcp_write",
                    vec![ParserInnerType::Host, ParserInnerType::Str],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::UInt)),
                    },
                ),
                #[cfg(feature = "native")]
                (
                    "net.tcp_close",
                    vec![ParserInnerType::Host],
                    ParserInnerType::Result {
                        err: Box::new(Self::native_type(ParserInnerType::Str)),
                        ok: Box::new(Self::native_type(ParserInnerType::Null)),
                    },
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
