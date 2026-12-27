use crate::{
    native::{self, NativeFunction, stdlib},
    value::RuntimeValue,
};
use rustc_hash::FxHashMap;
use std::sync::{Arc, OnceLock};

impl RuntimeValue {
    pub fn constants() -> &'static FxHashMap<String, Self> {
        static CONSTANTS: OnceLock<FxHashMap<String, RuntimeValue>> = OnceLock::new();

        CONSTANTS.get_or_init(|| {
            [
                ("true", RuntimeValue::Bool(true)),
                ("false", RuntimeValue::Bool(false)),
                ("none", RuntimeValue::Option(None)),
                ("INT_MIN", RuntimeValue::Int(isize::MIN)),
                ("INT_MAX", RuntimeValue::Int(isize::MAX)),
            ]
            .into_iter()
            .map(|(name, value)| (name.to_string(), value))
            .collect()
        })
    }

    pub fn natives() -> &'static FxHashMap<String, Self> {
        static NATIVES: OnceLock<FxHashMap<String, RuntimeValue>> = OnceLock::new();

        NATIVES.get_or_init(|| {
            let lst: Vec<(&str, Arc<dyn NativeFunction>)> = vec![
                ("console_output", Arc::new(native::global::ConsoleOutput)),
                ("console_input", Arc::new(native::global::ConsoleInput)),
                ("build.target_triple", Arc::new(stdlib::build::TargetTriple)),
                (
                    "console.input_stream",
                    Arc::new(stdlib::console::InputStream),
                ),
                ("ok", Arc::new(native::global::OkFn)),
                ("err", Arc::new(native::global::ErrFn)),
                ("some", Arc::new(native::global::SomeFn)),
                ("len", Arc::new(native::global::Len)),
                ("trim", Arc::new(native::global::Trim)),
                ("wait", Arc::new(native::global::Wait)),
                ("select_wait", Arc::new(stdlib::r#async::SelectWait)),
                ("exit", Arc::new(native::global::Exit)),
                ("random.rand", Arc::new(stdlib::random::Rand)),
                ("random.seed", Arc::new(stdlib::random::Seed)),
                ("time.unix_now", Arc::new(stdlib::time::UnixNow)),
                ("str.split", Arc::new(stdlib::str::StrSplit)),
                ("str.contains", Arc::new(stdlib::str::StrContains)),
                ("str.starts_with", Arc::new(stdlib::str::StrStartsWith)),
                ("str.ends_with", Arc::new(stdlib::str::StrEndsWith)),
                (
                    "str.percent_decode",
                    Arc::new(stdlib::str::StrPercentDecode),
                ),
                ("str.to_bytes", Arc::new(stdlib::str::StrToBytes)),
                ("str.from_bytes", Arc::new(stdlib::str::StrFromBytes)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "compression.compress",
                    Arc::new(stdlib::compression::Compress),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "compression.decompress",
                    Arc::new(stdlib::compression::Decompress),
                ),
                ("str.char_lowercase", Arc::new(stdlib::str::CharLowercase)),
                ("str.char_uppercase", Arc::new(stdlib::str::CharUppercase)),
                ("env.get_all", Arc::new(stdlib::env::EnvGetAll)),
                ("env.get", Arc::new(stdlib::env::EnvGet)),
                ("env.var", Arc::new(stdlib::env::EnvVar)),
                ("env.set_var", Arc::new(stdlib::env::EnvSetVar)),
                ("env.remove_var", Arc::new(stdlib::env::EnvRemoveVar)),
                ("env.vars", Arc::new(stdlib::env::EnvVars)),
                ("env.load_all", Arc::new(stdlib::env::EnvLoadAll)),
                #[cfg(not(target_arch = "wasm32"))]
                ("env.terminal_size", Arc::new(stdlib::env::EnvTerminalSize)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.dir_create", Arc::new(stdlib::fs::FsDirCreate)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.dir_create_all", Arc::new(stdlib::fs::FsDirCreateAll)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.dir_remove", Arc::new(stdlib::fs::FsDirRemove)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.dir_remove_all", Arc::new(stdlib::fs::FsDirRemoveAll)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_new", Arc::new(stdlib::fs::FsPathNew)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_as_str", Arc::new(stdlib::fs::FsPathAsStr)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_exists", Arc::new(stdlib::fs::FsPathExists)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_file_type", Arc::new(stdlib::fs::FsPathFileType)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_canonicalize",
                    Arc::new(stdlib::fs::FsPathCanonicalize),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_parent", Arc::new(stdlib::fs::FsPathParent)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_file_name", Arc::new(stdlib::fs::FsPathFileName)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_extension", Arc::new(stdlib::fs::FsPathExtension)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_stem", Arc::new(stdlib::fs::FsPathStem)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_join", Arc::new(stdlib::fs::FsPathJoin)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_with_extension",
                    Arc::new(stdlib::fs::FsPathWithExtension),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.path_with_file_name",
                    Arc::new(stdlib::fs::FsPathWithFileName),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_read_dir", Arc::new(stdlib::fs::FsPathReadDir)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.direntry_path", Arc::new(stdlib::fs::FsDirEntryPath)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.direntry_file_name",
                    Arc::new(stdlib::fs::FsDirEntryFileName),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.direntry_file_type",
                    Arc::new(stdlib::fs::FsDirEntryFileType),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.path_metadata", Arc::new(stdlib::fs::FsPathMetadata)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.direntry_metadata",
                    Arc::new(stdlib::fs::FsDirEntryMetadata),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_file_type",
                    Arc::new(stdlib::fs::FsMetadataFileType),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.metadata_len", Arc::new(stdlib::fs::FsMetadataLen)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_modified",
                    Arc::new(stdlib::fs::FsMetadataModified),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_created",
                    Arc::new(stdlib::fs::FsMetadataCreated),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_accessed",
                    Arc::new(stdlib::fs::FsMetadataAccessed),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.metadata_is_readonly",
                    Arc::new(stdlib::fs::FsMetadataIsReadOnly),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.file_open", Arc::new(stdlib::fs::FsFileOpen)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.file_close", Arc::new(stdlib::fs::FsFileClose)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.file_write", Arc::new(stdlib::fs::FsFileWrite)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.file_write_line", Arc::new(stdlib::fs::FsFileWriteLine)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.file_read_all", Arc::new(stdlib::fs::FsFileReadAll)),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.file_read_bytes", Arc::new(stdlib::fs::FsFileReadBytes)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "fs.file_stream_lines",
                    Arc::new(stdlib::fs::FsFileStreamLines),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("fs.file_flush", Arc::new(stdlib::fs::FsFileFlush)),
                ("console_panic", Arc::new(native::global::ConsolePanicFn)),
                ("assert", Arc::new(native::global::AssertFn)),
                ("min_or_zero", Arc::new(native::global::MinOrZero)),
                ("async.channel_new", Arc::new(stdlib::r#async::ChannelNew)),
                ("async.channel_send", Arc::new(stdlib::r#async::ChannelSend)),
                ("async.channel_get", Arc::new(stdlib::r#async::ChannelGet)),
                (
                    "async.channel_close",
                    Arc::new(stdlib::r#async::ChannelClose),
                ),
                (
                    "async.channel_closed",
                    Arc::new(stdlib::r#async::ChannelClosed),
                ),
                ("crypto.sha256", Arc::new(stdlib::crypto::Sha256Fn)),
                ("crypto.sha512", Arc::new(stdlib::crypto::Sha512Fn)),
                ("crypto.blake3", Arc::new(stdlib::crypto::Blake3Fn)),
                ("regex.is_match", Arc::new(stdlib::regex::IsMatchFn)),
                ("regex.find", Arc::new(stdlib::regex::FindFn)),
                ("regex.replace", Arc::new(stdlib::regex::ReplaceFn)),
                (
                    "process.raw_exec",
                    Arc::new(stdlib::process::ProcessRawExec),
                ),
                (
                    "collections.hashmap_new",
                    Arc::new(stdlib::collections::HashMapNew),
                ),
                (
                    "collections.hashmap_set",
                    Arc::new(stdlib::collections::HashMapSet),
                ),
                (
                    "collections.hashmap_get",
                    Arc::new(stdlib::collections::HashMapGet),
                ),
                (
                    "collections.hashmap_remove",
                    Arc::new(stdlib::collections::HashMapRemove),
                ),
                (
                    "collections.hashmap_contains",
                    Arc::new(stdlib::collections::HashMapContains),
                ),
                (
                    "collections.hashmap_len",
                    Arc::new(stdlib::collections::HashMapLen),
                ),
                (
                    "collections.hashmap_keys",
                    Arc::new(stdlib::collections::HashMapKeys),
                ),
                (
                    "collections.hashmap_values",
                    Arc::new(stdlib::collections::HashMapValues),
                ),
                (
                    "collections.hashmap_entries",
                    Arc::new(stdlib::collections::HashMapEntries),
                ),
                (
                    "collections.hashmap_clear",
                    Arc::new(stdlib::collections::HashMapClear),
                ),
                (
                    "collections.hashset_new",
                    Arc::new(stdlib::collections::HashSetNew),
                ),
                (
                    "collections.hashset_add",
                    Arc::new(stdlib::collections::HashSetAdd),
                ),
                (
                    "collections.hashset_remove",
                    Arc::new(stdlib::collections::HashSetRemove),
                ),
                (
                    "collections.hashset_contains",
                    Arc::new(stdlib::collections::HashSetContains),
                ),
                (
                    "collections.hashset_len",
                    Arc::new(stdlib::collections::HashSetLen),
                ),
                (
                    "collections.hashset_values",
                    Arc::new(stdlib::collections::HashSetValues),
                ),
                (
                    "collections.hashset_clear",
                    Arc::new(stdlib::collections::HashSetClear),
                ),
                (
                    "list.binary_search_by",
                    Arc::new(stdlib::list::ListBinarySearchBy),
                ),
                ("list.raw_remove", Arc::new(stdlib::list::ListRawRemove)),
                ("list.raw_insert", Arc::new(stdlib::list::ListRawInsert)),
                ("list.raw_push", Arc::new(stdlib::list::ListRawPush)),
                (
                    "list.raw_push_front",
                    Arc::new(stdlib::list::ListRawPushFront),
                ),
                (
                    "list.raw_pop_front",
                    Arc::new(stdlib::list::ListRawPopFront),
                ),
                ("array.matmul", Arc::new(stdlib::array::ArrayMatmul)),
                ("array.transpose", Arc::new(stdlib::array::ArrayTranspose)),
                ("math.sin", Arc::new(stdlib::math::Sin)),
                ("math.cos", Arc::new(stdlib::math::Cos)),
                ("math.tan", Arc::new(stdlib::math::Tan)),
                ("math.asin", Arc::new(stdlib::math::Asin)),
                ("math.acos", Arc::new(stdlib::math::Acos)),
                ("math.atan", Arc::new(stdlib::math::Atan)),
                ("math.atan2", Arc::new(stdlib::math::Atan2)),
                ("math.exp", Arc::new(stdlib::math::Exp)),
                ("math.ln", Arc::new(stdlib::math::Ln)),
                ("math.cbrt", Arc::new(stdlib::math::Cbrt)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_connect", Arc::new(stdlib::net::TcpConnect)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_listen", Arc::new(stdlib::net::TcpListen)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_accept", Arc::new(stdlib::net::TcpAccept)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_read", Arc::new(stdlib::net::TcpRead)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_read_exact", Arc::new(stdlib::net::TcpReadExact)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_read_line", Arc::new(stdlib::net::TcpReadLine)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_write", Arc::new(stdlib::net::TcpWrite)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_write_bytes", Arc::new(stdlib::net::TcpWriteBytes)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_read_bytes", Arc::new(stdlib::net::TcpReadBytes)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_close", Arc::new(stdlib::net::TcpClose)),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tcp_set_timeout", Arc::new(stdlib::net::TcpSetTimeout)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tcp_connect_timeout",
                    Arc::new(stdlib::net::TcpConnectTimeout),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tls_connect", Arc::new(stdlib::net::TlsConnect)),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "net.tls_connect_timeout",
                    Arc::new(stdlib::net::TlsConnectTimeout),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                ("net.tls_accept", Arc::new(stdlib::net::TlsAccept)),
                (
                    "async.waitgroup_new",
                    Arc::new(stdlib::r#async::WaitGroupNew),
                ),
                (
                    "async.waitgroup_raw_add",
                    Arc::new(stdlib::r#async::WaitGroupRawAdd),
                ),
                (
                    "async.waitgroup_raw_done",
                    Arc::new(stdlib::r#async::WaitGroupRawDone),
                ),
                (
                    "async.waitgroup_join",
                    Arc::new(stdlib::r#async::WaitGroupJoin),
                ),
                (
                    "async.waitgroup_wait",
                    Arc::new(stdlib::r#async::WaitGroupWait),
                ),
                (
                    "async.waitgroup_count",
                    Arc::new(stdlib::r#async::WaitGroupCount),
                ),
                ("async.task_wait", Arc::new(stdlib::r#async::TaskWait)),
                ("async.cond_new", Arc::new(stdlib::r#async::CondNew)),
                ("async.cond_lock", Arc::new(stdlib::r#async::CondLock)),
                ("async.cond_unlock", Arc::new(stdlib::r#async::CondUnlock)),
                (
                    "async.cond_try_lock",
                    Arc::new(stdlib::r#async::CondTryLock),
                ),
                (
                    "async.cond_is_locked",
                    Arc::new(stdlib::r#async::CondIsLocked),
                ),
                ("async.cond_wait", Arc::new(stdlib::r#async::CondWait)),
                ("async.cond_signal", Arc::new(stdlib::r#async::CondSignal)),
                (
                    "async.cond_broadcast",
                    Arc::new(stdlib::r#async::CondBroadcast),
                ),
                (
                    "async.cond_subscribe",
                    Arc::new(stdlib::r#async::CondSubscribe),
                ),
                ("async.mutex_new", Arc::new(stdlib::r#async::MutexNew)),
                ("async.mutex_lock", Arc::new(stdlib::r#async::MutexLock)),
                ("async.mutex_unlock", Arc::new(stdlib::r#async::MutexUnlock)),
                (
                    "async.mutex_try_lock",
                    Arc::new(stdlib::r#async::MutexTryLock),
                ),
                ("async.mutex_locked", Arc::new(stdlib::r#async::MutexLocked)),
                ("async.mutex_get", Arc::new(stdlib::r#async::MutexGet)),
                ("async.mutex_peek", Arc::new(stdlib::r#async::MutexPeek)),
                ("async.mutex_store", Arc::new(stdlib::r#async::MutexStore)),
                (
                    "context.raw_default",
                    Arc::new(stdlib::context::ContextBackground),
                ),
                (
                    "context.raw_with_cancel",
                    Arc::new(stdlib::context::ContextWithCancel),
                ),
                (
                    "context.raw_with_timeout",
                    Arc::new(stdlib::context::ContextWithTimeout),
                ),
                (
                    "context.raw_with_deadline",
                    Arc::new(stdlib::context::ContextWithDeadline),
                ),
                (
                    "context.raw_with_value",
                    Arc::new(stdlib::context::ContextWithValue),
                ),
                (
                    "context.raw_cancel",
                    Arc::new(stdlib::context::ContextCancel),
                ),
                ("context.raw_done", Arc::new(stdlib::context::ContextDone)),
                ("context.raw_err", Arc::new(stdlib::context::ContextErr)),
                ("context.raw_value", Arc::new(stdlib::context::ContextValue)),
                (
                    "context.raw_deadline",
                    Arc::new(stdlib::context::ContextDeadline),
                ),
                (
                    "context.raw_has_deadline",
                    Arc::new(stdlib::context::ContextHasDeadline),
                ),
                ("json.parse_value", Arc::new(stdlib::json::JsonParseValue)),
                (
                    "json.stringify_value",
                    Arc::new(stdlib::json::JsonStringifyValue),
                ),
                ("json.kind_value", Arc::new(stdlib::json::JsonKindValue)),
                ("json.get_value", Arc::new(stdlib::json::JsonGetValue)),
                (
                    "json.get_index_value",
                    Arc::new(stdlib::json::JsonGetIndexValue),
                ),
                ("json.len_value", Arc::new(stdlib::json::JsonLenValue)),
                (
                    "json.as_bool_value",
                    Arc::new(stdlib::json::JsonAsBoolValue),
                ),
                (
                    "json.as_number_value",
                    Arc::new(stdlib::json::JsonAsNumberValue),
                ),
                (
                    "json.as_string_value",
                    Arc::new(stdlib::json::JsonAsStringValue),
                ),
                ("json.keys_value", Arc::new(stdlib::json::JsonKeysValue)),
                ("json.values_value", Arc::new(stdlib::json::JsonValuesValue)),
                ("json.value_from", Arc::new(stdlib::json::JsonValueFrom)),
                ("json.as_value", Arc::new(stdlib::json::JsonAsValue)),
                ("json.object_new", Arc::new(stdlib::json::JsonObjectNew)),
                ("json.object_set", Arc::new(stdlib::json::JsonObjectSet)),
                ("json.array_new", Arc::new(stdlib::json::JsonArrayNew)),
                ("json.array_push", Arc::new(stdlib::json::JsonArrayPush)),
                ("json.array_set", Arc::new(stdlib::json::JsonArraySet)),
                (
                    "reflect.type_of_value",
                    Arc::new(stdlib::reflect::TypeOfValue),
                ),
                (
                    "reflect.type_named_value",
                    Arc::new(stdlib::reflect::TypeNamedValue),
                ),
                (
                    "reflect.type_name_value",
                    Arc::new(stdlib::reflect::TypeNameValue),
                ),
                (
                    "reflect.type_kind_value",
                    Arc::new(stdlib::reflect::TypeKindValue),
                ),
                (
                    "reflect.type_fields_value",
                    Arc::new(stdlib::reflect::TypeFieldsValue),
                ),
                (
                    "reflect.type_field_value",
                    Arc::new(stdlib::reflect::TypeFieldValue),
                ),
                (
                    "reflect.type_variants_value",
                    Arc::new(stdlib::reflect::TypeVariantsValue),
                ),
                (
                    "reflect.type_new_value",
                    Arc::new(stdlib::reflect::TypeNewValue),
                ),
                (
                    "reflect.field_get_value",
                    Arc::new(stdlib::reflect::FieldGetValue),
                ),
                (
                    "reflect.field_set_value",
                    Arc::new(stdlib::reflect::FieldSetValue),
                ),
                (
                    "reflect.enum_variant_value",
                    Arc::new(stdlib::reflect::EnumVariantValue),
                ),
                (
                    "reflect.enum_payload_value",
                    Arc::new(stdlib::reflect::EnumPayloadValue),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_connect",
                    Arc::new(stdlib::database::SqliteConnect),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_close",
                    Arc::new(stdlib::database::SqliteClose),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_execute",
                    Arc::new(stdlib::database::SqliteExecute),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sqlite_query",
                    Arc::new(stdlib::database::SqliteQuery),
                ),
                #[cfg(not(target_arch = "wasm32"))]
                (
                    "database.sql_row_value",
                    Arc::new(stdlib::database::SqlRowValue),
                ),
            ];

            lst.into_iter()
                .map(|(name, func)| (name.to_string(), RuntimeValue::NativeFunction(func)))
                .collect()
        })
    }
}
