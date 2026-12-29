use crate::{
    native::{r#async, calibre_panic, fs, json},
    values::{
        aggregate, big, clone, enums, hasher, list, operation, range, reader,
        string::{self, GcString},
    },
};
use astro_float::RoundingMode;

pub mod exit;
pub mod gc;
pub mod native;
pub mod registry;
pub mod scheduler;
pub mod values;

pub const BIG_PRECISION: usize = 128;
pub const BIG_ROUNDING: RoundingMode = RoundingMode::ToEven;

pub fn panic_with(message: &str) -> ! {
    calibre_panic(
        GcString {
            data: message.to_string(),
        }
        .alloc(),
    )
}

#[derive(Debug, Clone, Copy)]
pub struct RuntimeSymbol {
    pub name: &'static str,
    pub ptr: *const u8,
}

unsafe impl Send for RuntimeSymbol {}
unsafe impl Sync for RuntimeSymbol {}

pub fn get_runtime_symbols() -> &'static [RuntimeSymbol] {
    &[
        // memory
        RuntimeSymbol {
            name: "calibre_deep_clone",
            ptr: clone::calibre_deep_clone as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_deref",
            ptr: values::calibre_deref as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_deref_dyn",
            ptr: values::calibre_deref_dyn as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_deref_ref",
            ptr: values::calibre_deref_ref as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_set_type",
            ptr: values::calibre_gc_set_type as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_type_register",
            ptr: registry::calibre_type_register as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_type_register_member",
            ptr: registry::calibre_type_register_member as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_is_type_id",
            ptr: registry::calibre_is_type_id as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_dyn_field",
            ptr: aggregate::calibre_dyn_field as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_dyn_box",
            ptr: aggregate::calibre_dyn_box as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_dyn_unbox",
            ptr: values::calibre_dyn_unbox as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_ptr_get",
            ptr: values::convert::calibre_ptr_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_set_ref",
            ptr: values::calibre_set_ref as *const u8,
        },
        // operation
        RuntimeSymbol {
            name: "calibre_comparison",
            ptr: operation::calibre_comparison as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_binary",
            ptr: operation::calibre_binary as *const u8,
        },
        // gc
        RuntimeSymbol {
            name: "calibre_gc_collect",
            ptr: gc::calibre_gc_collect as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_stats",
            ptr: gc::calibre_gc_stats as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_add_root",
            ptr: gc::calibre_gc_add_root as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_remove_root",
            ptr: gc::calibre_gc_remove_root as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_frame_root",
            ptr: gc::calibre_gc_frame_root as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_frame_root_perm",
            ptr: gc::calibre_gc_frame_root_perm as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_root_mark",
            ptr: gc::calibre_gc_root_mark as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_root_restore",
            ptr: gc::calibre_gc_root_restore as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_temp_mark",
            ptr: gc::calibre_gc_temp_mark as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_temp_restore",
            ptr: gc::calibre_gc_temp_restore as *const u8,
        },
        // big
        RuntimeSymbol {
            name: "calibre_gc_alloc_big_from_float",
            ptr: big::calibre_gc_alloc_big_from_float as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_alloc_big",
            ptr: big::calibre_gc_alloc_big as *const u8,
        },
        // reader
        RuntimeSymbol {
            name: "calibre_reader_next",
            ptr: reader::calibre_reader_next as *const u8,
        },
        // range
        RuntimeSymbol {
            name: "calibre_range_slice",
            ptr: range::calibre_range_slice as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_range_index",
            ptr: range::calibre_range_index as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_range_index_option",
            ptr: range::calibre_range_index_option as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_range_slice_option",
            ptr: range::calibre_range_slice_option as *const u8,
        },
        // string
        RuntimeSymbol {
            name: "calibre_gc_alloc_string",
            ptr: string::calibre_gc_alloc_string as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_string_from_utf8",
            ptr: string::calibre_gc_string_from_utf8 as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_string_push",
            ptr: string::calibre_string_push as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_to_string",
            ptr: string::calibre_to_string as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_as",
            ptr: values::convert::calibre_as as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_string_index",
            ptr: string::calibre_string_index as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_string_slice",
            ptr: string::calibre_string_slice as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_string_index_option",
            ptr: string::calibre_string_index_option as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_string_slice_option",
            ptr: string::calibre_string_slice_option as *const u8,
        },
        // aggregate
        RuntimeSymbol {
            name: "calibre_gc_alloc_aggregate",
            ptr: aggregate::calibre_gc_alloc_aggregate as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_aggregate_set_field",
            ptr: aggregate::calibre_aggregate_set_field as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_aggregate_get_field_and_deref",
            ptr: aggregate::calibre_aggregate_get_field_and_deref as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_aggregate_get_field",
            ptr: aggregate::calibre_aggregate_get_field as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_aggregate_ref_get_field",
            ptr: aggregate::calibre_aggregate_ref_get_field as *const u8,
        },
        // ffi
        #[cfg(all(feature = "ffi", not(target_arch = "wasm32")))]
        RuntimeSymbol {
            name: "calibre_ffi_call",
            ptr: values::ffi::calibre_ffi_call as *const u8,
        },
        #[cfg(all(feature = "ffi", not(target_arch = "wasm32")))]
        RuntimeSymbol {
            name: "calibre_ffi_call_ptr",
            ptr: values::ffi::calibre_ffi_call_ptr as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_is_host",
            ptr: values::calibre_is_host as *const u8,
        },
        // closure
        RuntimeSymbol {
            name: "calibre_fn_closure_new",
            ptr: values::closure::calibre_fn_closure_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fn_entry",
            ptr: values::closure::calibre_fn_entry as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_value_cell_new",
            ptr: values::closure::calibre_value_cell_new as *const u8,
        },
        // list
        RuntimeSymbol {
            name: "calibre_gc_alloc_list",
            ptr: list::calibre_gc_alloc_list as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_set_index",
            ptr: list::calibre_list_set_index as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_push",
            ptr: list::calibre_list_push as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_index",
            ptr: list::calibre_list_index as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_index_option",
            ptr: list::calibre_list_index_option as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_ref_index",
            ptr: list::calibre_list_ref_index as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_slice",
            ptr: list::calibre_list_slice as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_slice_option",
            ptr: list::calibre_list_slice_option as *const u8,
        },
        // enums
        RuntimeSymbol {
            name: "calibre_option_none",
            ptr: enums::calibre_option_none as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_option_some",
            ptr: enums::calibre_option_some as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_result_ok",
            ptr: enums::calibre_result_ok as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_result_err",
            ptr: enums::calibre_result_err as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_enum_get",
            ptr: enums::calibre_enum_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_enum_ref_get",
            ptr: enums::calibre_enum_ref_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_enum_discriminant",
            ptr: enums::calibre_enum_discriminant as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_gc_alloc_enum",
            ptr: enums::calibre_gc_alloc_enum as *const u8,
        },
        // native
        RuntimeSymbol {
            name: "calibre_console_input",
            ptr: native::calibre_console_input as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_console_output",
            ptr: native::calibre_console_output as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_len",
            ptr: native::calibre_len as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_min_or_zero",
            ptr: native::calibre_min_or_zero as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_panic",
            ptr: native::calibre_panic as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_trim",
            ptr: native::calibre_trim as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_exit",
            ptr: native::calibre_exit as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_exit_check",
            ptr: exit::calibre_exit_check as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_exit_flush",
            ptr: exit::calibre_exit_flush as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_wait",
            ptr: native::calibre_wait as *const u8,
        },
        // native console
        RuntimeSymbol {
            name: "calibre_console_input_stream",
            ptr: native::console::calibre_console_input_stream as *const u8,
        },
        // native env
        RuntimeSymbol {
            name: "calibre_env_get_all",
            ptr: native::env::calibre_env_get_all as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_env_get",
            ptr: native::env::calibre_env_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_env_var",
            ptr: native::env::calibre_env_var as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_env_set_var",
            ptr: native::env::calibre_env_set_var as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_env_remove_var",
            ptr: native::env::calibre_env_remove_var as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_env_vars",
            ptr: native::env::calibre_env_vars as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_env_load_all",
            ptr: native::env::calibre_env_load_all as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_env_terminal_size",
            ptr: native::env::calibre_env_terminal_size as *const u8,
        },
        // native str
        RuntimeSymbol {
            name: "calibre_str_char_lowercase",
            ptr: native::str::calibre_str_char_lowercase as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_char_uppercase",
            ptr: native::str::calibre_str_char_uppercase as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_split",
            ptr: native::str::calibre_str_split as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_contains",
            ptr: native::str::calibre_str_contains as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_starts_with",
            ptr: native::str::calibre_str_starts_with as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_ends_with",
            ptr: native::str::calibre_str_ends_with as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_percent_decode",
            ptr: native::str::calibre_str_percent_decode as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_to_bytes",
            ptr: native::str::calibre_str_to_bytes as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_str_from_bytes",
            ptr: native::str::calibre_str_from_bytes as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_compression_compress",
            ptr: native::compression::calibre_compression_compress as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_compression_decompress",
            ptr: native::compression::calibre_compression_decompress as *const u8,
        },
        // native crypto
        RuntimeSymbol {
            name: "calibre_crypto_sha256",
            ptr: native::crypto::calibre_crypto_sha256 as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_crypto_sha512",
            ptr: native::crypto::calibre_crypto_sha512 as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_crypto_blake3",
            ptr: native::crypto::calibre_crypto_blake3 as *const u8,
        },
        // native libc
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_libc_get_c_errno",
            ptr: native::libc::calibre_libc_get_c_errno as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_libc_get_c_errno_description",
            ptr: native::libc::calibre_libc_get_c_errno_description as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_libc_set_c_errno",
            ptr: native::libc::calibre_libc_set_c_errno as *const u8,
        },
        // native list
        RuntimeSymbol {
            name: "calibre_list_raw_remove",
            ptr: native::list::calibre_list_raw_remove as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_raw_insert",
            ptr: native::list::calibre_list_raw_insert as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_raw_push",
            ptr: native::list::calibre_list_raw_push as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_raw_push_front",
            ptr: native::list::calibre_list_raw_push_front as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_list_raw_pop_front",
            ptr: native::list::calibre_list_raw_pop_front as *const u8,
        },
        // native array
        RuntimeSymbol {
            name: "calibre_array_matmul",
            ptr: native::array::calibre_array_matmul as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_array_transpose",
            ptr: native::array::calibre_array_transpose as *const u8,
        },
        // native random
        RuntimeSymbol {
            name: "calibre_random_rand",
            ptr: native::random::calibre_random_rand as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_random_seed",
            ptr: native::random::calibre_random_seed as *const u8,
        },
        // native time
        RuntimeSymbol {
            name: "calibre_time_unix_now",
            ptr: native::time::calibre_time_unix_now as *const u8,
        },
        // native math
        RuntimeSymbol {
            name: "calibre_math_sin",
            ptr: native::math::calibre_math_sin as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_cos",
            ptr: native::math::calibre_math_cos as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_tan",
            ptr: native::math::calibre_math_tan as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_asin",
            ptr: native::math::calibre_math_asin as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_acos",
            ptr: native::math::calibre_math_acos as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_atan",
            ptr: native::math::calibre_math_atan as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_atan2",
            ptr: native::math::calibre_math_atan2 as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_exp",
            ptr: native::math::calibre_math_exp as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_ln",
            ptr: native::math::calibre_math_ln as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_math_cbrt",
            ptr: native::math::calibre_math_cbrt as *const u8,
        },
        // native regex
        RuntimeSymbol {
            name: "calibre_regex_is_match",
            ptr: native::regex::calibre_regex_is_match as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_regex_find",
            ptr: native::regex::calibre_regex_find as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_regex_replace",
            ptr: native::regex::calibre_regex_replace as *const u8,
        },
        // hasher
        RuntimeSymbol {
            name: "calibre_hash_init",
            ptr: hasher::calibre_hash_init as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hash_add",
            ptr: hasher::calibre_hash_add as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hash_single",
            ptr: hasher::calibre_hash_single as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hash_finish",
            ptr: hasher::calibre_hash_finish as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_memo_contains",
            ptr: hasher::calibre_memo_contains as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_memo_get",
            ptr: hasher::calibre_memo_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_memo_set",
            ptr: hasher::calibre_memo_set as *const u8,
        },
        // native fs
        RuntimeSymbol {
            name: "calibre_fs_path_new",
            ptr: fs::calibre_fs_path_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_as_str",
            ptr: fs::calibre_fs_path_as_str as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_exists",
            ptr: fs::calibre_fs_path_exists as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_file_type",
            ptr: fs::calibre_fs_path_file_type as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_canonicalize",
            ptr: fs::calibre_fs_path_canonicalize as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_parent",
            ptr: fs::calibre_fs_path_parent as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_file_name",
            ptr: fs::calibre_fs_path_file_name as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_extension",
            ptr: fs::calibre_fs_path_extension as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_stem",
            ptr: fs::calibre_fs_path_stem as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_join",
            ptr: fs::calibre_fs_path_join as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_with_extension",
            ptr: fs::calibre_fs_path_with_extension as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_with_file_name",
            ptr: fs::calibre_fs_path_with_file_name as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_read_dir",
            ptr: fs::calibre_fs_path_read_dir as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_direntry_path",
            ptr: fs::calibre_fs_direntry_path as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_direntry_file_name",
            ptr: fs::calibre_fs_direntry_file_name as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_direntry_file_type",
            ptr: fs::calibre_fs_direntry_file_type as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_path_metadata",
            ptr: fs::calibre_fs_path_metadata as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_direntry_metadata",
            ptr: fs::calibre_fs_direntry_metadata as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_metadata_file_type",
            ptr: fs::calibre_fs_metadata_file_type as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_metadata_len",
            ptr: fs::calibre_fs_metadata_len as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_metadata_modified",
            ptr: fs::calibre_fs_metadata_modified as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_metadata_created",
            ptr: fs::calibre_fs_metadata_created as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_metadata_accessed",
            ptr: fs::calibre_fs_metadata_accessed as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_metadata_is_readonly",
            ptr: fs::calibre_fs_metadata_is_readonly as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_open",
            ptr: fs::calibre_fs_file_open as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_close",
            ptr: fs::calibre_fs_file_close as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_write",
            ptr: fs::calibre_fs_file_write as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_write_line",
            ptr: fs::calibre_fs_file_write_line as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_read_all",
            ptr: fs::calibre_fs_file_read_all as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_read_bytes",
            ptr: fs::calibre_fs_file_read_bytes as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_stream_lines",
            ptr: fs::calibre_fs_file_stream_lines as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_file_flush",
            ptr: fs::calibre_fs_file_flush as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_dir_create",
            ptr: fs::calibre_fs_dir_create as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_dir_create_all",
            ptr: fs::calibre_fs_dir_create_all as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_dir_remove",
            ptr: fs::calibre_fs_dir_remove as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_fs_dir_remove_all",
            ptr: fs::calibre_fs_dir_remove_all as *const u8,
        },
        // native json
        RuntimeSymbol {
            name: "calibre_json_parse_value",
            ptr: json::calibre_json_parse_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_stringify_value",
            ptr: json::calibre_json_stringify_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_kind_value",
            ptr: json::calibre_json_kind_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_get_value",
            ptr: json::calibre_json_get_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_get_index_value",
            ptr: json::calibre_json_get_index_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_len_value",
            ptr: json::calibre_json_len_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_as_bool_value",
            ptr: json::calibre_json_as_bool_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_as_number_value",
            ptr: json::calibre_json_as_number_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_as_string_value",
            ptr: json::calibre_json_as_string_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_keys_value",
            ptr: json::calibre_json_keys_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_values_value",
            ptr: json::calibre_json_values_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_value_from",
            ptr: json::calibre_json_value_from as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_object_new",
            ptr: json::calibre_json_object_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_object_set",
            ptr: json::calibre_json_object_set as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_array_new",
            ptr: json::calibre_json_array_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_array_push",
            ptr: json::calibre_json_array_push as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_json_array_set",
            ptr: json::calibre_json_array_set as *const u8,
        },
        // native reflect
        RuntimeSymbol {
            name: "calibre_reflect_register_default",
            ptr: native::reflect::calibre_reflect_register_default as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_of_value",
            ptr: native::reflect::calibre_reflect_type_of_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_named_value",
            ptr: native::reflect::calibre_reflect_type_named_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_name_value",
            ptr: native::reflect::calibre_reflect_type_name_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_kind_value",
            ptr: native::reflect::calibre_reflect_type_kind_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_fields_value",
            ptr: native::reflect::calibre_reflect_type_fields_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_field_value",
            ptr: native::reflect::calibre_reflect_type_field_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_variants_value",
            ptr: native::reflect::calibre_reflect_type_variants_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_type_new_value",
            ptr: native::reflect::calibre_reflect_type_new_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_field_get_value",
            ptr: native::reflect::calibre_reflect_field_get_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_field_set_value",
            ptr: native::reflect::calibre_reflect_field_set_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_enum_variant_value",
            ptr: native::reflect::calibre_reflect_enum_variant_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_reflect_enum_payload_value",
            ptr: native::reflect::calibre_reflect_enum_payload_value as *const u8,
        },
        // native database
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_database_sqlite_connect",
            ptr: native::database::calibre_database_sqlite_connect as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_database_sqlite_close",
            ptr: native::database::calibre_database_sqlite_close as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_database_sqlite_execute",
            ptr: native::database::calibre_database_sqlite_execute as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_database_sqlite_query",
            ptr: native::database::calibre_database_sqlite_query as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_database_sql_row_value",
            ptr: native::database::calibre_database_sql_row_value as *const u8,
        },
        // native collections
        RuntimeSymbol {
            name: "calibre_hashmap_new",
            ptr: native::collections::calibre_hashmap_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_set",
            ptr: native::collections::calibre_hashmap_set as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_get",
            ptr: native::collections::calibre_hashmap_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_remove",
            ptr: native::collections::calibre_hashmap_remove as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_contains",
            ptr: native::collections::calibre_hashmap_contains as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_len",
            ptr: native::collections::calibre_hashmap_len as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_keys",
            ptr: native::collections::calibre_hashmap_keys as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_values",
            ptr: native::collections::calibre_hashmap_values as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_entries",
            ptr: native::collections::calibre_hashmap_entries as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashmap_clear",
            ptr: native::collections::calibre_hashmap_clear as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashset_new",
            ptr: native::collections::calibre_hashset_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashset_add",
            ptr: native::collections::calibre_hashset_add as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashset_remove",
            ptr: native::collections::calibre_hashset_remove as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashset_contains",
            ptr: native::collections::calibre_hashset_contains as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashset_len",
            ptr: native::collections::calibre_hashset_len as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashset_values",
            ptr: native::collections::calibre_hashset_values as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_hashset_clear",
            ptr: native::collections::calibre_hashset_clear as *const u8,
        },
        // native net
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_connect",
            ptr: native::net::calibre_net_tcp_connect as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tls_connect",
            ptr: native::net::calibre_net_tls_connect as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tls_connect_timeout",
            ptr: native::net::calibre_net_tls_connect_timeout as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tls_accept",
            ptr: native::net::calibre_net_tls_accept as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_listen",
            ptr: native::net::calibre_net_tcp_listen as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_accept",
            ptr: native::net::calibre_net_tcp_accept as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_read",
            ptr: native::net::calibre_net_tcp_read as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_read_exact",
            ptr: native::net::calibre_net_tcp_read_exact as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_read_line",
            ptr: native::net::calibre_net_tcp_read_line as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_write",
            ptr: native::net::calibre_net_tcp_write as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_close",
            ptr: native::net::calibre_net_tcp_close as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_set_timeout",
            ptr: native::net::calibre_net_tcp_set_timeout as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_connect_timeout",
            ptr: native::net::calibre_net_tcp_connect_timeout as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_write_bytes",
            ptr: native::net::calibre_net_tcp_write_bytes as *const u8,
        },
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_net_tcp_read_bytes",
            ptr: native::net::calibre_net_tcp_read_bytes as *const u8,
        },
        // native process
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeSymbol {
            name: "calibre_process_raw_exec",
            ptr: native::process::calibre_process_raw_exec as *const u8,
        },
        // native async
        RuntimeSymbol {
            name: "calibre_select_wait",
            ptr: r#async::calibre_select_wait as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_channel_new",
            ptr: r#async::calibre_channel_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_channel_send",
            ptr: r#async::calibre_channel_send as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_channel_get",
            ptr: r#async::calibre_channel_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_channel_close",
            ptr: r#async::calibre_channel_close as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_channel_closed",
            ptr: r#async::calibre_channel_closed as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_new",
            ptr: r#async::calibre_mutex_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_lock",
            ptr: r#async::calibre_mutex_lock as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_unlock",
            ptr: r#async::calibre_mutex_unlock as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_try_lock",
            ptr: r#async::calibre_mutex_try_lock as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_locked",
            ptr: r#async::calibre_mutex_locked as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_get",
            ptr: r#async::calibre_mutex_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_peek",
            ptr: r#async::calibre_mutex_peek as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_mutex_store",
            ptr: r#async::calibre_mutex_store as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_waitgroup_new",
            ptr: r#async::calibre_waitgroup_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_waitgroup_raw_add",
            ptr: r#async::calibre_waitgroup_raw_add as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_waitgroup_raw_done",
            ptr: r#async::calibre_waitgroup_raw_done as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_waitgroup_join",
            ptr: r#async::calibre_waitgroup_join as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_waitgroup_wait",
            ptr: r#async::calibre_waitgroup_wait as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_waitgroup_count",
            ptr: r#async::calibre_waitgroup_count as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_task_wait",
            ptr: r#async::calibre_task_wait as *const u8,
        },
        // native cond
        RuntimeSymbol {
            name: "calibre_cond_new",
            ptr: r#async::calibre_cond_new as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_lock",
            ptr: r#async::calibre_cond_lock as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_unlock",
            ptr: r#async::calibre_cond_unlock as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_try_lock",
            ptr: r#async::calibre_cond_try_lock as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_is_locked",
            ptr: r#async::calibre_cond_is_locked as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_wait",
            ptr: r#async::calibre_cond_wait as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_signal",
            ptr: r#async::calibre_cond_signal as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_broadcast",
            ptr: r#async::calibre_cond_broadcast as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_cond_subscribe",
            ptr: r#async::calibre_cond_subscribe as *const u8,
        },
        // native context
        RuntimeSymbol {
            name: "calibre_context_background",
            ptr: native::context::calibre_context_background as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_with_cancel",
            ptr: native::context::calibre_context_with_cancel as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_with_timeout",
            ptr: native::context::calibre_context_with_timeout as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_with_deadline",
            ptr: native::context::calibre_context_with_deadline as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_with_value",
            ptr: native::context::calibre_context_with_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_cancel",
            ptr: native::context::calibre_context_cancel as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_done",
            ptr: native::context::calibre_context_done as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_err",
            ptr: native::context::calibre_context_err as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_value",
            ptr: native::context::calibre_context_value as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_deadline",
            ptr: native::context::calibre_context_deadline as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_context_has_deadline",
            ptr: native::context::calibre_context_has_deadline as *const u8,
        },
        // scheduler
        RuntimeSymbol {
            name: "calibre_scheduler_configure",
            ptr: scheduler::calibre_scheduler_configure as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_spawn_task",
            ptr: scheduler::calibre_spawn_task as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_task_local_get",
            ptr: scheduler::calibre_task_local_get as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_task_local_set",
            ptr: scheduler::calibre_task_local_set as *const u8,
        },
        RuntimeSymbol {
            name: "calibre_scheduler_drain",
            ptr: scheduler::calibre_scheduler_drain as *const u8,
        },
    ]
}
