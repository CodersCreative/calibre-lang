use calibre_lir::{
    FullyQualifiedPath, Key, MirDataType, TemplateType, TypeKey, VariableKey,
    environment::LirRegistry,
};
use cranelift::prelude::*;
use rustc_hash::FxHashMap;
use std::sync::OnceLock;
use ustr::Ustr;

#[derive(Clone, Copy, Debug)]
pub enum ArgumentKind {
    Direct,
    TagPayload,
}

#[derive(Clone, Debug)]
pub struct RuntimeFunction {
    pub params: Vec<(Type, ArgumentKind)>,
    pub returns: Option<Type>,
    pub typed_return: Option<MirDataType>,
}

pub(crate) fn runtime_functions() -> &'static FxHashMap<&'static str, RuntimeFunction> {
    static SIGNATURES: OnceLock<FxHashMap<&'static str, RuntimeFunction>> = OnceLock::new();

    SIGNATURES.get_or_init(|| {
        let lst = [
            (
                "calibre_gc_alloc_list",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_gc_alloc_string",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_gc_string_from_utf8",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_gc_alloc_big_from_float",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Big),
                },
            ),
            (
                "calibre_gc_alloc_big",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Big),
                },
            ),
            (
                "calibre_reader_next",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_gc_alloc_aggregate",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_aggregate_set_field",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_aggregate_get_field_and_deref",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_aggregate_get_field",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_aggregate_ref_get_field",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_fn_closure_new",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_is_host",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_fn_entry",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_value_cell_new",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_ffi_call",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_ffi_call_ptr",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_deref",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_ptr_get",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_deref_dyn",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_deref_ref",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_gc_set_type",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_type_register",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_type_register_member",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_is_type_id",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_dyn_field",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_dyn_box",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_dyn_unbox",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_set_ref",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_deep_clone",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_list_set_index",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_list_push",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_list_index",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_list_index_option",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_list_ref_index",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_list_slice",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_list_slice_option",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_gc_collect",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_gc_stats",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_gc_add_root",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_gc_remove_root",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_gc_frame_root",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_gc_frame_root_perm",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_gc_root_mark",
                RuntimeFunction {
                    params: vec![],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_gc_root_restore",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_gc_temp_mark",
                RuntimeFunction {
                    params: vec![],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_gc_temp_restore",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_range_index",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_range_slice",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Range),
                },
            ),
            (
                "calibre_range_index_option",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_range_slice_option",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_comparison",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_binary",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_option_none",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_option_some",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_result_ok",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Dynamic),
                        err: Box::new(MirDataType::Dynamic),
                    }),
                },
            ),
            (
                "calibre_result_err",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Dynamic),
                        err: Box::new(MirDataType::Dynamic),
                    }),
                },
            ),
            (
                "calibre_enum_get",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_enum_ref_get",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_enum_discriminant",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::UInt),
                },
            ),
            (
                "calibre_gc_alloc_enum",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Struct {
                        identifier: TypeKey::from("1"),
                    }),
                },
            ),
            (
                "calibre_panic",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_console_input",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_console_output",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_to_string",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_as",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_string_index",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I32),
                    typed_return: Some(MirDataType::Char),
                },
            ),
            (
                "calibre_string_slice",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_string_index_option",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_string_slice_option",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_string_push",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I32, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_trim",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_exit",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_exit_check",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_exit_flush",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_wait",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_len",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::UInt),
                },
            ),
            (
                "calibre_min_or_zero",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            // console
            (
                "calibre_console_input_stream",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Template(Box::new(TemplateType::Struct {
                        identifier: TypeKey {
                            fully_qualified_path: FullyQualifiedPath::combine(
                                None,
                                Ustr::from("gen"),
                            ),
                        },
                        generic_types: vec![TemplateType::Str],
                    }))),
                },
            ),
            // env
            (
                "calibre_env_get_all",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_env_get",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_env_var",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_env_set_var",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_env_remove_var",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_env_vars",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Tuple(vec![
                        MirDataType::Str,
                        MirDataType::Str,
                    ])))),
                },
            ),
            (
                "calibre_env_vars",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Tuple(vec![
                        MirDataType::Str,
                        MirDataType::Str,
                    ])))),
                },
            ),
            (
                "calibre_env_load_all",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::UInt),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_env_terminal_size",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Array {
                        element: Box::new(MirDataType::UInt),
                        dimensions: vec![MirDataType::ConstInt(2)],
                    }))),
                },
            ),
            // str
            (
                "calibre_str_char_lowercase",
                RuntimeFunction {
                    params: vec![(types::I32, ArgumentKind::Direct)],
                    returns: Some(types::I32),
                    typed_return: Some(MirDataType::Char),
                },
            ),
            (
                "calibre_str_char_uppercase",
                RuntimeFunction {
                    params: vec![(types::I32, ArgumentKind::Direct)],
                    returns: Some(types::I32),
                    typed_return: Some(MirDataType::Char),
                },
            ),
            (
                "calibre_str_split",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_str_contains",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_str_starts_with",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_str_ends_with",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_str_percent_decode",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_str_to_bytes",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Byte))),
                },
            ),
            (
                "calibre_str_from_bytes",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Str),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_compression_compress",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::List(Box::new(MirDataType::Byte))),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_compression_decompress",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::List(Box::new(MirDataType::Byte))),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_write_bytes",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::UInt),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_read_bytes",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::List(Box::new(MirDataType::Byte))),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            // crypto
            (
                "calibre_crypto_sha256",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_crypto_sha512",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_crypto_blake3",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            // libc
            (
                "calibre_libc_get_c_errno",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_libc_get_c_errno_description",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_libc_set_c_errno",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            // list
            (
                "calibre_list_raw_remove",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_list_raw_insert",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_list_raw_push",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: Some(MirDataType::Null),
                },
            ),
            (
                "calibre_list_raw_push_front",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: Some(MirDataType::Null),
                },
            ),
            (
                "calibre_list_raw_pop_front",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            // array
            (
                "calibre_array_matmul",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_array_transpose",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            // random
            (
                "calibre_random_rand",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_random_seed",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            // time
            (
                "calibre_time_unix_now",
                RuntimeFunction {
                    params: vec![],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::UInt),
                },
            ),
            // math
            (
                "calibre_math_sin",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_cos",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_tan",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_asin",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_acos",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_atan",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_atan2",
                RuntimeFunction {
                    params: vec![
                        (types::F64, ArgumentKind::Direct),
                        (types::F64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_exp",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_ln",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            (
                "calibre_math_cbrt",
                RuntimeFunction {
                    params: vec![(types::F64, ArgumentKind::Direct)],
                    returns: Some(types::F64),
                    typed_return: Some(MirDataType::Float),
                },
            ),
            // regex
            (
                "calibre_regex_is_match",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_regex_find",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_regex_replace",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            // hasher
            (
                "calibre_hash_init",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_hash_add",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_hash_single",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: None,
                },
            ),
            (
                "calibre_hash_finish",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: None,
                },
            ),
            (
                "calibre_memo_contains",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_memo_get",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: None,
                },
            ),
            (
                "calibre_memo_set",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            // fs
            (
                "calibre_fs_path_new",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_fs_path_as_str",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_fs_path_exists",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_fs_path_file_type",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    // TODO Come back and type this
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_fs_path_canonicalize",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_path_parent",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Host))),
                },
            ),
            (
                "calibre_fs_path_file_name",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_fs_path_extension",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_fs_path_stem",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_fs_path_join",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_fs_path_with_extension",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_fs_path_with_file_name",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_fs_path_read_dir",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::List(Box::new(MirDataType::Host))),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_path_metadata",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_direntry_path",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_fs_direntry_file_name",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_fs_direntry_file_type",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        // TODO Come back and type this
                        ok: Box::new(MirDataType::Dynamic),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_direntry_metadata",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_metadata_file_type",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    // TODO Come back and type this
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_fs_metadata_len",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::UInt),
                },
            ),
            (
                "calibre_fs_metadata_modified",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::UInt),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_metadata_created",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::UInt),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_metadata_accessed",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::UInt),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_metadata_is_readonly",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_fs_file_open",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_file_close",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_file_write",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_file_write_line",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_file_read_all",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Str),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_file_read_bytes",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::List(Box::new(MirDataType::Byte))),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_file_stream_lines",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Template(Box::new(TemplateType::Struct {
                        identifier: TypeKey {
                            fully_qualified_path: FullyQualifiedPath::combine(
                                None,
                                Ustr::from("gen"),
                            ),
                        },
                        generic_types: vec![TemplateType::Str],
                    }))),
                },
            ),
            (
                "calibre_fs_file_flush",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_dir_create",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_dir_create_all",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_dir_remove",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_fs_dir_remove_all",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            // json
            (
                "calibre_json_parse_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_json_stringify_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I8, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Str),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_json_kind_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_json_get_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Host))),
                },
            ),
            (
                "calibre_json_get_index_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Host))),
                },
            ),
            (
                "calibre_json_len_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Int))),
                },
            ),
            (
                "calibre_json_as_bool_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Bool))),
                },
            ),
            (
                "calibre_json_as_number_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Float))),
                },
            ),
            (
                "calibre_json_as_string_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_json_keys_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::List(Box::new(
                        MirDataType::Str,
                    ))))),
                },
            ),
            (
                "calibre_json_values_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::List(Box::new(
                        MirDataType::Host,
                    ))))),
                },
            ),
            (
                "calibre_json_as_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            (
                "calibre_json_value_from",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_json_object_new",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_json_object_set",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_json_array_new",
                RuntimeFunction {
                    params: Vec::new(),
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_json_array_push",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_json_array_set",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            // reflect
            (
                "calibre_reflect_register_default",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_reflect_type_of_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_reflect_type_named_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Host))),
                },
            ),
            (
                "calibre_reflect_type_name_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_reflect_type_kind_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Str),
                },
            ),
            (
                "calibre_reflect_type_fields_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::List(Box::new(
                        MirDataType::Dynamic,
                    ))))),
                },
            ),
            (
                "calibre_reflect_type_field_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_reflect_type_variants_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::List(Box::new(
                        MirDataType::Dynamic,
                    ))))),
                },
            ),
            (
                "calibre_reflect_type_new_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_reflect_field_get_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_reflect_field_set_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_reflect_enum_variant_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_reflect_enum_payload_value",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_database_sqlite_connect",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_database_sqlite_close",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_database_sqlite_execute",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Dynamic),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_database_sqlite_query",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Dynamic),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_database_sql_row_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            // collections
            (
                "calibre_hashmap_new",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_hashmap_set",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_hashmap_get",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_hashmap_remove",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_hashmap_contains",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_hashmap_len",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_hashmap_keys",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_hashmap_values",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_hashmap_entries",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_hashmap_clear",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_hashset_new",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_hashset_add",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_hashset_remove",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_hashset_contains",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_hashset_len",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_hashset_values",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::List(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_hashset_clear",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            // net
            (
                "calibre_net_tcp_connect",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_listen",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_accept",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_read",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Str),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_read_line",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Str),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_write",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::UInt),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_close",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_set_timeout",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_connect_timeout",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tls_connect",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tls_connect_timeout",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Host),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tls_accept",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Null),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            (
                "calibre_net_tcp_read_exact",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Str),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            // process
            (
                "calibre_process_raw_exec",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Result {
                        ok: Box::new(MirDataType::Dynamic),
                        err: Box::new(MirDataType::Str),
                    }),
                },
            ),
            // async
            (
                "calibre_select_wait",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::TagPayload),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_channel_new",
                RuntimeFunction {
                    params: vec![],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_channel_send",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_channel_get",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_channel_close",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_channel_closed",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_mutex_new",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::TagPayload)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_mutex_lock",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_mutex_unlock",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_mutex_try_lock",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_mutex_locked",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_mutex_get",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_mutex_peek",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_mutex_store",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Null),
                },
            ),
            (
                "calibre_waitgroup_new",
                RuntimeFunction {
                    params: vec![],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_waitgroup_raw_add",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_waitgroup_raw_done",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_waitgroup_join",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_waitgroup_wait",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_waitgroup_count",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_task_wait",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Dynamic),
                },
            ),
            // native cond
            (
                "calibre_cond_new",
                RuntimeFunction {
                    params: vec![],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_cond_lock",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_cond_unlock",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_cond_try_lock",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_cond_is_locked",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            (
                "calibre_cond_wait",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_cond_signal",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_cond_broadcast",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_cond_subscribe",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            // context
            (
                "calibre_context_background",
                RuntimeFunction {
                    params: vec![],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_context_with_cancel",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_context_with_timeout",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_context_with_deadline",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_context_with_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::TagPayload),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_context_cancel",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_context_done",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_context_err",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Str))),
                },
            ),
            (
                "calibre_context_value",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::Dynamic))),
                },
            ),
            (
                "calibre_context_deadline",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Option(Box::new(MirDataType::UInt))),
                },
            ),
            (
                "calibre_context_has_deadline",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I8),
                    typed_return: Some(MirDataType::Bool),
                },
            ),
            // scheduler
            (
                "calibre_scheduler_configure",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_spawn_task",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Host),
                },
            ),
            (
                "calibre_task_local_get",
                RuntimeFunction {
                    params: vec![(types::I64, ArgumentKind::Direct)],
                    returns: Some(types::I64),
                    typed_return: Some(MirDataType::Int),
                },
            ),
            (
                "calibre_task_local_set",
                RuntimeFunction {
                    params: vec![
                        (types::I64, ArgumentKind::Direct),
                        (types::I64, ArgumentKind::Direct),
                    ],
                    returns: None,
                    typed_return: None,
                },
            ),
            (
                "calibre_scheduler_drain",
                RuntimeFunction {
                    params: vec![],
                    returns: None,
                    typed_return: None,
                },
            ),
        ];

        lst.into_iter().collect()
    })
}

pub(crate) fn natives() -> &'static FxHashMap<&'static str, &'static str> {
    static NATIVES: OnceLock<FxHashMap<&'static str, &'static str>> = OnceLock::new();

    NATIVES.get_or_init(|| {
        let lst = [
            ("ok", "calibre_result_ok"),
            ("err", "calibre_result_err"),
            ("some", "calibre_option_some"),
            ("console_panic", "calibre_panic"),
            ("console_output", "calibre_console_output"),
            ("console_input", "calibre_console_input"),
            ("trim", "calibre_trim"),
            ("exit", "calibre_exit"),
            ("wait", "calibre_wait"),
            ("len", "calibre_len"),
            ("min_or_zero", "calibre_min_or_zero"),
            // console
            ("console.input_stream", "calibre_console_input_stream"),
            // env
            ("env.get_all", "calibre_env_get_all"),
            ("env.get", "calibre_env_get"),
            ("env.var", "calibre_env_var"),
            ("env.set_var", "calibre_env_set_var"),
            ("env.remove_var", "calibre_env_remove_var"),
            ("env.vars", "calibre_env_vars"),
            ("env.load_all", "calibre_env_load_all"),
            ("env.terminal_size", "calibre_env_terminal_size"),
            // str
            ("str.split", "calibre_str_split"),
            ("str.contains", "calibre_str_contains"),
            ("str.starts_with", "calibre_str_starts_with"),
            ("str.ends_with", "calibre_str_ends_with"),
            ("str.percent_decode", "calibre_str_percent_decode"),
            ("str.to_bytes", "calibre_str_to_bytes"),
            ("str.from_bytes", "calibre_str_from_bytes"),
            ("compression.compress", "calibre_compression_compress"),
            ("compression.decompress", "calibre_compression_decompress"),
            ("net.tcp_write_bytes", "calibre_net_tcp_write_bytes"),
            ("net.tcp_read_bytes", "calibre_net_tcp_read_bytes"),
            ("str.char_lowercase", "calibre_str_char_lowercase"),
            ("str.char_uppercase", "calibre_str_char_uppercase"),
            // crypto
            ("crypto.sha256", "calibre_crypto_sha256"),
            ("crypto.sha512", "calibre_crypto_sha512"),
            ("crypto.blake3", "calibre_crypto_blake3"),
            // libc
            ("libc.get_c_errno", "calibre_libc_get_c_errno"),
            (
                "libc.get_c_errno_description",
                "calibre_libc_get_c_errno_description",
            ),
            ("libc.set_c_errno", "calibre_libc_set_c_errno"),
            // list
            ("list.raw_remove", "calibre_list_raw_remove"),
            ("list.raw_insert", "calibre_list_raw_insert"),
            ("list.raw_push", "calibre_list_raw_push"),
            ("list.raw_push_front", "calibre_list_raw_push_front"),
            ("list.raw_pop_front", "calibre_list_raw_pop_front"),
            // array
            ("array.matmul", "calibre_array_matmul"),
            ("array.transpose", "calibre_array_transpose"),
            // random
            ("random.rand", "calibre_random_rand"),
            ("random.seed", "calibre_random_seed"),
            // time
            ("time.unix_now", "calibre_time_unix_now"),
            // math
            ("math.sin", "calibre_math_sin"),
            ("math.cos", "calibre_math_cos"),
            ("math.tan", "calibre_math_tan"),
            ("math.asin", "calibre_math_asin"),
            ("math.acos", "calibre_math_acos"),
            ("math.atan", "calibre_math_atan"),
            ("math.atan2", "calibre_math_atan2"),
            ("math.exp", "calibre_math_exp"),
            ("math.ln", "calibre_math_ln"),
            ("math.cbrt", "calibre_math_cbrt"),
            // regex
            ("regex.is_match", "calibre_regex_is_match"),
            ("regex.find", "calibre_regex_find"),
            ("regex.replace", "calibre_regex_replace"),
            // fs
            ("fs.path_new", "calibre_fs_path_new"),
            ("fs.path_as_str", "calibre_fs_path_as_str"),
            ("fs.path_exists", "calibre_fs_path_exists"),
            ("fs.path_file_type", "calibre_fs_path_file_type"),
            ("fs.path_canonicalize", "calibre_fs_path_canonicalize"),
            ("fs.path_parent", "calibre_fs_path_parent"),
            ("fs.path_file_name", "calibre_fs_path_file_name"),
            ("fs.path_extension", "calibre_fs_path_extension"),
            ("fs.path_stem", "calibre_fs_path_stem"),
            ("fs.path_join", "calibre_fs_path_join"),
            ("fs.path_with_extension", "calibre_fs_path_with_extension"),
            ("fs.path_with_file_name", "calibre_fs_path_with_file_name"),
            ("fs.path_read_dir", "calibre_fs_path_read_dir"),
            ("fs.path_metadata", "calibre_fs_path_metadata"),
            ("fs.direntry_path", "calibre_fs_direntry_path"),
            ("fs.direntry_file_name", "calibre_fs_direntry_file_name"),
            ("fs.direntry_file_type", "calibre_fs_direntry_file_type"),
            ("fs.direntry_metadata", "calibre_fs_direntry_metadata"),
            ("fs.metadata_file_type", "calibre_fs_metadata_file_type"),
            ("fs.metadata_len", "calibre_fs_metadata_len"),
            ("fs.metadata_modified", "calibre_fs_metadata_modified"),
            ("fs.metadata_created", "calibre_fs_metadata_created"),
            ("fs.metadata_accessed", "calibre_fs_metadata_accessed"),
            ("fs.metadata_is_readonly", "calibre_fs_metadata_is_readonly"),
            ("fs.file_open", "calibre_fs_file_open"),
            ("fs.file_close", "calibre_fs_file_close"),
            ("fs.file_write", "calibre_fs_file_write"),
            ("fs.file_write_line", "calibre_fs_file_write_line"),
            ("fs.file_read_all", "calibre_fs_file_read_all"),
            ("fs.file_read_bytes", "calibre_fs_file_read_bytes"),
            ("fs.file_stream_lines", "calibre_fs_file_stream_lines"),
            ("fs.file_flush", "calibre_fs_file_flush"),
            ("fs.dir_create", "calibre_fs_dir_create"),
            ("fs.dir_create_all", "calibre_fs_dir_create_all"),
            ("fs.dir_remove", "calibre_fs_dir_remove"),
            ("fs.dir_remove_all", "calibre_fs_dir_remove_all"),
            // json
            ("json.parse_value", "calibre_json_parse_value"),
            ("json.stringify_value", "calibre_json_stringify_value"),
            ("json.kind_value", "calibre_json_kind_value"),
            ("json.get_value", "calibre_json_get_value"),
            ("json.get_index_value", "calibre_json_get_index_value"),
            ("json.len_value", "calibre_json_len_value"),
            ("json.as_bool_value", "calibre_json_as_bool_value"),
            ("json.as_number_value", "calibre_json_as_number_value"),
            ("json.as_string_value", "calibre_json_as_string_value"),
            ("json.keys_value", "calibre_json_keys_value"),
            ("json.values_value", "calibre_json_values_value"),
            ("json.value_from", "calibre_json_value_from"),
            ("json.object_new", "calibre_json_object_new"),
            ("json.object_set", "calibre_json_object_set"),
            ("json.array_new", "calibre_json_array_new"),
            ("json.array_push", "calibre_json_array_push"),
            ("json.array_set", "calibre_json_array_set"),
            // reflect
            ("reflect.type_of_value", "calibre_reflect_type_of_value"),
            (
                "reflect.type_named_value",
                "calibre_reflect_type_named_value",
            ),
            ("reflect.type_name_value", "calibre_reflect_type_name_value"),
            ("reflect.type_kind_value", "calibre_reflect_type_kind_value"),
            (
                "reflect.type_fields_value",
                "calibre_reflect_type_fields_value",
            ),
            (
                "reflect.type_field_value",
                "calibre_reflect_type_field_value",
            ),
            (
                "reflect.type_variants_value",
                "calibre_reflect_type_variants_value",
            ),
            ("reflect.type_new_value", "calibre_reflect_type_new_value"),
            ("reflect.field_get_value", "calibre_reflect_field_get_value"),
            ("reflect.field_set_value", "calibre_reflect_field_set_value"),
            (
                "reflect.enum_variant_value",
                "calibre_reflect_enum_variant_value",
            ),
            (
                "reflect.enum_payload_value",
                "calibre_reflect_enum_payload_value",
            ),
            // database
            ("database.sqlite_connect", "calibre_database_sqlite_connect"),
            ("database.sqlite_close", "calibre_database_sqlite_close"),
            ("database.sqlite_execute", "calibre_database_sqlite_execute"),
            ("database.sqlite_query", "calibre_database_sqlite_query"),
            ("database.sql_row_value", "calibre_database_sql_row_value"),
            // collections
            ("collections.hashmap_new", "calibre_hashmap_new"),
            ("collections.hashmap_set", "calibre_hashmap_set"),
            ("collections.hashmap_get", "calibre_hashmap_get"),
            ("collections.hashmap_remove", "calibre_hashmap_remove"),
            ("collections.hashmap_contains", "calibre_hashmap_contains"),
            ("collections.hashmap_len", "calibre_hashmap_len"),
            ("collections.hashmap_keys", "calibre_hashmap_keys"),
            ("collections.hashmap_values", "calibre_hashmap_values"),
            ("collections.hashmap_entries", "calibre_hashmap_entries"),
            ("collections.hashmap_clear", "calibre_hashmap_clear"),
            ("collections.hashset_new", "calibre_hashset_new"),
            ("collections.hashset_add", "calibre_hashset_add"),
            ("collections.hashset_remove", "calibre_hashset_remove"),
            ("collections.hashset_contains", "calibre_hashset_contains"),
            ("collections.hashset_len", "calibre_hashset_len"),
            ("collections.hashset_values", "calibre_hashset_values"),
            ("collections.hashset_clear", "calibre_hashset_clear"),
            // net
            ("net.tcp_connect", "calibre_net_tcp_connect"),
            ("net.tcp_listen", "calibre_net_tcp_listen"),
            ("net.tcp_accept", "calibre_net_tcp_accept"),
            ("net.tcp_read", "calibre_net_tcp_read"),
            ("net.tcp_read_exact", "calibre_net_tcp_read_exact"),
            ("net.tcp_read_line", "calibre_net_tcp_read_line"),
            ("net.tcp_write", "calibre_net_tcp_write"),
            ("net.tcp_close", "calibre_net_tcp_close"),
            ("net.tcp_set_timeout", "calibre_net_tcp_set_timeout"),
            ("net.tcp_connect_timeout", "calibre_net_tcp_connect_timeout"),
            ("net.tls_connect", "calibre_net_tls_connect"),
            ("net.tls_connect_timeout", "calibre_net_tls_connect_timeout"),
            ("net.tls_accept", "calibre_net_tls_accept"),
            // process
            ("process.raw_exec", "calibre_process_raw_exec"),
            // async
            ("select_wait", "calibre_select_wait"),
            ("async.channel_new", "calibre_channel_new"),
            ("async.channel_send", "calibre_channel_send"),
            ("async.channel_get", "calibre_channel_get"),
            ("async.channel_close", "calibre_channel_close"),
            ("async.channel_closed", "calibre_channel_closed"),
            ("async.mutex_new", "calibre_mutex_new"),
            ("async.mutex_lock", "calibre_mutex_lock"),
            ("async.mutex_unlock", "calibre_mutex_unlock"),
            ("async.mutex_try_lock", "calibre_mutex_try_lock"),
            ("async.mutex_locked", "calibre_mutex_locked"),
            ("async.mutex_get", "calibre_mutex_get"),
            ("async.mutex_peek", "calibre_mutex_peek"),
            ("async.mutex_store", "calibre_mutex_store"),
            ("async.waitgroup_new", "calibre_waitgroup_new"),
            ("async.waitgroup_raw_add", "calibre_waitgroup_raw_add"),
            ("async.waitgroup_raw_done", "calibre_waitgroup_raw_done"),
            ("async.waitgroup_join", "calibre_waitgroup_join"),
            ("async.waitgroup_wait", "calibre_waitgroup_wait"),
            ("async.waitgroup_count", "calibre_waitgroup_count"),
            ("async.task_wait", "calibre_task_wait"),
            ("async.cond_new", "calibre_cond_new"),
            ("async.cond_lock", "calibre_cond_lock"),
            ("async.cond_unlock", "calibre_cond_unlock"),
            ("async.cond_try_lock", "calibre_cond_try_lock"),
            ("async.cond_is_locked", "calibre_cond_is_locked"),
            ("async.cond_wait", "calibre_cond_wait"),
            ("async.cond_signal", "calibre_cond_signal"),
            ("async.cond_broadcast", "calibre_cond_broadcast"),
            ("async.cond_subscribe", "calibre_cond_subscribe"),
            ("context.raw_default", "calibre_context_background"),
            ("context.raw_with_cancel", "calibre_context_with_cancel"),
            ("context.raw_with_timeout", "calibre_context_with_timeout"),
            ("context.raw_with_deadline", "calibre_context_with_deadline"),
            ("context.raw_with_value", "calibre_context_with_value"),
            ("context.raw_cancel", "calibre_context_cancel"),
            ("context.raw_done", "calibre_context_done"),
            ("context.raw_err", "calibre_context_err"),
            ("context.raw_value", "calibre_context_value"),
            ("context.raw_deadline", "calibre_context_deadline"),
            ("context.raw_has_deadline", "calibre_context_has_deadline"),
        ];

        lst.into_iter().collect()
    })
}

pub type Natives = FxHashMap<VariableKey, &'static str>;

pub(crate) fn build_native_mapping(registry: &LirRegistry) -> Natives {
    let mut map = FxHashMap::default();

    for (name, key) in &registry.natives {
        if let Key::VariableKey(var_key) = key {
            let base = registry.native_aliases.get(name).unwrap_or(name);

            if let Some(runtime_name) = natives().get(base.as_str()) {
                map.insert(var_key.clone(), *runtime_name);
            }
        }
    }

    map
}
