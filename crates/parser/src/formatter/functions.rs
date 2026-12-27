use crate::{
    ast::nodes::{
        AstNodeType, DestructurePattern, VarType,
        functions::{AstCall, AstCurry, AstExtern, AstFunction, CallArg, FunctionParam},
    },
    formatter::{AstFormatting, Formatter, handle_comment},
};
use rustc_hash::FxHashMap;

pub struct FunctionPreFormat {
    generics_str: String,
    param_groups: Vec<Vec<FunctionParamInfo>>,
    param_count: usize,
    has_comments: bool,
    return_type_str: String,
    body_str: String,
}

pub struct FunctionParamInfo {
    var_type: VarType,
    name: String,
    data_type: Option<String>,
    default_value: Option<String>,
    expanded: String,
    leading: Option<String>,
    trailing: Option<String>,
}

impl FunctionPreFormat {
    fn new(func: &AstFunction, formatter: &mut Formatter) -> Self {
        let generics_str = if func.header.generics.0.is_empty() {
            String::new()
        } else {
            func.header.generics.format(formatter)
        };

        let destructure_map: FxHashMap<usize, _> = func
            .header
            .param_destructures
            .iter()
            .map(|(idx, pattern)| (*idx, pattern))
            .collect();

        let param_groups =
            Self::group_parameters(&func.header.parameters, &destructure_map, formatter);

        let return_type_str = if func.header.return_type.is_null() {
            String::new()
        } else {
            format!(" -> {}", func.header.return_type)
        };

        let body_str = func.body.format(formatter);

        let param_count = param_groups.iter().map(|g| g.len()).sum();

        let has_comments = param_groups
            .iter()
            .flatten()
            .any(|p| p.leading.is_some() || p.trailing.is_some());

        Self {
            generics_str,
            param_groups,
            param_count,
            has_comments,
            return_type_str,
            body_str,
        }
    }

    fn group_parameters(
        parameters: &[FunctionParam],
        destructure_map: &FxHashMap<usize, &DestructurePattern>,
        formatter: &mut Formatter,
    ) -> Vec<Vec<FunctionParamInfo>> {
        let mut groups = Vec::new();

        for (idx, param) in parameters.iter().enumerate() {
            let param_info = Self::create_param_info(param, idx, destructure_map, formatter);

            let should_group = groups
                .last()
                .and_then(|last_group: &Vec<FunctionParamInfo>| last_group.first())
                .map(|last| {
                    last.data_type == param_info.data_type
                        && last.default_value.is_none() == param_info.default_value.is_none()
                })
                .unwrap_or(false);

            if let Some(group) = groups.last_mut()
                && should_group
            {
                group.push(param_info);
            } else {
                groups.push(vec![param_info]);
            }
        }

        groups
    }

    fn create_param_info(
        param: &FunctionParam,
        idx: usize,
        destructure_map: &FxHashMap<usize, &DestructurePattern>,
        formatter: &mut Formatter,
    ) -> FunctionParamInfo {
        let name = if let Some(pattern) = destructure_map.get(&idx) {
            pattern.format(formatter)
        } else {
            param.identifier.to_string()
        };

        let data_type = param.data_type.as_ref().map(|dt| dt.to_string());
        let default_value = param.default.as_ref().map(|val| val.format(formatter));

        let mut span = *param.identifier.span();

        if let Some(dt) = &param.data_type {
            span.from = span.from.min(dt.span.from);
            span.to = span.to.max(dt.span.to);
        }

        if let Some(default) = &param.default {
            span.from = span.from.min(default.span.from);
            span.to = span.to.max(default.span.to);
        }

        let leading = formatter.get_potential_comment(&span);
        let trailing = formatter.get_trailing_comment(&span);

        let expanded = {
            let mut txt = if param.var_type == VarType::Immutable {
                name.clone()
            } else {
                format!("{} {}", param.var_type.print_only_ends(), name)
            };

            if let Some(dt) = &data_type {
                txt.push_str(&format!(" : {}", dt));
            }

            if let Some(val) = &default_value {
                txt.push_str(&format!(
                    " {}= {}",
                    if data_type.is_some() { "" } else { ":" },
                    val
                ));
            }

            txt
        };

        FunctionParamInfo {
            var_type: param.var_type,
            name,
            data_type,
            default_value,
            expanded,
            leading,
            trailing,
        }
    }

    fn format_params_grouped(&self, _formatter: &mut Formatter) -> String {
        self.param_groups
            .iter()
            .map(|group| {
                let names: Vec<String> = group
                    .iter()
                    .map(|p| {
                        if p.var_type == VarType::Immutable {
                            p.name.clone()
                        } else {
                            format!("{} {}", p.var_type.print_only_ends(), p.name)
                        }
                    })
                    .collect();

                let mut txt = names.join(" ");

                let Some(last) = group.last() else { return txt };

                if let Some(dt) = &last.data_type {
                    txt.push_str(&format!(" : {}", dt));
                }

                if let Some(val) = &last.default_value {
                    txt.push_str(&format!(
                        " {}= {}",
                        if last.data_type.is_some() { " " } else { ":" },
                        val
                    ));
                }

                txt
            })
            .collect::<Vec<_>>()
            .join(", ")
    }

    fn format_params_expanded(&self, _formatter: &mut Formatter) -> String {
        let params: Vec<&FunctionParamInfo> = self.param_groups.iter().flatten().collect();
        let last = params.len().saturating_sub(1);

        params
            .iter()
            .enumerate()
            .map(|(i, param)| {
                let mut line = handle_comment!(param.leading.clone(), param.expanded.clone());

                if i != last {
                    line.push(',');
                }

                if let Some(trailing) = &param.trailing {
                    line.push(' ');
                    line.push_str(trailing);
                }

                line
            })
            .collect::<Vec<_>>()
            .join("\n")
    }

    fn format_params_multiline(&self, formatter: &mut Formatter) -> String {
        let params = self.format_params_expanded(formatter);
        format!(
            "(\n{}\n{})",
            formatter.fmt_txt_with_tab(&params, 1, true),
            formatter.tab.get_tab_from_amt(0)
        )
    }
}

impl AstFormatting for AstFunction {
    type PreFormat = FunctionPreFormat;

    fn preformat(&self, formatter: &mut Formatter) -> Option<Self::PreFormat> {
        Some(FunctionPreFormat::new(self, formatter))
    }

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let Some(preformat) = self.preformat(formatter) else {
            return String::new();
        };

        let mut txt = format!("fn{}", preformat.generics_str);

        if !preformat.param_groups.is_empty() {
            if preformat.has_comments {
                txt.push_str(&preformat.format_params_multiline(formatter));
            } else {
                let param_str = preformat.format_params_grouped(formatter);
                txt.push_str(&format!("({})", param_str));
            }
        }

        txt.push_str(&preformat.return_type_str);
        txt.push_str(&format!(" {}", preformat.body_str));

        txt
    }

    fn wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        let preformat = self.preformat(formatter)?;

        if preformat.param_count <= 1 && !preformat.has_comments {
            return None;
        }

        let mut txt = format!("fn{}", preformat.generics_str);

        if !preformat.param_groups.is_empty() {
            if preformat.has_comments {
                txt.push_str(&preformat.format_params_multiline(formatter));
            } else {
                let param_str = preformat.format_params_grouped(formatter);
                txt = format!(
                    "{}(\n{}\n{})",
                    txt,
                    formatter.fmt_txt_with_tab(&param_str, 1, true),
                    formatter.tab.get_tab_from_amt(0)
                );
            }
        }

        txt.push_str(&preformat.return_type_str);
        txt.push_str(&format!(" {}", preformat.body_str));

        Some(txt)
    }

    fn extra_wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        let preformat = self.preformat(formatter)?;

        if preformat.param_count <= 1 && !preformat.has_comments {
            return None;
        }

        let mut txt = format!("fn{}", preformat.generics_str);

        if !preformat.param_groups.is_empty() {
            txt.push_str(&preformat.format_params_multiline(formatter));
        }

        txt.push_str(&preformat.return_type_str);
        txt.push_str(&format!(" {}", preformat.body_str));

        Some(txt)
    }
}

impl AstFormatting for AstExtern {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let mut txt = format!("extern \"{}\" const {} := fn", self.abi, self.identifier);
        let params: Vec<String> = self
            .parameters
            .iter()
            .map(|p| formatter.fmt_ffi_type(p))
            .collect();

        if !params.is_empty() {
            txt = format!("{}({})", txt, params.join(", "));
        }

        if !self.return_type.is_null() {
            txt.push_str(&format!(
                " -> {}",
                formatter.fmt_ffi_type(&self.return_type)
            ));
        }

        txt.push_str(&format!(" from \"{}\"", self.library));

        if let Some(sym) = &self.symbol {
            txt.push_str(&format!(" as \"{}\"", sym));
        }

        txt
    }

    fn wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        let mut txt = format!("extern \"{}\" const {} := fn", self.abi, self.identifier);
        let params: Vec<String> = self
            .parameters
            .iter()
            .map(|p| formatter.fmt_ffi_type(p))
            .collect();

        if !params.is_empty() {
            txt = format!(
                "{}(\n{}\n{})",
                txt,
                formatter.fmt_txt_with_tab(&params.join(",\n"), 1, true),
                formatter.tab.get_tab_from_amt(0)
            );
        }

        if !self.return_type.is_null() {
            txt.push_str(&format!(
                " -> {}",
                formatter.fmt_ffi_type(&self.return_type)
            ));
        }

        txt.push_str(&format!(" from \"{}\"", self.library));

        if let Some(sym) = &self.symbol {
            txt.push_str(&format!(" as \"{}\"", sym));
        }

        Some(txt)
    }
}

impl AstCall {
    fn format_caller(&self, formatter: &mut Formatter) -> String {
        match &self.caller.node_type {
            AstNodeType::DataType(data_type) => data_type.data_type.to_string(),
            _ => self.caller.format(formatter),
        }
    }
}

impl AstFormatting for AstCall {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let checkpoint = formatter.comments.clone();
        let mut txt = self.format_caller(formatter);

        if !self.generic_types.is_empty() {
            txt.push_str(&format!(
                ":<{}>",
                self.generic_types
                    .iter()
                    .map(|x| x.to_string())
                    .collect::<Vec<_>>()
                    .join(", "),
            ));
        }

        if let Some(sfn) = &self.string_fn {
            txt.push_str(&format!("{:?}", sfn.text));
        } else {
            txt.push('(');

            let mut arg_txt = Vec::new();
            let mut has_comments = false;

            for arg in &self.args {
                let leading = formatter.get_potential_comment(arg.span());

                if leading.is_some() {
                    has_comments = true;
                }

                match arg {
                    CallArg::Value(x) => {
                        arg_txt.push(handle_comment!(leading, x.format(formatter)))
                    }
                    CallArg::Named(x, y) => arg_txt.push(handle_comment!(
                        leading,
                        format!("{} : {}", x, y.format(formatter))
                    )),
                }
            }

            if has_comments {
                formatter.comments = checkpoint;

                if let Some(wide) = self.wide_format(formatter) {
                    return wide;
                }
            }

            txt = format!("{}{})", txt, arg_txt.join(", "));
        };

        if !self.reverse_args.is_empty() {
            txt.push_str(&format!(
                " <({})",
                self.reverse_args
                    .iter()
                    .map(|x| x.format(formatter))
                    .collect::<Vec<_>>()
                    .join(", ")
            ));
        }

        txt
    }

    #[inline(always)]
    fn wide_override(&self, formatter: &Formatter) -> bool {
        self.args.len() > formatter.max_values
    }

    fn wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        let mut txt = self.format_caller(formatter);

        if !self.generic_types.is_empty() {
            txt.push_str(&format!(
                ":<{}>",
                self.generic_types
                    .iter()
                    .map(|x| x.to_string())
                    .collect::<Vec<_>>()
                    .join(", "),
            ));
        }

        if let Some(sfn) = &self.string_fn {
            txt.push_str(&format!("{:?}", sfn.text));
        } else {
            txt.push('(');

            let mut arg_txt = Vec::new();
            for arg in &self.args {
                let leading = formatter.get_potential_comment(arg.span());

                match arg {
                    CallArg::Value(x) => {
                        arg_txt.push(handle_comment!(leading, x.format(formatter)))
                    }
                    CallArg::Named(x, y) => arg_txt.push(handle_comment!(
                        leading,
                        format!("{} : {}", x, y.format(formatter))
                    )),
                }
            }

            if self.args.is_empty() {
                txt.push(')');
            } else {
                txt = format!(
                    "{}\n{}\n{})",
                    txt,
                    formatter.fmt_txt_with_tab(&arg_txt.join(",\n"), 1, true),
                    formatter.tab.get_tab_from_amt(0)
                );
            }
        };

        if !self.reverse_args.is_empty() {
            txt.push_str(&format!(
                "<({})",
                self.reverse_args
                    .iter()
                    .map(|x| x.format(formatter))
                    .collect::<Vec<_>>()
                    .join(", ")
            ));
        }

        Some(txt)
    }
}

impl AstFormatting for AstCurry {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        format!("curry {}", self.value.format(formatter))
    }
}
