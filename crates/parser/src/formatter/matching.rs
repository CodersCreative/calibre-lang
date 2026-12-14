use crate::{
    ast::nodes::{
        AstNode, VarType,
        matching::{AstFnMatch, AstMatch, MatchArmType, MatchBody},
    },
    formatter::{AstFormatting, Formatter, handle_comment},
};

impl AstFormatting for AstMatch {
    type PreFormat = MatchPreFormat;

    fn preformat(&self, formatter: &mut Formatter) -> Option<Self::PreFormat> {
        Some(MatchPreFormat::new(
            self.value.as_ref().map(|v| v.as_ref()),
            formatter,
        ))
    }

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let Some(preformat) = self.preformat(formatter) else {
            return String::new();
        };

        let value = preformat.value_str.as_deref().unwrap_or("");
        format!("match {}{}", value, self.body.narrow_format(formatter))
    }

    fn wide_format(&self, _formatter: &mut Formatter) -> Option<String> {
        None
    }
}

impl AstFormatting for AstFnMatch {
    type PreFormat = FnMatchPreFormat;

    fn preformat(&self, formatter: &mut Formatter) -> Option<Self::PreFormat> {
        Some(FnMatchPreFormat::new(self, formatter))
    }

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let Some(preformat) = self.preformat(formatter) else {
            return String::new();
        };

        format!(
            "fn match{}{}{} {}",
            preformat.generics_str,
            preformat.param_str,
            preformat.return_type_str,
            self.body.narrow_format(formatter)
        )
    }

    fn wide_format(&self, _formatter: &mut Formatter) -> Option<String> {
        None
    }
}

impl AstFormatting for MatchBody {
    type PreFormat = MatchBodyPreFormat;

    fn preformat(&self, formatter: &mut Formatter) -> Option<Self::PreFormat> {
        Some(MatchBodyPreFormat::new(self, formatter))
    }

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let Some(preformat) = self.preformat(formatter) else {
            return String::new();
        };

        if preformat.arms.is_empty() {
            return String::from("{ }");
        }

        let last = preformat.arms.len().saturating_sub(1);

        let arms_str = preformat
            .arms
            .iter()
            .enumerate()
            .map(|(i, arm)| {
                let conditionals_str = if arm.conditionals.is_empty() {
                    String::new()
                } else {
                    format!(" {}", arm.conditionals.trim_end())
                };
                let mut line = handle_comment!(
                    arm.leading.clone(),
                    format!("{}{} {}", arm.pattern_str, conditionals_str, arm.body_str)
                );
                if i != last {
                    line.push(',');
                }
                if let Some(trailing) = &arm.trailing {
                    line.push(' ');
                    line.push_str(trailing);
                }
                line
            })
            .collect::<Vec<_>>()
            .join("\n");

        format!("{{\n{}\n}}", formatter.fmt_txt_with_tab(&arms_str, 1, true))
    }
}

pub struct MatchPreFormat {
    value_str: Option<String>,
}

pub struct FnMatchPreFormat {
    generics_str: String,
    param_str: String,
    return_type_str: String,
}

pub struct MatchBodyPreFormat {
    arms: Vec<MatchArmPreFormat>,
}

struct MatchArmPreFormat {
    pattern_str: String,
    conditionals: String,
    body_str: String,
    leading: Option<String>,
    trailing: Option<String>,
}

impl MatchBodyPreFormat {
    fn new(body: &MatchBody, formatter: &mut Formatter) -> Self {
        #[allow(clippy::type_complexity)]
        let mut groups: Vec<Vec<&(MatchArmType, Vec<AstNode>, Box<AstNode>)>> = Vec::new();

        for entry in &body.values {
            let merge = groups.last().is_some_and(|group| {
                let (_, first_cond, first_body) = group[0];
                first_cond == &entry.1 && first_body == &entry.2
            });

            if merge {
                groups.last_mut().expect("checked above").push(entry);
            } else {
                groups.push(vec![entry]);
            }
        }

        let arms = groups
            .iter()
            .map(|group| Self::format_arm(group, formatter))
            .collect();
        Self { arms }
    }

    fn format_arm(
        group: &[&(MatchArmType, Vec<AstNode>, Box<AstNode>)],
        formatter: &mut Formatter,
    ) -> MatchArmPreFormat {
        let (arm_type, conditionals, body_node) = group[0];

        let mut leading_parts = Vec::new();
        if let Some(comment) = formatter.get_potential_comment(arm_type.span()) {
            leading_parts.push(comment);
        }

        let shared_subpattern = if group.len() > 1
            && group
                .iter()
                .all(|(t, _, _)| matches!(t, MatchArmType::Enum { .. }))
        {
            let first_pattern = match arm_type {
                MatchArmType::Enum { pattern, .. } => pattern.as_deref(),
                _ => None,
            };

            group
                .iter()
                .all(|(t, _, _)| match t {
                    MatchArmType::Enum { pattern, .. } => pattern.as_deref() == first_pattern,
                    _ => false,
                })
                .then_some(first_pattern)
                .flatten()
        } else {
            None
        };

        let pattern_str = if group.len() == 1 {
            formatter.fmt_match_arm(arm_type)
        } else if let Some(sub) = shared_subpattern {
            let variants = group
                .iter()
                .map(|(t, _, _)| match t {
                    MatchArmType::Enum { value, .. } => format!(".{}", value),
                    other => formatter.fmt_match_arm(other),
                })
                .collect::<Vec<_>>()
                .join(" | ");
            format!("{} : {}", variants, formatter.fmt_match_arm(sub))
        } else {
            group
                .iter()
                .map(|(t, _, _)| formatter.fmt_match_arm(t))
                .collect::<Vec<_>>()
                .join(" | ")
        };

        let conditionals_str = formatter.fmt_conditionals(conditionals);
        let body_str = body_node.format(formatter);

        for (arm_type, _, _) in group.iter().skip(1) {
            if let Some(comment) = formatter.get_potential_comment(arm_type.span()) {
                leading_parts.push(comment);
            }
        }

        let leading = if leading_parts.is_empty() {
            None
        } else {
            Some(leading_parts.join("\n"))
        };

        let trailing = formatter.get_trailing_comment(&body_node.span);

        MatchArmPreFormat {
            pattern_str,
            conditionals: conditionals_str,
            body_str,
            leading,
            trailing,
        }
    }
}

impl MatchPreFormat {
    fn new(value: Option<&AstNode>, formatter: &mut Formatter) -> Self {
        let value_str = value.map(|v| format!("{} ", v.format(formatter)));
        Self { value_str }
    }
}

impl FnMatchPreFormat {
    fn new(fn_match: &AstFnMatch, formatter: &mut Formatter) -> Self {
        let generics_str = if fn_match.header.generics.0.is_empty() {
            String::new()
        } else {
            format!(" {}", fn_match.header.generics.format(formatter))
        };

        let param_str = if let Some(param) = fn_match.header.parameters.first() {
            let mut txt = if param.var_type == VarType::Immutable {
                String::new()
            } else {
                format!(" {}", param.var_type.print_only_ends())
            };

            if let Some(dt) = &param.data_type {
                txt.push_str(&format!(" {}", dt));
            }

            if let Some(default) = &param.default {
                txt.push_str(&format!(" = {}", default.format(formatter)));
            }

            txt
        } else {
            String::new()
        };

        let return_type_str = if fn_match.header.return_type.is_null() {
            String::new()
        } else {
            format!(" -> {}", fn_match.header.return_type)
        };

        Self {
            generics_str,
            param_str,
            return_type_str,
        }
    }
}
