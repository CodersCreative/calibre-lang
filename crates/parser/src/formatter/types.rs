use crate::{
    Span,
    ast::{
        ObjectType,
        idents::PotentialDollarIdentifier,
        nodes::{
            AstNode,
            misc::StandaloneTag,
            types::{AstImpl, AstType, ErrorSetPart, TypeDefType},
        },
        types::{GenericTypes, ParserDataType},
    },
    formatter::{AstFormatting, Formatter, handle_comment},
};
use ustr::Ustr;

fn member_span(
    tags: &[StandaloneTag],
    name_span: Option<&Span>,
    data_type: Option<&ParserDataType>,
    default: Option<&AstNode>,
) -> Span {
    let mut from = name_span.map(|s| s.from).unwrap_or(usize::MAX);
    let mut to = name_span.map(|s| s.to).unwrap_or(0);

    if let Some(tag) = tags.first() {
        from = from.min(tag.tag.span.from);
        to = to.max(tag.tag.span.to);
    }

    if let Some(dt) = data_type {
        from = from.min(dt.span.from);
        to = to.max(dt.span.to);
    }

    if let Some(default) = default {
        from = from.min(default.span.from);
        to = to.max(default.span.to);
    }

    if from == usize::MAX {
        Span::default()
    } else {
        Span::new(from, to)
    }
}

fn fmt_tags(tags: &[StandaloneTag], formatter: &mut Formatter) -> String {
    if tags.is_empty() {
        String::new()
    } else {
        format!(
            "{}\n",
            tags.iter()
                .map(|x| x.format(formatter))
                .collect::<Vec<_>>()
                .join(" ")
        )
    }
}

impl AstFormatting for AstImpl {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let mut txt = format!("impl{} {} {{", self.generics.format(formatter), self.target);

        if !self.variables.is_empty() {
            txt.push_str(&format!(
                "\n{}\n}}",
                self.variables
                    .iter()
                    .map(|var| {
                        let temp = handle_comment!(
                            formatter.get_potential_comment(&var.span),
                            var.format(formatter)
                        );
                        format!("{};", formatter.fmt_txt_with_tab(&temp, 1, true))
                    })
                    .collect::<Vec<_>>()
                    .join("\n\n")
            ));
        } else {
            txt.push('}');
        }

        txt
    }
}

impl AstFormatting for AstType {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        format!(
            "type {} := {}",
            self.identifier,
            self.object.format(formatter),
        )
    }
}

impl AstFormatting for TypeDefType {
    type PreFormat = TypeDefPreFormat;

    fn preformat(&self, formatter: &mut Formatter) -> Option<Self::PreFormat> {
        Some(TypeDefPreFormat::new(self, formatter))
    }

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let Some(preformat) = self.preformat(formatter) else {
            return String::new();
        };

        match preformat.kind {
            TypeDefKind::Enum {
                single,
                multi,
                has_comments,
                force_multi,
            } => {
                if has_comments || force_multi {
                    multi.clone()
                } else {
                    single.clone()
                }
            }
            TypeDefKind::Struct {
                single,
                multi,
                has_comments,
                force_multi,
            } => {
                if has_comments || force_multi {
                    multi.clone()
                } else {
                    single.clone()
                }
            }
            TypeDefKind::ErrorSet {
                single,
                multi,
                has_comments,
                force_multi,
            } => {
                if has_comments || force_multi {
                    multi.clone()
                } else {
                    single.clone()
                }
            }
            TypeDefKind::NewType(inner) => inner.clone(),
        }
    }

    fn wide_override(&self, formatter: &Formatter) -> bool {
        match self {
            TypeDefType::Struct { fields } => fields.len() > formatter.max_values,
            TypeDefType::Enum { variants, .. } => variants.len() > formatter.max_values,
            TypeDefType::ErrorSet { parts } => {
                parts
                    .iter()
                    .map(|part| match part {
                        ErrorSetPart::Variants(variants) => variants.len(),
                        ErrorSetPart::Member(_) => 1,
                    })
                    .sum::<usize>()
                    > formatter.max_values
            }
            _ => false,
        }
    }

    fn wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        let preformat = self.preformat(formatter)?;

        Some(match preformat.kind {
            TypeDefKind::Enum { multi, .. } => multi,
            TypeDefKind::Struct { multi, .. } => multi,
            TypeDefKind::ErrorSet { multi, .. } => multi,
            TypeDefKind::NewType(inner) => inner,
        })
    }
}

pub struct TypeDefPreFormat {
    kind: TypeDefKind,
}

enum TypeDefKind {
    Enum {
        single: String,
        multi: String,
        has_comments: bool,
        force_multi: bool,
    },
    Struct {
        single: String,
        multi: String,
        has_comments: bool,
        force_multi: bool,
    },
    ErrorSet {
        single: String,
        multi: String,
        has_comments: bool,
        force_multi: bool,
    },
    NewType(String),
}

impl TypeDefPreFormat {
    fn new(type_def: &TypeDefType, formatter: &mut Formatter) -> Self {
        let kind = match type_def {
            TypeDefType::Enum {
                variants,
                default_variant,
                default_value,
            } => {
                let default_variant = (*default_variant).unwrap_or(variants.len() + 1);

                #[allow(clippy::type_complexity)]
                let entries: Vec<(
                    Vec<StandaloneTag>,
                    PotentialDollarIdentifier,
                    Option<ParserDataType>,
                    Option<String>,
                    Option<String>,
                )> = variants
                    .iter()
                    .map(|arm| {
                        let span = member_span(&arm.0, Some(arm.1.span()), arm.2.as_ref(), None);

                        let leading = formatter.get_potential_comment(&span);
                        let trailing = formatter.get_trailing_comment(&span);

                        (
                            arm.0.clone(),
                            arm.1.clone(),
                            arm.2.clone(),
                            leading,
                            trailing,
                        )
                    })
                    .collect();

                let has_comments = entries
                    .iter()
                    .any(|(_, _, _, leading, trailing)| leading.is_some() || trailing.is_some());

                let has_tags = entries.iter().any(|(tags, _, _, _, _)| !tags.is_empty());

                let (single, multi) = if has_comments || has_tags {
                    Self::format_enum_with_comments(
                        &entries,
                        default_value,
                        default_variant,
                        formatter,
                    )
                } else {
                    Self::format_enum_grouped(&entries, default_value, default_variant, formatter)
                };

                TypeDefKind::Enum {
                    single,
                    multi,
                    has_comments,
                    force_multi: variants.len() > formatter.max_values || has_tags,
                }
            }
            TypeDefType::Struct { fields } => {
                let (single, multi, has_comments, force_multi) = match fields {
                    ObjectType::Map(map) => Self::format_struct_map_vec(map, formatter),
                    ObjectType::Tuple(items) => Self::format_struct_tuple_vec(items, formatter),
                };

                TypeDefKind::Struct {
                    single,
                    multi,
                    has_comments,
                    force_multi,
                }
            }
            TypeDefType::ErrorSet { parts } => {
                let (single, multi, has_comments, force_multi) =
                    Self::format_error_set(parts, formatter);

                TypeDefKind::ErrorSet {
                    single,
                    multi,
                    has_comments,
                    force_multi,
                }
            }
            TypeDefType::NewType(inner) => TypeDefKind::NewType(inner.to_string()),
        };

        Self { kind }
    }

    #[allow(clippy::type_complexity)]
    fn format_enum_with_comments(
        entries: &[(
            Vec<StandaloneTag>,
            PotentialDollarIdentifier,
            Option<ParserDataType>,
            Option<String>,
            Option<String>,
        )],
        default_value: &Option<Box<AstNode>>,
        _default_variant: usize,
        formatter: &mut Formatter,
    ) -> (String, String) {
        let single = entries
            .iter()
            .map(|(tags, name, data, _, _)| {
                let tags_txt = fmt_tags(tags, formatter);

                let mut entry = if let Some(x) = data {
                    format!("{}{} : {}", tags_txt, name, x)
                } else {
                    format!("{}{}", tags_txt, name)
                };

                if tags.iter().any(|tag| tag.tag.text == "default")
                    && let Some(default) = default_value
                {
                    entry.push_str(&format!(" = {}", default.format(formatter)));
                }

                format!("{}, ", entry)
            })
            .collect::<String>();
        let single = format!("enum {{ {} }}", single.trim().trim_end_matches(','));

        let last = entries.len().saturating_sub(1);

        let multi = entries
            .iter()
            .enumerate()
            .map(|(i, (tags, name, data, leading, trailing))| {
                let tags_txt = fmt_tags(tags, formatter);

                let mut base = if let Some(x) = data {
                    format!("{}{} : {}", tags_txt, name, x)
                } else {
                    format!("{}{}", tags_txt, name)
                };

                if tags.iter().any(|tag| tag.tag.text == "default")
                    && let Some(default) = default_value
                {
                    base.push_str(&format!(" = {}", default.format(formatter)));
                }

                let mut line = handle_comment!(leading.clone(), base);
                if i != last {
                    line.push(',');
                }
                if let Some(trailing) = trailing {
                    line.push(' ');
                    line.push_str(trailing);
                }

                line
            })
            .collect::<Vec<_>>()
            .join("\n");

        let multi = format!(
            "enum {{\n{}\n}}",
            formatter.fmt_txt_with_tab(multi.trim(), 1, true)
        );

        (single, multi)
    }

    #[allow(clippy::type_complexity)]
    fn format_enum_grouped(
        entries: &[(
            Vec<StandaloneTag>,
            PotentialDollarIdentifier,
            Option<ParserDataType>,
            Option<String>,
            Option<String>,
        )],
        default_value: &Option<Box<AstNode>>,
        default_variant: usize,
        formatter: &mut Formatter,
    ) -> (String, String) {
        let groups: Vec<(Vec<String>, Option<String>)> = entries.iter().enumerate().fold(
            Vec::new(),
            |mut groups, (i, (_, name, data, _, _))| {
                let data_txt: Option<String> = data.as_ref().map(|x| x.to_string());

                let _default_idx = groups
                    .iter()
                    .position(|(_, dt)| dt == &data_txt)
                    .unwrap_or(groups.len());

                if let Some((names, last_data)) = groups.last_mut()
                    && *last_data == data_txt
                    && i != default_variant
                {
                    names.push(name.to_string());
                } else {
                    groups.push((vec![name.to_string()], data_txt));
                }

                groups
            },
        );

        let default_idx = if let Some(_idx) = entries.iter().position(|(_, _, _, _, _)| true) {
            groups
                .iter()
                .position(|(names, _)| {
                    entries
                        .iter()
                        .position(|(_, name, _, _, _)| {
                            name.to_string() == names.first().map(|s| s.as_str()).unwrap_or("")
                        })
                        .is_some_and(|x| x == default_variant)
                })
                .unwrap_or(groups.len())
        } else {
            groups.len()
        };

        let single = groups
            .iter()
            .enumerate()
            .map(|(i, (names, data_txt))| {
                let mut txt = String::new();
                if i == default_idx {
                    txt.push_str("@default ");
                }

                if let Some(dt) = data_txt {
                    txt.push_str(&format!("{} : {}", names.join(" "), dt));
                } else {
                    txt.push_str(&names.join(", "));
                }

                if let Some(x) = default_value
                    && i == default_idx
                {
                    txt.push_str(&format!(" = {}", x.format(formatter)));
                }

                txt
            })
            .collect::<Vec<_>>()
            .join(", ");

        let single = format!("enum {{ {} }}", single);

        let multi = groups
            .iter()
            .enumerate()
            .map(|(i, (names, data_txt))| {
                let mut txt = String::new();

                if i == default_idx {
                    txt.push_str("@default\n");
                }

                if let Some(dt) = data_txt {
                    txt.push_str(&format!("{} : {}", names.join(" "), dt));
                } else {
                    txt.push_str(&names.join(", "));
                }

                if let Some(x) = default_value
                    && i == default_idx
                {
                    txt.push_str(&format!(" = {}", x.format(formatter)));
                }

                format!("{},", txt)
            })
            .collect::<Vec<_>>()
            .join("\n");

        let multi = format!(
            "enum {{\n{}\n}}",
            formatter.fmt_txt_with_tab(multi.trim().trim_end_matches(','), 1, true)
        );

        (single, multi)
    }

    fn format_error_set(
        parts: &[ErrorSetPart],
        formatter: &mut Formatter,
    ) -> (String, String, bool, bool) {
        #[derive(Clone)]
        struct VariantEntry {
            tags: Vec<StandaloneTag>,
            name: String,
            payload: Option<String>,
            message: Option<String>,
            leading: Option<String>,
            trailing: Option<String>,
        }

        let mut has_comments = false;
        let mut has_tags = false;
        let mut entry_count = 0usize;

        let variant_entries: Vec<Option<Vec<VariantEntry>>> = parts
            .iter()
            .map(|part| match part {
                ErrorSetPart::Member(_) => {
                    entry_count += 1;
                    None
                }
                ErrorSetPart::Variants(variants) => {
                    entry_count += 1;

                    Some(
                        variants
                            .iter()
                            .map(|v| {
                                let span = member_span(
                                    &v.tags,
                                    Some(v.name.span()),
                                    v.payload.as_ref(),
                                    v.message.as_deref(),
                                );

                                let leading = formatter.get_potential_comment(&span);
                                let trailing = formatter.get_trailing_comment(&span);

                                if leading.is_some() || trailing.is_some() {
                                    has_comments = true;
                                }

                                if !v.tags.is_empty() {
                                    has_tags = true;
                                }

                                VariantEntry {
                                    tags: v.tags.clone(),
                                    name: v.name.text().to_string(),
                                    payload: v.payload.as_ref().map(|x| x.to_string()),
                                    message: v.message.as_ref().map(|x| x.to_string()),
                                    leading,
                                    trailing,
                                }
                            })
                            .collect(),
                    )
                }
            })
            .collect();

        let grouped = !has_comments && !has_tags;

        let render_group =
            |names: &[String], payload: &Option<String>, message: &Option<String>| {
                let joiner = if payload.is_some() || message.is_some() {
                    " "
                } else {
                    ", "
                };

                let mut txt = names.join(joiner);

                if let Some(payload) = payload {
                    txt.push_str(&format!(" : {}", payload));
                }

                if let Some(message) = message {
                    txt.push_str(&format!(" = {}", message));
                }

                txt
            };

        let mut render_variants = |entries: &[VariantEntry], single_line: bool| {
            if entries.is_empty() {
                return "error {  }".to_string();
            }

            if grouped {
                let mut groups: Vec<(Vec<String>, Option<String>, Option<String>)> = Vec::new();

                for entry in entries {
                    let key = (entry.payload.clone(), entry.message.clone());

                    if let Some((names, payload, message)) = groups.last_mut()
                        && *payload == key.0
                        && *message == key.1
                    {
                        names.push(entry.name.clone());
                        continue;
                    }

                    groups.push((vec![entry.name.clone()], key.0, key.1));
                }

                if single_line {
                    let inner = groups
                        .iter()
                        .map(|(names, payload, message)| render_group(names, payload, message))
                        .collect::<Vec<_>>()
                        .join(", ");

                    return format!("error {{ {} }}", inner);
                }

                let last = groups.len().saturating_sub(1);

                let inner = groups
                    .iter()
                    .enumerate()
                    .map(|(i, (names, payload, message))| {
                        let mut line = render_group(names, payload, message);

                        if i != last {
                            line.push(',');
                        }

                        line
                    })
                    .collect::<Vec<_>>()
                    .join("\n");

                return format!(
                    "error {{\n{}\n}}",
                    formatter.fmt_txt_with_tab(inner.trim(), 1, true)
                );
            }

            if single_line {
                let inner = entries
                    .iter()
                    .map(|entry| {
                        let mut s = entry.name.clone();

                        if let Some(payload) = &entry.payload {
                            s.push_str(&format!(" : {}", payload));
                        }

                        if let Some(message) = &entry.message {
                            s.push_str(&format!(" = {}", message));
                        }

                        s
                    })
                    .collect::<Vec<_>>()
                    .join(", ");

                return format!("error {{ {} }}", inner);
            }

            let last = entries.len().saturating_sub(1);

            let inner = entries
                .iter()
                .enumerate()
                .map(|(i, entry)| {
                    let tags_txt = fmt_tags(&entry.tags, formatter);
                    let mut body = format!("{}{}", tags_txt, entry.name);

                    if let Some(payload) = &entry.payload {
                        body.push_str(&format!(" : {}", payload));
                    }

                    if let Some(message) = &entry.message {
                        body.push_str(&format!(" = {}", message));
                    }

                    let mut line = handle_comment!(entry.leading.clone(), body);

                    if i != last {
                        line.push(',');
                    }

                    if let Some(trailing) = &entry.trailing {
                        line.push(' ');
                        line.push_str(trailing);
                    }

                    line
                })
                .collect::<Vec<_>>()
                .join("\n");

            format!(
                "error {{\n{}\n}}",
                formatter.fmt_txt_with_tab(inner.trim(), 1, true)
            )
        };

        let mut render_part = |idx: usize, single_line: bool| {
            let prefix = if idx == 0 || single_line { "" } else { "|| " };

            match &parts[idx] {
                ErrorSetPart::Member(ty) => format!("{}{}", prefix, ty),
                ErrorSetPart::Variants(_) => format!(
                    "{}{}",
                    prefix,
                    render_variants(variant_entries[idx].as_deref().unwrap_or(&[]), single_line)
                ),
            }
        };

        let single = (0..parts.len())
            .map(|idx| render_part(idx, true))
            .collect::<Vec<_>>()
            .join(" || ");

        let multi = (0..parts.len())
            .map(|idx| render_part(idx, false))
            .collect::<Vec<_>>()
            .join("\n");

        (
            single,
            multi,
            has_comments,
            entry_count > formatter.max_values || has_tags,
        )
    }

    #[allow(clippy::type_complexity)]
    fn format_struct_map_vec(
        map: &[(Ustr, (Vec<StandaloneTag>, ParserDataType, Option<AstNode>))],
        formatter: &mut Formatter,
    ) -> (String, String, bool, bool) {
        if map.is_empty() {
            return ("struct".to_string(), "struct".to_string(), false, false);
        }

        #[allow(clippy::type_complexity)]
        let fields_vec: Vec<(
            String,
            String,
            String,
            Option<String>,
            Option<String>,
            bool,
        )> = map
            .iter()
            .map(|(key, (tags, value, default_value))| {
                let span = member_span(tags, None, Some(value), default_value.as_ref());

                let leading = formatter.get_potential_comment(&span);
                let trailing = formatter.get_trailing_comment(&span);

                let type_txt = value.to_string();
                let tags_txt = fmt_tags(tags, formatter);

                let field_txt = if let Some(default) = default_value {
                    format!(
                        "{}{} : {} = {}",
                        tags_txt,
                        key,
                        type_txt,
                        default.format(formatter)
                    )
                } else {
                    format!("{}{} : {}", tags_txt, key, type_txt)
                };

                (
                    key.to_string(),
                    type_txt,
                    field_txt,
                    leading,
                    trailing,
                    default_value.is_some() || !tags.is_empty(),
                )
            })
            .collect();

        let has_comments = fields_vec
            .iter()
            .any(|(_, _, _, leading, trailing, _)| leading.is_some() || trailing.is_some());

        let force_multi = fields_vec.iter().any(|(_, _, _, _, _, special)| *special);

        let grouped = Self::group_struct_fields(&fields_vec);

        let single = grouped
            .iter()
            .map(|group| {
                if group.len() == 1 {
                    group[0].2.to_string()
                } else {
                    let names: Vec<&str> = group
                        .iter()
                        .map(|(name, _, _, _, _)| name.as_str())
                        .collect();
                    format!("{} : {}", names.join(" "), group[0].1)
                }
            })
            .collect::<Vec<_>>()
            .join(", ");

        let single = format!("struct {{ {} }}", single);

        let last_group = grouped.len().saturating_sub(1);

        let multi = grouped
            .iter()
            .enumerate()
            .map(|(i, group)| {
                let (leading, trailing, body) = if group.len() == 1 {
                    let (_, _, field_txt, leading, trailing) = &group[0];
                    (leading.clone(), trailing.clone(), field_txt.clone())
                } else {
                    let names: Vec<&str> = group
                        .iter()
                        .map(|(name, _, _, _, _)| name.as_str())
                        .collect();
                    let leading = group.first().and_then(|f| f.3.clone());
                    let trailing = group.last().and_then(|f| f.4.clone());
                    (
                        leading,
                        trailing,
                        format!("{} : {}", names.join(" "), group[0].1),
                    )
                };

                let mut line = handle_comment!(leading, body);
                if i != last_group {
                    line.push(',');
                }
                if let Some(trailing) = trailing {
                    line.push(' ');
                    line.push_str(&trailing);
                }
                line
            })
            .collect::<Vec<_>>()
            .join("\n");

        let multi = format!(
            "struct {{\n{}\n}}",
            formatter.fmt_txt_with_tab(multi.trim(), 1, true)
        );

        (single, multi, has_comments, force_multi)
    }

    fn format_struct_tuple_vec(
        items: &[(Vec<StandaloneTag>, ParserDataType, Option<AstNode>)],
        formatter: &mut Formatter,
    ) -> (String, String, bool, bool) {
        if items.is_empty() {
            return ("struct".to_string(), "struct".to_string(), false, false);
        }

        #[allow(clippy::type_complexity)]
        let fields_vec: Vec<(String, Option<String>, Option<String>, bool)> = items
            .iter()
            .map(|(tags, data_type, default_value)| {
                let span = member_span(tags, None, Some(data_type), default_value.as_ref());

                let leading = formatter.get_potential_comment(&span);
                let trailing = formatter.get_trailing_comment(&span);

                let mut txt = fmt_tags(tags, formatter);
                txt.push_str(&data_type.to_string());

                if let Some(default) = default_value {
                    txt.push_str(&format!(" = {}", default.format(formatter)));
                }

                (
                    txt,
                    leading,
                    trailing,
                    !tags.is_empty() || default_value.is_some(),
                )
            })
            .collect();

        let has_comments = fields_vec
            .iter()
            .any(|(_, leading, trailing, _)| leading.is_some() || trailing.is_some());

        let force_multi = fields_vec.iter().any(|(_, _, _, special)| *special);

        let single = format!(
            "struct ({})",
            fields_vec
                .iter()
                .map(|(txt, _, _, _)| txt.replace('\n', " "))
                .collect::<Vec<_>>()
                .join(", ")
        );

        let last = fields_vec.len().saturating_sub(1);

        let multi = fields_vec
            .iter()
            .enumerate()
            .map(|(i, (txt, leading, trailing, _))| {
                let mut line = handle_comment!(leading.clone(), txt.clone());
                if i != last {
                    line.push(',');
                }
                if let Some(trailing) = trailing {
                    line.push(' ');
                    line.push_str(trailing);
                }
                line
            })
            .collect::<Vec<_>>()
            .join("\n");

        let multi = format!(
            "struct (\n{}\n)",
            formatter.fmt_txt_with_tab(multi.trim(), 1, true)
        );

        (single, multi, has_comments, force_multi)
    }

    #[allow(clippy::type_complexity)]
    fn group_struct_fields(
        fields_vec: &[(String, String, String, Option<String>, Option<String>, bool)],
    ) -> Vec<Vec<(String, String, String, Option<String>, Option<String>)>> {
        let mut grouped = Vec::new();
        let mut i = 0;

        while i < fields_vec.len() {
            let (key, type_txt, field_txt, leading, trailing, has_default) = &fields_vec[i];

            if leading.is_some() || trailing.is_some() || *has_default {
                grouped.push(vec![(
                    key.clone(),
                    type_txt.clone(),
                    field_txt.clone(),
                    leading.clone(),
                    trailing.clone(),
                )]);

                i += 1;
            } else {
                let mut group = vec![(
                    key.clone(),
                    type_txt.clone(),
                    field_txt.clone(),
                    leading.clone(),
                    trailing.clone(),
                )];

                let current_type = type_txt.clone();
                i += 1;

                while i < fields_vec.len() {
                    let (next_key, next_type, _, next_leading, next_trailing, next_has_default) =
                        &fields_vec[i];

                    if next_type == &current_type
                        && !next_has_default
                        && next_leading.is_none()
                        && next_trailing.is_none()
                    {
                        group.push((
                            next_key.clone(),
                            next_type.clone(),
                            String::new(),
                            next_leading.clone(),
                            next_trailing.clone(),
                        ));

                        i += 1;
                    } else {
                        break;
                    }
                }
                grouped.push(group);
            }
        }

        grouped
    }
}

impl AstFormatting for GenericTypes {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        if self.0.is_empty() {
            return String::new();
        }

        format!(
            "<{}>",
            self.0
                .iter()
                .map(|typ| { typ.to_string() })
                .collect::<Vec<_>>()
                .join(", ")
        )
    }
}
