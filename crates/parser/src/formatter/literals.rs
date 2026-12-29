use crate::{
    ast::{
        ObjectType,
        idents::ParserText,
        nodes::{
            AstNodeType,
            literals::{
                AstBig, AstChar, AstDataType, AstEnum, AstFloat, AstInt, AstRange, AstString,
                AstStruct, AstTuple,
            },
        },
    },
    formatter::{AstFormatting, Formatter, handle_comment},
};

impl AstFormatting for AstStruct {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let checkpoint = formatter.comments.clone();
        let mut has_comments = false;

        match &self.value {
            ObjectType::Map(map) => {
                for (_, value) in map {
                    if formatter.get_potential_comment(&value.span).is_some()
                        || formatter.get_trailing_comment(&value.span).is_some()
                    {
                        has_comments = true;
                    }
                }

                if let Some(update) = &self.update
                    && (formatter.get_potential_comment(&update.span).is_some()
                        || formatter.get_trailing_comment(&update.span).is_some())
                {
                    has_comments = true;
                }
            }
            ObjectType::Tuple(lst) => {
                for value in lst {
                    if formatter.get_potential_comment(&value.span).is_some()
                        || formatter.get_trailing_comment(&value.span).is_some()
                    {
                        has_comments = true;
                    }
                }
            }
        }

        if has_comments {
            formatter.comments = checkpoint;
            if let Some(wide) = self.wide_format(formatter) {
                return wide;
            }
        }

        match &self.value {
            ObjectType::Map(map) => {
                let mut entries: Vec<String> = map
                    .iter()
                    .map(|(key, value)| {
                        if let AstNodeType::Identifier(x) = &value.node_type
                            && x.value.get_ident().text() == key
                        {
                            key.to_string()
                        } else {
                            format!("{} : {}", key, value.format(formatter))
                        }
                    })
                    .collect();

                if let Some(update) = &self.update {
                    entries.push(format!("..{}", update.format(formatter)));
                }

                if entries.is_empty() {
                    return format!(
                        "{}{{}}",
                        match &self.identifier {
                            Some(x) => format!("{x} "),
                            _ => String::from("."),
                        }
                    );
                }

                format!(
                    "{}{{ {} }}",
                    match &self.identifier {
                        Some(x) => format!("{x} "),
                        _ => String::from("."),
                    },
                    entries.join(", ")
                )
            }
            ObjectType::Tuple(lst) => {
                format!(
                    "{}({})",
                    match &self.identifier {
                        Some(x) => format!("{x} "),
                        _ => String::from("."),
                    },
                    lst.iter()
                        .map(|x| x.format(formatter))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }
        }
    }

    fn wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        match &self.value {
            ObjectType::Map(map) => {
                let has_update = self.update.is_some();
                let last = map.len().saturating_sub(1);

                let mut entries: Vec<String> = map
                    .iter()
                    .enumerate()
                    .map(|(i, (key, value))| {
                        let leading = formatter.get_potential_comment(&value.span);
                        let trailing = formatter.get_trailing_comment(&value.span);

                        let base = if let AstNodeType::Identifier(x) = &value.node_type
                            && x.value.get_ident().text() == key
                        {
                            key.to_string()
                        } else {
                            format!("{} : {}", key, value.format(formatter))
                        };

                        let mut entry = handle_comment!(leading, base);

                        if i != last || has_update {
                            entry.push(',');
                        }

                        if let Some(trailing) = trailing {
                            entry.push(' ');
                            entry.push_str(&trailing);
                        }

                        entry
                    })
                    .collect();

                if let Some(update) = &self.update {
                    let leading = formatter.get_potential_comment(&update.span);
                    let trailing = formatter.get_trailing_comment(&update.span);

                    let mut entry =
                        handle_comment!(leading, format!("..{}", update.format(formatter)));

                    if let Some(trailing) = trailing {
                        entry.push(' ');
                        entry.push_str(&trailing);
                    }

                    entries.push(entry);
                }

                let txt = formatter.fmt_txt_with_tab(entries.join("\n"), 1, true);

                Some(format!(
                    "{}{{\n{}\n}}",
                    match &self.identifier {
                        Some(x) => format!("{x} "),
                        _ => String::from("."),
                    },
                    txt
                ))
            }
            ObjectType::Tuple(lst) => {
                let last = lst.len().saturating_sub(1);
                let entries = lst
                    .iter()
                    .enumerate()
                    .map(|(i, value)| {
                        let leading = formatter.get_potential_comment(&value.span);
                        let trailing = formatter.get_trailing_comment(&value.span);

                        let mut entry = handle_comment!(leading, value.format(formatter));

                        if i != last {
                            entry.push(',');
                        }

                        if let Some(trailing) = trailing {
                            entry.push(' ');
                            entry.push_str(&trailing);
                        }

                        entry
                    })
                    .collect::<Vec<_>>();

                Some(format!(
                    "{}(\n{}\n)",
                    match &self.identifier {
                        Some(x) => format!("{x} "),
                        _ => String::from("."),
                    },
                    formatter.fmt_txt_with_tab(entries.join("\n"), 1, true)
                ))
            }
        }
    }
}

impl AstFormatting for AstEnum {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        let prefix = match &self.identifier {
            Some(identifier) => format!("{}.", identifier),
            None => String::from("."),
        };

        match &self.data {
            Some(data) => format!("{}{} : {}", prefix, self.value, data),
            None => format!("{}{}", prefix, self.value),
        }
    }

    fn wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        if let Some(identifier) = &self.identifier {
            let txt =
                formatter.fmt_txt_with_tab(format!("{}\n.{}", identifier, self.value), 1, false);

            Some(match &self.data {
                Some(data) => {
                    format!("{} : {}", txt, data.format(formatter))
                }
                _ => txt,
            })
        } else {
            None
        }
    }
}

impl AstFormatting for AstTuple {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        format!(
            "({})",
            self.values
                .iter()
                .map(|x| x.format(formatter))
                .collect::<Vec<_>>()
                .join(", ")
        )
    }

    #[inline(always)]
    fn wide_override(&self, formatter: &Formatter) -> bool {
        self.values.len() > formatter.max_values
    }

    fn wide_format(&self, formatter: &mut Formatter) -> Option<String> {
        let txt = self
            .values
            .iter()
            .map(|x| x.format(formatter))
            .collect::<Vec<_>>()
            .join(",\n");

        Some(format!(
            "(\n{}\n)",
            formatter.fmt_txt_with_tab(&txt, 1, true)
        ))
    }
}

impl AstFormatting for AstString {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        let mut out = ParserText::format_string_value(&self.value.text);

        if let Some(suffix) = self.suffix {
            out.push(char::from(suffix));
        }

        out
    }
}

impl AstFormatting for AstRange {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        format!(
            "{}..{}{}",
            self.from
                .as_ref()
                .map(|x| x.format(formatter))
                .unwrap_or_default(),
            if self.inclusive { "=" } else { "" },
            self.to
                .as_ref()
                .map(|x| x.format(formatter))
                .unwrap_or_default()
        )
    }
}

impl AstFormatting for AstChar {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        let mut out = ParserText::format_char_literal(self.value);

        if let Some(suffix) = self.suffix {
            out.push(char::from(suffix));
        }

        out
    }
}

impl AstFormatting for AstFloat {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        if let Some(format) = &self.format {
            format.text.clone()
        } else {
            let mut temp = self.value.to_string();
            if temp.contains(".") {
                temp
            } else {
                temp.push('f');
                temp
            }
        }
    }
}

impl AstFormatting for AstInt {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        if let Some(format) = &self.format {
            format.text.clone()
        } else {
            self.value.to_string()
        }
    }
}

impl AstFormatting for AstBig {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        if let Some(format) = &self.format {
            format.text.clone()
        } else {
            format!("{}g", self.value)
        }
    }
}

impl AstFormatting for AstDataType {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        format!("type : {}", self.data_type)
    }
}
