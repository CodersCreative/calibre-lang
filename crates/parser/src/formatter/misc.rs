use crate::{
    ast::{
        idents::PotentialDollarIdentifier,
        nodes::misc::{AstImport, AstParen, AstTag, AstTest, StandaloneTag},
    },
    formatter::{AstFormatting, Formatter},
};

impl AstFormatting for AstParen {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        format!("({})", self.value.format(formatter))
    }
}

impl AstFormatting for AstTest {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        format!(
            "test {:?} {}",
            self.identifier.text,
            self.body.format(formatter)
        )
    }
}

impl AstFormatting for AstImport {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let mut txt = String::from("import ");

        let get_module = |module: &[PotentialDollarIdentifier]| -> String {
            let mut txt = module[0].to_string();
            for val in module.iter().skip(1) {
                txt.push_str(&format!("::{}", val));
            }
            txt
        };

        if let Some(alias) = &self.alias {
            txt.push_str(&get_module(&self.module));
            txt.push_str(&format!(" as {}", alias));
        } else {
            if self.values.len() == 1 && self.values[0].name.text().as_str() == "*" {
                txt.push('*');
            } else if self.values.len() == 1 {
                txt.push_str(&self.values[0].to_string());
            } else if !self.values.is_empty() {
                txt.push_str(&format!(
                    "({})",
                    self.values
                        .iter()
                        .map(|x| x.to_string())
                        .collect::<Vec<_>>()
                        .join(", ")
                ));
            } else {
                txt.push_str(&get_module(&self.module));
                return txt;
            }

            txt.push_str(&format!(" from {}", get_module(&self.module)));
        }

        if !formatter.should_wrap(&txt) {
            return txt;
        }

        if self.alias.is_some() {
            return txt;
        }

        if self.values.is_empty() {
            return txt;
        }

        let mut value_lines = Vec::new();
        for val in &self.values {
            value_lines.push(val.to_string());
        }

        format!(
            "import (\n{}\n) from {}",
            formatter.fmt_txt_with_tab(value_lines.join(",\n"), 1, true),
            get_module(&self.module)
        )
    }
}

impl AstFormatting for StandaloneTag {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let args = if self.arguments.is_empty() {
            String::new()
        } else {
            format!(
                "({})",
                self.arguments
                    .iter()
                    .map(|arg| arg.format(formatter))
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        };

        format!("@{}{}", self.tag, args)
    }
}

pub const INLINE_TAGS: &[&str] = &["embed", "overload"];

impl AstFormatting for AstTag {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        let args = if self.arguments.is_empty() {
            String::new()
        } else {
            format!(
                "({})",
                self.arguments
                    .iter()
                    .map(|arg| arg.format(formatter))
                    .collect::<Box<[_]>>()
                    .join(", ")
            )
        };

        if self.nodes.is_empty() {
            return match formatter.drain_scope_trailing_comments() {
                Some(comment) => format!(
                    "@{}{} {{\n{}\n}}",
                    self.tag,
                    args,
                    formatter.fmt_txt_with_tab(comment, 1, true)
                ),
                None => format!("@{}{} {{}}", self.tag, args),
            };
        }

        let braced = if self.nodes.len() == 1 {
            let node = &self.nodes[0];

            let prefix_end = self
                .arguments
                .last()
                .map(|arg| arg.span.to)
                .unwrap_or(self.tag.span.to);

            formatter
                .source
                .get(prefix_end..node.span.from)
                .is_some_and(|range| range.contains(&'{'))
        } else {
            true
        };

        if braced {
            let mut txt = format!("@{}{} {{\n", self.tag, args);

            if let Some(first) = self.nodes.first()
                && let Some(comment) = formatter.take_leading_scope_comments(&first.span)
            {
                txt.push_str(&format!("{}\n", comment));
            }

            for line in formatter.get_scope_lines(&self.nodes) {
                txt.push_str(&line);
            }

            if let Some(comment) = formatter.drain_scope_trailing_comments() {
                txt.push_str(&format!("{}\n", comment));
            }

            txt = formatter
                .fmt_txt_with_tab(&txt, 1, false)
                .trim_end()
                .to_string();

            txt.push('\n');
            txt.push('}');

            return txt;
        }

        let node = &self.nodes[0];
        let leading = formatter.get_potential_comment(&node.span);
        let body = node.format(formatter);

        let body = match leading {
            Some(comment) => format!("{}\n{}", comment, body),
            None => body,
        };

        let separator = if INLINE_TAGS.contains(&self.tag.text.as_str()) {
            " "
        } else {
            "\n"
        };

        format!("@{}{}{}{}", self.tag, args, separator, body)
    }
}
