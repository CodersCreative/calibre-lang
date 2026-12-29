use crate::{
    ParserError, Span,
    ast::{
        Substitutable,
        nodes::{AstNode, AstNodeType, access::AstIdentifier},
        types::ParserDataType,
    },
};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::{
    fmt::Display,
    ops::{Deref, DerefMut},
    str::FromStr,
};
use ustr::Ustr;

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum PotentialGenericTypeIdentifier {
    Identifier(PotentialDollarIdentifier),
    Generic {
        identifier: PotentialDollarIdentifier,
        generic_types: Vec<ParserDataType>,
    },
}

impl From<Ustr> for PotentialGenericTypeIdentifier {
    fn from(value: Ustr) -> Self {
        Self::new(Span::default(), value)
    }
}

impl Display for PotentialGenericTypeIdentifier {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Identifier(x) => write!(f, "{}", x),
            Self::Generic {
                identifier,
                generic_types,
            } => {
                if generic_types.is_empty() {
                    return write!(f, "{}", identifier);
                }
                let mut txt = format!(
                    "{}:<{}",
                    identifier,
                    generic_types
                        .first()
                        .map(|x| x.to_string())
                        .unwrap_or(String::new())
                );

                for typ in generic_types.iter().skip(1) {
                    txt.push_str(&format!(", {}", typ));
                }

                txt.push('>');

                write!(f, "{}", txt)
            }
        }
    }
}

impl PotentialGenericTypeIdentifier {
    pub fn new(span: Span, text: impl ToString) -> Self {
        Self::Identifier(PotentialDollarIdentifier::new(span, text))
    }
}

impl Substitutable for PotentialGenericTypeIdentifier {
    fn substitute(self, subst: &FxHashMap<String, ParserDataType>) -> Self {
        match self {
            Self::Generic {
                identifier,
                generic_types,
            } => Self::Generic {
                identifier: identifier.substitute(subst),
                generic_types: generic_types
                    .into_iter()
                    .map(|x| x.substitute(subst))
                    .collect(),
            },
            Self::Identifier(x) => Self::Identifier(x.substitute(subst)),
        }
    }
}

impl PotentialGenericTypeIdentifier {
    pub fn get_ident(&self) -> &PotentialDollarIdentifier {
        match self {
            Self::Identifier(x) => x,
            Self::Generic {
                identifier,
                generic_types: _,
            } => identifier,
        }
    }
}

impl From<PotentialGenericTypeIdentifier> for PotentialDollarIdentifier {
    fn from(val: PotentialGenericTypeIdentifier) -> PotentialDollarIdentifier {
        match val {
            PotentialGenericTypeIdentifier::Identifier(x) => x,
            PotentialGenericTypeIdentifier::Generic {
                identifier,
                generic_types: _,
            } => identifier,
        }
    }
}

impl From<PotentialGenericTypeIdentifier> for AstNode {
    fn from(val: PotentialGenericTypeIdentifier) -> AstNode {
        AstNode {
            span: *val.span(),
            node_type: AstNodeType::Identifier(AstIdentifier { value: val }),
        }
    }
}

impl From<ParserText> for PotentialGenericTypeIdentifier {
    fn from(value: ParserText) -> Self {
        Self::Identifier(value.into())
    }
}

impl PotentialGenericTypeIdentifier {
    pub fn span(&self) -> &Span {
        match self {
            Self::Identifier(x) => x.span(),
            Self::Generic {
                identifier,
                generic_types: _,
            } => identifier.span(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub enum PotentialDollarIdentifier {
    DollarIdentifier(ParserText),
    Identifier(ParserText),
}

impl PotentialDollarIdentifier {
    pub fn new(span: Span, text: impl ToString) -> Self {
        Self::Identifier(ParserText::new(span, text))
    }

    pub fn span(&self) -> &Span {
        match self {
            Self::Identifier(x) => &x.span,
            Self::DollarIdentifier(x) => &x.span,
        }
    }

    pub fn text(&self) -> &String {
        match self {
            Self::Identifier(x) => &x.text,
            Self::DollarIdentifier(x) => &x.text,
        }
    }
}

impl Substitutable for PotentialDollarIdentifier {
    fn substitute(self, subst: &FxHashMap<String, ParserDataType>) -> Self {
        match self {
            Self::Identifier(ident) => Self::Identifier(if let Some(x) = subst.get(&ident.text) {
                ParserText::new(ident.span, x.impl_name())
            } else {
                ident
            }),
            x => x,
        }
    }
}

impl From<PotentialDollarIdentifier> for PotentialGenericTypeIdentifier {
    fn from(val: PotentialDollarIdentifier) -> PotentialGenericTypeIdentifier {
        PotentialGenericTypeIdentifier::Identifier(val)
    }
}

impl From<PotentialDollarIdentifier> for AstIdentifier {
    fn from(value: PotentialDollarIdentifier) -> Self {
        Self {
            value: PotentialGenericTypeIdentifier::Identifier(value),
        }
    }
}

impl From<PotentialDollarIdentifier> for AstNode {
    fn from(val: PotentialDollarIdentifier) -> AstNode {
        AstNode {
            span: *val.span(),
            node_type: AstNodeType::Identifier(AstIdentifier {
                value: PotentialGenericTypeIdentifier::Identifier(val),
            }),
        }
    }
}

impl From<Ustr> for PotentialDollarIdentifier {
    fn from(value: Ustr) -> Self {
        Self::Identifier(ParserText::new(Span::default(), value))
    }
}

impl From<ParserText> for PotentialDollarIdentifier {
    fn from(value: ParserText) -> Self {
        Self::Identifier(value)
    }
}

impl Display for PotentialDollarIdentifier {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Identifier(x) => write!(f, "{}", x),
            Self::DollarIdentifier(x) => write!(f, "${}", x),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, Default)]
pub enum IntLiteralType {
    #[default]
    Int,
    UInt,
    Byte,
    Char,
}

impl From<IntLiteralType> for char {
    fn from(value: IntLiteralType) -> Self {
        match value {
            IntLiteralType::Int => 'i',
            IntLiteralType::UInt => 'u',
            IntLiteralType::Byte => 'b',
            IntLiteralType::Char => 'c',
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ParsedStrLiteral<'a> {
    pub text: &'a str,
    pub suffix: Option<IntLiteralType>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct ParsedIntLiteral {
    pub value: isize,
    pub int_type: IntLiteralType,
}

impl Display for ParsedIntLiteral {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}{}",
            self.value,
            match &self.int_type {
                IntLiteralType::Byte => "b",
                IntLiteralType::UInt => "u",
                IntLiteralType::Char => "c",
                _ => "",
            }
        )
    }
}

impl ParsedIntLiteral {
    pub fn parse(text: impl ToString) -> Option<Self> {
        let text = text.to_string();

        let (number_text, int_suffix) = match text.chars().last() {
            Some(c) if matches!(c, 'u' | 'i' | 'b' | 'c') => {
                (&text[..text.len().saturating_sub(1)], Some(c))
            }
            _ => (text.as_str(), None),
        };

        let number_text = number_text.replace('_', "");
        let parse_base = |text: &str| {
            if let Some((_, x)) = text.split_once("x") {
                isize::from_str_radix(x, 16)
            } else if let Some((_, x)) = text.split_once("o") {
                isize::from_str_radix(x, 8)
            } else if let Some((_, x)) = text.split_once("b") {
                isize::from_str_radix(x, 2)
            } else {
                text.parse()
            }
        };

        let parsed = if let Some((base, exp)) = number_text.split_once('e') {
            match (parse_base(base).ok(), exp.parse::<u32>().ok()) {
                (Some(base_val), Some(power)) => {
                    base_val.checked_mul(10_isize.pow(power)).ok_or(())
                }
                _ => Err(()),
            }
        } else {
            parse_base(&number_text).map_err(|_| ())
        };

        Some(Self {
            value: parsed.ok()?,
            int_type: match int_suffix {
                Some('u') => IntLiteralType::UInt,
                Some('b') => IntLiteralType::Byte,
                Some('c') => IntLiteralType::Char,
                _ => IntLiteralType::Int,
            },
        })
    }
}

#[derive(Debug, Clone, Eq, PartialOrd, Ord, Serialize, Deserialize, Default)]
pub struct ParserText {
    pub text: String,
    pub span: Span,
}

impl PartialEq for ParserText {
    fn eq(&self, other: &Self) -> bool {
        self.text.eq(&other.text)
    }
}

impl Deref for ParserText {
    type Target = String;
    fn deref(&self) -> &Self::Target {
        &self.text
    }
}

impl DerefMut for ParserText {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.text
    }
}

impl ParserText {
    pub fn new(span: Span, text: impl ToString) -> Self {
        Self {
            text: text.to_string(),
            span,
        }
    }

    pub fn decode_literal(input: &str) -> String {
        let input = input
            .strip_prefix('"')
            .and_then(|value| value.strip_suffix('"'))
            .or_else(|| {
                input
                    .strip_prefix('\'')
                    .and_then(|value| value.strip_suffix('\''))
            })
            .unwrap_or(input);
        let mut out = String::with_capacity(input.len());
        let mut chars = input.chars().peekable();
        while let Some(ch) = chars.next() {
            if ch != '\\' {
                out.push(ch);
                continue;
            }
            let Some(escaped) = chars.next() else {
                out.push('\\');
                break;
            };
            match escaped {
                'n' => out.push('\n'),
                'r' => out.push('\r'),
                't' => out.push('\t'),
                '0' => out.push('\0'),
                '\\' => out.push('\\'),
                '"' => out.push('"'),
                '\'' => out.push('\''),
                'x' => {
                    let digits: String = chars.by_ref().take(2).collect();
                    match u8::from_str_radix(&digits, 16) {
                        Ok(value) => out.push(value as char),
                        Err(_) => {
                            out.push('\\');
                            out.push('x');
                            out.push_str(&digits);
                        }
                    }
                }
                'u' if chars.next_if_eq(&'{').is_some() => {
                    let mut digits = String::new();
                    while let Some(&value) = chars.peek() {
                        chars.next();
                        if value == '}' {
                            break;
                        }
                        digits.push(value);
                    }
                    match u32::from_str_radix(&digits, 16)
                        .ok()
                        .and_then(char::from_u32)
                    {
                        Some(value) => out.push(value),
                        None => {
                            out.push_str("\\u{");
                            out.push_str(&digits);
                            out.push('}');
                        }
                    }
                }
                other => {
                    out.push('\\');
                    out.push(other);
                }
            }
        }
        out
    }

    pub fn escape_literal(input: &str, delimiter: char) -> String {
        let mut out = String::with_capacity(input.len());
        for ch in input.chars() {
            match ch {
                '\\' => out.push_str("\\\\"),
                '\n' => out.push_str("\\n"),
                '\r' => out.push_str("\\r"),
                '\t' => out.push_str("\\t"),
                '\0' => out.push_str("\\0"),
                ch if ch == delimiter => {
                    out.push('\\');
                    out.push(ch);
                }
                ch if ch.is_control() => out.push_str(&format!("\\u{{{:x}}}", ch as u32)),
                ch => out.push(ch),
            }
        }
        out
    }

    pub fn format_string_literal(input: &str) -> String {
        let value = if input.starts_with('"') && input.ends_with('"') {
            Self::decode_literal(input)
        } else {
            input.to_string()
        };
        Self::format_string_value(&value)
    }

    pub fn format_string_value(input: &str) -> String {
        format!("\"{}\"", Self::escape_literal(input, '"'))
    }

    pub fn format_char_literal(input: char) -> String {
        format!("'{}'", Self::escape_literal(&input.to_string(), '\''))
    }
}

impl From<String> for ParserText {
    fn from(value: String) -> Self {
        Self::new(Span::default(), value)
    }
}

impl From<Ustr> for ParserText {
    fn from(value: Ustr) -> Self {
        Self::new(Span::default(), value)
    }
}

impl FromStr for ParserText {
    type Err = ParserError;
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Ok(Self::from(s.to_string()))
    }
}

impl Display for ParserText {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.text)
    }
}
