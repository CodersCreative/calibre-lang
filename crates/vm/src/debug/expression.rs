// For right now this system is meant to just focus on small, simple expressions to be used in the DAP.
// Expanding it to a full AST interpetter would almost definately be wayyyyy too much effort.
use crate::{
    VM,
    value::{
        RuntimeValue,
        operation::{binary, comparison},
    },
};
use calibre_parser::ast::{binary::BinaryOperator, comparison::ComparisonOperator};
use ustr::Ustr;

impl VM {
    pub fn evaluate_expr(&mut self, expr: &str) -> Result<RuntimeValue, String> {
        let mut parser = ExprParser::new(expr);
        let value = parser.parse(self)?;
        parser.skip_ws();

        if parser.pos != parser.chars.len() {
            return Err(format!("unexpected `{}`", parser.peek().unwrap_or('\0')));
        }

        Ok(value)
    }
}

pub(super) fn format_log_message(vm: &mut VM, mut rest: &str) -> String {
    let mut out = String::with_capacity(rest.len());

    while let Some(start) = rest.find('{') {
        out.push_str(&rest[..start]);
        let after = &rest[start + 1..];

        let Some(end) = after.find('}') else {
            out.push('{');
            out.push_str(after);
            return out;
        };

        let expr = after[..end].trim();
        match vm.evaluate_expr(expr) {
            Ok(value) => out.push_str(&value.display(vm)),
            Err(_) => out.push_str("<error>"),
        }

        rest = &after[end + 1..];
    }

    out.push_str(rest);
    out
}

struct ExprParser {
    chars: Vec<char>,
    pos: usize,
}

impl ExprParser {
    fn new(input: &str) -> Self {
        Self {
            chars: input.chars().collect(),
            pos: 0,
        }
    }

    fn peek(&self) -> Option<char> {
        self.chars.get(self.pos).copied()
    }

    fn peek_next(&self) -> Option<char> {
        self.chars.get(self.pos + 1).copied()
    }

    fn pop(&mut self) -> Option<char> {
        let ch = self.peek()?;
        self.pos += 1;
        Some(ch)
    }

    fn skip_ws(&mut self) {
        while self.peek().is_some_and(|ch| ch.is_whitespace()) {
            self.pos += 1;
        }
    }

    fn starts_with(&self, text: &str) -> bool {
        for (pos, expected) in (self.pos..).zip(text.chars()) {
            if self.chars.get(pos) != Some(&expected) {
                return false;
            }
        }

        true
    }

    fn eat(&mut self, text: &str) -> bool {
        self.skip_ws();

        if !self.starts_with(text) {
            return false;
        }

        self.pos += text.chars().count();
        true
    }

    fn expect(&mut self, expected: char) -> Result<(), String> {
        self.skip_ws();

        if self.pop().is_some_and(|x| x == expected) {
            Ok(())
        } else {
            Err(format!("expected `{expected}`"))
        }
    }

    fn parse(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        self.parse_or(vm)
    }

    fn parse_or(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        let mut left = self.parse_and(vm)?;

        while self.eat("||") {
            let right = self.parse_and(vm)?;
            left = RuntimeValue::Bool(left.truthy() || right.truthy());
        }

        Ok(left)
    }

    fn parse_and(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        let mut left = self.parse_equality(vm)?;

        while self.eat("&&") {
            let right = self.parse_equality(vm)?;
            left = RuntimeValue::Bool(left.truthy() && right.truthy());
        }

        Ok(left)
    }

    fn parse_equality(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        let mut left = self.parse_comparison(vm)?;

        loop {
            let op = if self.eat("!=") {
                ComparisonOperator::NotEqual
            } else if self.eat("=") {
                ComparisonOperator::Equal
            } else {
                break;
            };

            let right = self.parse_comparison(vm)?;
            left = comparison(&op, left, right)
                .map_err(|error| format!("comparison failed: {error}"))?;
        }

        Ok(left)
    }

    fn parse_comparison(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        let mut left = self.parse_additive(vm)?;

        loop {
            let op = if self.eat("<=") {
                ComparisonOperator::LesserEqual
            } else if self.eat(">=") {
                ComparisonOperator::GreaterEqual
            } else if self.eat("<") {
                ComparisonOperator::Lesser
            } else if self.eat(">") {
                ComparisonOperator::Greater
            } else {
                break;
            };

            let right = self.parse_additive(vm)?;
            left = comparison(&op, left, right)
                .map_err(|error| format!("comparison failed: {error}"))?;
        }

        Ok(left)
    }

    fn parse_additive(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        let mut left = self.parse_multiplicative(vm)?;

        loop {
            let op = if self.eat("+") {
                BinaryOperator::Add
            } else if self.eat("-") {
                BinaryOperator::Sub
            } else {
                break;
            };

            let right = self.parse_multiplicative(vm)?;
            left = binary(vm, &op, left, right).map_err(|error| format!("{error}"))?;
        }

        Ok(left)
    }

    fn parse_multiplicative(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        let mut left = self.parse_unary(vm)?;

        loop {
            let op = if self.eat("*") {
                BinaryOperator::Mul
            } else if self.eat("/") {
                BinaryOperator::Div
            } else if self.eat("%") {
                BinaryOperator::Mod
            } else {
                break;
            };

            let right = self.parse_unary(vm)?;
            left = binary(vm, &op, left, right).map_err(|error| format!("{error}"))?;
        }

        Ok(left)
    }

    fn parse_unary(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        self.skip_ws();

        if self.eat("!") {
            let value = self.parse_unary(vm)?;
            return Ok(RuntimeValue::Bool(!value.truthy()));
        }

        if self.eat("-") {
            let value = self.parse_unary(vm)?;
            return value.negate();
        }

        if self.eat("+") {
            return self.parse_unary(vm);
        }

        self.parse_primary(vm)
    }

    fn parse_primary(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        self.skip_ws();

        match self.peek() {
            Some('(') => {
                self.pop();
                let value = self.parse(vm)?;
                self.expect(')')?;
                Ok(value)
            }
            Some('"') | Some('\'') => self.parse_string(),
            Some(ch)
                if ch.is_ascii_digit()
                    || (ch == '.' && self.peek_next().is_some_and(|c| c.is_ascii_digit())) =>
            {
                self.parse_number()
            }
            Some(ch) if ch.is_alphabetic() || ch == '_' => self.parse_identifier(vm),
            Some(ch) => Err(format!("unexpected `{ch}`")),
            None => Err("unexpected end of expression".to_string()),
        }
    }

    fn parse_identifier(&mut self, vm: &mut VM) -> Result<RuntimeValue, String> {
        let start = self.pos;

        while self
            .peek()
            .is_some_and(|ch| ch.is_alphanumeric() || ch == '_')
        {
            self.pos += 1;
        }

        let name: String = self.chars[start..self.pos].iter().collect();

        match name.as_str() {
            "true" => return Ok(RuntimeValue::Bool(true)),
            "false" => return Ok(RuntimeValue::Bool(false)),
            "null" => return Ok(RuntimeValue::Null),
            "none" => return Ok(RuntimeValue::Option(None)),
            _ => {}
        }

        vm.resolve_from_str(&name).map_err(|e| e.to_string())
    }

    fn parse_number(&mut self) -> Result<RuntimeValue, String> {
        let start = self.pos;

        while self
            .peek()
            .is_some_and(|ch| ch.is_ascii_digit() || ch == '_')
        {
            self.pos += 1;
        }

        if self.peek().is_some_and(|x| x == '.')
            && self.peek_next().is_some_and(|ch| ch.is_ascii_digit())
        {
            self.pos += 1;

            while self
                .peek()
                .is_some_and(|ch| ch.is_ascii_digit() || ch == '_')
            {
                self.pos += 1;
            }
        }

        if self.peek().is_some_and(|ch| matches!(ch, 'e' | 'E')) {
            self.pos += 1;

            if self.peek().is_some_and(|ch| matches!(ch, '+' | '-')) {
                self.pos += 1;
            }

            while self
                .peek()
                .is_some_and(|ch| ch.is_ascii_digit() || ch == '_')
            {
                self.pos += 1;
            }
        }

        let suffix = self
            .peek()
            .filter(|ch| matches!(ch, 'u' | 'U' | 'b' | 'B' | 'i' | 'I' | 'f' | 'F'));

        let mut text: String = self.chars[start..self.pos].iter().collect();
        if let Some(suffix) = suffix {
            self.pos += 1;
            text.push(suffix.to_ascii_lowercase());
        }

        RuntimeValue::from_number_literal(&text)
    }

    fn parse_string(&mut self) -> Result<RuntimeValue, String> {
        let quote = self
            .pop()
            .ok_or_else(|| "unterminated string".to_string())?;

        let mut out = String::new();
        let mut escaped = false;

        loop {
            let Some(ch) = self.pop() else {
                return Err("unterminated string".to_string());
            };

            if ch == quote {
                break;
            }

            if ch == '\\' {
                escaped = true;
                let Some(escaped_ch) = self.pop() else {
                    return Err("unterminated escape".to_string());
                };

                match escaped_ch {
                    'n' => out.push('\n'),
                    'r' => out.push('\r'),
                    't' => out.push('\t'),
                    '0' => out.push('\0'),
                    other => out.push(other),
                }
            } else {
                out.push(ch);
            }
        }

        if quote == '\''
            && !escaped
            && out.chars().count() == 1
            && let Some(ch) = out.chars().next()
        {
            return Ok(RuntimeValue::Char(ch));
        }

        Ok(RuntimeValue::Str(Ustr::from(out.as_str())))
    }
}
