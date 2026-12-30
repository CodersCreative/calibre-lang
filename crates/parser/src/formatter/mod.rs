use crate::{
    Parser, Span,
    ast::{
        idents::ParserText,
        nodes::{
            AstNode, AstNodeType, DestructurePattern, IdentifierOrDestructure, VarType,
            matching::{
                MatchArmType, MatchStringPatternPart, MatchStructFieldPattern, RestPattern,
            },
            scopes::AstScopeDef,
        },
        types::{ParserDataType, ParserInnerType},
    },
};
use rustc_hash::FxHashMap;
use std::error::Error;

pub mod access;
pub mod assignment;
pub mod binary;
pub mod conditionals;
pub mod declarations;
pub mod flow;
pub mod functions;
pub mod generator;
pub mod lists;
pub mod literals;
pub mod loops;
pub mod matching;
pub mod memory;
pub mod misc;
pub mod scopes;
pub mod spawn;
pub mod types;
pub mod unary;

pub trait AstFormatting {
    type PreFormat;

    fn preformat(&self, _formatter: &mut Formatter) -> Option<Self::PreFormat> {
        None
    }

    fn format(&self, formatter: &mut Formatter) -> String {
        let checkpoint = formatter.comments.clone();

        let narrow = self.narrow_format(formatter);
        let mut chosen = narrow;
        let mut chosen_comments = formatter.comments.clone();

        formatter.comments = checkpoint.clone();

        if let Some(wide) = self.wide_format(formatter) {
            let wide_comments = formatter.comments.clone();
            if formatter.should_wrap_width_only(&chosen) || self.wide_override(formatter) {
                chosen = wide;
                chosen_comments = wide_comments;
            }
        }

        formatter.comments = checkpoint;

        if let Some(extra_wide) = self.extra_wide_format(formatter) {
            let extra_comments = formatter.comments.clone();
            if formatter.should_wrap_width_only(&chosen) || self.extra_wide_override(formatter) {
                chosen = extra_wide;
                chosen_comments = extra_comments;
            }
        }

        formatter.comments = chosen_comments;
        chosen
    }

    fn format_no_formatter(&self) -> String {
        let mut formatter = Formatter::default();
        self.format(&mut formatter)
    }

    fn narrow_format(&self, formatter: &mut Formatter) -> String;

    fn wide_override(&self, _formatter: &Formatter) -> bool {
        false
    }

    fn wide_format(&self, _formatter: &mut Formatter) -> Option<String> {
        None
    }

    fn extra_wide_override(&self, _formatter: &Formatter) -> bool {
        false
    }

    fn extra_wide_format(&self, _formatter: &mut Formatter) -> Option<String> {
        None
    }
}

impl AstFormatting for IdentifierOrDestructure {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        match self {
            Self::Identifier {
                var_type: VarType::Immutable,
                identifier,
            } => identifier.to_string(),
            Self::Identifier {
                var_type,
                identifier,
            } => format!("{} {}", var_type.print_only_ends(), identifier),
            Self::Destructure(x) => x.format(formatter),
        }
    }
}

impl AstFormatting for DestructurePattern {
    type PreFormat = ();

    fn narrow_format(&self, _formatter: &mut Formatter) -> String {
        match self {
            DestructurePattern::Tuple(bindings) => {
                let mut txt = String::new();
                let mut first = true;

                txt.push('(');

                for binding in bindings {
                    if !first {
                        txt.push_str(", ");
                    }
                    first = false;
                    match binding {
                        None => txt.push_str(".."),
                        Some((var_type, name)) => {
                            if *var_type == VarType::Mutable {
                                txt.push_str("mut ");
                            }
                            txt.push_str(&name.to_string());
                        }
                    }
                }

                txt.push(')');

                txt
            }
            DestructurePattern::Struct(fields) => {
                let mut txt = String::from("{");
                let mut first = true;

                for (field, var_type, name) in fields {
                    if !first {
                        txt.push_str(", ");
                    }
                    first = false;

                    if *var_type == VarType::Immutable && &name.to_string() == field {
                        txt.push_str(field);
                        continue;
                    }

                    txt.push_str(field);
                    txt.push_str(" : ");

                    match var_type {
                        VarType::Mutable => txt.push_str("mut "),
                        VarType::Constant => txt.push_str("const "),
                        VarType::Immutable => {}
                    }

                    txt.push_str(&name.to_string());
                }

                txt.push('}');
                txt
            }
        }
    }
}

#[derive(Clone)]
pub struct Tab {
    character: char,
    amt: usize,
}

impl Default for Tab {
    fn default() -> Self {
        Self::new('\t', 1)
    }
}

impl Tab {
    pub fn new(character: char, amt: usize) -> Self {
        Self { character, amt }
    }

    pub fn get_singular_tab(&self) -> String {
        let mut txt = String::new();
        for _ in 0..self.amt {
            txt.push(self.character);
        }
        txt
    }

    pub fn get_tab_from_amt(&self, amt: usize) -> String {
        let mut txt = String::new();
        for _ in 0..amt {
            txt.push_str(&self.get_singular_tab());
        }
        txt
    }
}

#[derive(Clone)]
pub struct Comment {
    pub value: String,
    pub span: Span,
    pub kind: CommentKind,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CommentKind {
    Line,
    Shebang,
    Block,
}

#[derive(Clone)]
pub struct Formatter {
    pub comments: Vec<Comment>,
    pub range_to_line: FxHashMap<usize, usize>,
    pub max_width: usize,
    pub max_values: usize,
    pub tab: Tab,

    pub scope_span: Option<Span>,
    pub comment_floor: Option<usize>,
    pub source: Vec<char>,
}

impl Default for Formatter {
    fn default() -> Self {
        Self {
            comments: Vec::new(),
            range_to_line: FxHashMap::default(),
            max_width: 80,
            max_values: 3,
            tab: Tab::default(),
            scope_span: None,
            comment_floor: None,
            source: Vec::new(),
        }
    }
}

impl AstFormatting for AstNode {
    type PreFormat = ();

    fn narrow_format(&self, formatter: &mut Formatter) -> String {
        match &self.node_type {
            AstNodeType::Null => String::from("null"),
            AstNodeType::EmptyLine => String::new(),

            // Flow
            AstNodeType::Break(x) => x.format(formatter),
            AstNodeType::Emit(x) => x.format(formatter),
            AstNodeType::Continue(x) => x.format(formatter),
            AstNodeType::Defer(x) => x.format(formatter),
            AstNodeType::Return(x) => x.format(formatter),
            AstNodeType::Try(x) => x.format(formatter),
            AstNodeType::PipeExpression(x) => x.format(formatter),

            // Literals
            AstNodeType::StructLiteral(x) => x.format(formatter),
            AstNodeType::EnumExpression(x) => x.format(formatter),
            AstNodeType::TupleLiteral(x) => x.format(formatter),
            AstNodeType::StringLiteral(x) => x.format(formatter),
            AstNodeType::RangeDeclaration(x) => x.format(formatter),
            AstNodeType::IntLiteral(x) => x.format(formatter),
            AstNodeType::BigLiteral(x) => x.format(formatter),
            AstNodeType::FloatLiteral(x) => x.format(formatter),
            AstNodeType::CharLiteral(x) => x.format(formatter),
            AstNodeType::DataType(x) => x.format(formatter),

            // Lists
            AstNodeType::ListLiteral(x) => x.format(formatter),

            // Conditionals
            AstNodeType::IfStatement(x) => x.format(formatter),
            AstNodeType::Ternary(x) => x.format(formatter),
            AstNodeType::LetExpression(x) => x.format(formatter),

            // Binary
            AstNodeType::AsExpression(x) => x.format(formatter),
            AstNodeType::IsExpression(x) => x.format(formatter),
            AstNodeType::InDeclaration(x) => x.format(formatter),
            AstNodeType::BooleanExpression(x) => x.format(formatter),
            AstNodeType::ComparisonExpression(x) => x.format(formatter),
            AstNodeType::BinaryExpression(x) => x.format(formatter),

            // Unary
            AstNodeType::NegExpression(x) => x.format(formatter),
            AstNodeType::NotExpression(x) => x.format(formatter),

            // Functions
            AstNodeType::FunctionDeclaration(x) => x.format(formatter),
            AstNodeType::ExternFunctionDeclaration(x) => x.format(formatter),
            AstNodeType::CurryExpression(x) => x.format(formatter),
            AstNodeType::CallExpression(x) => x.format(formatter),

            // Memory
            AstNodeType::Drop(x) => x.format(formatter),
            AstNodeType::Mut(x) => x.format(formatter),
            AstNodeType::MoveExpression(x) => x.format(formatter),
            AstNodeType::CloneExpression(x) => x.format(formatter),

            // Access
            AstNodeType::FieldAccess(x) => x.format(formatter),
            AstNodeType::ScopeAccess(x) => x.format(formatter),
            AstNodeType::IndexAccess(x) => x.format(formatter),
            AstNodeType::Identifier(x) => x.format(formatter),

            // Spawn
            AstNodeType::Spawn(x) => x.format(formatter),
            AstNodeType::SelectStatement(x) => x.format(formatter),

            // Matching
            AstNodeType::MatchStatement(x) => x.format(formatter),
            AstNodeType::FnMatchDeclaration(x) => x.format(formatter),

            // Assignment
            AstNodeType::AssignmentExpression(x) => x.format(formatter),
            AstNodeType::DestructureAssignment(x) => x.format(formatter),

            // Declarations
            AstNodeType::VariableDeclaration(x) => x.format(formatter),
            AstNodeType::DestructureDeclaration(x) => x.format(formatter),

            // Types
            AstNodeType::ImplDeclaration(x) => x.format(formatter),
            AstNodeType::TypeDeclaration(x) => x.format(formatter),

            // Loops
            AstNodeType::LoopDeclaration(x) => x.format(formatter),
            AstNodeType::IterExpression(x) => x.format(formatter),

            // Scopes
            AstNodeType::ScopeDeclaration(x) => {
                let span = formatter.scope_span.replace(self.span);

                let floor = if x.is_temp {
                    formatter.comment_floor.replace(self.span.from)
                } else {
                    formatter.comment_floor
                };

                let out = x.format(formatter);

                formatter.scope_span = span;
                formatter.comment_floor = floor;

                out
            }

            // Generator
            AstNodeType::InlineGenerator(x) => x.format(formatter),

            // Misc
            AstNodeType::ImportStatement(x) => x.format(formatter),
            AstNodeType::TestDeclaration(x) => x.format(formatter),
            AstNodeType::Tag(x) => {
                let span = formatter.scope_span.replace(self.span);
                let floor = formatter.comment_floor.replace(self.span.from);

                let out = x.format(formatter);

                formatter.scope_span = span;
                formatter.comment_floor = floor;

                out
            }
            AstNodeType::ParenExpression(x) => x.format(formatter),
        }
    }
}

impl Formatter {
    pub fn start_format(
        &mut self,
        text: &str,
        range: Option<Span>,
    ) -> Result<String, Box<dyn Error>> {
        (self.comments, self.range_to_line) = Self::extract_comments_and_lines(text);

        self.source = text.chars().collect();
        self.scope_span = None;
        self.comment_floor = None;

        let mut parser = Parser::default();
        let ast = parser.produce_ast(text);

        if !parser.errors.is_empty() {
            return Err(format!("{:?}", parser.errors).into());
        }

        let formatted = ast.format(self);
        let formatted = Self::strip_blank_line_whitespace(&formatted);

        if let Some(range) = range {
            Ok(Self::slice_by_span(&formatted, range))
        } else {
            Ok(formatted)
        }
    }

    fn strip_blank_line_whitespace(text: &str) -> String {
        let mut out = String::with_capacity(text.len());

        for line in text.split_inclusive('\n') {
            let body = line.strip_suffix('\n').unwrap_or(line);

            if body.trim().is_empty() {
                out.push('\n');
            } else {
                out.push_str(line);
            }
        }

        out
    }

    pub fn get_imports(&self, contents: &str) -> Result<Vec<AstNode>, Box<dyn Error>> {
        let mut parser = Parser::default();

        let AstNodeType::ScopeDeclaration(AstScopeDef { body, .. }) =
            parser.produce_ast(contents).node_type
        else {
            return Err("Expected scope declaration".into());
        };

        Ok(body
            .into_iter()
            .filter(|x| matches!(x.node_type, AstNodeType::ImportStatement { .. }))
            .collect())
    }
}

macro_rules! handle_comment {
    ($comments:expr, $input:expr) => {{
        if let Some(comment) = $comments {
            format!("{}\n{}", comment, $input)
        } else {
            $input
        }
    }};
}

pub(crate) use handle_comment;

impl Formatter {
    fn slice_by_span(text: &str, span: Span) -> String {
        text.get(span.to_range()).unwrap_or("").to_string()
    }

    fn extract_comments_and_lines(text: &str) -> (Vec<Comment>, FxHashMap<usize, usize>) {
        #[derive(Copy, Clone, PartialEq, Eq)]
        enum State {
            Normal,
            String,
            Char,
        }

        let chars: Vec<char> = text.chars().collect();
        let mut comments = Vec::new();
        let mut i = 0;
        let mut state = State::Normal;
        let mut escaped = false;

        let mut range_to_line = FxHashMap::default();
        let mut line = 1;
        range_to_line.insert(0, line);

        while i < chars.len() {
            let c = chars[i];
            let next = chars.get(i + 1).copied();

            match state {
                State::String => {
                    if escaped {
                        escaped = false;
                    } else if c == '\\' {
                        escaped = true;
                    } else if c == '"' {
                        state = State::Normal;
                    }
                }
                State::Char => {
                    if escaped {
                        escaped = false;
                    } else if c == '\\' {
                        escaped = true;
                    } else if c == '\'' {
                        state = State::Normal;
                    }
                }
                State::Normal => {
                    if c == '"' {
                        state = State::String;
                    } else if c == '\'' {
                        state = State::Char;
                    } else if c == '/' && next.is_some_and(|x| x == '/') {
                        let start_offset = i;
                        i += 2;
                        let mut val = String::new();
                        while i < chars.len() {
                            let ch = chars[i];
                            if ch == '\n' {
                                break;
                            }
                            val.push(ch);
                            i += 1;
                        }
                        let end_offset = i;
                        comments.push(Comment {
                            value: val,
                            kind: CommentKind::Line,
                            span: Span::new(start_offset, end_offset),
                        });
                        continue;
                    } else if c == '#' && next.is_some_and(|x| x == '!') {
                        let start_offset = i;
                        i += 2;
                        let mut val = String::new();
                        while i < chars.len() {
                            let ch = chars[i];
                            if ch == '\n' {
                                break;
                            }
                            val.push(ch);
                            i += 1;
                        }
                        let end_offset = i;
                        comments.push(Comment {
                            value: val,
                            kind: CommentKind::Shebang,
                            span: Span::new(start_offset, end_offset),
                        });
                        continue;
                    } else if c == '/' && next.is_some_and(|x| x == '*') {
                        let start_offset = i;
                        i += 2;
                        let mut val = String::new();
                        while i < chars.len() {
                            let ch = chars[i];
                            let ch_next = chars.get(i + 1).copied();
                            if ch == '*' && ch_next.is_some_and(|x| x == '/') {
                                i += 2;
                                break;
                            }
                            val.push(ch);
                            i += 1;
                        }
                        let end_offset = i;
                        comments.push(Comment {
                            value: val,
                            kind: CommentKind::Block,
                            span: Span::new(start_offset, end_offset),
                        });
                        continue;
                    } else if c == '\n' {
                        line += 1;
                        range_to_line.insert(i + 1, line);
                    }
                }
            }

            i += 1;
        }

        (comments, range_to_line)
    }

    pub fn should_wrap(&self, text: &str) -> bool {
        text.contains('\n') || text.len() > self.max_width
    }

    fn should_wrap_width_only(&self, text: &str) -> bool {
        text.lines().any(|line| line.len() > self.max_width)
    }

    pub fn wrap_if_wide_or_if(&self, single: String, multiline: &str, condition: bool) -> String {
        if self.should_wrap_width_only(&single) || condition {
            multiline.to_string()
        } else {
            single
        }
    }

    pub(crate) fn get_scope_lines(&mut self, nodes: &[AstNode]) -> Vec<String> {
        let mut last_line: Option<usize> = None;
        let mut last_end: Option<usize> = None;
        let mut lines = Vec::new();

        for node in nodes {
            let leading_anchor = {
                let idx = self.comment_floor_index();

                self.comments
                    .get(idx)
                    .filter(|c| c.span.to < node.span.from)
                    .map(|c| c.span.from)
            };

            let leading = self.get_potential_comment(&node.span);
            let trailing = self.get_trailing_comment(&node.span);

            let formatted = handle_comment!(leading, node.format(self));
            let formatted = formatted.trim_end().trim_end_matches(';').to_string();

            let formatted = if let Some(trailing) = trailing {
                format!("{}; {}", formatted, trailing)
            } else {
                format!("{};", formatted)
            };

            let mut line_added = false;

            if !self.range_to_line.is_empty() {
                let line_of = |offset: usize| {
                    self.range_to_line
                        .iter()
                        .filter(|(start, _)| *start <= &offset)
                        .max_by_key(|(start, _)| *start)
                        .map(|(_, line)| *line)
                };

                let anchor = leading_anchor.unwrap_or(node.span.from);
                let current_line = line_of(anchor);
                let content_end = self.content_end(node.span.to);
                let end_line = line_of(content_end.saturating_sub(1));

                if let (Some(current), Some(last)) = (current_line, last_line)
                    && current.abs_diff(last) > 1
                {
                    lines.push(format!("\n{}\n", formatted));
                    line_added = true;
                }

                last_line = end_line.or(current_line);
            }

            if !line_added {
                if let Some(end) = last_end {
                    let gap = node.span.from.abs_diff(end);

                    if gap > 100 {
                        lines.push(format!("\n{}\n", formatted));
                    } else {
                        lines.push(format!("{}\n", formatted));
                    }
                } else {
                    lines.push(format!("{}\n", formatted));
                }
            }

            last_end = Some(node.span.from);
        }

        lines
    }

    pub fn fmt_txt_with_tab(
        &mut self,
        txt: impl AsRef<str>,
        tab_amt: usize,
        starting_tab: bool,
    ) -> String {
        let tab = self.tab.get_tab_from_amt(tab_amt);
        let txt = txt.as_ref().replace('\n', &format!("\n{}", tab));
        format!("{}{}", if starting_tab { &tab } else { "" }, txt)
    }

    pub(crate) fn fmt_next_comment(&mut self) -> Option<String> {
        if !self.comments.is_empty() {
            let mut comments = vec![self.comments.remove(0)];

            while let Some(comment) = self.comments.first() {
                let close_enough = comments
                    .last()
                    .map(|last| comment.span.from.saturating_sub(last.span.to) <= 100)
                    .unwrap_or(false);
                if close_enough {
                    comments.push(self.comments.remove(0));
                } else {
                    break;
                }
            }

            Some(Formatter::fmt_comments(comments))
        } else {
            None
        }
    }

    fn fmt_comments(comments: Vec<Comment>) -> String {
        comments
            .iter()
            .map(|comment| {
                let value = comment.value.trim();
                match comment.kind {
                    CommentKind::Line => format!("// {}", value),
                    CommentKind::Shebang => format!("#!{}", value),
                    CommentKind::Block => {
                        let stripped = value
                            .lines()
                            .map(|line| line.trim_start())
                            .collect::<Vec<_>>()
                            .join("\n");
                        if stripped.contains('\n') {
                            format!("/* {}\n*/", stripped)
                        } else {
                            format!("/* {} */", stripped)
                        }
                    }
                }
            })
            .collect::<Vec<_>>()
            .join("\n")
    }

    fn comment_floor_index(&self) -> usize {
        let floor = self.comment_floor.unwrap_or(0);
        self.comments.partition_point(|c| c.span.from < floor)
    }

    fn leading_comment_range(&self, bound_from: usize) -> (usize, usize) {
        let start = self.comment_floor_index();
        let mut end = start;

        while end < self.comments.len() && self.comments[end].span.to < bound_from {
            end += 1;
        }

        (start, end)
    }

    pub fn get_potential_comment(&mut self, span: &Span) -> Option<String> {
        let (start, end) = self.leading_comment_range(span.from);

        if start == end {
            return None;
        }

        let comments: Vec<Comment> = self.comments.drain(start..end).collect();
        Some(Formatter::fmt_comments(comments))
    }

    fn line_for_offset(&self, offset: usize) -> Option<usize> {
        self.range_to_line
            .iter()
            .filter(|(start, _)| *start <= &offset)
            .max_by_key(|(start, _)| *start)
            .map(|(_, line)| *line)
    }

    pub fn get_trailing_comment(&mut self, span: &Span) -> Option<String> {
        let index = self.comments.partition_point(|c| c.span.from < span.to);

        if let Some(first) = self.comments.get(index) {
            let same_line = self.line_for_offset(span.to) == self.line_for_offset(first.span.from);

            let is_close = first.span.from >= span.to
                && first.span.from.saturating_sub(span.to) <= 50
                && same_line;

            if is_close {
                let comment = self.comments.remove(index);
                return Some(Formatter::fmt_comments(vec![comment]));
            }
        }

        None
    }

    pub fn take_leading_scope_comments(&mut self, first_body_span: &Span) -> Option<String> {
        let (start, end) = self.leading_comment_range(first_body_span.from);

        if start == end {
            return None;
        }

        let comments: Vec<Comment> = self.comments.drain(start..end).collect();
        Some(Self::fmt_comments(comments))
    }

    fn content_end(&self, end: usize) -> usize {
        let mut pos = end.min(self.source.len());
        loop {
            while pos > 0 && self.source[pos - 1].is_whitespace() {
                pos -= 1;
            }

            if let Some(comment) = self
                .comments
                .iter()
                .find(|c| pos > c.span.from && pos <= c.span.to)
            {
                pos = comment.span.from;
                continue;
            }

            break;
        }

        pos
    }

    fn scope_content_end(&self) -> Option<usize> {
        let scope = self.scope_span?;
        Some(self.content_end(scope.to))
    }

    pub fn drain_scope_trailing_comments(&mut self) -> Option<String> {
        let end = self.scope_content_end()?;
        let start = self.comment_floor_index();
        let mut idx = start;
        let mut last = start;
        while idx < self.comments.len() && self.comments[idx].span.from < end {
            last = idx + 1;
            idx += 1;
        }
        if last == start {
            return None;
        }

        let comments: Vec<Comment> = self.comments.drain(start..last).collect();
        Some(Self::fmt_comments(comments))
    }

    pub fn has_comments_within_scope(&self) -> bool {
        let Some(scope) = self.scope_span else {
            return false;
        };
        let Some(end) = self.scope_content_end() else {
            return false;
        };
        let start = self.comment_floor_index();
        self.comments[start..]
            .iter()
            .any(|c| c.span.from >= scope.from && c.span.from < end)
    }

    fn fmt_match_string_parts(&self, parts: &[MatchStringPatternPart]) -> String {
        parts
            .iter()
            .map(|part| match part {
                MatchStringPatternPart::Literal(text) => {
                    ParserText::format_string_value(&text.text)
                }
                MatchStringPatternPart::Binding { var_type, name } => {
                    if *var_type == VarType::Immutable {
                        name.to_string()
                    } else {
                        format!("{} {}", var_type.print_only_ends(), name)
                    }
                }
                MatchStringPatternPart::Wildcard(_) => "_".to_string(),
            })
            .collect::<Vec<_>>()
            .join(" & ")
    }

    pub fn fmt_match_arm(&mut self, arm: &MatchArmType) -> String {
        match arm {
            MatchArmType::Rest(RestPattern::Discard(_)) => "..".to_string(),
            MatchArmType::Rest(RestPattern::Binding { var_type, name }) => {
                format!(".. : {} {}", var_type.print_only_ends(), name)
            }
            MatchArmType::At {
                var_type,
                name,
                pattern,
            } => {
                let left = if *var_type == VarType::Immutable {
                    name.to_string()
                } else {
                    format!("{} {}", var_type.print_only_ends(), name)
                };
                format!("{left} @ {}", self.fmt_match_arm(pattern))
            }
            MatchArmType::In(node) => format!("in {}", node.format(self)),
            MatchArmType::StringPattern(parts) => self.fmt_match_string_parts(parts),
            MatchArmType::ActivePattern { function, pattern } => {
                format!("{} : {}", function, self.fmt_match_arm(pattern))
            }
            MatchArmType::Enum {
                value,
                pattern: Some(pattern),
                ..
            } => format!(".{} : {}", value, self.fmt_match_arm(pattern)),
            MatchArmType::Let { var_type, name } => {
                format!("{} {}", var_type.print_only_ends(), name)
            }
            MatchArmType::Enum { value, .. } => format!(".{}", value),
            MatchArmType::TuplePattern(items) => format!(
                "({})",
                items
                    .iter()
                    .map(|x| self.fmt_match_arm(x))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            MatchArmType::ListPattern(items) => format!(
                "[{}]",
                items
                    .iter()
                    .map(|x| self.fmt_match_arm(x))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            MatchArmType::StructPattern(fields) => {
                let mut out = Vec::new();
                for field in fields {
                    out.push(match field {
                        MatchStructFieldPattern::Value { field, value } => {
                            format!("{} : {}", field, value.format(self))
                        }
                        MatchStructFieldPattern::AlternativeValues { field, values } => {
                            format!(
                                "{} : {}",
                                field,
                                values
                                    .iter()
                                    .map(|v| v.format(self))
                                    .collect::<Vec<_>>()
                                    .join(" | ")
                            )
                        }
                        MatchStructFieldPattern::Binding {
                            field,
                            var_type,
                            name,
                        } => {
                            if field == &name.to_string() && *var_type == VarType::Immutable {
                                field.to_string()
                            } else {
                                format!("{} : {} {}", field, var_type.print_only_ends(), name)
                            }
                        }
                    });
                }
                format!("{{{}}}", out.join(", "))
            }
            MatchArmType::Value(x) => x.format(self),
            MatchArmType::IsType(data_type) => {
                format!("is {}", data_type.format(self))
            }
            MatchArmType::Wildcard(_) => String::from("_"),
        }
    }

    pub fn fmt_conditionals(&mut self, conditionals: &[AstNode]) -> String {
        let mut txt = String::new();

        for node in conditionals {
            let temp = handle_comment!(self.get_potential_comment(&node.span), node.format(self));
            txt.push_str(&self.fmt_txt_with_tab(format!("if {} ", temp), 0, false));
        }
        txt.trim_end().to_string()
    }

    pub fn fmt_infix_expr<T: std::fmt::Display>(
        &mut self,
        left: &dyn AstFormatting<PreFormat = ()>,
        operator: T,
        right: &dyn AstFormatting<PreFormat = ()>,
    ) -> String {
        let lhs = left.format(self);
        let rhs = right.format(self);
        format!("{} {} {}", lhs, operator, rhs)
    }

    pub fn fmt_ffi_type(&mut self, data_type: &ParserDataType) -> String {
        self.fmt_ffi_normal_type(data_type)
    }

    fn fmt_ffi_normal_type(&mut self, data_type: &ParserDataType) -> String {
        match &data_type.data_type {
            ParserInnerType::Ptr(inner) => format!("ptr:<{}>", self.fmt_ffi_normal_type(inner)),
            _ => data_type.to_string(),
        }
    }
}
