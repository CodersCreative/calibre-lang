use crate::ast::nodes::binary::AstIn;
use crate::ast::nodes::loops::{AstIter, AstLoop, LoopType};
use crate::ast::nodes::{AstNodeType, DestructurePattern, IdentifierOrDestructure, VarType};
use crate::ast::types::ParserDataType;
use crate::parse::{MapWithSpanExt, StatementData, potential_new_line};
use crate::{
    lexer::Token,
    parse::{AstParser, AstParserErr},
};
use chumsky::input::ValueInput;
use chumsky::prelude::*;
use chumsky::{Parser, select};

use super::matching::parse_pattern_list;

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I> for LoopType {
    type Data = StatementData<'a, I>;

    #[inline(always)]
    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        choice((
            // loop
            just(Token::FatArrow).rewind().map(|_| LoopType::Loop),
            // ... (covers in for now)
            data.node.clone().map(LoopType::While),
            // destructure in
            IdentifierOrDestructure::parser(data.clone())
                .then_ignore(just(Token::In))
                .then(data.node.clone())
                .map(|(ident, value)| LoopType::For(ident, value)),
            // let ... <- ...
            just(Token::Let)
                .ignore_then(parse_pattern_list(data.clone()))
                .then_ignore(just(Token::LeftArrow))
                .then(data.node.clone())
                .map(|((patterns, _), value)| LoopType::Let {
                    value,
                    pattern: (patterns, Vec::new()),
                }),
        ))
        .or_not()
        .map(|x| match x.unwrap_or(LoopType::Loop) {
            LoopType::While(node) => {
                if let AstNodeType::InDeclaration(AstIn { identifier, value }) = &node.node_type
                    && let AstNodeType::Identifier(ident) = &identifier.node_type
                {
                    LoopType::For(
                        IdentifierOrDestructure::Identifier {
                            identifier: ident.value.get_ident().clone(),
                            var_type: VarType::Immutable,
                        },
                        (**value).clone(),
                    )
                } else if let AstNodeType::InDeclaration(AstIn { identifier, value }) =
                    &node.node_type
                    && let AstNodeType::TupleLiteral(values) = &identifier.node_type
                {
                    LoopType::For(
                        IdentifierOrDestructure::Destructure(DestructurePattern::Tuple(
                            values
                                .values
                                .iter()
                                .map(|x| {
                                    if let AstNodeType::Identifier(x) = &x.node_type {
                                        Some((VarType::Immutable, x.value.get_ident().clone()))
                                    } else {
                                        None
                                    }
                                })
                                .collect(),
                        )),
                        (**value).clone(),
                    )
                } else {
                    LoopType::While(node)
                }
            }
            x => x,
        })
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I> for AstLoop {
    type Data = StatementData<'a, I>;

    #[inline(always)]
    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        let label = just(Token::At)
            .ignore_then(data.dollar_ident.clone())
            .or_not();

        just(Token::For)
            .ignore_then(LoopType::parser(data.clone()))
            .then(label)
            .then(data.scope.clone())
            .then(just(Token::Else).ignore_then(data.scope.clone()).or_not())
            .then(just(Token::Until).ignore_then(data.node.clone()).or_not())
            .map(|((((loop_type, label), body), else_body), until)| AstLoop {
                loop_type: Box::new(loop_type),
                body: Box::new(body),
                until: until.map(Box::new),
                label,
                else_body: else_body.map(Box::new),
            })
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I> for AstIter {
    type Data = StatementData<'a, I>;

    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        let data_type = choice((
            select! { Token::Identifier(x) if x == "list" => () }.ignore_then(
                data.data_type
                    .clone()
                    .padded_by(potential_new_line())
                    .delimited_by(just(Token::Vampire), just(Token::Greater)),
            ),
            select! { Token::Identifier(x) if x == "list" => () }
                .map_with_span(|_, span| ParserDataType::auto(span)),
        ))
        .or_not()
        .map_with_span(|x, span| x.unwrap_or_else(|| ParserDataType::auto(span)));

        data_type
            .then(
                data.node
                    .clone()
                    .then(
                        choice((
                            select! { Token::AutoSpawn => true },
                            select! { Token::Spawn => false },
                        ))
                        .or_not(),
                    )
                    .then_ignore(just(Token::For))
                    .then(LoopType::parser(data.clone()))
                    .then(
                        just(Token::If)
                            .ignore_then(data.node.clone())
                            .repeated()
                            .collect::<Vec<_>>(),
                    )
                    .then(just(Token::Until).ignore_then(data.node.clone()).or_not())
                    .padded_by(potential_new_line())
                    .delimited_by(just(Token::LeftSquare), just(Token::RightSquare)),
            )
            .map(
                |(data_type, ((((map, spawn), loop_type), conditionals), until))| {
                    let (spawned, auto_wait) = spawn.map(|x| (true, x)).unwrap_or((false, false));

                    AstIter {
                        data_type,
                        map: Box::new(map),
                        spawned,
                        auto_wait,
                        loop_type: Box::new(loop_type),
                        conditionals,
                        until: until.map(Box::new),
                    }
                },
            )
    }
}
