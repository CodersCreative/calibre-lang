use crate::{
    Span,
    ast::{
        ffi::{ParserFfiDataType, ParserFfiInnerType},
        types::{GenericTypes, ParserDataType, ParserInnerType},
    },
    lexer::Token,
    parse::{AstParser, AstParserErr, MapWithSpanExt, StatementData, potential_new_line},
};
use chumsky::pratt::{infix, left, postfix, prefix};
use chumsky::prelude::*;
use chumsky::{Parser, select};
use chumsky::{error::Rich, input::ValueInput};
use std::str::FromStr;

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I>
    for ParserFfiInnerType
{
    type Data = ();

    #[inline(always)]
    fn parser(_data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        just(Token::At)
            .ignore_then(select! { Token::Identifier(x) => x })
            .try_map(|name, span| {
                ParserFfiInnerType::from_str(name)
                    .map_err(|()| chumsky::error::Rich::custom(span, "invalid FFI type"))
            })
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I>
    for ParserFfiDataType
{
    type Data = ();

    #[inline(always)]
    fn parser(_data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        ParserFfiInnerType::parser(())
            .map_with_span(|data_type, span| ParserFfiDataType::new(span, data_type))
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I>
    for ParserDataType
{
    type Data = ();

    fn parser(_data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        recursive(
            |ty: chumsky::recursive::Recursive<
                dyn chumsky::Parser<'_, I, ParserDataType, AstParserErr<'a>>,
            >| {
                let tuple_parser = ty.clone()
                            .separated_by(just(Token::Comma).padded_by(potential_new_line()))
                            .allow_trailing()
                            .collect::<Vec<_>>().padded_by(potential_new_line()).delimited_by(just(Token::Lesser), just(Token::Greater))
                    .map_with_span(|types, span| {
                        if types.len() == 1 {
                            ParserDataType::new(span, ParserInnerType::Paren(Box::new(types.into_iter().next().expect("Length already checked, unreachable"))))
                        } else {
                            ParserDataType::new(span, ParserInnerType::Tuple(types))
                        }
                    })
                    .boxed();

                let ffi_parser: Boxed<'a, 'a, I, ParserDataType, AstParserErr<'a>> = ParserFfiInnerType::parser(())
                    .map_with_span(|ffi, span| {
                        ParserDataType::new(span, ParserInnerType::FfiType(ffi))
                    })
                    .boxed();

                let function_parser = just(Token::Fn)
                    .ignore_then(

                                ty.clone()
                                    .separated_by(just(Token::Comma).padded_by(potential_new_line()))
                                    .allow_trailing()
                                    .collect::<Vec<_>>()
                                    .padded_by(potential_new_line())
                            .delimited_by(just(Token::LeftParen), just(Token::RightParen))
                            .or_not(),
                    )
                    .then(
                        just(Token::RightArrow)
                            .ignore_then(ty.clone())
                            .or_not(),
                    )
                    .map_with_span(|(parameters, ret), span| {
                        ParserDataType::new(
                            span,
                            ParserInnerType::Function {
                                return_type: Box::new(ret.unwrap_or_else(|| {
                                    ParserDataType::new(span, ParserInnerType::Null)
                                })),
                                parameters : parameters.unwrap_or_default(),
                            },
                        )
                    })
                    .boxed();

                let curry_parser = just(Token::Curry)
                    .ignore_then(
                        ty.clone()
                            .separated_by(just(Token::RightArrow))
                            .at_least(2)
                            .collect::<Vec<_>>(),
                    )
                    .map_with_span(|types, span| {
                        let mut types = types.into_iter().rev();
                        if let Some(mut function) = types.next() {

                        for parameter in types {
                            function = ParserDataType::function(
                                span,
                                vec![parameter],
                                function,
                            );
                        }

                        function
                    }else {
                        ParserDataType::null(span)
                    }
                    })
                    .boxed();

                let generic_arg = choice((
                    select! { Token::IntLiteral(x) => x }
                        .map_with_span(|lit, span| {
                            ParserDataType::new(
                                span,
                                ParserInnerType::ConstInt(lit.value),
                            )
                        }),
                    ty.clone(),
                ))
                .boxed();

                let struct_parser: Boxed<'a, 'a, I, ParserDataType, AstParserErr<'a>> = select! { Token::Identifier(x) => x, Token::Dyn => "dyn" }
                    .then(
                                generic_arg.clone()
                                    .separated_by(just(Token::Comma).padded_by(potential_new_line()))
                                    .allow_trailing()
                                    .collect::<Vec<_>>()
                                    .padded_by(potential_new_line())
                                    .delimited_by(just(Token::Vampire), just(Token::Greater))
                            .or_not(),
                    )
                    .try_map_with_span(|(name, generic_types), span| {
                        Ok(if let Some(generic_types) = generic_types && !generic_types.is_empty() {
                            match name {
                                "list" => {
                                    if generic_types.len() == 1 && let Some(ty) = generic_types.into_iter().next() {
                                        ParserDataType::new(
                                            span,
                                            ParserInnerType::List(Box::new(
                                                ty,
                                            )),
                                        )
                                    } else {
                                        return Err(Rich::custom(
                                            span.into(),
                                            "expected exactly one type parameter with a 'list' type",
                                        ))
                                    }
                                }
                                "ptr" => {
                                    if generic_types.len() == 1 && let Some(ty) = generic_types.into_iter().next() {
                                        ParserDataType::new(
                                            span,
                                            ParserInnerType::Ptr(Box::new(
                                                ty,
                                            )),
                                        )
                                    } else {
                                        return Err(Rich::custom(
                                            span.into(),
                                            "expected exactly one type parameter with a 'ptr' type",
                                        ))
                                    }
                                }
                                "option" => {
                                    if generic_types.len() == 1 && let Some(ty) = generic_types.into_iter().next() {
                                        ParserDataType::new(
                                            span,
                                            ParserInnerType::Option(Box::new(
                                                ty,
                                            )),
                                        )
                                    } else {
                                        return Err(Rich::custom(
                                            span.into(),
                                            "expected exactly one type parameter with a 'option' type",
                                        ))
                                    }
                                }
                                "result" => {
                                    if generic_types.len() == 2 {
                                        let mut types = generic_types.into_iter();
                                        ParserDataType::new(
                                            span,
                                            ParserInnerType::Result {
                                                ok: Box::new(types.next().expect("Length already checked, unreachable")),
                                                err: Box::new(types.next().expect("Length already checked, unreachable")),
                                            },
                                        )
                                    } else {
                                        return Err(Rich::custom(
                                            span.into(),
                                            "expected exactly two type parameter with a 'result' type",
                                        ))
                                    }
                                }
                                _ => {
                                    if let Ok(inner) = ParserInnerType::from_str(name)
                                        && !matches!(inner, ParserInnerType::Struct(_))
                                    {
                                        ParserDataType::new(
                                            span,
                                            ParserInnerType::Array {
                                                element: Box::new(ParserDataType::new(
                                                    span, inner,
                                                )),
                                                dimensions: generic_types,
                                            },
                                        )
                                    } else {
                                        ParserDataType::new(
                                            span,
                                            ParserInnerType::StructWithGenerics {
                                                identifier: name.to_string(),
                                                generic_types,
                                            },
                                        )
                                    }
                                }
                            }
                        } else {
                            ParserDataType::new(
                                span,
                                ParserInnerType::from_str(name)
                                    .expect("ParserInnerType::from_str cannot error"),
                            )
                        })
                    })
                    .boxed();

                let dollar_parser = just(Token::Dollar)
                    .ignore_then(select! { Token::Identifier(x) => x })
                    .map_with_span(|name, span| {
                        ParserDataType::new(
                            span,
                            ParserInnerType::DollarIdentifier(name.to_string()),
                        )
                    })
                    .boxed();

                let null_parser = just(Token::Null).map_with_span(|_, sp| {
                    ParserDataType::new(sp, ParserInnerType::Null)
                }).boxed();

                let atom = choice((
                    null_parser,
                    tuple_parser,
                    ffi_parser,
                    curry_parser,
                    function_parser,
                    struct_parser,
                    dollar_parser,
                ));

                choice((
                atom.clone().pratt((
                    prefix(90, select! { Token::Not => () }, |_, inner: ParserDataType, _| {
                        ParserDataType::new(
                            inner.span,
                            ParserInnerType::Result {
                                ok: Box::new(inner.clone()),
                                err: Box::new(ParserDataType::new(
                                    inner.span,
                                    ParserInnerType::InferredError,
                                )),
                            },
                        )
                    }),
                    infix(left(30), select! { Token::Not => () }, |err: ParserDataType, _, ok: ParserDataType, _| {
                        ParserDataType::new(
                            Span::new_from_spans(err.span, ok.span),
                            ParserInnerType::Result {
                                ok: Box::new(ok),
                                err: Box::new(err),
                            },
                        )
                    }),
                    infix(left(90), just(Token::Scope), |left: ParserDataType, _, right: ParserDataType, _| {
                        let span = Span::new_from_spans(left.span, right.span);
                        let mut scopes = Vec::new();

                        match left.data_type {
                            ParserInnerType::Scope(mut x) => scopes.append(&mut x),
                            _ => scopes.push(left),
                        }

                        match right.data_type {
                            ParserInnerType::Scope(mut x) => scopes.append(&mut x),
                            _ => scopes.push(right),
                        }

                        ParserDataType::new(span, ParserInnerType::Scope(scopes))
                    }),
                    postfix(40, select! { Token::Question => () }, |inner: ParserDataType, _, _| {
                        ParserDataType::new(
                            inner.span,
                            ParserInnerType::Option(Box::new(inner)),
                        )
                    }),
                    postfix(
                        45,
                        just(Token::Vampire)
                            .ignore_then(
                                choice((
                                    select! { Token::IntLiteral(x) => x }
                                        .map_with_span(|lit, span| {
                                            ParserDataType::new(
                                                span,
                                                ParserInnerType::ConstInt(lit.value),
                                            )
                                        }),
                                    ty.clone(),
                                ))
                                .separated_by(
                                    just(Token::Comma).padded_by(potential_new_line()),
                                )
                                .at_least(1)
                                .collect::<Vec<_>>()
                                .padded_by(potential_new_line())
                                .then_ignore(just(Token::Greater)),
                            ),
                        |inner: ParserDataType, dimensions: Vec<ParserDataType>, _| {
                            ParserDataType::new(
                                inner.span,
                                ParserInnerType::Array {
                                    element: Box::new(inner),
                                    dimensions,
                                },
                            )
                        },
                    ),
                    postfix(100, just(Token::Dot).ignore_then(just(Token::Mut)), |inner : ParserDataType, _, _| {
                        ParserDataType::new(
                            inner.span,
                            ParserInnerType::Mut(Box::new(inner)),
                        )
                    })
                )), atom,
                )).boxed()
            },
        )
        .boxed()
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I>
    for GenericTypes
{
    type Data = StatementData<'a, I>;

    #[inline(always)]
    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        data.dollar_ident
            .clone()
            .then(
                just(Token::Colon)
                    .padded_by(potential_new_line())
                    .ignore_then(select! {
                        Token::Identifier(x) if matches!(x, "int" | "uint" | "byte") => x,
                    })
                    .padded_by(potential_new_line())
                    .or_not(),
            )
            .separated_by(just(Token::Comma).padded_by(potential_new_line()))
            .allow_trailing()
            .collect::<Vec<_>>()
            .padded_by(potential_new_line())
            .delimited_by(just(Token::Lesser), just(Token::Greater))
            .or_not()
            .map(|items| {
                GenericTypes(
                    items
                        .map(|x| {
                            x.into_iter()
                                .map(|(ident, _const_ty)| ident.text().clone())
                                .collect()
                        })
                        .unwrap_or_default(),
                )
            })
    }
}
