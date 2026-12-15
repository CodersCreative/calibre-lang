use crate::ast::ObjectType;
use crate::ast::nodes::binary::IsType;
use crate::ast::nodes::misc::StandaloneTag;
use crate::ast::nodes::types::{AstImpl, AstType, ErrorSetPart, ErrorVariantDef, TypeDefType};
use crate::ast::types::GenericTypes;
use crate::ast::types::ParserInnerType;
use crate::parse::potential_new_line;
use crate::parse::{PrattData, StatementData};
use crate::{
    lexer::Token,
    parse::{AstParser, AstParserErr},
};
use chumsky::input::ValueInput;
use chumsky::prelude::*;
use chumsky::{Parser, select};
use ustr::Ustr;

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I> for TypeDefType {
    type Data = StatementData<'a, I>;

    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        let struct_named_fields = StandaloneTag::parser(data.clone())
            .padded_by(potential_new_line())
            .repeated()
            .collect::<Vec<_>>()
            .then(
                data.dollar_ident
                    .clone()
                    .repeated()
                    .at_least(1)
                    .collect::<Vec<_>>(),
            )
            .then_ignore(just(Token::Colon).padded_by(potential_new_line()))
            .then(data.data_type.clone())
            .then(just(Token::Eq).ignore_then(data.node.clone()).or_not())
            .separated_by(just(Token::Comma).padded_by(potential_new_line()))
            .allow_trailing()
            .collect::<Vec<_>>()
            .padded_by(potential_new_line())
            .delimited_by(just(Token::LeftBracket), just(Token::RightBracket))
            .map(|groups| {
                let mut fields = Vec::new();
                for (((tags, names), ty), default_value) in groups {
                    for name in names {
                        fields.push((
                            Ustr::from(&name.text().clone()),
                            (tags.clone(), ty.clone(), default_value.clone()),
                        ));
                    }
                }
                if fields.is_empty() {
                    TypeDefType::Struct {
                        fields: ObjectType::Tuple(Vec::new()),
                    }
                } else {
                    TypeDefType::Struct {
                        fields: ObjectType::Map(fields),
                    }
                }
            });

        let struct_tuple_fields = StandaloneTag::parser(data.clone())
            .padded_by(potential_new_line())
            .repeated()
            .collect::<Vec<_>>()
            .then(data.data_type.clone())
            .separated_by(just(Token::Comma).padded_by(potential_new_line()))
            .allow_trailing()
            .collect::<Vec<_>>()
            .padded_by(potential_new_line())
            .delimited_by(just(Token::LeftParen), just(Token::RightParen))
            .map(|types| TypeDefType::Struct {
                fields: ObjectType::Tuple(
                    types.into_iter().map(|(tags, t)| (tags, t, None)).collect(),
                ),
            });

        let enum_parser = just(Token::Enum)
            .ignore_then(
                StandaloneTag::parser(data.clone())
                    .padded_by(potential_new_line())
                    .repeated()
                    .collect::<Vec<_>>()
                    .then(data.dollar_ident.clone().repeated().collect::<Vec<_>>())
                    .then(
                        just(Token::Colon)
                            .padded_by(potential_new_line())
                            .ignore_then(data.data_type.clone())
                            .or_not(),
                    )
                    .then(
                        just(Token::Eq)
                            .padded_by(potential_new_line())
                            .ignore_then(data.node.clone())
                            .or_not(),
                    )
                    .map(|(((tags, names), t), default_value)| {
                        names
                            .into_iter()
                            .map(|name| (name, t.clone(), default_value.clone(), tags.clone()))
                            .collect::<Vec<_>>()
                    })
                    .separated_by(just(Token::Comma).padded_by(potential_new_line()))
                    .allow_trailing()
                    .collect::<Vec<_>>()
                    .padded_by(potential_new_line())
                    .delimited_by(just(Token::LeftBracket), just(Token::RightBracket)),
            )
            .map(|groups| {
                let mut variants = Vec::new();
                let mut default_variant = None;
                let mut default_value = None;

                for (idx, group) in groups.iter().enumerate() {
                    for (name, data_type, default_val, tags) in group {
                        for tag in tags {
                            if *tag.tag == "default" {
                                default_variant = Some(idx);
                                default_value = default_val.clone().map(Box::new);
                            }
                        }

                        variants.push((tags.clone(), name.clone(), data_type.clone()));
                    }
                }

                TypeDefType::Enum {
                    variants,
                    default_variant,
                    default_value,
                }
            });

        let error_variant = StandaloneTag::parser(data.clone())
            .padded_by(potential_new_line())
            .repeated()
            .collect::<Vec<_>>()
            .then(data.dollar_ident.clone().repeated().collect::<Vec<_>>())
            .then(
                just(Token::Colon)
                    .padded_by(potential_new_line())
                    .ignore_then(data.data_type.clone())
                    .or_not(),
            )
            .then(
                choice((just(Token::Walrus), just(Token::Eq)))
                    .padded_by(potential_new_line())
                    .ignore_then(data.node.clone())
                    .or_not(),
            )
            .map(|(((tags, names), payload), message)| {
                names
                    .into_iter()
                    .map(|name| ErrorVariantDef {
                        tags: tags.clone(),
                        name,
                        payload: payload.clone(),
                        message: message.clone().map(Box::new),
                    })
                    .collect::<Vec<_>>()
            });

        let error_block = select! { Token::Identifier(x) if x == "error" => () }
            .ignore_then(
                error_variant
                    .padded_by(potential_new_line())
                    .separated_by(just(Token::Comma).padded_by(potential_new_line()))
                    .allow_trailing()
                    .collect::<Vec<_>>()
                    .padded_by(potential_new_line())
                    .delimited_by(just(Token::LeftBracket), just(Token::RightBracket)),
            )
            .map(|groups| ErrorSetPart::Variants(groups.into_iter().flatten().collect()));

        let error_set_part = choice((
            error_block,
            data.data_type.clone().map(ErrorSetPart::Member),
        ))
        .boxed();

        let error_set_parser = error_set_part
            .clone()
            .then(
                just(Token::Or)
                    .padded_by(potential_new_line())
                    .ignore_then(error_set_part.clone())
                    .repeated()
                    .collect::<Vec<_>>(),
            )
            .map(|(first, rest)| {
                let mut parts = vec![first];
                parts.extend(rest);
                parts
            })
            .try_map(|parts, span| {
                let has_variants = parts.iter().any(|p| matches!(p, ErrorSetPart::Variants(_)));
                let merged = parts.len() > 1;

                if has_variants || merged {
                    Ok(TypeDefType::ErrorSet { parts })
                } else {
                    Err(Rich::custom(
                        span,
                        "expected `error { ... }` or error sets merged with `||`",
                    ))
                }
            });

        let newtype_parser = data.data_type.clone().try_map(|typ, sp| {
            if typ.data_type == ParserInnerType::Dynamic
                || typ.data_type == ParserInnerType::Auto(None)
            {
                Err(Rich::custom(
                    sp,
                    "cannot overload `auto` or `dyn`; specify a concrete type",
                ))
            } else {
                Ok(TypeDefType::NewType(Box::new(typ)))
            }
        });

        choice((
            error_set_parser,
            select! { Token::Struct => () }.ignore_then(choice((
                struct_named_fields,
                struct_tuple_fields,
                empty().map(|_| TypeDefType::Struct {
                    fields: ObjectType::Map(Vec::new()),
                }),
            ))),
            enum_parser,
            newtype_parser,
        ))
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I> for AstImpl {
    type Data = StatementData<'a, I>;

    #[inline(always)]
    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        just(Token::Impl)
            .ignore_then(GenericTypes::parser(data.clone()))
            .then(data.data_type.clone())
            .then(
                data.node
                    .clone()
                    .padded_by(potential_new_line())
                    .repeated()
                    .collect::<Vec<_>>()
                    .padded_by(potential_new_line())
                    .delimited_by(just(Token::LeftBracket), just(Token::RightBracket)),
            )
            .map(|((generics, target), variables)| AstImpl {
                generics,
                target,
                variables,
            })
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I> for AstType {
    type Data = StatementData<'a, I>;

    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        just(Token::Type)
            .ignore_then(data.generic_ident.clone())
            .then_ignore(just(Token::Walrus).padded_by(potential_new_line()))
            .then(TypeDefType::parser(data.clone()))
            .map(|(identifier, object)| AstType { identifier, object })
    }
}

impl<'a, I: ValueInput<'a, Token = Token<'a>, Span = SimpleSpan>> AstParser<'a, I> for IsType {
    type Data = PrattData<'a, I>;

    fn parser(data: Self::Data) -> impl Parser<'a, I, Self, AstParserErr<'a>> {
        just(Token::Is)
            .padded_by(potential_new_line())
            .ignore_then(choice((
                just(Token::Dot)
                    .ignore_then(data.dollar_ident.clone())
                    .map(|variant| Self::Enum {
                        base: None,
                        variant,
                    }),
                data.data_type
                    .clone()
                    .then(
                        just(Token::Dot)
                            .ignore_then(data.dollar_ident.clone())
                            .or_not(),
                    )
                    .map(|(base, variant)| match variant {
                        Some(variant) => Self::Enum {
                            base: Some(base),
                            variant,
                        },
                        _ => Self::DataType(base),
                    }),
            )))
    }
}
