/*
This file handles :
Identifier,
StringLiteral,
ListLiteral,
CharLiteral,
FloatLiteral,
IntLiteral,
BigLiteral
*/

use crate::{
    ast::{LirLValue, LirList, LirLiteral, LirLoad, LirNodeType},
    environment::LirEnvironment,
    translate::LirLowering,
};
use calibre_mir::ast::{MirBig, MirChar, MirFloat, MirIdentifier, MirInt, MirList, MirString};
use calibre_parser::{Span, ast::idents::IntLiteralType};

impl LirLowering for MirIdentifier {
    #[inline(always)]
    fn lower<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        LirNodeType::Load(LirLoad {
            value: self.identifier,
        })
    }

    #[inline(always)]
    fn lower_lvalue<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> Option<LirLValue>
    where
        Self: Sized,
    {
        Some(LirLValue::Var(self.identifier))
    }
}

impl LirLowering for MirString {
    #[inline(always)]
    fn lower<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        LirNodeType::Literal(LirLiteral::String(self.value))
    }
}

impl LirLowering for MirList {
    #[inline(always)]
    fn lower<'a>(self, env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        LirNodeType::List(LirList {
            values: env.lower_nodes(self.values),
            data_type: self.data_type,
        })
    }
}

impl LirLowering for MirChar {
    #[inline(always)]
    fn lower<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        LirNodeType::Literal(LirLiteral::Char(self.value))
    }
}

impl LirLowering for MirFloat {
    #[inline(always)]
    fn lower<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        LirNodeType::Literal(LirLiteral::Float(self.value))
    }
}

impl LirLowering for MirInt {
    #[inline(always)]
    fn lower<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        match self.value.int_type {
            IntLiteralType::Int => LirNodeType::Literal(LirLiteral::Int(self.value.value)),
            IntLiteralType::UInt => {
                LirNodeType::Literal(LirLiteral::UInt(self.value.value.cast_unsigned()))
            }
            IntLiteralType::Byte => {
                LirNodeType::Literal(LirLiteral::Byte(self.value.value.cast_unsigned() as u8))
            }
            IntLiteralType::Char => LirNodeType::Literal(LirLiteral::Char(
                char::from_u32(self.value.value.cast_unsigned() as u32).unwrap_or('\u{FFFD}'),
            )),
        }
    }
}

impl LirLowering for MirBig {
    #[inline(always)]
    fn lower<'a>(self, _env: &mut LirEnvironment<'a>, _span: Span) -> LirNodeType {
        LirNodeType::Literal(LirLiteral::Big(self.value))
    }
}
