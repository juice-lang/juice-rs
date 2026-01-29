use std::fmt::{Display, Formatter, Result as FmtResult};

use ariadne::{Color, Fmt as _};
use chumsky::DefaultExpected;
use itertools::Itertools as _;
use juice_core::diag::DiagnosticArg;

use crate::{
    parser::lexer::{LiteralKind, TokenKind},
    source_manager::SourceManager,
};

#[derive(Debug, Clone)]
pub struct TokenKindArg {
    string: String,
}

impl TokenKindArg {
    pub fn new<M: SourceManager>(kind: &TokenKind<'_, M>) -> Self {
        let string = match kind {
            TokenKind::Keyword(keyword) => format!("keyword.{keyword}"),
            TokenKind::Punctuation(punctuation) => format!("punctuation.{punctuation}"),
            TokenKind::Literal(LiteralKind::Int(_, _)) | TokenKind::Literal(LiteralKind::BigInt(_, _)) => {
                "literal.int".to_string()
            }
            TokenKind::Literal(LiteralKind::Float(_)) => "literal.float".to_string(),
            TokenKind::Literal(LiteralKind::Char(_)) => "literal.char".to_string(),
            TokenKind::Literal(LiteralKind::String(_)) => "literal.string".to_string(),
            TokenKind::Literal(LiteralKind::StringInterpolation(_)) => "literal.string_interpolation".to_string(),
            TokenKind::Literal(LiteralKind::InvalidInt) => "literal.invalid_int".to_string(),
            TokenKind::Literal(LiteralKind::InvalidFloat) => "literal.invalid_float".to_string(),
            TokenKind::Literal(LiteralKind::InvalidChar) => "literal.invalid_char".to_string(),
            TokenKind::Literal(LiteralKind::InvalidString) => "literal.invalid_string".to_string(),
            TokenKind::Identifier(ident) => format!("identifier.{ident}"),
            TokenKind::PrefixOperator(op) => format!("prefix_operator.{op}"),
            TokenKind::PostfixOperator(op) => format!("postfix_operator.{op}"),
            TokenKind::BinaryOperator(op) => format!("binary_operator.{op}"),
            TokenKind::Unknown => "unknown".to_string(),
        };

        Self { string }
    }
}

impl<M: SourceManager> From<TokenKind<'_, M>> for TokenKindArg {
    fn from(kind: TokenKind<'_, M>) -> Self {
        Self::new(&kind)
    }
}

impl Display for TokenKindArg {
    fn fmt(&self, f: &mut Formatter) -> FmtResult {
        write!(f, "{}", self.string)
    }
}

impl DiagnosticArg for TokenKindArg {
    fn with_color(self, color: impl Into<Option<Color>>) -> impl Display {
        self.fg(color)
    }
}

#[derive(Debug, Clone)]
pub enum ParserTokenKindArg {
    Token(TokenKindArg),
    Any,
    SomethingElse,
    EndOfInput,
    Unknown,
}

impl ParserTokenKindArg {
    pub fn new<'src, 'lex, M: 'src + SourceManager>(expected: DefaultExpected<'lex, TokenKind<'src, M>>) -> Self
    where
        'src: 'lex,
    {
        match expected {
            DefaultExpected::Token(kind) => Self::Token(TokenKindArg::new(&*kind)),
            DefaultExpected::Any => Self::Any,
            DefaultExpected::SomethingElse => Self::SomethingElse,
            DefaultExpected::EndOfInput => Self::EndOfInput,
            _ => Self::Unknown,
        }
    }
}

impl<'src, 'lex, M: 'src + SourceManager> From<DefaultExpected<'lex, TokenKind<'src, M>>> for ParserTokenKindArg
where
    'src: 'lex,
{
    fn from(expected: DefaultExpected<'lex, TokenKind<'src, M>>) -> Self {
        Self::new(expected)
    }
}

impl<'src, M: 'src + SourceManager> From<Option<TokenKind<'src, M>>> for ParserTokenKindArg {
    fn from(token_kind: Option<TokenKind<'src, M>>) -> Self {
        match token_kind {
            Some(kind) => Self::Token(kind.into()),
            None => Self::Unknown,
        }
    }
}

impl Display for ParserTokenKindArg {
    fn fmt(&self, f: &mut Formatter) -> FmtResult {
        match self {
            Self::Token(kind) => write!(f, "{kind}"),
            Self::Any => write!(f, "<any token>"),
            Self::SomethingElse => write!(f, "<something else>"),
            Self::EndOfInput => write!(f, "<end of file>"),
            Self::Unknown => write!(f, "<unknown>"),
        }
    }
}

impl DiagnosticArg for ParserTokenKindArg {
    fn with_color(self, color: impl Into<Option<Color>>) -> impl Display {
        self.fg(color)
    }
}

#[derive(Debug, Clone)]
pub struct ParserExpectedListArg {
    expected: Vec<ParserTokenKindArg>,
}

impl ParserExpectedListArg {
    pub fn new<'src, 'lex, M: 'src + SourceManager>(
        expected: impl Iterator<Item = DefaultExpected<'lex, TokenKind<'src, M>>>,
    ) -> Self
    where
        'src: 'lex,
    {
        let expected = expected.map(ParserTokenKindArg::from).collect();
        Self { expected }
    }
}

impl<'src, 'lex, M: 'src + SourceManager, I: IntoIterator<Item = DefaultExpected<'lex, TokenKind<'src, M>>>> From<I>
    for ParserExpectedListArg
where
    'src: 'lex,
{
    fn from(iter: I) -> Self {
        Self::new(iter.into_iter())
    }
}

impl Display for ParserExpectedListArg {
    fn fmt(&self, f: &mut Formatter) -> FmtResult {
        write!(f, "[{}]", self.expected.iter().format(", "))
    }
}

impl DiagnosticArg for ParserExpectedListArg {
    fn with_color(self, color: impl Into<Option<Color>>) -> impl Display {
        let color = color.into();

        format!(
            "[{}]",
            self.expected
                .into_iter()
                .format_with(", ", |arg, f| f(&arg.with_color(color)))
        )
    }
}
