use super::*;

#[derive(Debug, Clone, PartialEq)]
pub enum Token<'src> {
    Unit,
    Float(f64),
    Int(i64),
    Uint(u64),
    Char(char),
    Str(Rc<String>),
    InterpPart(Rc<String>),
    InterpSpec(&'src str),
    InterpEnd(Rc<String>),
    Bool(bool),
    OpenParen,
    CloseParen,
    OpenBrace,
    CloseBrace,
    OpenBracket,
    CloseBracket,
    Comma,
    Semicolon,
    Dot,
    Hash,
    Wildcard,
    Fn,
    As,
    Import,
    Let,
    If,
    Else,
    Case,
    Opl,
    Opr,
    BindArrow,
    Assign,
    Ident(&'src str),
}

impl fmt::Display for Token<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Token::Unit => write!(f, "unit"),
            Token::Float(value) => write!(f, "{value}"),
            Token::Int(value) => write!(f, "{value}"),
            Token::Uint(value) => write!(f, "{}", Prim::Uint(*value)),
            Token::Char(value) => write!(f, "{}", Prim::Char(*value)),
            Token::Str(value) => write!(f, "{value:?}"),
            Token::InterpPart(text) => write!(f, "{text:?}{{"),
            Token::InterpSpec(spec) => write!(f, "{spec}}}"),
            Token::InterpEnd(text) => write!(f, "{text:?}"),
            Token::Bool(value) => write!(f, "{}", Prim::Bool(*value)),
            Token::OpenParen => write!(f, "("),
            Token::CloseParen => write!(f, ")"),
            Token::OpenBrace => write!(f, "{{"),
            Token::CloseBrace => write!(f, "}}"),
            Token::OpenBracket => write!(f, "["),
            Token::CloseBracket => write!(f, "]"),
            Token::Comma => write!(f, ","),
            Token::Semicolon => write!(f, ";"),
            Token::Dot => write!(f, "."),
            Token::Hash => write!(f, "#"),
            Token::Wildcard => write!(f, "_"),
            Token::Fn => write!(f, "fn"),
            Token::As => write!(f, "as"),
            Token::Import => write!(f, "import"),
            Token::Let => write!(f, "let"),
            Token::If => write!(f, "if"),
            Token::Else => write!(f, "else"),
            Token::Case => write!(f, "case"),
            Token::Opl => write!(f, "opl"),
            Token::Opr => write!(f, "opr"),
            Token::BindArrow => write!(f, "<-"),
            Token::Assign => write!(f, "="),
            Token::Ident(ident) => write!(f, "{ident}"),
        }
    }
}

impl SpanlessPartialEq for Token<'_> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.eq(other)
    }
}
