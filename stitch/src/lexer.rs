//! Module for tokenizing stitch programs using chumsky.

use chumsky::prelude::*;

use crate::span::{SimpleSpan, Spanned};

#[derive(Clone, PartialEq, Debug)]
pub enum Token {
    // Keywords
    Let,
    Import,
    Node,
    Function,
    Modifier,
    Internal,
    If,
    Else,
    True,
    False,
    And,
    Or,
    Foreach,
    In,
    Flow,

    // Operators
    Minus,
    Plus,
    Slash,
    Star,
    Modulus,
    Assign,
    Equal,
    Less,
    Great,
    LessEq,
    GreatEq,
    Not,
    NotEq,
    Arrow,

    // Delimiters
    LParen,
    RParen,
    LBrace,
    RBrace,
    LBracket,
    RBracket,
    Comma,
    Semicolon,
    Colon,

    // Literals
    Integer(i32),
    Str(String),

    Identifier(String),
}

impl std::fmt::Display for Token {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Token::Let => write!(f, "let"),
            Token::Import => write!(f, "import"),
            Token::Node => write!(f, "node"),
            Token::Function => write!(f, "fn"),
            Token::Modifier => write!(f, "mod"),
            Token::Internal => write!(f, "internal"),
            Token::If => write!(f, "if"),
            Token::Else => write!(f, "else"),
            Token::True => write!(f, "true"),
            Token::False => write!(f, "false"),
            Token::And => write!(f, "and"),
            Token::Or => write!(f, "or"),
            Token::Foreach => write!(f, "foreach"),
            Token::In => write!(f, "in"),
            Token::Flow => write!(f, "flow"),
            Token::Minus => write!(f, "-"),
            Token::Plus => write!(f, "+"),
            Token::Slash => write!(f, "/"),
            Token::Star => write!(f, "*"),
            Token::Modulus => write!(f, "%"),
            Token::Assign => write!(f, "="),
            Token::Equal => write!(f, "=="),
            Token::Less => write!(f, "<"),
            Token::Great => write!(f, ">"),
            Token::LessEq => write!(f, "<="),
            Token::GreatEq => write!(f, ">="),
            Token::Not => write!(f, "!"),
            Token::NotEq => write!(f, "!="),
            Token::Arrow => write!(f, "->"),
            Token::LParen => write!(f, "("),
            Token::RParen => write!(f, ")"),
            Token::LBrace => write!(f, "{{"),
            Token::RBrace => write!(f, "}}"),
            Token::LBracket => write!(f, "["),
            Token::RBracket => write!(f, "]"),
            Token::Comma => write!(f, ","),
            Token::Semicolon => write!(f, ";"),
            Token::Colon => write!(f, ":"),
            Token::Integer(n) => write!(f, "{}", n),
            Token::Str(s) => write!(f, "\"{}\"", s),
            Token::Identifier(s) => write!(f, "{}", s),
        }
    }
}

/// Creates a lexer that tokenizes source code into a vector of spanned tokens.
pub fn lexer<'src>(
) -> impl Parser<'src, &'src str, Vec<Spanned<Token>>, extra::Err<Rich<'src, char, SimpleSpan>>> {
    // Integer literals
    let int = text::int(10).map(|s: &str| Token::Integer(s.parse().unwrap()));

    // String literals with escape sequences
    let escape = just('\\').ignore_then(
        just('\\')
            .or(just('/'))
            .or(just('"'))
            .or(just('n').to('\n'))
            .or(just('r').to('\r'))
            .or(just('t').to('\t')),
    );

    let string = just('"')
        .ignore_then(none_of("\"\\").or(escape).repeated().collect::<String>())
        .then_ignore(just('"'))
        .map(Token::Str);

    // Identifiers and keywords
    let ident = text::ident().map(|s: &str| match s {
        "let" => Token::Let,
        "if" => Token::If,
        "else" => Token::Else,
        "true" => Token::True,
        "false" => Token::False,
        "and" => Token::And,
        "or" => Token::Or,
        "foreach" => Token::Foreach,
        "in" => Token::In,
        "internal" => Token::Internal,
        "import" => Token::Import,
        "node" => Token::Node,
        "fn" => Token::Function,
        "mod" => Token::Modifier,
        "flow" => Token::Flow,
        _ => Token::Identifier(s.to_string()),
    });

    // Operators (order matters: longer operators first)
    let op = choice((
        just("==").to(Token::Equal),
        just("!=").to(Token::NotEq),
        just("<=").to(Token::LessEq),
        just(">=").to(Token::GreatEq),
        just("->").to(Token::Arrow),
        just("=").to(Token::Assign),
        just("<").to(Token::Less),
        just(">").to(Token::Great),
        just("!").to(Token::Not),
        just("+").to(Token::Plus),
        just("-").to(Token::Minus),
        just("*").to(Token::Star),
        just("/").to(Token::Slash),
        just("%").to(Token::Modulus),
    ));

    // Delimiters
    let delim = choice((
        just("(").to(Token::LParen),
        just(")").to(Token::RParen),
        just("{").to(Token::LBrace),
        just("}").to(Token::RBrace),
        just("[").to(Token::LBracket),
        just("]").to(Token::RBracket),
        just(",").to(Token::Comma),
        just(";").to(Token::Semicolon),
        just(":").to(Token::Colon),
    ));

    // Comments (skip them)
    let comment = just('#')
        .then(any().and_is(just('\n').not()).repeated())
        .padded();

    // A single token
    let token = choice((int, string, op, delim, ident));

    // Collect tokens with spans, skipping whitespace and comments
    token
        .map_with(|tok, e| (tok, e.span()))
        .padded_by(comment.repeated())
        .padded()
        .repeated()
        .collect()
}

/// Tokenize a source string into a vector of spanned tokens.
/// Returns tokens and any lexer errors.
pub fn tokenize(src: &str) -> (Vec<Spanned<Token>>, Vec<Rich<'_, char, SimpleSpan>>) {
    let (tokens, errs) = lexer().parse(src).into_output_errors();
    (tokens.unwrap_or_default(), errs)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn get_tokens(src: &str) -> Vec<Token> {
        let (tokens, errs) = tokenize(src);
        assert!(errs.is_empty(), "Unexpected lexer errors: {:?}", errs);
        tokens.into_iter().map(|(tok, _)| tok).collect()
    }

    #[test]
    fn tokenize_basic_test() {
        assert_eq!(get_tokens("10"), vec![Token::Integer(10)]);
        assert_eq!(
            get_tokens("foo"),
            vec![Token::Identifier("foo".to_string())]
        );
    }

    #[test]
    fn tokenize_operators() {
        assert_eq!(get_tokens("="), vec![Token::Assign]);
        assert_eq!(get_tokens("=="), vec![Token::Equal]);
        assert_eq!(get_tokens("<"), vec![Token::Less]);
        assert_eq!(get_tokens("<="), vec![Token::LessEq]);
        assert_eq!(get_tokens(">"), vec![Token::Great]);
        assert_eq!(get_tokens(">="), vec![Token::GreatEq]);
        assert_eq!(get_tokens("!"), vec![Token::Not]);
        assert_eq!(get_tokens("!="), vec![Token::NotEq]);
    }

    #[test]
    fn tokenize_keywords() {
        assert_eq!(get_tokens("let"), vec![Token::Let]);
        assert_eq!(get_tokens("if"), vec![Token::If]);
        assert_eq!(get_tokens("else"), vec![Token::Else]);
        assert_eq!(get_tokens("true"), vec![Token::True]);
        assert_eq!(get_tokens("false"), vec![Token::False]);
        assert_eq!(get_tokens("and"), vec![Token::And]);
        assert_eq!(get_tokens("or"), vec![Token::Or]);
        assert_eq!(get_tokens("foreach"), vec![Token::Foreach]);
        assert_eq!(get_tokens("in"), vec![Token::In]);
        assert_eq!(get_tokens("internal"), vec![Token::Internal]);
        assert_eq!(get_tokens("import"), vec![Token::Import]);
        assert_eq!(get_tokens("node"), vec![Token::Node]);
        assert_eq!(get_tokens("fn"), vec![Token::Function]);
        assert_eq!(get_tokens("mod"), vec![Token::Modifier]);
    }

    #[test]
    fn tokenize_integers() {
        assert_eq!(get_tokens("12345"), vec![Token::Integer(12345)]);
        assert_eq!(get_tokens(" 12"), vec![Token::Integer(12)]);
    }

    #[test]
    fn tokenize_strings() {
        assert_eq!(
            get_tokens("\"foo\""),
            vec![Token::Str("foo".to_string())]
        );
        assert_eq!(
            get_tokens("\"hello\\nworld\""),
            vec![Token::Str("hello\nworld".to_string())]
        );
    }

    #[test]
    fn tokenize_multiple() {
        let tokens = get_tokens("let x = 42");
        assert_eq!(
            tokens,
            vec![
                Token::Let,
                Token::Identifier("x".to_string()),
                Token::Assign,
                Token::Integer(42),
            ]
        );
    }

    #[test]
    fn tokenize_with_comments() {
        let tokens = get_tokens("let x = 1 # this is a comment\nlet y = 2");
        assert_eq!(
            tokens,
            vec![
                Token::Let,
                Token::Identifier("x".to_string()),
                Token::Assign,
                Token::Integer(1),
                Token::Let,
                Token::Identifier("y".to_string()),
                Token::Assign,
                Token::Integer(2),
            ]
        );
    }

    #[test]
    fn tokenize_basic_errors() {
        let (_, errs) = tokenize("\"foo");
        assert!(!errs.is_empty(), "Expected error for unclosed string");
    }

    #[test]
    fn tokenize_colon() {
        assert_eq!(get_tokens(":"), vec![Token::Colon]);
    }

    #[test]
    fn tokenize_map_literal() {
        let tokens = get_tokens(r#"{"foo": 10}"#);
        assert_eq!(
            tokens,
            vec![
                Token::LBrace,
                Token::Str("foo".to_string()),
                Token::Colon,
                Token::Integer(10),
                Token::RBrace,
            ]
        );
    }

    #[test]
    fn tokenize_flow_keyword() {
        assert_eq!(get_tokens("flow"), vec![Token::Flow]);
    }

    #[test]
    fn tokenize_arrow() {
        assert_eq!(get_tokens("->"), vec![Token::Arrow]);
    }

    #[test]
    fn tokenize_arrow_vs_minus() {
        // Ensure `a -> b` doesn't become `a - > b`
        let tokens = get_tokens("a -> b");
        assert_eq!(
            tokens,
            vec![
                Token::Identifier("a".to_string()),
                Token::Arrow,
                Token::Identifier("b".to_string()),
            ]
        );
    }

    #[test]
    fn tokenize_flow_definition() {
        let tokens = get_tokens("flow main { }");
        assert_eq!(
            tokens,
            vec![
                Token::Flow,
                Token::Identifier("main".to_string()),
                Token::LBrace,
                Token::RBrace,
            ]
        );
    }
}
