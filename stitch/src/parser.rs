//! Parser for stitch programs using chumsky.

use chumsky::input::Input;
use chumsky::pratt::*;
use chumsky::prelude::*;

use crate::ast::{Ast, BinOp, Expression, Statement};
use crate::lexer::Token;
use crate::span::{SimpleSpan, Spanned};

/// Creates a parser for expressions using Pratt parsing for operator precedence.
fn expr_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Expression, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    recursive(|expr| {
        // Atoms: literals, identifiers, parenthesized expressions
        let atom = {
            let int_lit = select! {
                Token::Integer(n) = e => Expression::IntLiteral {
                    value: n,
                    span: e.span(),
                }
            };

            let str_lit = select! {
                Token::Str(s) = e => Expression::StringLiteral {
                    value: s.clone(),
                    span: e.span(),
                }
            };

            let bool_lit = select! {
                Token::True = e => Expression::BooleanLiteral {
                    value: true,
                    span: e.span(),
                },
                Token::False = e => Expression::BooleanLiteral {
                    value: false,
                    span: e.span(),
                }
            };

            let ident = select! {
                Token::Identifier(name) = e => Expression::Identifier {
                    name: name.clone(),
                    span: e.span(),
                }
            };

            let paren = expr
                .clone()
                .delimited_by(just(Token::LParen), just(Token::RParen));

            choice((int_lit, str_lit, bool_lit, ident, paren))
        };

        // Pratt parser with prefix and infix operators
        atom.pratt((
            // Prefix operators (highest precedence)
            prefix(5, just(Token::Minus), |_, exp: Expression, _| {
                // Use expression span - the actual span would include the operator
                let span = exp.span();
                Expression::Negation {
                    exp: Box::new(exp),
                    span,
                }
            }),
            prefix(5, just(Token::Not), |_, exp: Expression, _| {
                let span = exp.span();
                Expression::Not {
                    exp: Box::new(exp),
                    span,
                }
            }),
            // Multiplicative operators (precedence 4)
            infix(left(4), just(Token::Star), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Mul,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(4), just(Token::Slash), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Div,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(4), just(Token::Modulus), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Mod,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            // Additive operators (precedence 3)
            infix(left(3), just(Token::Plus), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Add,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(3), just(Token::Minus), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Sub,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            // Comparison operators (precedence 2)
            infix(left(2), just(Token::Equal), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Eq,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(2), just(Token::NotEq), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::NotEq,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(2), just(Token::Less), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Less,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(2), just(Token::LessEq), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::LessEq,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(2), just(Token::Great), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Great,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(2), just(Token::GreatEq), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::GreatEq,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            // Logical operators (precedence 1)
            infix(left(1), just(Token::And), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::And,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
            infix(left(1), just(Token::Or), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Or,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
        ))
    })
}

/// Creates a parser for statements.
fn statement_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Statement, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    let let_stmt = just(Token::Let)
        .ignore_then(select! { Token::Identifier(name) => name.clone() })
        .then_ignore(just(Token::Assign))
        .then(expr_parser())
        .then_ignore(just(Token::Semicolon).or_not())
        .map(|(name, expression)| Statement::Let { name, expression });

    let_stmt
}

/// Creates a parser for a complete program.
fn program_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Ast, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    statement_parser()
        .repeated()
        .collect::<Vec<_>>()
        .map(|statements| Ast { statements })
}

/// Parse a token stream into an AST.
pub fn parse_tokens(
    tokens: &[Spanned<Token>],
    src_len: usize,
) -> (Option<Ast>, Vec<Rich<'_, Token, SimpleSpan>>) {
    let eoi = SimpleSpan::from(src_len..src_len);
    let input = tokens.map(eoi, |(tok, span)| (tok, span));
    program_parser()
        .parse(input)
        .into_output_errors()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::tokenize;

    fn parse_src(src: &str) -> Ast {
        let (tokens, lex_errs) = tokenize(src);
        assert!(
            lex_errs.is_empty(),
            "Unexpected lexer errors: {:?}",
            lex_errs
        );

        let (ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(
            parse_errs.is_empty(),
            "Unexpected parser errors: {:?}",
            parse_errs
        );
        ast.expect("Expected AST output")
    }

    #[test]
    fn test_single_statement() {
        let ast = parse_src(r#"let foo = "bar""#);
        assert_eq!(ast.statements.len(), 1);
    }

    #[test]
    fn test_let_statement_string() {
        let ast = parse_src(r#"let foo = "bar""#);
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { name, expression } = &ast.statements[0] {
            assert_eq!(name, "foo");
            match expression {
                Expression::StringLiteral { value, .. } => assert_eq!(value, "bar"),
                _ => panic!("Expected StringLiteral"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_let_statement_int() {
        let ast = parse_src("let foo = 1;");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { name, expression } = &ast.statements[0] {
            assert_eq!(name, "foo");
            match expression {
                Expression::IntLiteral { value, .. } => assert_eq!(*value, 1),
                _ => panic!("Expected IntLiteral"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_let_statement_identifier() {
        let ast = parse_src("let foo = bar;");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { name, expression } = &ast.statements[0] {
            assert_eq!(name, "foo");
            match expression {
                Expression::Identifier {
                    name: ident_name, ..
                } => assert_eq!(ident_name, "bar"),
                _ => panic!("Expected Identifier"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_let_statement_bool() {
        let ast = parse_src("let foo = true;");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { name, expression } = &ast.statements[0] {
            assert_eq!(name, "foo");
            match expression {
                Expression::BooleanLiteral { value, .. } => assert!(*value),
                _ => panic!("Expected BooleanLiteral"),
            }
        } else {
            panic!("Expected Let statement");
        }

        let ast = parse_src("let foo = false;");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::BooleanLiteral { value, .. } => assert!(!*value),
                _ => panic!("Expected BooleanLiteral"),
            }
        }
    }

    #[test]
    fn test_binary_operators() {
        let ast = parse_src("let x = 1 + 2");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::BinaryOp {
                    op, left, right, ..
                } => {
                    assert_eq!(*op, BinOp::Add);
                    assert!(matches!(**left, Expression::IntLiteral { value: 1, .. }));
                    assert!(matches!(**right, Expression::IntLiteral { value: 2, .. }));
                }
                _ => panic!("Expected BinaryOp"),
            }
        }
    }

    #[test]
    fn test_operator_precedence() {
        // 1 + 2 * 3 should parse as 1 + (2 * 3)
        let ast = parse_src("let x = 1 + 2 * 3");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::BinaryOp {
                    op, left, right, ..
                } => {
                    assert_eq!(*op, BinOp::Add);
                    assert!(matches!(**left, Expression::IntLiteral { value: 1, .. }));
                    // right should be 2 * 3
                    match right.as_ref() {
                        Expression::BinaryOp {
                            op: inner_op,
                            left: inner_left,
                            right: inner_right,
                            ..
                        } => {
                            assert_eq!(*inner_op, BinOp::Mul);
                            assert!(matches!(
                                **inner_left,
                                Expression::IntLiteral { value: 2, .. }
                            ));
                            assert!(matches!(
                                **inner_right,
                                Expression::IntLiteral { value: 3, .. }
                            ));
                        }
                        _ => panic!("Expected inner BinaryOp"),
                    }
                }
                _ => panic!("Expected BinaryOp"),
            }
        }
    }

    #[test]
    fn test_negation() {
        let ast = parse_src("let x = -5");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Negation { exp, .. } => {
                    assert!(matches!(**exp, Expression::IntLiteral { value: 5, .. }));
                }
                _ => panic!("Expected Negation"),
            }
        }
    }

    #[test]
    fn test_logical_not() {
        let ast = parse_src("let x = !true");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Not { exp, .. } => {
                    assert!(matches!(
                        **exp,
                        Expression::BooleanLiteral { value: true, .. }
                    ));
                }
                _ => panic!("Expected Not"),
            }
        }
    }

    #[test]
    fn test_parentheses() {
        // (1 + 2) * 3 should parse as (1 + 2) * 3
        let ast = parse_src("let x = (1 + 2) * 3");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::BinaryOp {
                    op, left, right, ..
                } => {
                    assert_eq!(*op, BinOp::Mul);
                    // left should be 1 + 2
                    match left.as_ref() {
                        Expression::BinaryOp {
                            op: inner_op,
                            left: inner_left,
                            right: inner_right,
                            ..
                        } => {
                            assert_eq!(*inner_op, BinOp::Add);
                            assert!(matches!(
                                **inner_left,
                                Expression::IntLiteral { value: 1, .. }
                            ));
                            assert!(matches!(
                                **inner_right,
                                Expression::IntLiteral { value: 2, .. }
                            ));
                        }
                        _ => panic!("Expected inner BinaryOp"),
                    }
                    assert!(matches!(**right, Expression::IntLiteral { value: 3, .. }));
                }
                _ => panic!("Expected BinaryOp"),
            }
        }
    }

    #[test]
    fn test_multiple_statements() {
        let ast = parse_src("let x = 1; let y = 2;");
        assert_eq!(ast.statements.len(), 2);
    }
}
