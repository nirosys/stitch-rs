//! Parser for stitch programs using chumsky.

use chumsky::input::Input;
use chumsky::pratt::*;
use chumsky::prelude::*;

use crate::ast::{Ast, BinOp, Connection, Expression, FlowDefinition, FlowStatement, ForEachPattern, FunctionBody, FunctionDefinition, NodeDefinition, NodeProperty, PortRef, Statement, TypeAnnotation, TypedParameter};
use crate::lexer::Token;
use crate::span::{SimpleSpan, Spanned};

/// Creates a parser for expressions using Pratt parsing for operator precedence.
fn expr_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Expression, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    recursive(|expr| {
        // Block expression: { statements... final_expr? }
        let block = recursive(|_block| {
            let let_stmt = just(Token::Let)
                .ignore_then(select! { Token::Identifier(name) => name.clone() })
                .then(
                    just(Token::Colon)
                        .ignore_then(type_annotation_parser())
                        .or_not()
                )
                .then_ignore(just(Token::Assign))
                .then(expr.clone())
                .then_ignore(just(Token::Semicolon).or_not())
                .map(|((name, type_annotation), expression)| Statement::Let {
                    name,
                    type_annotation,
                    expression,
                });

            let expr_stmt = expr
                .clone()
                .then_ignore(just(Token::Semicolon))
                .map(|expression| Statement::Expression { expression });

            let block_statement = choice((let_stmt, expr_stmt));

            block_statement
                .repeated()
                .collect::<Vec<_>>()
                .then(expr.clone().or_not())
                .delimited_by(just(Token::LBrace), just(Token::RBrace))
                .map_with(|(statements, value), e| Expression::Block {
                    statements,
                    value: value.map(Box::new),
                    span: e.span(),
                })
        });

        // If expression: if cond { ... } else { ... }
        let if_expr = recursive(|if_expr| {
            just(Token::If)
                .ignore_then(expr.clone())
                .then(block.clone())
                .then(
                    just(Token::Else)
                        .ignore_then(if_expr.clone().or(block.clone()))
                        .or_not(),
                )
                .map_with(|((condition, then_branch), else_branch), e| Expression::If {
                    condition: Box::new(condition),
                    then_branch: Box::new(then_branch),
                    else_branch: else_branch.map(Box::new),
                    span: e.span(),
                })
        });

        // Foreach expression: foreach pattern in iterable { body }
        let foreach_expr = just(Token::Foreach)
            .ignore_then(foreach_pattern_parser())
            .then_ignore(just(Token::In))
            .then(expr.clone())
            .then(block.clone())
            .map_with(|((pattern, iterable), body), e| Expression::Foreach {
                pattern,
                iterable: Box::new(iterable),
                body: Box::new(body),
                span: e.span(),
            });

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

            // Node property: name = value ;
            let node_property = select! { Token::Identifier(name) => name.clone() }
                .then_ignore(just(Token::Assign))
                .then(expr.clone())
                .then_ignore(just(Token::Semicolon))
                .map_with(|(name, value), e| NodeProperty {
                    name,
                    value,
                    span: e.span(),
                });

            // Node instantiation body: { prop = value; ... }
            let node_inst_body = node_property
                .repeated()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::LBrace), just(Token::RBrace));

            // Identifier or node instantiation: Identifier or Identifier { ... }
            let ident_or_node_inst = select! { Token::Identifier(name) = e => (name.clone(), e.span()) }
                .then(node_inst_body.or_not())
                .map_with(|((name, ident_span), properties), e| {
                    match properties {
                        Some(props) => Expression::NodeInstantiation {
                            node_type: name,
                            properties: props,
                            span: e.span(),
                        },
                        None => Expression::Identifier {
                            name,
                            span: ident_span,
                        },
                    }
                });

            let paren = expr
                .clone()
                .delimited_by(just(Token::LParen), just(Token::RParen));

            let list_lit = expr
                .clone()
                .separated_by(just(Token::Comma))
                .allow_trailing()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::LBracket), just(Token::RBracket))
                .map_with(|elements, e| Expression::ListLiteral {
                    elements,
                    span: e.span(),
                });

            // Map literal: {"key": expr, ...}
            // We need to distinguish from block expressions - maps have string:expr pairs
            let map_entry = select! { Token::Str(s) => s.clone() }
                .then_ignore(just(Token::Colon))
                .then(expr.clone());

            let map_lit = map_entry
                .separated_by(just(Token::Comma))
                .allow_trailing()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::LBrace), just(Token::RBrace))
                .map_with(|entries, e| Expression::MapLiteral {
                    entries,
                    span: e.span(),
                });

            // Lambda expression: fn(params): expr or fn(params) -> (returns) { body }
            let lambda = just(Token::Function)
                .ignore_then(parameter_list_parser())
                .then(
                    // Optional return types: -> (param1: Type, ...)
                    just(Token::Arrow)
                        .ignore_then(parameter_list_parser())
                        .or_not()
                )
                .then(
                    // Body can be either: : expr or { statements }
                    choice((
                        // Simple lambda: fn(x): expr
                        just(Token::Colon)
                            .ignore_then(expr.clone())
                            .map(|e| FunctionBody::Expression(Box::new(e))),
                        // Block lambda: fn(x) { ... }
                        // We need to parse statements inside the block
                        just(Token::LBrace)
                            .ignore_then({
                                let let_stmt = just(Token::Let)
                                    .ignore_then(select! { Token::Identifier(name) => name.clone() })
                                    .then(
                                        just(Token::Colon)
                                            .ignore_then(type_annotation_parser())
                                            .or_not()
                                    )
                                    .then_ignore(just(Token::Assign))
                                    .then(expr.clone())
                                    .then_ignore(just(Token::Semicolon).or_not())
                                    .map(|((name, type_annotation), expression)| Statement::Let {
                                        name,
                                        type_annotation,
                                        expression,
                                    });

                                let expr_stmt = expr
                                    .clone()
                                    .then_ignore(just(Token::Semicolon))
                                    .map(|expression| Statement::Expression { expression });

                                choice((let_stmt, expr_stmt))
                                    .repeated()
                                    .collect::<Vec<_>>()
                            })
                            .then_ignore(just(Token::RBrace))
                            .map(|stmts| FunctionBody::Block(stmts)),
                    ))
                )
                .map_with(|((parameters, return_types), body), e| Expression::Lambda {
                    parameters,
                    return_types: return_types.unwrap_or_default(),
                    body,
                    span: e.span(),
                });

            // Note: map_lit must come before block to try it first (maps start with { "string": )
            choice((int_lit, str_lit, bool_lit, ident_or_node_inst, list_lit, paren, if_expr, foreach_expr, lambda, map_lit, block))
        };

        // Pratt parser with prefix, postfix, and infix operators
        atom.pratt((
            // Postfix index access (highest precedence)
            postfix(
                6,
                expr.clone()
                    .delimited_by(just(Token::LBracket), just(Token::RBracket)),
                |object: Expression, index: Expression, _| {
                    let span = SimpleSpan::from(object.span().start..index.span().end);
                    Expression::Index {
                        object: Box::new(object),
                        index: Box::new(index),
                        span,
                    }
                },
            ),
            // Postfix function call (same precedence as index)
            postfix(
                6,
                expr.clone()
                    .separated_by(just(Token::Comma))
                    .allow_trailing()
                    .collect::<Vec<_>>()
                    .delimited_by(just(Token::LParen), just(Token::RParen))
                    .map_with(|args, e| (args, e.span())),
                |function: Expression, (arguments, args_span): (Vec<Expression>, SimpleSpan), _| {
                    let span = SimpleSpan::from(function.span().start..args_span.end);
                    Expression::Call {
                        function: Box::new(function),
                        arguments,
                        span,
                    }
                },
            ),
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
            // Assignment operator (precedence 0, right-associative)
            infix(right(0), just(Token::Assign), |left: Expression, _, right: Expression, _| {
                let span = SimpleSpan::from(left.span().start..right.span().end);
                Expression::BinaryOp {
                    op: BinOp::Assign,
                    left: Box::new(left),
                    right: Box::new(right),
                    span,
                }
            }),
        ))
    })
}

/// Creates a parser for port references (node or node:port).
fn port_ref_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, PortRef, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    select! { Token::Identifier(name) => name.clone() }
        .then(
            just(Token::Colon)
                .ignore_then(select! { Token::Identifier(port) => port.clone() })
                .or_not(),
        )
        .map_with(|(node, port), e| PortRef {
            node,
            port,
            span: e.span(),
        })
}

/// Creates a parser for type annotations.
fn type_annotation_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, TypeAnnotation, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    select! { Token::Identifier(name) => name.clone() }
        .map_with(|name, e| TypeAnnotation {
            name,
            span: e.span(),
        })
}

/// Creates a parser for foreach patterns: x or (x, y)
fn foreach_pattern_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, ForEachPattern, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    // Single variable: just an identifier
    let single = select! { Token::Identifier(name) = e =>
        ForEachPattern::Single {
            name: name.clone(),
            span: e.span(),
        }
    };

    // Tuple: (name1, name2, ...)
    let tuple = select! { Token::Identifier(name) => name.clone() }
        .separated_by(just(Token::Comma))
        .at_least(2)  // Must have at least 2 names for tuple
        .collect::<Vec<_>>()
        .delimited_by(just(Token::LParen), just(Token::RParen))
        .map_with(|names, e| ForEachPattern::Tuple {
            names,
            span: e.span(),
        });

    // Try tuple first, then fall back to single
    choice((tuple, single))
}

/// Creates a parser for typed parameters (name: Type).
fn typed_parameter_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, TypedParameter, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    select! { Token::Identifier(name) => name.clone() }
        .then_ignore(just(Token::Colon))
        .then(type_annotation_parser())
        .map_with(|(name, type_annotation), e| TypedParameter {
            name,
            type_annotation,
            span: e.span(),
        })
}

/// Creates a parser for parameter lists: (param1: Type, param2: Type, ...)
fn parameter_list_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Vec<TypedParameter>, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    typed_parameter_parser()
        .separated_by(just(Token::Comma))
        .allow_trailing()
        .collect::<Vec<_>>()
        .delimited_by(just(Token::LParen), just(Token::RParen))
}

/// Creates a parser for connections (source -> target).
fn connection_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Connection, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    port_ref_parser()
        .then_ignore(just(Token::Arrow))
        .then(port_ref_parser())
        .map_with(|(source, target), e| Connection {
            source,
            target,
            span: e.span(),
        })
}

/// Creates a parser for expressions allowed in flow context (node instantiation only).
fn flow_expr_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Expression, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    recursive(|_flow_expr| {
        // Node property: name = value ;
        let node_property = select! { Token::Identifier(name) => name.clone() }
            .then_ignore(just(Token::Assign))
            .then(expr_parser())  // Property values can be any expression
            .then_ignore(just(Token::Semicolon))
            .map_with(|(name, value), e| NodeProperty {
                name,
                value,
                span: e.span(),
            });

        // Node instantiation body: { prop = value; ... }
        let node_inst_body = node_property
            .repeated()
            .collect::<Vec<_>>()
            .delimited_by(just(Token::LBrace), just(Token::RBrace));

        // Node instantiation ONLY: Identifier { ... }
        select! { Token::Identifier(name) => name.clone() }
            .then(node_inst_body)
            .map_with(|(node_type, properties), e| Expression::NodeInstantiation {
                node_type,
                properties,
                span: e.span(),
            })
            .labelled("node instantiation")
    })
}

/// Creates a parser for flow statements (let or connection).
fn flow_statement_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, FlowStatement, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    let let_stmt = just(Token::Let)
        .ignore_then(select! { Token::Identifier(name) => name.clone() })
        .then(
            just(Token::Colon)
                .ignore_then(type_annotation_parser())
                .or_not()
        )
        .then_ignore(just(Token::Assign))
        .then(flow_expr_parser())
        .then_ignore(just(Token::Semicolon).or_not())
        .map(|((name, type_annotation), expression)| FlowStatement::Let {
            name,
            type_annotation,
            expression,
        });

    let connection = connection_parser()
        .then_ignore(just(Token::Semicolon).or_not())
        .map(FlowStatement::Connection);

    // Try let_stmt first, then connection
    choice((let_stmt, connection))
}

/// Creates a parser for flow definitions.
fn flow_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, FlowDefinition, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    just(Token::Flow)
        .ignore_then(select! { Token::Identifier(name) => name.clone() })
        .then(
            flow_statement_parser()
                .repeated()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::LBrace), just(Token::RBrace)),
        )
        .map_with(|(name, body), e| FlowDefinition {
            name,
            body,
            span: e.span(),
        })
}

/// Creates a parser for statements.
fn statement_parser<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Statement, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    recursive(|stmt| {
        let let_stmt = just(Token::Let)
            .ignore_then(select! { Token::Identifier(name) => name.clone() })
            .then(
                just(Token::Colon)
                    .ignore_then(type_annotation_parser())
                    .or_not()
            )
            .then_ignore(just(Token::Assign))
            .then(expr_parser())
            .then_ignore(just(Token::Semicolon).or_not())
            .map(|((name, type_annotation), expression)| Statement::Let {
                name,
                type_annotation,
                expression,
            });

        let flow_stmt = flow_parser().map(Statement::Flow);

        let node_stmt = just(Token::Node)
            .ignore_then(select! { Token::Identifier(name) => name.clone() })
            .then(parameter_list_parser())
            .then(
                just(Token::Arrow)
                    .ignore_then(parameter_list_parser())
                    .or_not()
            )
            .then(
                stmt
                    .clone()
                    .repeated()
                    .collect::<Vec<_>>()
                    .delimited_by(just(Token::LBrace), just(Token::RBrace))
            )
            .map_with(|(((name, inputs), outputs), body), e| NodeDefinition {
                name,
                inputs,
                outputs: outputs.unwrap_or_default(),
                body,
                span: e.span(),
            })
            .map(Statement::Node);

        let function_stmt = just(Token::Function)
            .ignore_then(select! { Token::Identifier(name) => name.clone() })
            .then(parameter_list_parser())
            .then(
                just(Token::Arrow)
                    .ignore_then(parameter_list_parser())
                    .or_not()
            )
            .then(
                stmt
                    .clone()
                    .repeated()
                    .collect::<Vec<_>>()
                    .delimited_by(just(Token::LBrace), just(Token::RBrace))
            )
            .map_with(|(((name, parameters), return_types), body), e| FunctionDefinition {
                name,
                parameters,
                return_types: return_types.unwrap_or_default(),
                body: FunctionBody::Block(body),
                span: e.span(),
            })
            .map(Statement::Function);

        let expr_stmt = expr_parser()
            .then_ignore(just(Token::Semicolon).or_not())
            .map(|expression| Statement::Expression { expression });

        // Try let_stmt first, then flow, then node, then function, then fall back to expr_stmt
        choice((let_stmt, flow_stmt, node_stmt, function_stmt, expr_stmt))
    })
}

/// Creates a parser for statements allowed at the top level (definitions only).
/// This parser enforces the top-level context restriction: only flow, node, and function
/// definitions are allowed at the top level. Let statements and expression statements
/// must be inside node or function bodies.
fn statement_parser_strict<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Statement, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    let flow_stmt = flow_parser().map(Statement::Flow);

    let node_stmt = just(Token::Node)
        .ignore_then(select! { Token::Identifier(name) => name.clone() })
        .then(parameter_list_parser())
        .then(
            just(Token::Arrow)
                .ignore_then(parameter_list_parser())
                .or_not()
        )
        .then(
            statement_parser()  // Use full statement parser for node bodies
                .repeated()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::LBrace), just(Token::RBrace))
        )
        .map_with(|(((name, inputs), outputs), body), e| NodeDefinition {
            name,
            inputs,
            outputs: outputs.unwrap_or_default(),
            body,
            span: e.span(),
        })
        .map(Statement::Node);

    let function_stmt = just(Token::Function)
        .ignore_then(select! { Token::Identifier(name) => name.clone() })
        .then(parameter_list_parser())
        .then(
            just(Token::Arrow)
                .ignore_then(parameter_list_parser())
                .or_not()
        )
        .then(
            statement_parser()  // Use full statement parser for function bodies
                .repeated()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::LBrace), just(Token::RBrace))
        )
        .map_with(|(((name, parameters), return_types), body), e| FunctionDefinition {
            name,
            parameters,
            return_types: return_types.unwrap_or_default(),
            body: FunctionBody::Block(body),
            span: e.span(),
        })
        .map(Statement::Function);

    // NOTE: Omit let_stmt and expr_stmt - only definitions allowed at top level
    choice((flow_stmt, node_stmt, function_stmt))
        .labelled("top-level definition (flow, node, or function)")
}

/// Creates a parser for complete programs with strict top-level rules.
/// This is the production parser that enforces top-level context restrictions.
fn program_parser_strict<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Ast, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    statement_parser_strict()
        .repeated()
        .collect::<Vec<_>>()
        .map(|statements| Ast { statements })
}

/// Creates a parser for a complete program (relaxed mode, allows any statement).
/// This parser is used for testing fragments and may be useful for REPL/scripting.
fn program_parser_relaxed<'tokens, 'src: 'tokens, I>(
) -> impl Parser<'tokens, I, Ast, extra::Err<Rich<'tokens, Token, SimpleSpan>>> + Clone
where
    I: Input<'tokens, Token = Token, Span = SimpleSpan>,
{
    statement_parser()
        .repeated()
        .collect::<Vec<_>>()
        .map(|statements| Ast { statements })
}

/// Parse a token stream into an AST using strict top-level rules.
/// This is the production parser that enforces top-level context restrictions:
/// only flow, node, and function definitions are allowed at the top level.
pub fn parse_tokens(
    tokens: &[Spanned<Token>],
    src_len: usize,
) -> (Option<Ast>, Vec<Rich<'_, Token, SimpleSpan>>) {
    let eoi = SimpleSpan::from(src_len..src_len);
    let input = tokens.map(eoi, |(tok, span)| (tok, span));
    program_parser_strict()
        .parse(input)
        .into_output_errors()
}

/// Parse a token stream into an AST using relaxed rules (allows any statement at top level).
/// This parser is used for testing language feature fragments and may be useful for
/// REPL/scripting environments where users want to evaluate individual expressions.
pub fn parse_tokens_fragment(
    tokens: &[Spanned<Token>],
    src_len: usize,
) -> (Option<Ast>, Vec<Rich<'_, Token, SimpleSpan>>) {
    let eoi = SimpleSpan::from(src_len..src_len);
    let input = tokens.map(eoi, |(tok, span)| (tok, span));
    program_parser_relaxed()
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

        let (ast, parse_errs) = parse_tokens_fragment(&tokens, src.len());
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
        if let Statement::Let { name, expression, .. } = &ast.statements[0] {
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
        if let Statement::Let { name, expression, .. } = &ast.statements[0] {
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
        if let Statement::Let { name, expression, .. } = &ast.statements[0] {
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
        if let Statement::Let { name, expression, .. } = &ast.statements[0] {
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

    #[test]
    fn test_empty_list() {
        let ast = parse_src("let x = []");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::ListLiteral { elements, .. } => {
                    assert!(elements.is_empty());
                }
                _ => panic!("Expected ListLiteral"),
            }
        }
    }

    #[test]
    fn test_single_element_list() {
        let ast = parse_src("let x = [1]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::ListLiteral { elements, .. } => {
                    assert_eq!(elements.len(), 1);
                    assert!(matches!(elements[0], Expression::IntLiteral { value: 1, .. }));
                }
                _ => panic!("Expected ListLiteral"),
            }
        }
    }

    #[test]
    fn test_multiple_element_list() {
        let ast = parse_src("let x = [1, 2, 3]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::ListLiteral { elements, .. } => {
                    assert_eq!(elements.len(), 3);
                    assert!(matches!(elements[0], Expression::IntLiteral { value: 1, .. }));
                    assert!(matches!(elements[1], Expression::IntLiteral { value: 2, .. }));
                    assert!(matches!(elements[2], Expression::IntLiteral { value: 3, .. }));
                }
                _ => panic!("Expected ListLiteral"),
            }
        }
    }

    #[test]
    fn test_list_trailing_comma() {
        let ast = parse_src("let x = [1, 2, 3,]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::ListLiteral { elements, .. } => {
                    assert_eq!(elements.len(), 3);
                }
                _ => panic!("Expected ListLiteral"),
            }
        }
    }

    #[test]
    fn test_list_mixed_types() {
        let ast = parse_src(r#"let x = [1, "hello", true]"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::ListLiteral { elements, .. } => {
                    assert_eq!(elements.len(), 3);
                    assert!(matches!(elements[0], Expression::IntLiteral { value: 1, .. }));
                    assert!(matches!(elements[1], Expression::StringLiteral { .. }));
                    assert!(matches!(elements[2], Expression::BooleanLiteral { value: true, .. }));
                }
                _ => panic!("Expected ListLiteral"),
            }
        }
    }

    #[test]
    fn test_nested_lists() {
        let ast = parse_src("let x = [[1, 2], [3, 4]]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::ListLiteral { elements, .. } => {
                    assert_eq!(elements.len(), 2);
                    // Check first nested list
                    match &elements[0] {
                        Expression::ListLiteral { elements: inner, .. } => {
                            assert_eq!(inner.len(), 2);
                            assert!(matches!(inner[0], Expression::IntLiteral { value: 1, .. }));
                            assert!(matches!(inner[1], Expression::IntLiteral { value: 2, .. }));
                        }
                        _ => panic!("Expected nested ListLiteral"),
                    }
                    // Check second nested list
                    match &elements[1] {
                        Expression::ListLiteral { elements: inner, .. } => {
                            assert_eq!(inner.len(), 2);
                            assert!(matches!(inner[0], Expression::IntLiteral { value: 3, .. }));
                            assert!(matches!(inner[1], Expression::IntLiteral { value: 4, .. }));
                        }
                        _ => panic!("Expected nested ListLiteral"),
                    }
                }
                _ => panic!("Expected ListLiteral"),
            }
        }
    }

    #[test]
    fn test_list_with_expressions() {
        let ast = parse_src("let x = [1 + 2, 3 * 4]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::ListLiteral { elements, .. } => {
                    assert_eq!(elements.len(), 2);
                    // First element should be 1 + 2
                    match &elements[0] {
                        Expression::BinaryOp { op, .. } => {
                            assert_eq!(*op, BinOp::Add);
                        }
                        _ => panic!("Expected BinaryOp for first element"),
                    }
                    // Second element should be 3 * 4
                    match &elements[1] {
                        Expression::BinaryOp { op, .. } => {
                            assert_eq!(*op, BinOp::Mul);
                        }
                        _ => panic!("Expected BinaryOp for second element"),
                    }
                }
                _ => panic!("Expected ListLiteral"),
            }
        }
    }

    #[test]
    fn test_simple_if() {
        let ast = parse_src("let x = if true { 1 }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::If {
                    condition,
                    then_branch,
                    else_branch,
                    ..
                } => {
                    assert!(matches!(
                        **condition,
                        Expression::BooleanLiteral { value: true, .. }
                    ));
                    match then_branch.as_ref() {
                        Expression::Block {
                            statements, value, ..
                        } => {
                            assert!(statements.is_empty());
                            assert!(matches!(
                                value.as_deref(),
                                Some(Expression::IntLiteral { value: 1, .. })
                            ));
                        }
                        _ => panic!("Expected Block in then branch"),
                    }
                    assert!(else_branch.is_none());
                }
                _ => panic!("Expected If expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_if_else() {
        let ast = parse_src("let x = if true { 1 } else { 2 }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::If {
                    condition,
                    then_branch,
                    else_branch,
                    ..
                } => {
                    assert!(matches!(
                        **condition,
                        Expression::BooleanLiteral { value: true, .. }
                    ));
                    match then_branch.as_ref() {
                        Expression::Block { value, .. } => {
                            assert!(matches!(
                                value.as_deref(),
                                Some(Expression::IntLiteral { value: 1, .. })
                            ));
                        }
                        _ => panic!("Expected Block in then branch"),
                    }
                    match else_branch.as_deref() {
                        Some(Expression::Block { value, .. }) => {
                            assert!(matches!(
                                value.as_deref(),
                                Some(Expression::IntLiteral { value: 2, .. })
                            ));
                        }
                        _ => panic!("Expected Block in else branch"),
                    }
                }
                _ => panic!("Expected If expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_if_else_if_chain() {
        let ast = parse_src("let x = if a { 1 } else if b { 2 } else { 3 }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::If {
                    condition,
                    else_branch,
                    ..
                } => {
                    // First condition is `a`
                    assert!(matches!(
                        **condition,
                        Expression::Identifier { ref name, .. } if name == "a"
                    ));
                    // else branch is a nested If
                    match else_branch.as_deref() {
                        Some(Expression::If {
                            condition: inner_cond,
                            else_branch: inner_else,
                            ..
                        }) => {
                            assert!(matches!(
                                **inner_cond,
                                Expression::Identifier { ref name, .. } if name == "b"
                            ));
                            // inner else is a block with 3
                            match inner_else.as_deref() {
                                Some(Expression::Block { value, .. }) => {
                                    assert!(matches!(
                                        value.as_deref(),
                                        Some(Expression::IntLiteral { value: 3, .. })
                                    ));
                                }
                                _ => panic!("Expected Block in final else"),
                            }
                        }
                        _ => panic!("Expected nested If in else branch"),
                    }
                }
                _ => panic!("Expected If expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_if_with_statements_in_block() {
        let ast = parse_src("let x = if true { let y = 1; y }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::If { then_branch, .. } => match then_branch.as_ref() {
                    Expression::Block {
                        statements, value, ..
                    } => {
                        assert_eq!(statements.len(), 1);
                        assert!(matches!(&statements[0], Statement::Let { name, .. } if name == "y"));
                        assert!(matches!(
                            value.as_deref(),
                            Some(Expression::Identifier { ref name, .. }) if name == "y"
                        ));
                    }
                    _ => panic!("Expected Block in then branch"),
                },
                _ => panic!("Expected If expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_if_complex_condition() {
        let ast = parse_src("let x = if a > 10 and b < 5 { 1 } else { 2 }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::If { condition, .. } => {
                    // Condition should be: (a > 10) and (b < 5)
                    match condition.as_ref() {
                        Expression::BinaryOp { op, left, right, .. } => {
                            assert_eq!(*op, BinOp::And);
                            // left: a > 10
                            match left.as_ref() {
                                Expression::BinaryOp { op: left_op, .. } => {
                                    assert_eq!(*left_op, BinOp::Great);
                                }
                                _ => panic!("Expected BinaryOp for left side of and"),
                            }
                            // right: b < 5
                            match right.as_ref() {
                                Expression::BinaryOp { op: right_op, .. } => {
                                    assert_eq!(*right_op, BinOp::Less);
                                }
                                _ => panic!("Expected BinaryOp for right side of and"),
                            }
                        }
                        _ => panic!("Expected BinaryOp for condition"),
                    }
                }
                _ => panic!("Expected If expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_block_expression() {
        let ast = parse_src("let x = { 1 }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Block {
                    statements, value, ..
                } => {
                    assert!(statements.is_empty());
                    assert!(matches!(
                        value.as_deref(),
                        Some(Expression::IntLiteral { value: 1, .. })
                    ));
                }
                _ => panic!("Expected Block expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_block_with_semicolon_no_value() {
        // { 3; } has no return value - the 3 becomes a statement
        let ast = parse_src("let x = { 3; }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Block {
                    statements, value, ..
                } => {
                    // 3; becomes an expression statement
                    assert_eq!(statements.len(), 1);
                    assert!(matches!(
                        &statements[0],
                        Statement::Expression {
                            expression: Expression::IntLiteral { value: 3, .. }
                        }
                    ));
                    // No return value
                    assert!(value.is_none());
                }
                _ => panic!("Expected Block expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_block_value_vs_statement() {
        // { 3 } returns 3, { 3; } does not
        let ast_with_value = parse_src("{ 3 }");
        let ast_no_value = parse_src("{ 3; }");

        // With value
        if let Statement::Expression {
            expression: Expression::Block { value, .. },
        } = &ast_with_value.statements[0]
        {
            assert!(value.is_some(), "{{ 3 }} should have a value");
        } else {
            panic!("Expected Block");
        }

        // Without value
        if let Statement::Expression {
            expression: Expression::Block { value, .. },
        } = &ast_no_value.statements[0]
        {
            assert!(value.is_none(), "{{ 3; }} should NOT have a value");
        } else {
            panic!("Expected Block");
        }
    }

    #[test]
    fn test_block_with_statements() {
        let ast = parse_src("let x = { let a = 1; let b = 2; a }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Block {
                    statements, value, ..
                } => {
                    assert_eq!(statements.len(), 2);
                    assert!(matches!(
                        value.as_deref(),
                        Some(Expression::Identifier { ref name, .. }) if name == "a"
                    ));
                }
                _ => panic!("Expected Block expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_standalone_if() {
        let ast = parse_src("if true { 1 }");
        assert_eq!(ast.statements.len(), 1);
        assert!(matches!(
            &ast.statements[0],
            Statement::Expression {
                expression: Expression::If { .. }
            }
        ));
    }

    #[test]
    fn test_if_in_sequence() {
        let ast = parse_src("let x = 1; if x > 0 { 2 }");
        assert_eq!(ast.statements.len(), 2);
        assert!(matches!(&ast.statements[0], Statement::Let { .. }));
        assert!(matches!(
            &ast.statements[1],
            Statement::Expression {
                expression: Expression::If { .. }
            }
        ));
    }

    #[test]
    fn test_standalone_block() {
        let ast = parse_src("{ let x = 1; x }");
        assert_eq!(ast.statements.len(), 1);
        assert!(matches!(
            &ast.statements[0],
            Statement::Expression {
                expression: Expression::Block { .. }
            }
        ));
    }

    #[test]
    fn test_expression_statement_in_block() {
        // Test that expression statements work inside blocks
        let ast = parse_src("{ 1 + 2; 3 }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Expression {
            expression: Expression::Block { statements, value, .. },
        } = &ast.statements[0]
        {
            assert_eq!(statements.len(), 1);
            assert!(matches!(
                &statements[0],
                Statement::Expression {
                    expression: Expression::BinaryOp { op: BinOp::Add, .. }
                }
            ));
            assert!(matches!(
                value.as_deref(),
                Some(Expression::IntLiteral { value: 3, .. })
            ));
        } else {
            panic!("Expected Expression statement with Block");
        }
    }

    // Map literal tests

    #[test]
    fn test_empty_map() {
        let ast = parse_src("let x = {}");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::MapLiteral { entries, .. } => {
                    assert!(entries.is_empty());
                }
                _ => panic!("Expected MapLiteral, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_single_entry_map() {
        let ast = parse_src(r#"let x = {"foo": 1}"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::MapLiteral { entries, .. } => {
                    assert_eq!(entries.len(), 1);
                    assert_eq!(entries[0].0, "foo");
                    assert!(matches!(entries[0].1, Expression::IntLiteral { value: 1, .. }));
                }
                _ => panic!("Expected MapLiteral, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_multiple_entry_map() {
        let ast = parse_src(r#"let x = {"foo": 1, "bar": 2}"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::MapLiteral { entries, .. } => {
                    assert_eq!(entries.len(), 2);
                    assert_eq!(entries[0].0, "foo");
                    assert!(matches!(entries[0].1, Expression::IntLiteral { value: 1, .. }));
                    assert_eq!(entries[1].0, "bar");
                    assert!(matches!(entries[1].1, Expression::IntLiteral { value: 2, .. }));
                }
                _ => panic!("Expected MapLiteral, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_map_trailing_comma() {
        let ast = parse_src(r#"let x = {"foo": 1,}"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::MapLiteral { entries, .. } => {
                    assert_eq!(entries.len(), 1);
                }
                _ => panic!("Expected MapLiteral, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_nested_maps() {
        let ast = parse_src(r#"let x = {"outer": {"inner": 1}}"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::MapLiteral { entries, .. } => {
                    assert_eq!(entries.len(), 1);
                    assert_eq!(entries[0].0, "outer");
                    match &entries[0].1 {
                        Expression::MapLiteral { entries: inner, .. } => {
                            assert_eq!(inner.len(), 1);
                            assert_eq!(inner[0].0, "inner");
                            assert!(matches!(inner[0].1, Expression::IntLiteral { value: 1, .. }));
                        }
                        _ => panic!("Expected nested MapLiteral"),
                    }
                }
                _ => panic!("Expected MapLiteral, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_map_with_expression_values() {
        let ast = parse_src(r#"let x = {"sum": 1 + 2}"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::MapLiteral { entries, .. } => {
                    assert_eq!(entries.len(), 1);
                    assert_eq!(entries[0].0, "sum");
                    match &entries[0].1 {
                        Expression::BinaryOp { op, .. } => {
                            assert_eq!(*op, BinOp::Add);
                        }
                        _ => panic!("Expected BinaryOp for value"),
                    }
                }
                _ => panic!("Expected MapLiteral, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    // Index access tests

    #[test]
    fn test_simple_index() {
        let ast = parse_src(r#"let y = x["foo"]"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Index { object, index, .. } => {
                    assert!(matches!(
                        **object,
                        Expression::Identifier { ref name, .. } if name == "x"
                    ));
                    assert!(matches!(
                        **index,
                        Expression::StringLiteral { ref value, .. } if value == "foo"
                    ));
                }
                _ => panic!("Expected Index, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_chained_index() {
        let ast = parse_src(r#"let z = x["a"]["b"]"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Index { object, index, .. } => {
                    // The outer index is ["b"]
                    assert!(matches!(
                        **index,
                        Expression::StringLiteral { ref value, .. } if value == "b"
                    ));
                    // The object is x["a"]
                    match object.as_ref() {
                        Expression::Index {
                            object: inner_obj,
                            index: inner_idx,
                            ..
                        } => {
                            assert!(matches!(
                                **inner_obj,
                                Expression::Identifier { ref name, .. } if name == "x"
                            ));
                            assert!(matches!(
                                **inner_idx,
                                Expression::StringLiteral { ref value, .. } if value == "a"
                            ));
                        }
                        _ => panic!("Expected inner Index"),
                    }
                }
                _ => panic!("Expected Index, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_index_on_literal() {
        let ast = parse_src(r#"let y = {"foo": 1}["foo"]"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Index { object, index, .. } => {
                    assert!(matches!(**object, Expression::MapLiteral { .. }));
                    assert!(matches!(
                        **index,
                        Expression::StringLiteral { ref value, .. } if value == "foo"
                    ));
                }
                _ => panic!("Expected Index, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_index_with_int() {
        // Index can also use integer (for list access)
        let ast = parse_src("let y = x[0]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Index { object, index, .. } => {
                    assert!(matches!(
                        **object,
                        Expression::Identifier { ref name, .. } if name == "x"
                    ));
                    assert!(matches!(**index, Expression::IntLiteral { value: 0, .. }));
                }
                _ => panic!("Expected Index, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_index_with_expression() {
        let ast = parse_src("let y = x[1 + 2]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Index { index, .. } => {
                    assert!(matches!(**index, Expression::BinaryOp { op: BinOp::Add, .. }));
                }
                _ => panic!("Expected Index, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    // Node instantiation tests

    #[test]
    fn test_empty_node_instantiation() {
        let ast = parse_src("let x = Node{}");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::NodeInstantiation { node_type, properties, .. } => {
                    assert_eq!(node_type, "Node");
                    assert!(properties.is_empty());
                }
                _ => panic!("Expected NodeInstantiation, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_node_instantiation_with_property() {
        let ast = parse_src(r#"let x = Reader { file = "data.txt"; }"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::NodeInstantiation { node_type, properties, .. } => {
                    assert_eq!(node_type, "Reader");
                    assert_eq!(properties.len(), 1);
                    assert_eq!(properties[0].name, "file");
                    assert!(matches!(
                        &properties[0].value,
                        Expression::StringLiteral { ref value, .. } if value == "data.txt"
                    ));
                }
                _ => panic!("Expected NodeInstantiation, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_node_instantiation_multiple_properties() {
        let ast = parse_src(r#"let x = Config { host = "localhost"; port = 8080; }"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::NodeInstantiation { node_type, properties, .. } => {
                    assert_eq!(node_type, "Config");
                    assert_eq!(properties.len(), 2);
                    assert_eq!(properties[0].name, "host");
                    assert_eq!(properties[1].name, "port");
                }
                _ => panic!("Expected NodeInstantiation, got {:?}", expression),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_node_vs_identifier() {
        // Without braces, should be an identifier
        let ast = parse_src("let x = Node");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            assert!(matches!(
                expression,
                Expression::Identifier { ref name, .. } if name == "Node"
            ));
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_node_vs_map() {
        // Map literal uses string keys with colon
        let ast = parse_src(r#"let x = {"key": 1}"#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            assert!(matches!(expression, Expression::MapLiteral { .. }));
        } else {
            panic!("Expected Let statement");
        }

        // Node instantiation uses identifier with = and ;
        let ast = parse_src("let x = Node { key = 1; }");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            assert!(matches!(expression, Expression::NodeInstantiation { .. }));
        } else {
            panic!("Expected Let statement");
        }
    }

    // Flow definition tests

    #[test]
    fn test_empty_flow() {
        let ast = parse_src("flow main {}");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Flow(flow) = &ast.statements[0] {
            assert_eq!(flow.name, "main");
            assert!(flow.body.is_empty());
        } else {
            panic!("Expected Flow statement, got {:?}", ast.statements[0]);
        }
    }

    #[test]
    fn test_flow_with_let() {
        let ast = parse_src(r#"flow main { let reader = Reader{}; }"#);
        if let Statement::Flow(flow) = &ast.statements[0] {
            assert_eq!(flow.name, "main");
            assert_eq!(flow.body.len(), 1);
            match &flow.body[0] {
                FlowStatement::Let { name, expression, .. } => {
                    assert_eq!(name, "reader");
                    assert!(matches!(expression, Expression::NodeInstantiation { .. }));
                }
                _ => panic!("Expected Let in flow body"),
            }
        } else {
            panic!("Expected Flow statement");
        }
    }

    #[test]
    fn test_flow_with_simple_connection() {
        let ast = parse_src("flow main { a -> b }");
        if let Statement::Flow(flow) = &ast.statements[0] {
            assert_eq!(flow.body.len(), 1);
            match &flow.body[0] {
                FlowStatement::Connection(conn) => {
                    assert_eq!(conn.source.node, "a");
                    assert!(conn.source.port.is_none());
                    assert_eq!(conn.target.node, "b");
                    assert!(conn.target.port.is_none());
                }
                _ => panic!("Expected Connection in flow body"),
            }
        } else {
            panic!("Expected Flow statement");
        }
    }

    #[test]
    fn test_flow_with_port_connection() {
        let ast = parse_src("flow main { reader:Out -> writer:In }");
        if let Statement::Flow(flow) = &ast.statements[0] {
            assert_eq!(flow.body.len(), 1);
            match &flow.body[0] {
                FlowStatement::Connection(conn) => {
                    assert_eq!(conn.source.node, "reader");
                    assert_eq!(conn.source.port.as_deref(), Some("Out"));
                    assert_eq!(conn.target.node, "writer");
                    assert_eq!(conn.target.port.as_deref(), Some("In"));
                }
                _ => panic!("Expected Connection in flow body"),
            }
        } else {
            panic!("Expected Flow statement");
        }
    }

    #[test]
    fn test_flow_complex() {
        let ast = parse_src(r#"
            flow main {
                let reader = Reader { file = "input.txt"; };
                let writer = Writer { file = "output.txt"; };
                reader:Out -> writer:In;
            }
        "#);
        if let Statement::Flow(flow) = &ast.statements[0] {
            assert_eq!(flow.name, "main");
            assert_eq!(flow.body.len(), 3);

            // First: let reader = ...
            match &flow.body[0] {
                FlowStatement::Let { name, .. } => assert_eq!(name, "reader"),
                _ => panic!("Expected Let for reader"),
            }

            // Second: let writer = ...
            match &flow.body[1] {
                FlowStatement::Let { name, .. } => assert_eq!(name, "writer"),
                _ => panic!("Expected Let for writer"),
            }

            // Third: connection
            match &flow.body[2] {
                FlowStatement::Connection(conn) => {
                    assert_eq!(conn.source.node, "reader");
                    assert_eq!(conn.target.node, "writer");
                }
                _ => panic!("Expected Connection"),
            }
        } else {
            panic!("Expected Flow statement");
        }
    }

    #[test]
    fn test_multiple_flows() {
        let ast = parse_src("flow a {} flow b {}");
        assert_eq!(ast.statements.len(), 2);
        assert!(matches!(&ast.statements[0], Statement::Flow(f) if f.name == "a"));
        assert!(matches!(&ast.statements[1], Statement::Flow(f) if f.name == "b"));
    }

    #[test]
    fn test_flow_mixed_with_statements() {
        let ast = parse_src("let x = 1; flow main {}");
        assert_eq!(ast.statements.len(), 2);
        assert!(matches!(&ast.statements[0], Statement::Let { .. }));
        assert!(matches!(&ast.statements[1], Statement::Flow(_)));
    }

    // ========================================================================
    // Assignment Tests
    // ========================================================================

    #[test]
    fn test_assignment_expression() {
        let ast = parse_src("x = 5");
        if let Statement::Expression { expression } = &ast.statements[0] {
            match expression {
                Expression::BinaryOp { op, left, right, .. } => {
                    assert_eq!(*op, BinOp::Assign);
                    assert!(matches!(**left, Expression::Identifier { ref name, .. } if name == "x"));
                    assert!(matches!(**right, Expression::IntLiteral { value: 5, .. }));
                }
                _ => panic!("Expected BinaryOp with Assign"),
            }
        } else {
            panic!("Expected Expression statement");
        }
    }

    #[test]
    fn test_assignment_precedence() {
        // x = y + 1 should parse as x = (y + 1)
        let ast = parse_src("x = y + 1");
        if let Statement::Expression { expression } = &ast.statements[0] {
            match expression {
                Expression::BinaryOp { op: BinOp::Assign, right, .. } => {
                    assert!(matches!(**right, Expression::BinaryOp { op: BinOp::Add, .. }));
                }
                _ => panic!("Expected assignment with addition on right"),
            }
        } else {
            panic!("Expected Expression statement");
        }
    }

    #[test]
    fn test_assignment_right_associative() {
        // a = b = c should parse as a = (b = c)
        let ast = parse_src("a = b = c");
        if let Statement::Expression { expression } = &ast.statements[0] {
            match expression {
                Expression::BinaryOp { op: BinOp::Assign, left, right, .. } => {
                    assert!(matches!(**left, Expression::Identifier { ref name, .. } if name == "a"));
                    assert!(matches!(**right, Expression::BinaryOp { op: BinOp::Assign, .. }));
                }
                _ => panic!("Expected nested assignment"),
            }
        } else {
            panic!("Expected Expression statement");
        }
    }

    // ========================================================================
    // Node Definition Tests
    // ========================================================================

    #[test]
    fn test_empty_node() {
        let ast = parse_src("node foo() -> () {}");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.name, "foo");
            assert!(node.inputs.is_empty());
            assert!(node.outputs.is_empty());
            assert!(node.body.is_empty());
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_single_input() {
        let ast = parse_src("node foo(x: String) -> () {}");
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.inputs.len(), 1);
            assert_eq!(node.inputs[0].name, "x");
            assert_eq!(node.inputs[0].type_annotation.name, "String");
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_single_output() {
        let ast = parse_src("node foo() -> (result: i32) {}");
        if let Statement::Node(node) = &ast.statements[0] {
            assert!(node.inputs.is_empty());
            assert_eq!(node.outputs.len(), 1);
            assert_eq!(node.outputs[0].name, "result");
            assert_eq!(node.outputs[0].type_annotation.name, "i32");
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_multiple_inputs() {
        let ast = parse_src("node add(a: i32, b: i32) -> (sum: i32) {}");
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.inputs.len(), 2);
            assert_eq!(node.inputs[0].name, "a");
            assert_eq!(node.inputs[0].type_annotation.name, "i32");
            assert_eq!(node.inputs[1].name, "b");
            assert_eq!(node.inputs[1].type_annotation.name, "i32");
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_trailing_comma() {
        let ast = parse_src("node foo(x: String,) -> (y: String,) {}");
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.inputs.len(), 1);
            assert_eq!(node.outputs.len(), 1);
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_with_assignment() {
        let ast = parse_src(r#"
            node foo(x: i32) -> (y: i32) {
                y = x + 1
            }
        "#);
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.body.len(), 1);
            match &node.body[0] {
                Statement::Expression { expression: Expression::BinaryOp { op: BinOp::Assign, .. } } => {
                    // Success
                }
                _ => panic!("Expected assignment in body"),
            }
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_language_md_example() {
        // The exact example from language.md lines 95-101
        let ast = parse_src(r#"
            node foo(input: String) -> (output: String) {
                if input == "Foo" {
                    output = "foo"
                } else {
                    output = "not foo"
                }
            }
        "#);
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.name, "foo");
            assert_eq!(node.inputs.len(), 1);
            assert_eq!(node.inputs[0].name, "input");
            assert_eq!(node.outputs.len(), 1);
            assert_eq!(node.outputs[0].name, "output");
            assert_eq!(node.body.len(), 1);
            // Body should be an if-else expression statement
            assert!(matches!(&node.body[0], Statement::Expression { expression: Expression::If { .. } }));
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_without_outputs() {
        let ast = parse_src("node logger(msg: String) {}");
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.inputs.len(), 1);
            assert!(node.outputs.is_empty());
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_multiple_nodes() {
        let ast = parse_src(r#"
            node add(a: i32, b: i32) -> (sum: i32) {}
            node mul(a: i32, b: i32) -> (product: i32) {}
        "#);
        assert_eq!(ast.statements.len(), 2);
        assert!(matches!(&ast.statements[0], Statement::Node(n) if n.name == "add"));
        assert!(matches!(&ast.statements[1], Statement::Node(n) if n.name == "mul"));
    }

    #[test]
    fn test_node_mixed_with_flow() {
        let ast = parse_src(r#"
            node foo(a: i32) -> (b: i32) {}
            flow main {}
        "#);
        assert_eq!(ast.statements.len(), 2);
        assert!(matches!(&ast.statements[0], Statement::Node(_)));
        assert!(matches!(&ast.statements[1], Statement::Flow(_)));
    }

    #[test]
    fn test_node_with_let_statement() {
        let ast = parse_src(r#"
            node foo(x: i32) -> (y: i32) {
                let temp = x * 2;
                y = temp + 1
            }
        "#);
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.body.len(), 2);
            assert!(matches!(&node.body[0], Statement::Let { .. }));
            assert!(matches!(&node.body[1], Statement::Expression { .. }));
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_multiple_outputs() {
        let ast = parse_src("node divmod(a: i32, b: i32) -> (quotient: i32, remainder: i32) {}");
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.outputs.len(), 2);
            assert_eq!(node.outputs[0].name, "quotient");
            assert_eq!(node.outputs[1].name, "remainder");
        } else {
            panic!("Expected Node statement");
        }
    }

    #[test]
    fn test_node_complex_types() {
        let ast = parse_src("node process(data: DataType, config: ConfigType) -> (result: ResultType) {}");
        if let Statement::Node(node) = &ast.statements[0] {
            assert_eq!(node.inputs[0].type_annotation.name, "DataType");
            assert_eq!(node.inputs[1].type_annotation.name, "ConfigType");
            assert_eq!(node.outputs[0].type_annotation.name, "ResultType");
        } else {
            panic!("Expected Node statement");
        }
    }

    // Function Call Tests

    #[test]
    fn test_simple_function_call() {
        let ast = parse_src("let x = f(y)");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Call { function, arguments, .. } = expression {
                if let Expression::Identifier { name, .. } = &**function {
                    assert_eq!(name, "f");
                } else {
                    panic!("Expected identifier");
                }
                assert_eq!(arguments.len(), 1);
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_function_call_no_args() {
        let ast = parse_src("let x = f()");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Call { function, arguments, .. } = expression {
                if let Expression::Identifier { name, .. } = &**function {
                    assert_eq!(name, "f");
                } else {
                    panic!("Expected identifier");
                }
                assert_eq!(arguments.len(), 0);
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_function_call_multiple_args() {
        let ast = parse_src("let x = add(1, 2)");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Call { arguments, .. } = expression {
                assert_eq!(arguments.len(), 2);
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_function_call_trailing_comma() {
        let ast = parse_src("let x = f(1, 2,)");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Call { arguments, .. } = expression {
                assert_eq!(arguments.len(), 2);
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_nested_function_calls() {
        let ast = parse_src("let x = f(g(y))");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Call { function, arguments, .. } = expression {
                if let Expression::Identifier { name, .. } = &**function {
                    assert_eq!(name, "f");
                }
                assert_eq!(arguments.len(), 1);
                // The argument should be another call
                if let Expression::Call { function: inner_fn, .. } = &arguments[0] {
                    if let Expression::Identifier { name, .. } = &**inner_fn {
                        assert_eq!(name, "g");
                    } else {
                        panic!("Expected identifier for inner call");
                    }
                } else {
                    panic!("Expected inner call");
                }
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_chained_function_calls() {
        // Currying: f(x)(y)
        let ast = parse_src("let x = f(1)(2)");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Call { function, arguments, .. } = expression {
                // Outer call's argument should be 2
                assert_eq!(arguments.len(), 1);
                if let Expression::IntLiteral { value, .. } = &arguments[0] {
                    assert_eq!(*value, 2);
                }
                // function should be another call
                if let Expression::Call { arguments: inner_args, .. } = &**function {
                    assert_eq!(inner_args.len(), 1);
                    if let Expression::IntLiteral { value, .. } = &inner_args[0] {
                        assert_eq!(*value, 1);
                    }
                } else {
                    panic!("Expected inner call");
                }
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_function_call_then_index() {
        // f(x)[0]
        let ast = parse_src("let x = f(1)[0]");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Index { object, index, .. } = expression {
                // object should be a call
                if let Expression::Call { .. } = &**object {
                    // Good!
                } else {
                    panic!("Expected Call expression as index object");
                }
                // index should be 0
                if let Expression::IntLiteral { value, .. } = &**index {
                    assert_eq!(*value, 0);
                }
            } else {
                panic!("Expected Index expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_index_then_function_call() {
        // arr[0](x)
        let ast = parse_src("let x = arr[0](1)");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Call { function, arguments, .. } = expression {
                // function should be an index
                if let Expression::Index { object, index, .. } = &**function {
                    if let Expression::Identifier { name, .. } = &**object {
                        assert_eq!(name, "arr");
                    }
                    if let Expression::IntLiteral { value, .. } = &**index {
                        assert_eq!(*value, 0);
                    }
                } else {
                    panic!("Expected Index expression as call function");
                }
                assert_eq!(arguments.len(), 1);
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    // Lambda Expression Tests

    #[test]
    fn test_simple_lambda() {
        use crate::ast::FunctionBody;
        let ast = parse_src("let f = fn(x: i32): x + 1");
        if let Statement::Let { name, expression, .. } = &ast.statements[0] {
            assert_eq!(name, "f");
            if let Expression::Lambda { parameters, return_types, body, .. } = expression {
                assert_eq!(parameters.len(), 1);
                assert_eq!(parameters[0].name, "x");
                assert_eq!(parameters[0].type_annotation.name, "i32");
                assert_eq!(return_types.len(), 0);
                if let FunctionBody::Expression(expr) = body {
                    if let Expression::BinaryOp { op, .. } = &**expr {
                        assert_eq!(*op, BinOp::Add);
                    } else {
                        panic!("Expected BinaryOp");
                    }
                } else {
                    panic!("Expected Expression body");
                }
            } else {
                panic!("Expected Lambda expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_lambda_string_operation() {
        use crate::ast::FunctionBody;
        let ast = parse_src(r#"let f = fn(a: String): a + "-foo""#);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Lambda { parameters, body, .. } = expression {
                assert_eq!(parameters.len(), 1);
                assert_eq!(parameters[0].name, "a");
                assert_eq!(parameters[0].type_annotation.name, "String");
                if let FunctionBody::Expression(expr) = body {
                    if let Expression::BinaryOp { op, .. } = &**expr {
                        assert_eq!(*op, BinOp::Add);
                    }
                }
            } else {
                panic!("Expected Lambda expression");
            }
        }
    }

    #[test]
    fn test_lambda_multiple_params() {
        use crate::ast::FunctionBody;
        let ast = parse_src("let f = fn(a: i32, b: i32): a + b");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Lambda { parameters, body, .. } = expression {
                assert_eq!(parameters.len(), 2);
                assert_eq!(parameters[0].name, "a");
                assert_eq!(parameters[1].name, "b");
                if let FunctionBody::Expression(_) = body {
                    // Good
                } else {
                    panic!("Expected Expression body");
                }
            } else {
                panic!("Expected Lambda expression");
            }
        }
    }

    #[test]
    fn test_block_lambda() {
        use crate::ast::FunctionBody;
        let ast = parse_src("let f = fn(x: i32) -> (y: i32) { y = x + 1; }");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Lambda { parameters, return_types, body, .. } = expression {
                assert_eq!(parameters.len(), 1);
                assert_eq!(parameters[0].name, "x");
                assert_eq!(return_types.len(), 1);
                assert_eq!(return_types[0].name, "y");
                assert_eq!(return_types[0].type_annotation.name, "i32");
                if let FunctionBody::Block(stmts) = body {
                    assert_eq!(stmts.len(), 1);
                } else {
                    panic!("Expected Block body");
                }
            } else {
                panic!("Expected Lambda expression");
            }
        }
    }

    #[test]
    fn test_block_lambda_no_return_type() {
        use crate::ast::FunctionBody;
        let ast = parse_src("let f = fn(x: i32) { y = x + 1; }");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Lambda { parameters, return_types, body, .. } = expression {
                assert_eq!(parameters.len(), 1);
                assert_eq!(return_types.len(), 0);
                if let FunctionBody::Block(stmts) = body {
                    assert_eq!(stmts.len(), 1);
                } else {
                    panic!("Expected Block body");
                }
            } else {
                panic!("Expected Lambda expression");
            }
        }
    }

    #[test]
    fn test_lambda_assigned_and_called() {
        // From language spec line 121: let f = fn(x: i32): x + 1; let y = f(5)
        let ast = parse_src("let f = fn(x: i32): x + 1; let y = f(5);");
        assert_eq!(ast.statements.len(), 2);
        // First statement should be lambda
        if let Statement::Let { name, expression, .. } = &ast.statements[0] {
            assert_eq!(name, "f");
            if let Expression::Lambda { .. } = expression {
                // Good
            } else {
                panic!("Expected Lambda in first statement");
            }
        }
        // Second statement should be function call
        if let Statement::Let { name, expression, .. } = &ast.statements[1] {
            assert_eq!(name, "y");
            if let Expression::Call { .. } = expression {
                // Good
            } else {
                panic!("Expected Call in second statement");
            }
        }
    }

    #[test]
    fn test_lambda_complex_expression() {
        use crate::ast::FunctionBody;
        let ast = parse_src("let f = fn(a: i32, b: i32): a * 2 + b");
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            if let Expression::Lambda { parameters, body, .. } = expression {
                assert_eq!(parameters.len(), 2);
                if let FunctionBody::Expression(expr) = body {
                    // Should be an addition at the top level
                    if let Expression::BinaryOp { op: BinOp::Add, .. } = &**expr {
                        // Good
                    } else {
                        panic!("Expected Add at top level");
                    }
                } else {
                    panic!("Expected Expression body");
                }
            } else {
                panic!("Expected Lambda expression");
            }
        }
    }

    // Function Definition Tests

    #[test]
    fn test_empty_function() {
        use crate::ast::FunctionBody;
        let ast = parse_src("fn foo() {}");
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.name, "foo");
            assert_eq!(func.parameters.len(), 0);
            assert_eq!(func.return_types.len(), 0);
            if let FunctionBody::Block(stmts) = &func.body {
                assert_eq!(stmts.len(), 0);
            } else {
                panic!("Expected Block body");
            }
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_with_single_param() {
        let ast = parse_src("fn increment(x: i32) {}");
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.name, "increment");
            assert_eq!(func.parameters.len(), 1);
            assert_eq!(func.parameters[0].name, "x");
            assert_eq!(func.parameters[0].type_annotation.name, "i32");
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_with_multiple_params() {
        let ast = parse_src("fn add(a: i32, b: i32) {}");
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.name, "add");
            assert_eq!(func.parameters.len(), 2);
            assert_eq!(func.parameters[0].name, "a");
            assert_eq!(func.parameters[1].name, "b");
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_with_return_type() {
        let ast = parse_src("fn foo() -> (result: i32) {}");
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.return_types.len(), 1);
            assert_eq!(func.return_types[0].name, "result");
            assert_eq!(func.return_types[0].type_annotation.name, "i32");
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_with_multiple_return_types() {
        let ast = parse_src("fn divmod(a: i32, b: i32) -> (q: i32, r: i32) {}");
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.name, "divmod");
            assert_eq!(func.parameters.len(), 2);
            assert_eq!(func.return_types.len(), 2);
            assert_eq!(func.return_types[0].name, "q");
            assert_eq!(func.return_types[0].type_annotation.name, "i32");
            assert_eq!(func.return_types[1].name, "r");
            assert_eq!(func.return_types[1].type_annotation.name, "i32");
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_with_body() {
        use crate::ast::FunctionBody;
        let ast = parse_src("fn add(a: i32, b: i32) -> (result: i32) { result = a + b; }");
        if let Statement::Function(func) = &ast.statements[0] {
            if let FunctionBody::Block(stmts) = &func.body {
                assert_eq!(stmts.len(), 1);
                // First statement should be an expression (assignment)
                if let Statement::Expression { expression } = &stmts[0] {
                    if let Expression::BinaryOp { op: BinOp::Assign, .. } = expression {
                        // Good
                    } else {
                        panic!("Expected assignment");
                    }
                } else {
                    panic!("Expected Expression statement");
                }
            } else {
                panic!("Expected Block body");
            }
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_spec_example() {
        // From doc/language.md lines 108-115
        // Note: foreach not implemented yet, so simplified version
        use crate::ast::FunctionBody;
        let ast = parse_src(r#"
fn calculateSum(numbers: List) -> (sum: i32) {
    sum = 0;
    sum = sum + 1;
}
"#);
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.name, "calculateSum");
            assert_eq!(func.parameters.len(), 1);
            assert_eq!(func.parameters[0].name, "numbers");
            assert_eq!(func.return_types.len(), 1);
            assert_eq!(func.return_types[0].name, "sum");
            if let FunctionBody::Block(stmts) = &func.body {
                // Should have 2 assignment statements
                assert_eq!(stmts.len(), 2);
            }
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_with_let_statements() {
        use crate::ast::FunctionBody;
        let ast = parse_src("fn foo(x: i32) { let y = x + 1; }");
        if let Statement::Function(func) = &ast.statements[0] {
            if let FunctionBody::Block(stmts) = &func.body {
                assert_eq!(stmts.len(), 1);
                if let Statement::Let { name, .. } = &stmts[0] {
                    assert_eq!(name, "y");
                } else {
                    panic!("Expected Let statement");
                }
            }
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_function_definition_and_call() {
        let ast = parse_src("fn add(a: i32, b: i32) -> (result: i32) { result = a + b; } let x = add(1, 2);");
        assert_eq!(ast.statements.len(), 2);
        // First should be function definition
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.name, "add");
        } else {
            panic!("Expected Function statement");
        }
        // Second should be let with call
        if let Statement::Let { expression, .. } = &ast.statements[1] {
            if let Expression::Call { function, arguments, .. } = expression {
                if let Expression::Identifier { name, .. } = &**function {
                    assert_eq!(name, "add");
                }
                assert_eq!(arguments.len(), 2);
            } else {
                panic!("Expected Call expression");
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_function_trailing_comma() {
        let ast = parse_src("fn add(a: i32, b: i32,) -> (result: i32,) {}");
        if let Statement::Function(func) = &ast.statements[0] {
            assert_eq!(func.parameters.len(), 2);
            assert_eq!(func.return_types.len(), 1);
        } else {
            panic!("Expected Function statement");
        }
    }

    #[test]
    fn test_foreach_simple_list() {
        let ast = parse_src("foreach x in [1, 2, 3] { x }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Expression {
            expression: Expression::Foreach { pattern, iterable, body, .. }
        } = &ast.statements[0] {
            // Check pattern is single variable "x"
            match pattern {
                ForEachPattern::Single { name, .. } => assert_eq!(name, "x"),
                _ => panic!("Expected Single pattern"),
            }
            // Check iterable is a list literal
            match iterable.as_ref() {
                Expression::ListLiteral { elements, .. } => assert_eq!(elements.len(), 3),
                _ => panic!("Expected ListLiteral"),
            }
            // Check body is a block
            match body.as_ref() {
                Expression::Block { .. } => {},
                _ => panic!("Expected Block body"),
            }
        } else {
            panic!("Expected Expression statement with Foreach");
        }
    }

    #[test]
    fn test_foreach_tuple_pattern() {
        let ast = parse_src(r#"foreach (key, val) in {"a": 1, "b": 2} { key }"#);
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Expression {
            expression: Expression::Foreach { pattern, iterable, .. }
        } = &ast.statements[0] {
            // Check pattern is tuple with 2 names
            match pattern {
                ForEachPattern::Tuple { names, .. } => {
                    assert_eq!(names.len(), 2);
                    assert_eq!(names[0], "key");
                    assert_eq!(names[1], "val");
                },
                _ => panic!("Expected Tuple pattern"),
            }
            // Check iterable is a map literal
            match iterable.as_ref() {
                Expression::MapLiteral { entries, .. } => assert_eq!(entries.len(), 2),
                _ => panic!("Expected MapLiteral"),
            }
        } else {
            panic!("Expected Expression statement with Foreach");
        }
    }

    #[test]
    fn test_foreach_in_let() {
        let ast = parse_src("let result = foreach x in [1, 2] { x * 2 }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Let { expression, .. } = &ast.statements[0] {
            match expression {
                Expression::Foreach { .. } => {},
                _ => panic!("Expected Foreach expression"),
            }
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_foreach_nested() {
        let ast = parse_src("foreach x in [1, 2] { foreach y in [3, 4] { x + y } }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Expression {
            expression: Expression::Foreach { body: outer_body, .. }
        } = &ast.statements[0] {
            // Outer body should be a block containing a foreach
            match outer_body.as_ref() {
                Expression::Block { value, .. } => {
                    match value.as_deref() {
                        Some(Expression::Foreach { .. }) => {},
                        _ => panic!("Expected nested Foreach in block value"),
                    }
                },
                _ => panic!("Expected Block body"),
            }
        }
    }

    #[test]
    fn test_foreach_with_block_statements() {
        let ast = parse_src("foreach x in [1, 2] { let y = x * 2; y }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Expression {
            expression: Expression::Foreach { body, .. }
        } = &ast.statements[0] {
            match body.as_ref() {
                Expression::Block { statements, value, .. } => {
                    assert_eq!(statements.len(), 1);
                    assert!(matches!(&statements[0], Statement::Let { .. }));
                    assert!(matches!(value.as_deref(), Some(Expression::Identifier { .. })));
                },
                _ => panic!("Expected Block body"),
            }
        }
    }

    #[test]
    fn test_foreach_with_call() {
        let ast = parse_src("foreach item in get_list() { item }");
        assert_eq!(ast.statements.len(), 1);
        if let Statement::Expression {
            expression: Expression::Foreach { iterable, .. }
        } = &ast.statements[0] {
            match iterable.as_ref() {
                Expression::Call { .. } => {},
                _ => panic!("Expected Call expression as iterable"),
            }
        }
    }

    #[test]
    fn integration_test_foreach_parsing() {
        let test_cases = vec![
            "foreach x in [1, 2, 3] { x }",
            r#"foreach (k, v) in {"a": 1} { v }"#,
            "let r = foreach x in [1, 2] { x * 2 }",
        ];

        for test in test_cases {
            println!("Testing: {}", test);
            let ast = parse_src(test);
            println!("  ✓ Parsed successfully: {} statements", ast.statements.len());
            assert!(ast.statements.len() > 0);
        }
        println!("\n✓ All integration tests passed!");
    }

    // Flow context syntax enforcement tests

    #[test]
    fn test_flow_accepts_node_instantiation() {
        let src = "flow main { let x = Node{}; }";
        let ast = parse_src(src);
        assert_eq!(ast.statements.len(), 1);
    }

    #[test]
    fn test_flow_accepts_node_instantiation_with_properties() {
        let src = "flow main { let x = Add { a = 1; b = 2; }; }";
        let ast = parse_src(src);
        assert_eq!(ast.statements.len(), 1);
    }

    #[test]
    fn test_flow_rejects_arithmetic_expression() {
        let src = "flow main { let x = 1 + 2; }";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject arithmetic in flow let");
    }

    #[test]
    fn test_flow_rejects_function_call() {
        let src = "flow main { let x = foo(); }";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject function call in flow let");
    }

    #[test]
    fn test_flow_rejects_if_expression() {
        let src = "flow main { let x = if true { Node{} } else { Node{} }; }";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject if expression in flow let");
    }

    #[test]
    fn test_flow_rejects_foreach_loop() {
        let src = "flow main { foreach x in [1,2,3] { let node = Node{}; } }";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject foreach in flow body");
    }

    #[test]
    fn test_flow_rejects_literal() {
        let src = "flow main { let x = 42; }";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject literal in flow let");
    }

    #[test]
    fn test_node_body_allows_full_syntax() {
        let src = "node Add(a: i32, b: i32) -> (sum: i32) { let sum = a + b; }";
        let ast = parse_src(src);
        assert_eq!(ast.statements.len(), 1);
    }

    #[test]
    fn test_function_body_allows_full_syntax() {
        let src = "fn compute(x: i32) -> (result: i32) { let result = if x > 0 { x * 2 } else { 0 }; }";
        let ast = parse_src(src);
        assert_eq!(ast.statements.len(), 1);
    }

    // Top-level context syntax enforcement tests

    #[test]
    fn test_strict_top_level_accepts_definitions() {
        let src = "
            flow main { let x = Node{}; }
            node Add(a: i32, b: i32) -> (sum: i32) { let sum = a + b; }
            fn multiply(a: i32, b: i32) -> (result: i32) { let result = a * b; }
        ";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(parse_errs.is_empty(), "Valid definitions should parse: {:?}", parse_errs);
        assert!(ast.is_some());
        assert_eq!(ast.unwrap().statements.len(), 3);
    }

    #[test]
    fn test_strict_top_level_rejects_expression_statement() {
        let src = "if true { 1 } else { 2 }";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject expression at top level");
    }

    #[test]
    fn test_strict_top_level_rejects_foreach_statement() {
        let src = "foreach x in [1, 2, 3] { x }";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject foreach at top level");
    }

    #[test]
    fn test_strict_top_level_rejects_assignment() {
        let src = "x = 5;";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject assignment at top level");
    }

    #[test]
    fn test_strict_top_level_rejects_let_statement() {
        let src = "let x = 1;";
        let (tokens, lex_errs) = tokenize(src);
        assert!(lex_errs.is_empty());
        let (_ast, parse_errs) = parse_tokens(&tokens, src.len());
        assert!(!parse_errs.is_empty(), "Should reject let at top level");
    }
}
