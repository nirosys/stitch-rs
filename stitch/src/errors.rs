//! Error reporting using ariadne for pretty error output.

use ariadne::{Color, Label, Report, ReportKind, Source};
use chumsky::error::Rich;

use crate::lexer::Token;
use crate::span::SimpleSpan;
use crate::types::TypeError;

/// Report lexer errors using ariadne.
pub fn report_lex_errors(src: &str, filename: &str, errors: Vec<Rich<'_, char, SimpleSpan>>) {
    for err in errors {
        let span = err.span();
        let msg = format!("{:?}", err.reason());

        Report::build(ReportKind::Error, filename, span.start)
            .with_message("Lexer error")
            .with_label(
                Label::new((filename, span.start..span.end))
                    .with_message(msg)
                    .with_color(Color::Red),
            )
            .finish()
            .eprint((filename, Source::from(src)))
            .unwrap();
    }
}

/// Report parser errors using ariadne.
pub fn report_parse_errors(src: &str, filename: &str, errors: Vec<Rich<'_, Token, SimpleSpan>>) {
    for err in errors {
        let span = err.span();
        let msg = format!("{:?}", err.reason());

        Report::build(ReportKind::Error, filename, span.start)
            .with_message("Parse error")
            .with_label(
                Label::new((filename, span.start..span.end))
                    .with_message(msg)
                    .with_color(Color::Red),
            )
            .finish()
            .eprint((filename, Source::from(src)))
            .unwrap();
    }
}

/// Report type errors using ariadne.
pub fn report_type_errors(src: &str, filename: &str, errors: Vec<TypeError>) {
    for err in errors {
        match err {
            TypeError::InvalidType { name, span } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Invalid type")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!("Unknown type '{}'", name))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::TypeMismatch {
                expected,
                found,
                span,
            } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Type mismatch")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "Expected type '{}', but found '{}'",
                                expected, found
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::UndefinedVariable { name, span } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Undefined variable")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!("Variable '{}' is not defined", name))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::UndefinedFunction { name, span } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Undefined function")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!("Function '{}' is not defined", name))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::UndefinedNode { name, span } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Undefined node")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!("Node '{}' is not defined", name))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::ArityMismatch {
                expected,
                found,
                span,
            } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Function arity mismatch")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "Expected {} argument(s), but found {}",
                                expected, found
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::InvalidBinaryOp {
                op,
                left,
                right,
                span,
            } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Invalid binary operation")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "Cannot apply operator '{}' to types '{}' and '{}'",
                                op, left, right
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::InvalidUnaryOp { op, operand, span } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Invalid unary operation")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "Cannot apply operator '{}' to type '{}'",
                                op, operand
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::InvalidIndexOp { object, span } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Invalid index operation")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!("Cannot index type '{}'", object))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::InvalidIndexType {
                expected,
                found,
                span,
            } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Invalid index type")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "Expected index type '{}', but found '{}'",
                                expected, found
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::HeterogeneousList {
                expected,
                found,
                span,
            } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Heterogeneous list")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "All list elements must have the same type. Expected '{}', but found '{}'",
                                expected, found
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::HeterogeneousMap {
                expected,
                found,
                span,
            } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Heterogeneous map")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "All map values must have the same type. Expected '{}', but found '{}'",
                                expected, found
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::BranchTypeMismatch {
                then_type,
                else_type,
                span,
            } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("If branch type mismatch")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "Then branch has type '{}', but else branch has type '{}'",
                                then_type, else_type
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
            TypeError::NonBooleanCondition { found, span } => {
                Report::build(ReportKind::Error, filename, span.start)
                    .with_message("Non-boolean condition")
                    .with_label(
                        Label::new((filename, span.start..span.end))
                            .with_message(format!(
                                "Condition must have type 'bool', but found '{}'",
                                found
                            ))
                            .with_color(Color::Red),
                    )
                    .finish()
                    .eprint((filename, Source::from(src)))
                    .unwrap();
            }
        }
    }
}
