//! Error reporting using ariadne for pretty error output.

use ariadne::{Color, Label, Report, ReportKind, Source};
use chumsky::error::Rich;

use crate::lexer::Token;
use crate::span::SimpleSpan;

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
