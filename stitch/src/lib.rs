pub mod ast;
pub mod errors;
pub mod lexer;
pub mod parser;
pub mod span;

use crate::ast::Ast;
use crate::errors::{report_lex_errors, report_parse_errors};
use crate::lexer::tokenize;
use crate::parser::parse_tokens;

/// Parse a stitch program from source code.
///
/// This runs the lexer and parser, reporting any errors using ariadne.
/// Returns `Ok(Ast)` on success, or `Err(())` if there were errors.
pub fn parse(src: &str, filename: &str) -> Result<Ast, ()> {
    // Lex the source
    let (tokens, lex_errs) = tokenize(src);

    // Report lexer errors
    if !lex_errs.is_empty() {
        report_lex_errors(src, filename, lex_errs);
        return Err(());
    }

    // Parse tokens into AST
    let (ast, parse_errs) = parse_tokens(&tokens, src.len());

    // Report parser errors
    if !parse_errs.is_empty() {
        report_parse_errors(src, filename, parse_errs);
        return Err(());
    }

    ast.ok_or(())
}
