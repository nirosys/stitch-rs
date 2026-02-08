pub mod ast;
pub mod errors;
pub mod lexer;
pub mod parser;
pub mod span;
pub mod codegen;
pub mod proto;

use crate::ast::Ast;
use crate::errors::{report_lex_errors, report_parse_errors};
use crate::lexer::tokenize;
use crate::parser::parse_tokens;
pub use crate::codegen::{Compiler, CompilerOptions, CompilationResult};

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

/// Compile a Stitch AST to WASM
pub fn compile(
    ast: &Ast,
    options: CompilerOptions,
) -> Result<CompilationResult, codegen::CodegenError> {
    let compiler = Compiler::new(options);
    compiler.compile(ast)
}

/// Parse and compile in one step
pub fn parse_and_compile(
    src: &str,
    filename: &str,
    options: CompilerOptions,
) -> Result<CompilationResult, Box<dyn std::error::Error>> {
    let ast = parse(src, filename).map_err(|_| "Parse failed")?;
    Ok(compile(&ast, options)?)
}
