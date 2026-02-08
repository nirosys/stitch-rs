pub mod ast;
pub mod errors;
pub mod lexer;
pub mod parser;
pub mod span;
pub mod codegen;
pub mod proto;
pub mod types;
pub mod typechecker;

use crate::ast::Ast;
use crate::errors::{report_lex_errors, report_parse_errors, report_type_errors};
use crate::lexer::tokenize;
use crate::parser::parse_tokens;
use crate::typechecker::{TypeChecker, TypedAst};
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

/// Parse and type-check a stitch program from source code.
///
/// This runs the lexer, parser, and type checker, reporting any errors using ariadne.
/// Returns `Ok(TypedAst)` on success, or `Err(())` if there were errors.
pub fn parse_and_typecheck(src: &str, filename: &str) -> Result<TypedAst, ()> {
    let ast = parse(src, filename)?;

    let mut checker = TypeChecker::new();
    match checker.check_ast(&ast) {
        Ok(typed_ast) => Ok(typed_ast),
        Err(errors) => {
            report_type_errors(src, filename, errors);
            Err(())
        }
    }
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
