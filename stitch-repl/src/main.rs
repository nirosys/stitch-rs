mod input;

use rustyline::error::ReadlineError;
use rustyline::DefaultEditor;
use stitch::ast::Ast;
use stitch::parse;

use input::{check_input_completeness, InputState};

const VERSION: &str = env!("CARGO_PKG_VERSION");

/// Result of handling a special command.
enum CommandResult {
    Continue,
    Quit,
    Clear,
    Build { filename: Option<String> },
}

fn main() {
    if let Err(err) = run_repl() {
        eprintln!("Error: {}", err);
        std::process::exit(1);
    }
}

fn run_repl() -> rustyline::Result<()> {
    let mut rl = DefaultEditor::new()?;
    let mut program = String::new();
    let mut current_ast: Option<Ast> = None;
    let mut input_buffer = String::new();

    println!("Stitch REPL v{}", VERSION);
    println!("Type :help for commands, :quit to exit\n");

    loop {
        let prompt = if input_buffer.is_empty() {
            ">>> "
        } else {
            "... "
        };

        match rl.readline(prompt) {
            Ok(line) => {
                // Skip empty lines only when input_buffer is empty
                if line.trim().is_empty() && input_buffer.is_empty() {
                    continue;
                }

                // Block special commands when in multi-line input
                if line.trim().starts_with(':') && !input_buffer.is_empty() {
                    println!("Cannot run commands while in multi-line input. Press Ctrl-C to cancel.");
                    continue;
                }

                // Handle special commands (only when buffer is empty)
                if line.trim().starts_with(':') {
                    match handle_command(line.trim(), &program, &current_ast, &mut input_buffer) {
                        CommandResult::Quit => break,
                        CommandResult::Clear => {
                            program.clear();
                            current_ast = None;
                            println!("Cleared.");
                        }
                        CommandResult::Build { filename } => {
                            if let Err(e) = handle_build(&current_ast, filename) {
                                eprintln!("✗ Build failed: {}", e);
                            }
                        }
                        CommandResult::Continue => {}
                    }
                    continue;
                }

                // Add line to input buffer
                if input_buffer.is_empty() {
                    input_buffer.push_str(line.trim());
                } else {
                    input_buffer.push('\n');
                    input_buffer.push_str(line.trim());
                }

                // Check if input is complete
                match check_input_completeness(&input_buffer) {
                    InputState::Incomplete => {
                        // Need more input - continue to next iteration
                        continue;
                    }
                    InputState::Complete => {
                        // Try parsing the complete input
                        let candidate = if program.is_empty() {
                            format!("{}\n", input_buffer)
                        } else {
                            format!("{}{}\n", program, input_buffer)
                        };

                        match parse(&candidate, "<repl>") {
                            Ok(ast) => {
                                // Success: add to history, commit to program, clear buffer
                                let _ = rl.add_history_entry(&input_buffer);
                                program = candidate;
                                current_ast = Some(ast);
                                input_buffer.clear();
                            }
                            Err(()) => {
                                // Error already reported by parse()
                                // Clear buffer and return to prompt
                                input_buffer.clear();
                            }
                        }
                    }
                }
            }
            Err(ReadlineError::Interrupted) => {
                println!("^C");
                // Ctrl-C: clear input buffer and return to main prompt
                input_buffer.clear();
                continue;
            }
            Err(ReadlineError::Eof) => {
                println!("Goodbye!");
                break;
            }
            Err(err) => {
                eprintln!("Error: {:?}", err);
                break;
            }
        }
    }

    Ok(())
}

/// Handle a special command starting with ':'.
fn handle_command(cmd: &str, program: &str, ast: &Option<Ast>, input_buffer: &mut String) -> CommandResult {
    match cmd {
        ":help" | ":h" => {
            println!("Available commands:");
            println!("  :help, :h    Show this help message");
            println!("  :quit, :q    Exit the REPL");
            println!("  :ast         Pretty-print the current AST");
            println!("  :source      Show accumulated source code");
            println!("  :clear       Clear the program buffer and AST");
            println!("  :build, :b [file]  Compile to WASM (default: output.wasm)");
            CommandResult::Continue
        }
        ":quit" | ":q" => {
            println!("Goodbye!");
            CommandResult::Quit
        }
        ":ast" => {
            if let Some(ast) = ast {
                println!("{:#?}", ast);
            } else {
                println!("(no AST - enter some valid code first)");
            }
            CommandResult::Continue
        }
        ":source" => {
            if program.is_empty() {
                println!("(no source code yet)");
            } else {
                print!("{}", program);
            }
            CommandResult::Continue
        }
        ":clear" => {
            input_buffer.clear();
            CommandResult::Clear
        }
        _ if cmd.starts_with(":build") || cmd.starts_with(":b") => {
            let parts: Vec<&str> = cmd.split_whitespace().collect();
            let filename = if parts.len() > 1 {
                Some(parts[1].to_string())
            } else {
                None
            };
            CommandResult::Build { filename }
        }
        _ => {
            println!("Unknown command: {}", cmd);
            println!("Type :help for available commands");
            CommandResult::Continue
        }
    }
}

/// Handle the :build command to compile the current program to WASM.
fn handle_build(
    ast: &Option<Ast>,
    filename: Option<String>,
) -> Result<(), Box<dyn std::error::Error>> {
    // Validate AST exists
    let ast = ast
        .as_ref()
        .ok_or("No program to compile. Enter some code first.")?;

    // Determine output filename
    let output_path = filename.unwrap_or_else(|| "output.wasm".to_string());

    // Compile to WASM
    let result = stitch::compile(ast, stitch::CompilerOptions::default())?;

    // Write WASM bytes to file
    std::fs::write(&output_path, &result.wasm_bytes)?;

    // Display success message with metadata
    println!("✓ Compiled successfully to '{}'", output_path);
    println!("  Flows: {:?}", result.metadata.flows);
    println!("  Nodes: {:?}", result.metadata.nodes);
    println!("  WASM size: {} bytes", result.wasm_bytes.len());

    Ok(())
}
