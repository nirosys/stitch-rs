use rustyline::error::ReadlineError;
use rustyline::DefaultEditor;
use stitch::ast::Ast;
use stitch::parse;

const VERSION: &str = env!("CARGO_PKG_VERSION");

/// Result of handling a special command.
enum CommandResult {
    Continue,
    Quit,
    Clear,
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

    println!("Stitch REPL v{}", VERSION);
    println!("Type :help for commands, :quit to exit\n");

    loop {
        match rl.readline(">>> ") {
            Ok(line) => {
                let line = line.trim();

                // Skip empty lines
                if line.is_empty() {
                    continue;
                }

                let _ = rl.add_history_entry(line);

                // Handle special commands
                if line.starts_with(':') {
                    match handle_command(line, &program, &current_ast) {
                        CommandResult::Quit => break,
                        CommandResult::Clear => {
                            program.clear();
                            current_ast = None;
                            println!("Cleared.");
                        }
                        CommandResult::Continue => {}
                    }
                    continue;
                }

                // Try parsing with the new line added
                let candidate = if program.is_empty() {
                    format!("{}\n", line)
                } else {
                    format!("{}{}\n", program, line)
                };

                match parse(&candidate, "<repl>") {
                    Ok(ast) => {
                        // Success: commit the new line to the program
                        program = candidate;
                        current_ast = Some(ast);
                    }
                    Err(()) => {
                        // Error already reported by parse()
                        // Discard the invalid line, program unchanged
                    }
                }
            }
            Err(ReadlineError::Interrupted) => {
                println!("^C");
                // Ctrl-C: clear current line but don't exit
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
fn handle_command(cmd: &str, program: &str, ast: &Option<Ast>) -> CommandResult {
    match cmd {
        ":help" | ":h" => {
            println!("Available commands:");
            println!("  :help, :h    Show this help message");
            println!("  :quit, :q    Exit the REPL");
            println!("  :ast         Pretty-print the current AST");
            println!("  :source      Show accumulated source code");
            println!("  :clear       Clear the program buffer and AST");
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
        ":clear" => CommandResult::Clear,
        _ => {
            println!("Unknown command: {}", cmd);
            println!("Type :help for available commands");
            CommandResult::Continue
        }
    }
}
