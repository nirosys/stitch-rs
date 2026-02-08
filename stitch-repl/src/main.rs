mod input;
mod repl;
mod build;

use clap::{Parser, Subcommand};

#[derive(Parser)]
#[command(name = "stitch", version, about = "Stitch compiler and REPL")]
struct Cli {
    #[command(subcommand)]
    command: Option<Command>,
}

#[derive(Subcommand)]
enum Command {
    /// Compile a Stitch source file to WebAssembly
    Build {
        /// Input file to compile
        #[arg(value_name = "FILE")]
        input: String,

        /// Output file path (default: <input>.wasm)
        #[arg(short, long, value_name = "FILE")]
        output: Option<String>,

        /// Enable optimization
        #[arg(short = 'O', long)]
        optimize: bool,

        /// Include debug information
        #[arg(short, long)]
        debug_info: bool,
    },
}

fn main() {
    let cli = Cli::parse();

    let result = match cli.command {
        // No subcommand - launch REPL for backward compatibility
        None => repl::run_repl().map_err(|e| e.into()),

        // Build subcommand - compile file
        Some(Command::Build {
            input,
            output,
            optimize,
            debug_info,
        }) => build::run_build(input, output, optimize, debug_info),
    };

    if let Err(err) = result {
        eprintln!("Error: {}", err);
        std::process::exit(1);
    }
}
