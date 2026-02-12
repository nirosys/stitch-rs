use std::path::Path;

/// Run the build subcommand to compile a Stitch source file to WASM.
pub fn run_build(
    input: String,
    output: Option<String>,
    optimize: bool,
    debug_info: bool,
) -> Result<(), Box<dyn std::error::Error>> {
    // Validate input file exists
    let input_path = Path::new(&input);
    if !input_path.exists() {
        return Err(format!("Input file not found: {}", input).into());
    }

    // Read source file
    let source = std::fs::read_to_string(&input_path)
        .map_err(|e| format!("Failed to read {}: {}", input, e))?;

    // Determine output path (default: replace extension with .wasm)
    let output_path = output.unwrap_or_else(|| {
        input_path
            .with_extension("wasm")
            .to_string_lossy()
            .to_string()
    });

    // Create compiler options from CLI flags
    let options = stitch::CompilerOptions {
        optimize,
        debug_info,
    };

    // Compile using parse_and_compile
    let result = stitch::parse_and_compile(&source, &input, options)?;

    // Write WASM bytes to output file
    std::fs::write(&output_path, &result.wasm_bytes)
        .map_err(|e| format!("Failed to write {}: {}", output_path, e))?;

    // Display compilation summary
    println!("✓ Compiled successfully to '{}'", output_path);
    println!("  Flows: {:?}", result.metadata.flows);
    println!("  Nodes: {:?}", result.metadata.nodes);
    println!("  Functions: {:?}", result.metadata.functions.keys());
    println!("  WASM size: {} bytes", result.wasm_bytes.len());

    Ok(())
}
