/// Example demonstrating the WASM compilation API
///
/// Run with: cargo run --example compile_example

use stitch_rs::{parse, compile, CompilerOptions};

fn main() {
    println!("Stitch WASM Compilation Example\n");

    // Example 1: Empty flow
    println!("=== Example 1: Empty Flow ===");
    let src = "flow main {}";
    match parse(src, "example.st") {
        Ok(ast) => {
            println!("✓ Parsed successfully");
            match compile(&ast, CompilerOptions::default()) {
                Ok(result) => {
                    println!("✓ Compiled successfully");
                    println!("  WASM size: {} bytes", result.wasm_bytes.len());
                    println!("  Flows: {:?}", result.metadata.flows);
                    println!("  Nodes: {:?}", result.metadata.nodes);
                }
                Err(e) => println!("✗ Compilation failed: {}", e),
            }
        }
        Err(_) => println!("✗ Parse failed"),
    }

    // Example 2: With node definition
    println!("\n=== Example 2: Flow with Node Definition ===");
    let src = r#"
        node Reader() -> (data: String) {}
        node Writer(data: String) -> () {}

        flow main {}
    "#;
    match parse(src, "example.st") {
        Ok(ast) => {
            println!("✓ Parsed successfully");
            match compile(&ast, CompilerOptions::default()) {
                Ok(result) => {
                    println!("✓ Compiled successfully");
                    println!("  WASM size: {} bytes", result.wasm_bytes.len());
                    println!("  Flows: {:?}", result.metadata.flows);
                    println!("  Nodes: {:?}", result.metadata.nodes);
                    println!("  Node functions: {:?}", result.metadata.node_functions);
                }
                Err(e) => println!("✗ Compilation failed: {}", e),
            }
        }
        Err(_) => println!("✗ Parse failed"),
    }

    // Example 3: Multiple flows
    println!("\n=== Example 3: Multiple Flows ===");
    let src = r#"
        flow pipeline1 {}
        flow pipeline2 {}
        flow main {}
    "#;
    match parse(src, "example.st") {
        Ok(ast) => {
            println!("✓ Parsed successfully");
            match compile(&ast, CompilerOptions::default()) {
                Ok(result) => {
                    println!("✓ Compiled successfully");
                    println!("  WASM size: {} bytes", result.wasm_bytes.len());
                    println!("  Flows: {:?}", result.metadata.flows);
                }
                Err(e) => println!("✗ Compilation failed: {}", e),
            }
        }
        Err(_) => println!("✗ Parse failed"),
    }

    println!("\n=== Scaffolding Complete ===");
    println!("Note: Actual WASM function generation and DAG encoding not yet implemented.");
    println!("This scaffolding provides the foundation for future code generation work.");
}
