pub mod dag;
pub mod wasm;
pub mod function;
pub mod component;
pub mod types;

use crate::ast::Ast;
use std::collections::HashMap;

// Re-export key types
pub use dag::FlowDAG;
pub use wasm::WasmModuleBuilder;

#[derive(Debug)]
pub enum CodegenError {
    UnknownType(String),
    DuplicateFlow(String),
    DuplicateNode(String),
    UndefinedNodeType(String),
    UndefinedVariable(String),
    InvalidConnection(String),
    ProtobufError(prost::EncodeError),
    ComponentError(String),
    WasmEncodingError(String),
}

impl std::fmt::Display for CodegenError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            CodegenError::UnknownType(t) => write!(f, "Unknown type: {}", t),
            CodegenError::DuplicateFlow(n) => write!(f, "Duplicate flow: {}", n),
            CodegenError::DuplicateNode(n) => write!(f, "Duplicate node: {}", n),
            CodegenError::UndefinedNodeType(t) => write!(f, "Undefined node type: {}", t),
            CodegenError::UndefinedVariable(v) => write!(f, "Undefined variable: {}", v),
            CodegenError::InvalidConnection(msg) => write!(f, "Invalid connection: {}", msg),
            CodegenError::ProtobufError(e) => write!(f, "Protobuf error: {}", e),
            CodegenError::ComponentError(msg) => write!(f, "Component error: {}", msg),
            CodegenError::WasmEncodingError(msg) => write!(f, "WASM encoding error: {}", msg),
        }
    }
}

impl std::error::Error for CodegenError {}

impl From<prost::EncodeError> for CodegenError {
    fn from(err: prost::EncodeError) -> Self {
        CodegenError::ProtobufError(err)
    }
}

pub struct CompilationResult {
    pub wasm_bytes: Vec<u8>,
    pub metadata: CompilationMetadata,
}

pub struct CompilationMetadata {
    pub flows: Vec<String>,
    pub nodes: Vec<String>,
    pub node_functions: HashMap<String, u32>,
    pub functions: HashMap<String, u32>,
}

#[derive(Default)]
pub struct CompilerOptions {
    pub optimize: bool,
    pub debug_info: bool,
}

pub struct Compiler {
    #[allow(dead_code)]
    options: CompilerOptions,
}

impl Compiler {
    pub fn new(options: CompilerOptions) -> Self {
        Self { options }
    }

    pub fn compile(&self, ast: &Ast) -> Result<CompilationResult, CodegenError> {
        // 1. Extract flows, nodes, and functions from AST
        let flows = dag::FlowDAG::from_ast(ast)?;
        let nodes = dag::extract_node_definitions(ast)?;
        let functions = dag::extract_function_definitions(ast)?;

        // 2. Build WASM module
        let mut builder = WasmModuleBuilder::new();

        // 3. Add node functions
        let mut node_functions = HashMap::new();
        for node in &nodes {
            let func_idx = builder.add_node_function(node)?;
            node_functions.insert(node.name.clone(), func_idx);
        }

        // 4. Add regular functions
        let mut plain_functions= HashMap::new();
        for func in &functions {
            let func_id = builder.add_function(func)?;
            plain_functions.insert(func.name.clone(), func_id);
        }

        // 5. Add DAG custom sections
        for flow in &flows {
           builder.add_dag_section(&format!("stitch.flow.{}", flow.name), flow)?;
        }

        // 6. Encode module
        let wasm_bytes = builder.finish();

        Ok(CompilationResult {
            wasm_bytes,
            metadata: CompilationMetadata {
                flows: flows.iter().map(|f| f.name.clone()).collect(),
                nodes: nodes.iter().map(|n| n.name.clone()).collect(),
                node_functions,
                functions: plain_functions
            },
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse;

    #[test]
    fn test_compile_empty_flow() {
        let src = "flow main {}";
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);
        assert!(result.is_ok());

        let result = result.unwrap();
        assert!(!result.wasm_bytes.is_empty(), "WASM bytes should not be empty");
        assert_eq!(result.metadata.flows.len(), 1, "Should have 1 flow");
        assert_eq!(result.metadata.flows[0], "main", "Flow should be named 'main'");
    }

    #[test]
    fn test_compile_with_node_definition() {
        let src = r#"
            node Reader() -> (data: String) {}
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);
        assert!(result.is_ok());

        let result = result.unwrap();
        assert_eq!(result.metadata.nodes.len(), 1, "Should have 1 node");
        assert_eq!(result.metadata.nodes[0], "Reader", "Node should be named 'Reader'");
        assert!(result.metadata.node_functions.contains_key("Reader"), "Should have function for Reader node");
    }

    #[test]
    fn test_compile_multiple_flows() {
        let src = r#"
            flow main {}
            flow other {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);
        assert!(result.is_ok());

        let result = result.unwrap();
        assert_eq!(result.metadata.flows.len(), 2, "Should have 2 flows");
    }

    #[test]
    fn test_parse_and_compile() {
        let src = "flow main {}";
        let result = crate::parse_and_compile(src, "test.st", CompilerOptions::default());
        assert!(result.is_ok());
    }

    #[test]
    fn test_wasm_output_is_valid() {
        let src = "flow main {}";
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast).unwrap();

        // Verify WASM magic number
        assert!(result.wasm_bytes.len() >= 4, "WASM module too small");
        assert_eq!(&result.wasm_bytes[0..4], &[0x00, 0x61, 0x73, 0x6d], "Invalid WASM magic number");

        // Verify WASM version (1)
        assert!(result.wasm_bytes.len() >= 8, "WASM module missing version");
        assert_eq!(&result.wasm_bytes[4..8], &[0x01, 0x00, 0x00, 0x00], "Invalid WASM version");
    }

    #[test]
    fn test_compile_node_with_integer_variable() {
        let src = r#"
            node simple() -> (output: i32) {
                let x = 42;
                output = x;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Compilation should succeed");
        let result = result.unwrap();
        assert_eq!(result.metadata.nodes.len(), 1);
        assert!(result.metadata.node_functions.contains_key("simple"));

        // Verify WASM is valid
        assert!(&result.wasm_bytes[0..4] == &[0x00, 0x61, 0x73, 0x6d]);
    }

    #[test]
    fn test_compile_node_with_addition() {
        let src = r#"
            node add(a: i32, b: i32) -> (output: i32) {
                let temp = a + b;
                output = temp;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Compilation should succeed: {:?}", result.err());
        let result = result.unwrap();
        assert_eq!(result.metadata.nodes.len(), 1);
        assert!(result.metadata.node_functions.contains_key("add"));
    }

    #[test]
    fn test_compile_node_with_direct_addition() {
        let src = r#"
            node add(a: i32, b: i32) -> (result: i32) {
                result = a + b;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Compilation should succeed: {:?}", result.err());
    }

    #[test]
    fn test_compile_node_with_multiple_variables() {
        let src = r#"
            node complex(x: i32, y: i32) -> (out1: i32, out2: i32) {
                let sum = x + y;
                let temp = sum + x;
                out1 = sum;
                out2 = temp;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Compilation should succeed: {:?}", result.err());
    }

    #[test]
    fn test_generated_wasm_is_valid() {
        let src = r#"
            node add(a: i32, b: i32) -> (output: i32) {
                let temp = a + b;
                output = temp;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast).unwrap();

        // Validate the WASM bytecode using wasmparser
        let validation_result = wasmparser::validate(&result.wasm_bytes);
        assert!(
            validation_result.is_ok(),
            "Generated WASM should be valid: {:?}",
            validation_result.err()
        );
    }

    #[test]
    fn test_wasm_has_correct_structure() {
        let src = r#"
            node add(a: i32, b: i32) -> (result: i32) {
                result = a + b;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast).unwrap();

        // Parse the WASM to verify its structure
        use wasmparser::{Parser, Payload};
        let parser = Parser::new(0);

        let mut has_type_section = false;
        let mut has_function_section = false;
        let mut has_code_section = false;

        for payload in parser.parse_all(&result.wasm_bytes) {
            match payload.unwrap() {
                Payload::TypeSection(_) => has_type_section = true,
                Payload::FunctionSection(_) => has_function_section = true,
                Payload::CodeSectionEntry(_) => has_code_section = true,
                _ => {}
            }
        }

        assert!(has_type_section, "WASM should have type section");
        assert!(has_function_section, "WASM should have function section");
        assert!(has_code_section, "WASM should have code section");
    }

    // ========== Function Compilation Tests ==========

    #[test]
    fn test_compile_simple_function() {
        let src = r#"
            fn add(a: i32, b: i32) -> (result: i32) {
                result = a + b;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Should compile simple function: {:?}", result.err());
        let result = result.unwrap();

        // Validate WASM
        assert!(wasmparser::validate(&result.wasm_bytes).is_ok());
    }

    #[test]
    fn test_compile_block_function_single_return() {
        let src = r#"
            fn add(a: i32, b: i32) -> (c: i32) {
                c = a + b;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Should compile block function: {:?}", result.err());
        assert!(wasmparser::validate(&result.unwrap().wasm_bytes).is_ok());
    }

    #[test]
    fn test_compile_block_function_multi_return() {
        let src = r#"
            fn swap(a: i32, b: i32) -> (x: i32, y: i32) {
                x = b;
                y = a;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Should compile multi-return function: {:?}", result.err());
        assert!(wasmparser::validate(&result.unwrap().wasm_bytes).is_ok());
    }

    #[test]
    fn test_compile_function_no_params() {
        let src = r#"
            fn get_constant() -> (value: i32) {
                value = 42;
            }
            flow main {}
        "#;
        let result = crate::parse_and_compile(src, "test.st", CompilerOptions::default());
        assert!(result.is_ok(), "Should compile function with no params: {:?}", result.err());
    }

    #[test]
    fn test_compile_function_no_returns() {
        let src = r#"
            fn noop(x: i32) {
                let y = x + 1;
            }
            flow main {}
        "#;
        let result = crate::parse_and_compile(src, "test.st", CompilerOptions::default());
        assert!(result.is_ok(), "Should compile function with no returns: {:?}", result.err());
    }

    #[test]
    fn test_function_wasm_structure() {
        let src = r#"
            fn add(a: i32, b: i32) -> (result: i32) {
                result = a + b;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast).unwrap();

        // Parse WASM to verify structure
        use wasmparser::{Parser, Payload};
        let parser = Parser::new(0);

        let mut has_function_export = false;
        for payload in parser.parse_all(&result.wasm_bytes) {
            if let Ok(Payload::ExportSection(reader)) = payload {
                for export in reader {
                    let export = export.unwrap();
                    if export.name == "add" {
                        has_function_export = true;
                    }
                }
            }
        }

        assert!(has_function_export, "Function should be exported");
    }

    #[test]
    fn test_compile_multiple_functions() {
        let src = r#"
            fn add(a: i32, b: i32) -> (result: i32) {
                result = a + b;
            }
            fn multiply(a: i32, b: i32) -> (result: i32) {
                result = a + b;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Should compile multiple functions: {:?}", result.err());
        assert!(wasmparser::validate(&result.unwrap().wasm_bytes).is_ok());
    }

    #[test]
    fn test_compile_function_with_local_variables() {
        let src = r#"
            fn compute(a: i32, b: i32) -> (result: i32) {
                let temp = a + b;
                let temp2 = temp + a;
                result = temp2;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Should compile function with local variables: {:?}", result.err());
        assert!(wasmparser::validate(&result.unwrap().wasm_bytes).is_ok());
    }

    #[test]
    fn test_compile_nodes_and_functions_together() {
        let src = r#"
            fn helper(x: i32) -> (result: i32) {
                result = x + 1;
            }
            node processor(input: i32) -> (output: i32) {
                output = input + 10;
            }
            flow main {}
        "#;
        let ast = parse(src, "test.st").unwrap();
        let compiler = Compiler::new(CompilerOptions::default());
        let result = compiler.compile(&ast);

        assert!(result.is_ok(), "Should compile nodes and functions together: {:?}", result.err());
        let result = result.unwrap();

        assert_eq!(result.metadata.nodes.len(), 1, "Should have 1 node");
        assert!(wasmparser::validate(&result.wasm_bytes).is_ok());
    }
}
