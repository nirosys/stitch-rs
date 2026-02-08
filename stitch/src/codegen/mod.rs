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
        // 1. Extract flows and nodes from AST
        let flows = dag::FlowDAG::from_ast(ast)?;
        let nodes = dag::extract_node_definitions(ast)?;

        // 2. Build WASM module
        let mut builder = WasmModuleBuilder::new();

        // 3. Add node functions (stubs for now)
        let mut node_functions = HashMap::new();
        for node in &nodes {
            let func_idx = builder.add_node_function(node)?;
            node_functions.insert(node.name.clone(), func_idx);
        }

        // 4. Add DAG custom sections
        for flow in &flows {
           builder.add_dag_section(&format!("stitch.flow.{}", flow.name), flow)?;
        }

        // 5. Encode module
        let wasm_bytes = builder.finish();

        Ok(CompilationResult {
            wasm_bytes,
            metadata: CompilationMetadata {
                flows: flows.iter().map(|f| f.name.clone()).collect(),
                nodes: nodes.iter().map(|n| n.name.clone()).collect(),
                node_functions,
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
}
