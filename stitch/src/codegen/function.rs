use wasm_encoder::*;
use crate::ast::{NodeDefinition, Expression};
use crate::codegen::CodegenError;

/// Generates WASM function code from Stitch node bodies
pub struct FunctionGenerator {
    #[allow(dead_code)]
    locals: Vec<ValType>,
    #[allow(dead_code)]
    instructions: Vec<Instruction<'static>>,
}

impl FunctionGenerator {
    pub fn new() -> Self {
        Self {
            locals: Vec::new(),
            instructions: Vec::new(),
        }
    }

    /// Generate WASM function from node body (STUB)
    pub fn generate_from_node(&mut self, _node: &NodeDefinition) -> Result<Function, CodegenError> {
        // TODO: Walk node.body and generate WASM instructions
        let mut func = Function::new(vec![]);
        func.instruction(&Instruction::End);
        Ok(func)
    }

    /// Generate WASM from expression (STUB - pattern for future work)
    pub fn generate_from_expression(&mut self, expr: &Expression) -> Result<(), CodegenError> {
        match expr {
            Expression::IntLiteral { value, .. } => {
                self.instructions.push(Instruction::I32Const(*value));
                Ok(())
            }
            _ => {
                // TODO: Implement expression compilation
                Ok(())
            }
        }
    }
}
