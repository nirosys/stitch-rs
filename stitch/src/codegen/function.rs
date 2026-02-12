use wasm_encoder::*;
use crate::ast::{NodeDefinition, FunctionDefinition, FunctionBody, Expression, Statement, BinOp};
use crate::codegen::CodegenError;
use std::collections::HashMap;

/// Generates WASM function code from Stitch node bodies
pub struct FunctionGenerator {
    /// Maps variable names to their WASM local indices
    local_vars: HashMap<String, u32>,
    /// Next available local variable index
    next_local_index: u32,
    /// Types of each local variable (for WASM encoding)
    local_types: Vec<ValType>,
    /// Generated WASM instructions
    instructions: Vec<Instruction<'static>>,
}

impl FunctionGenerator {
    pub fn new() -> Self {
        Self {
            local_vars: HashMap::new(),
            next_local_index: 0,
            local_types: Vec::new(),
            instructions: Vec::new(),
        }
    }

    /// Register a function parameter (already allocated at indices 0..n)
    fn register_parameter(&mut self, name: String, index: u32) {
        self.local_vars.insert(name, index);
        // Parameters don't increment next_local_index since they're allocated by function signature
        if index >= self.next_local_index {
            self.next_local_index = index + 1;
        }
    }

    /// Allocate a new local variable and return its index
    fn allocate_local(&mut self, name: String, valtype: ValType) -> u32 {
        let index = self.next_local_index;
        self.local_vars.insert(name, index);
        self.local_types.push(valtype);
        self.next_local_index += 1;
        index
    }

    /// Look up a variable by name and return its local index
    fn lookup_variable(&self, name: &str) -> Result<u32, CodegenError> {
        self.local_vars
            .get(name)
            .copied()
            .ok_or_else(|| CodegenError::UndefinedVariable(name.to_string()))
    }

    /// Generate WASM instructions for a statement
    fn generate_statement(&mut self, stmt: &Statement) -> Result<(), CodegenError> {
        match stmt {
            Statement::Let { name, type_annotation, expression } => {
                // For now, we only handle i32 variables
                // TODO: Support other types via type_annotation
                let valtype = if let Some(ta) = type_annotation {
                    use crate::codegen::types::TypeMapper;
                    TypeMapper::to_wasm_type(ta)?
                } else {
                    // Default to i32 for untyped let bindings
                    ValType::I32
                };

                // Allocate a new local variable
                let index = self.allocate_local(name.clone(), valtype);

                // Generate code for the expression (leaves value on stack)
                self.generate_from_expression(expression)?;

                // Store the value into the local variable
                self.instructions.push(Instruction::LocalSet(index));

                Ok(())
            }
            Statement::Expression { expression } => {
                // For expression statements, we generate code but discard the result
                // This is useful for assignments and function calls with side effects
                self.generate_from_expression(expression)?;
                // Pop the result if it leaves a value on the stack
                // Assignment expressions leave a value, so we need to drop it
                if let Expression::BinaryOp { op: BinOp::Assign, .. } = expression {
                    self.instructions.push(Instruction::Drop);
                }
                Ok(())
            }
            _ => {
                // TODO: Implement other statement types
                Ok(())
            }
        }
    }

    /// Generate WASM function from node body
    pub fn generate_from_node(&mut self, node: &NodeDefinition) -> Result<Function, CodegenError> {
        // Register all input parameters (they become function parameters at indices 0..n)
        for (idx, param) in node.inputs.iter().enumerate() {
            self.register_parameter(param.name.clone(), idx as u32);
        }

        // Allocate local variables for output parameters
        use crate::codegen::types::TypeMapper;
        for output in &node.outputs {
            let valtype = TypeMapper::to_wasm_type(&output.type_annotation)?;
            self.allocate_local(output.name.clone(), valtype);
        }

        // Generate code for each statement in the node body
        for stmt in &node.body {
            self.generate_statement(stmt)?;
        }

        // Load output variables onto the stack for return
        for output in &node.outputs {
            let index = self.lookup_variable(&output.name)?;
            self.instructions.push(Instruction::LocalGet(index));
        }

        // Create function with local declarations
        // Group consecutive locals of the same type for efficient encoding
        let locals = self.group_locals();
        let mut func = Function::new(locals);
        for instr in &self.instructions {
            func.instruction(instr);
        }
        func.instruction(&Instruction::End);

        Ok(func)
    }

    /// Generate WASM function from regular function definition
    pub fn generate_from_function(&mut self, func: &FunctionDefinition) -> Result<Function, CodegenError> {
        use crate::codegen::types::TypeMapper;

        // Register all parameters (indices 0..n)
        for (idx, param) in func.parameters.iter().enumerate() {
            self.register_parameter(param.name.clone(), idx as u32);
        }

        // Handle function body based on type
        match &func.body {
            FunctionBody::Block(statements) => {
                // Allocate locals for return parameters (like nodes)
                for return_param in &func.return_types {
                    let valtype = TypeMapper::to_wasm_type(&return_param.type_annotation)?;
                    self.allocate_local(return_param.name.clone(), valtype);
                }

                // Generate code for statements
                for stmt in statements {
                    self.generate_statement(stmt)?;
                }

                // Load return values onto stack
                for return_param in &func.return_types {
                    let index = self.lookup_variable(&return_param.name)?;
                    self.instructions.push(Instruction::LocalGet(index));
                }
            }
            FunctionBody::Expression(expr) => {
                // Generate expression - value left on stack
                self.generate_from_expression(expr)?;
                // Value is already on stack for return
            }
        }

        // Assemble function
        let locals = self.group_locals();
        let mut function = Function::new(locals);
        for instr in &self.instructions {
            function.instruction(instr);
        }
        function.instruction(&Instruction::End);

        Ok(function)
    }

    /// Group consecutive locals of the same type for WASM encoding
    /// Returns Vec<(count, type)> as required by wasm_encoder
    fn group_locals(&self) -> Vec<(u32, ValType)> {
        let mut result = Vec::new();
        let mut i = 0;
        while i < self.local_types.len() {
            let current_type = self.local_types[i];
            let mut count = 1;
            // Count consecutive locals of the same type
            while i + count < self.local_types.len() && self.local_types[i + count] == current_type {
                count += 1;
            }
            result.push((count as u32, current_type));
            i += count;
        }
        result
    }

    /// Generate WASM from expression
    fn generate_from_expression(&mut self, expr: &Expression) -> Result<(), CodegenError> {
        match expr {
            Expression::IntLiteral { value, .. } => {
                self.instructions.push(Instruction::I32Const(*value));
                Ok(())
            }
            Expression::Identifier { name, .. } => {
                // Look up the variable and load it onto the stack
                let index = self.lookup_variable(name)?;
                self.instructions.push(Instruction::LocalGet(index));
                Ok(())
            }
            Expression::BinaryOp { op, left, right, .. } => {
                match op {
                    BinOp::Assign => {
                        // For assignment, the left side should be an identifier
                        if let Expression::Identifier { name, .. } = left.as_ref() {
                            // Generate code for the right side (leaves value on stack)
                            self.generate_from_expression(right)?;
                            // Look up the variable and store into it
                            let index = self.lookup_variable(name)?;
                            self.instructions.push(Instruction::LocalSet(index));
                            // Assignment expressions also produce the assigned value
                            // So we need to load it back onto the stack
                            self.instructions.push(Instruction::LocalGet(index));
                            Ok(())
                        } else {
                            return Err(CodegenError::WasmEncodingError(
                                "Left side of assignment must be an identifier".to_string()
                            ));
                        }
                    }
                    BinOp::Add => {
                        // Generate code for left operand (leaves value on stack)
                        self.generate_from_expression(left)?;
                        // Generate code for right operand (leaves second value on stack)
                        self.generate_from_expression(right)?;
                        // Add the two values
                        self.instructions.push(Instruction::I32Add);
                        Ok(())
                    }
                    _ => {
                        // TODO: Implement other binary operations
                        Err(CodegenError::WasmEncodingError(
                            format!("Binary operation {:?} not yet implemented", op)
                        ))
                    }
                }
            }
            _ => {
                // TODO: Implement other expression types
                Ok(())
            }
        }
    }
}
