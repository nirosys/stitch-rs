use wasm_encoder::{ValType, RefType, FuncType};
use crate::ast::{TypeAnnotation, NodeDefinition, FunctionDefinition};
use crate::codegen::CodegenError;

pub struct TypeMapper;

impl TypeMapper {
    /// Map Stitch type to WASM value type
    pub fn to_wasm_type(stitch_type: &TypeAnnotation) -> Result<ValType, CodegenError> {
        match stitch_type.name.as_str() {
            "Int" | "i32" => Ok(ValType::I32),
            "Float" | "f32" => Ok(ValType::F32),
            "Bool" => Ok(ValType::I32),  // Booleans as i32 (0/1)
            // Reference types for complex data
            "String" | "List" | "Map" => Ok(ValType::Ref(RefType::EXTERNREF)),
            _ => Err(CodegenError::UnknownType(stitch_type.name.clone())),
        }
    }

    /// Get function signature for a node
    pub fn node_signature(node: &NodeDefinition) -> Result<FuncType, CodegenError> {
        let params: Vec<ValType> = node
            .inputs
            .iter()
            .map(|p| Self::to_wasm_type(&p.type_annotation))
            .collect::<Result<_, _>>()?;

        let results: Vec<ValType> = node
            .outputs
            .iter()
            .map(|p| Self::to_wasm_type(&p.type_annotation))
            .collect::<Result<_, _>>()?;

        Ok(FuncType::new(params, results))
    }

    /// Get function signature for a regular function
    pub fn function_signature(func: &FunctionDefinition) -> Result<FuncType, CodegenError> {
        let params: Vec<ValType> = func
            .parameters
            .iter()
            .map(|p| Self::to_wasm_type(&p.type_annotation))
            .collect::<Result<_, _>>()?;

        let results: Vec<ValType> = func
            .return_types
            .iter()
            .map(|p| Self::to_wasm_type(&p.type_annotation))
            .collect::<Result<_, _>>()?;

        Ok(FuncType::new(params, results))
    }
}
