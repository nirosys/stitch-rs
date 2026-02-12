use wasm_encoder::*;
use crate::ast::{NodeDefinition, FunctionDefinition};
use crate::codegen::{CodegenError, FlowDAG};
use crate::codegen::types::TypeMapper;
use crate::codegen::function::FunctionGenerator;

pub struct WasmModuleBuilder {
    module: Module,
    type_section: TypeSection,
    function_section: FunctionSection,
    code_section: CodeSection,
    export_section: ExportSection,
    custom_sections: Vec<CustomSection<'static>>,
    next_function_index: u32,
}

impl WasmModuleBuilder {
    pub fn new() -> Self {
        Self {
            module: Module::new(),
            type_section: TypeSection::new(),
            function_section: FunctionSection::new(),
            code_section: CodeSection::new(),
            export_section: ExportSection::new(),
            custom_sections: Vec::new(),
            next_function_index: 0,
        }
    }

    pub fn add_dag_section(&mut self, name: &str, dag: &FlowDAG) -> Result<(), CodegenError> {
        let proto_bytes = dag.encode_to_protobuf()?;
        self.custom_sections.push(CustomSection {
            name: name.to_string().into(),
            data: proto_bytes.into(),
        });
        Ok(())
    }

    pub fn add_node_function(&mut self, node: &NodeDefinition) -> Result<u32, CodegenError> {
        let func_idx = self.next_function_index;
        self.next_function_index += 1;

        // Get function signature from node inputs/outputs
        let func_type = TypeMapper::node_signature(node)?;

        // Add function type to type section
        let type_idx = self.type_section.len();
        self.type_section.ty().function(
            func_type.params().iter().copied(),
            func_type.results().iter().copied()
        );

        // Add function declaration to function section
        self.function_section.function(type_idx);

        // Generate function code
        let mut generator = FunctionGenerator::new();
        let function = generator.generate_from_node(node)?;

        // Add function code to code section
        self.code_section.function(&function);

        Ok(func_idx)
    }

    pub fn add_function(&mut self, func: &FunctionDefinition) -> Result<u32, CodegenError> {
        let func_idx = self.next_function_index;
        self.next_function_index += 1;

        // Get function signature
        let func_type = TypeMapper::function_signature(func)?;

        // Add to type section
        let type_idx = self.type_section.len();
        self.type_section.ty().function(
            func_type.params().iter().copied(),
            func_type.results().iter().copied()
        );

        // Add to function section
        self.function_section.function(type_idx);

        // Generate code
        let mut generator = FunctionGenerator::new();
        let function = generator.generate_from_function(func)?;

        // Add to code section
        self.code_section.function(&function);

        // Export function by name (enables calling from runtime)
        self.export_section.export(
            &func.name,
            ExportKind::Func,
            func_idx
        );

        Ok(func_idx)
    }

    pub fn finish(mut self) -> Vec<u8> {
        self.module.section(&self.type_section);
        self.module.section(&self.function_section);
        self.module.section(&self.export_section);
        self.module.section(&self.code_section);

        for custom_section in &self.custom_sections {
            self.module.section(custom_section);
        }

        self.module.finish()
    }
}
