use wasm_encoder::*;
use crate::ast::NodeDefinition;
use crate::codegen::{CodegenError, FlowDAG};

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

    pub fn add_node_function(&mut self, _node: &NodeDefinition) -> Result<u32, CodegenError> {
        let func_idx = self.next_function_index;
        self.next_function_index += 1;

        // TODO: Actual function generation
        // For now, just reserve the index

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
