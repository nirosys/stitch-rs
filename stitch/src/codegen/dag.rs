use crate::ast::{Ast, Statement, NodeDefinition, FunctionDefinition, FlowDefinition, FlowStatement};
use crate::codegen::CodegenError;
use std::collections::HashMap;

pub struct FlowDAG {
    pub name: String,
    pub nodes: Vec<DAGNode>,
    pub edges: Vec<DAGEdge>,
}

pub struct DAGNode {
    pub instance_name: String,
    pub node_type: String,
    pub function_index: u32,
    pub properties: HashMap<String, DAGValue>,
}

pub struct DAGEdge {
    pub source: PortReference,
    pub target: PortReference,
}

pub struct PortReference {
    pub node: String,
    pub port: Option<String>,
}

pub enum DAGValue {
    Int(i32),
    String(String),
    Bool(bool),
    List(Vec<DAGValue>),
    Map(HashMap<String, DAGValue>),
}

impl FlowDAG {
    pub fn from_ast(ast: &Ast) -> Result<Vec<FlowDAG>, CodegenError> {
        let mut dags = Vec::new();

        for stmt in &ast.statements {
            if let Statement::Flow(flow) = stmt {
                dags.push(Self::from_flow_definition(flow)?);
            }
        }

        Ok(dags)
    }

    fn from_flow_definition(flow: &FlowDefinition) -> Result<FlowDAG, CodegenError> {
        let nodes = Vec::new();
        let mut edges = Vec::new();

        for stmt in &flow.body {
            match stmt {
                FlowStatement::Let { name: _name, expression: _expression, .. } => {
                    // Extract node instantiation
                    // TODO: Convert let_stmt to DAGNode
                }
                FlowStatement::Connection(conn) => {
                    // Extract connection
                    edges.push(DAGEdge {
                        source: PortReference {
                            node: conn.source.node.clone(),
                            port: conn.source.port.clone(),
                        },
                        target: PortReference {
                            node: conn.target.node.clone(),
                            port: conn.target.port.clone(),
                        },
                    });
                }
            }
        }

        Ok(FlowDAG {
            name: flow.name.clone(),
            nodes,
            edges,
        })
    }

    pub fn encode_to_protobuf(&self) -> Result<Vec<u8>, CodegenError> {
        // Convert to protobuf FlowDAG and encode
        // TODO: Implement conversion
        Ok(vec![])
    }
}

pub fn extract_node_definitions(ast: &Ast) -> Result<Vec<NodeDefinition>, CodegenError> {
    let mut nodes = Vec::new();

    for stmt in &ast.statements {
        if let Statement::Node(node) = stmt {
            nodes.push(node.clone());
        }
    }

    Ok(nodes)
}

pub fn extract_function_definitions(ast: &Ast) -> Result<Vec<FunctionDefinition>, CodegenError> {
    let mut functions = Vec::new();

    for stmt in &ast.statements {
        if let Statement::Function(func) = stmt {
            functions.push(func.clone());
        }
    }

    Ok(functions)
}
