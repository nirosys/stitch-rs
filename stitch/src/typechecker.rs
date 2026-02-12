//! Type checker for Stitch programs.
//!
//! This module implements a complete type checking pass that runs after parsing.
//! It performs type inference for expressions, checks type annotations, and builds
//! a typed AST with type information attached to each node.

use crate::ast::{Ast, BinOp, Expression, FlowDefinition, FunctionBody, FunctionDefinition, NodeDefinition, Statement};
use crate::span::SimpleSpan;
use crate::types::{Type, TypeError, TypeVarId};
use std::collections::HashMap;

/// Type environment managing variable bindings and scopes.
#[derive(Debug, Clone)]
struct TypeEnvironment {
    /// Stack of nested scopes (each scope maps variable names to types)
    scopes: Vec<HashMap<String, Type>>,

    /// Global function definitions
    functions: HashMap<String, Type>,

    /// Global node definitions
    nodes: HashMap<String, Type>,

    /// Counter for generating fresh type variables
    next_type_var: TypeVarId,
}

impl TypeEnvironment {
    fn new() -> Self {
        Self {
            scopes: vec![HashMap::new()], // Start with global scope
            functions: HashMap::new(),
            nodes: HashMap::new(),
            next_type_var: 0,
        }
    }

    /// Enter a new lexical scope (e.g., function body, block)
    fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }

    /// Exit the current lexical scope
    fn pop_scope(&mut self) {
        self.scopes.pop();
        assert!(!self.scopes.is_empty(), "Cannot pop global scope");
    }

    /// Look up a variable in the environment (searches from innermost to outermost scope)
    fn lookup(&self, name: &str) -> Option<&Type> {
        for scope in self.scopes.iter().rev() {
            if let Some(ty) = scope.get(name) {
                return Some(ty);
            }
        }
        None
    }

    /// Define a variable in the current scope
    fn define(&mut self, name: String, ty: Type) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name, ty);
        }
    }

    /// Generate a fresh type variable for inference
    fn fresh_type_var(&mut self) -> Type {
        let id = self.next_type_var;
        self.next_type_var += 1;
        Type::Variable(id)
    }

    /// Register a function definition
    fn register_function(&mut self, name: String, ty: Type) {
        self.functions.insert(name, ty);
    }

    /// Register a node definition
    fn register_node(&mut self, name: String, ty: Type) {
        self.nodes.insert(name, ty);
    }

    /// Look up a function type
    fn lookup_function(&self, name: &str) -> Option<&Type> {
        self.functions.get(name)
    }

    /// Look up a node type
    fn lookup_node(&self, name: &str) -> Option<&Type> {
        self.nodes.get(name)
    }
}

/// Main type checker structure
pub struct TypeChecker {
    env: TypeEnvironment,
    errors: Vec<TypeError>,
}

impl TypeChecker {
    pub fn new() -> Self {
        Self {
            env: TypeEnvironment::new(),
            errors: Vec::new(),
        }
    }

    /// Type check an entire AST
    pub fn check_ast(&mut self, ast: &Ast) -> Result<TypedAst, Vec<TypeError>> {
        // Pass 1: Register all function and node definitions
        for stmt in &ast.statements {
            match stmt {
                Statement::Function(f) => {
                    if let Err(e) = self.register_function(f) {
                        self.errors.push(e);
                    }
                }
                Statement::Node(n) => {
                    if let Err(e) = self.register_node(n) {
                        self.errors.push(e);
                    }
                }
                _ => {}
            }
        }

        // Pass 2: Type check all statements
        let mut typed_stmts = Vec::new();
        for stmt in &ast.statements {
            match self.check_statement(stmt) {
                Ok(typed) => typed_stmts.push(typed),
                Err(e) => self.errors.push(e),
            }
        }

        if self.errors.is_empty() {
            Ok(TypedAst {
                statements: typed_stmts,
            })
        } else {
            Err(std::mem::take(&mut self.errors))
        }
    }

    /// Register a function definition in the environment
    fn register_function(&mut self, func: &FunctionDefinition) -> Result<(), TypeError> {
        let param_types: Result<Vec<Type>, TypeError> = func
            .parameters
            .iter()
            .map(|p| Type::from_annotation(&p.type_annotation))
            .collect();

        let return_types: Result<Vec<Type>, TypeError> = func
            .return_types
            .iter()
            .map(|p| Type::from_annotation(&p.type_annotation))
            .collect();

        let func_type = Type::Function {
            params: param_types?,
            returns: return_types?,
        };

        self.env.register_function(func.name.clone(), func_type);
        Ok(())
    }

    /// Register a node definition in the environment
    fn register_node(&mut self, node: &NodeDefinition) -> Result<(), TypeError> {
        let input_types: Result<Vec<Type>, TypeError> = node
            .inputs
            .iter()
            .map(|p| Type::from_annotation(&p.type_annotation))
            .collect();

        let output_types: Result<Vec<Type>, TypeError> = node
            .outputs
            .iter()
            .map(|p| Type::from_annotation(&p.type_annotation))
            .collect();

        let node_type = Type::Node {
            name: node.name.clone(),
            inputs: input_types?,
            outputs: output_types?,
        };

        self.env.register_node(node.name.clone(), node_type);
        Ok(())
    }

    /// Type check a statement
    fn check_statement(&mut self, stmt: &Statement) -> Result<TypedStatement, TypeError> {
        match stmt {
            Statement::Let {
                name,
                type_annotation,
                expression,
            } => {
                // Infer expression type
                let typed_expr = self.check_expression(expression)?;

                // If annotation present, unify with inferred type
                let final_type = if let Some(annot) = type_annotation {
                    let annotated_type = Type::from_annotation(annot)?;
                    if typed_expr.ty != annotated_type {
                        return Err(TypeError::TypeMismatch {
                            expected: annotated_type,
                            found: typed_expr.ty.clone(),
                            span: expression.span(),
                        });
                    }
                    annotated_type
                } else {
                    typed_expr.ty.clone()
                };

                // Bind variable in environment
                self.env.define(name.clone(), final_type.clone());

                Ok(TypedStatement::Let {
                    name: name.clone(),
                    ty: final_type,
                    expression: typed_expr,
                })
            }

            Statement::Expression { expression } => {
                let typed_expr = self.check_expression(expression)?;
                Ok(TypedStatement::Expression {
                    expression: typed_expr,
                })
            }

            Statement::Function(func) => {
                // Type check function body
                self.check_function(func)?;
                Ok(TypedStatement::Function(func.clone()))
            }

            Statement::Node(node) => {
                // Type check node body
                self.check_node(node)?;
                Ok(TypedStatement::Node(node.clone()))
            }

            Statement::Flow(flow) => {
                // For now, flows are pass-through (no body type checking yet)
                Ok(TypedStatement::Flow(flow.clone()))
            }
        }
    }

    /// Type check a function definition body
    fn check_function(&mut self, func: &FunctionDefinition) -> Result<(), TypeError> {
        // Enter new scope for function parameters
        self.env.push_scope();

        // Bind parameters
        for param in &func.parameters {
            let ty = Type::from_annotation(&param.type_annotation)?;
            self.env.define(param.name.clone(), ty);
        }

        // Type check body
        let body_type = match &func.body {
            FunctionBody::Expression(expr) => self.check_expression(expr)?.ty,
            FunctionBody::Block(stmts) => {
                let mut last_type = Type::Unit;
                for stmt in stmts {
                    let typed_stmt = self.check_statement(stmt)?;
                    if let TypedStatement::Expression { expression } = typed_stmt {
                        last_type = expression.ty;
                    }
                }
                last_type
            }
        };

        // Check return type matches
        if !func.return_types.is_empty() {
            let expected_return = Type::from_annotation(&func.return_types[0].type_annotation)?;
            if body_type != expected_return {
                self.errors.push(TypeError::TypeMismatch {
                    expected: expected_return,
                    found: body_type,
                    span: func.span,
                });
            }
        }

        self.env.pop_scope();
        Ok(())
    }

    /// Type check a node definition body
    fn check_node(&mut self, node: &NodeDefinition) -> Result<(), TypeError> {
        // Enter new scope for node inputs
        self.env.push_scope();

        // Bind inputs
        for input in &node.inputs {
            let ty = Type::from_annotation(&input.type_annotation)?;
            self.env.define(input.name.clone(), ty);
        }

        // Bind outputs
        for output in &node.outputs {
            let ty = Type::from_annotation(&output.type_annotation)?;
            self.env.define(output.name.clone(), ty);
        }

        // Type check body statements
        for stmt in &node.body {
            self.check_statement(stmt)?;
        }

        self.env.pop_scope();
        Ok(())
    }

    /// Type check an expression and return its inferred type
    fn check_expression(&mut self, expr: &Expression) -> Result<TypedExpression, TypeError> {
        let (ty, span) = match expr {
            // Literals
            Expression::IntLiteral { span, .. } => (Type::I32, *span),
            Expression::StringLiteral { span, .. } => (Type::String, *span),
            Expression::BooleanLiteral { span, .. } => (Type::Bool, *span),

            // Variables
            Expression::Identifier { name, span } => {
                let ty = self
                    .env
                    .lookup(name)
                    .ok_or_else(|| TypeError::UndefinedVariable {
                        name: name.clone(),
                        span: *span,
                    })?
                    .clone();
                (ty, *span)
            }

            // List literals
            Expression::ListLiteral { elements, span } => {
                if elements.is_empty() {
                    // Empty list has generic type List<Unknown>
                    (Type::List(Box::new(Type::Unknown)), *span)
                } else {
                    // Check first element type
                    let first_typed = self.check_expression(&elements[0])?;
                    let element_type = first_typed.ty.clone();

                    // Check all other elements match
                    for elem in &elements[1..] {
                        let typed = self.check_expression(elem)?;
                        if typed.ty != element_type {
                            return Err(TypeError::HeterogeneousList {
                                expected: element_type,
                                found: typed.ty,
                                span: elem.span(),
                            });
                        }
                    }

                    (Type::List(Box::new(element_type)), *span)
                }
            }

            // Map literals
            Expression::MapLiteral { entries, span } => {
                if entries.is_empty() {
                    // Empty map has generic type Map<Unknown>
                    (Type::Map(Box::new(Type::Unknown)), *span)
                } else {
                    // Check first value type
                    let first_typed = self.check_expression(&entries[0].1)?;
                    let value_type = first_typed.ty.clone();

                    // Check all other values match
                    for (_key, value) in &entries[1..] {
                        let typed = self.check_expression(value)?;
                        if typed.ty != value_type {
                            return Err(TypeError::HeterogeneousMap {
                                expected: value_type,
                                found: typed.ty,
                                span: value.span(),
                            });
                        }
                    }

                    (Type::Map(Box::new(value_type)), *span)
                }
            }

            // Unary operators
            Expression::Negation { exp, span } => {
                let typed = self.check_expression(exp)?;
                if !typed.ty.is_numeric() {
                    return Err(TypeError::InvalidUnaryOp {
                        op: "-".to_string(),
                        operand: typed.ty,
                        span: *span,
                    });
                }
                (typed.ty, *span)
            }

            Expression::Not { exp, span } => {
                let typed = self.check_expression(exp)?;
                if typed.ty != Type::Bool {
                    return Err(TypeError::InvalidUnaryOp {
                        op: "!".to_string(),
                        operand: typed.ty,
                        span: *span,
                    });
                }
                (Type::Bool, *span)
            }

            // Binary operators
            Expression::BinaryOp {
                op,
                left,
                right,
                span,
            } => {
                let left_typed = self.check_expression(left)?;
                let right_typed = self.check_expression(right)?;

                let result_type = self.check_binary_op(*op, &left_typed.ty, &right_typed.ty, *span)?;
                (result_type, *span)
            }

            // If expressions
            Expression::If {
                condition,
                then_branch,
                else_branch,
                span,
            } => {
                // Condition must be bool
                let cond_typed = self.check_expression(condition)?;
                if cond_typed.ty != Type::Bool {
                    return Err(TypeError::NonBooleanCondition {
                        found: cond_typed.ty,
                        span: condition.span(),
                    });
                }

                // Check then branch
                let then_typed = self.check_expression(then_branch)?;

                // Check else branch (if present, must match then type)
                let result_type = if let Some(else_expr) = else_branch {
                    let else_typed = self.check_expression(else_expr)?;
                    if then_typed.ty != else_typed.ty {
                        return Err(TypeError::BranchTypeMismatch {
                            then_type: then_typed.ty,
                            else_type: else_typed.ty,
                            span: *span,
                        });
                    }
                    then_typed.ty
                } else {
                    // No else branch means result is Unit
                    Type::Unit
                };

                (result_type, *span)
            }

            // Foreach expressions
            Expression::Foreach {
                pattern,
                iterable,
                body,
                span,
            } => {
                use crate::ast::ForEachPattern;

                // Type check iterable
                let iter_typed = self.check_expression(iterable)?;

                // Create new scope for loop body
                self.env.push_scope();

                // Bind pattern variables based on iterable type
                match pattern {
                    ForEachPattern::Single { name, span: pat_span } => {
                        // For single pattern, iterable must be a List
                        match &iter_typed.ty {
                            Type::List(elem_ty) => {
                                self.env.define(name.clone(), elem_ty.as_ref().clone());
                            }
                            _ => {
                                return Err(TypeError::TypeMismatch {
                                    expected: Type::List(Box::new(Type::Unknown)),
                                    found: iter_typed.ty,
                                    span: *pat_span,
                                });
                            }
                        }
                    }
                    ForEachPattern::Tuple { names, span: pat_span } => {
                        // For tuple pattern, iterable must be a Map
                        match &iter_typed.ty {
                            Type::Map(val_ty) => {
                                if names.len() != 2 {
                                    return Err(TypeError::TypeMismatch {
                                        expected: Type::Map(Box::new(Type::Unknown)),
                                        found: iter_typed.ty,
                                        span: *pat_span,
                                    });
                                }
                                // First binding is key (always String)
                                self.env.define(names[0].clone(), Type::String);
                                // Second binding is value
                                self.env.define(names[1].clone(), val_ty.as_ref().clone());
                            }
                            _ => {
                                return Err(TypeError::TypeMismatch {
                                    expected: Type::Map(Box::new(Type::Unknown)),
                                    found: iter_typed.ty,
                                    span: *pat_span,
                                });
                            }
                        }
                    }
                }

                // Type check body
                let _body_typed = self.check_expression(body)?;

                self.env.pop_scope();

                // Foreach evaluates to Unit for now
                (Type::Unit, *span)
            }

            // Block expressions
            Expression::Block {
                statements,
                value,
                span,
            } => {
                self.env.push_scope();

                // Type check statements
                for stmt in statements {
                    self.check_statement(stmt)?;
                }

                // Block evaluates to final expression or Unit
                let result_type = if let Some(val_expr) = value {
                    self.check_expression(val_expr)?.ty
                } else {
                    Type::Unit
                };

                self.env.pop_scope();
                (result_type, *span)
            }

            // Index expressions
            Expression::Index {
                object,
                index,
                span,
            } => {
                let obj_typed = self.check_expression(object)?;
                let idx_typed = self.check_expression(index)?;

                match &obj_typed.ty {
                    Type::List(elem_ty) => {
                        // List indexing requires integer index
                        if !idx_typed.ty.is_integer() {
                            return Err(TypeError::InvalidIndexType {
                                expected: Type::I32,
                                found: idx_typed.ty,
                                span: index.span(),
                            });
                        }
                        (elem_ty.as_ref().clone(), *span)
                    }
                    Type::Map(val_ty) => {
                        // Map indexing requires string key
                        if idx_typed.ty != Type::String {
                            return Err(TypeError::InvalidIndexType {
                                expected: Type::String,
                                found: idx_typed.ty,
                                span: index.span(),
                            });
                        }
                        (val_ty.as_ref().clone(), *span)
                    }
                    _ => {
                        return Err(TypeError::InvalidIndexOp {
                            object: obj_typed.ty,
                            span: object.span(),
                        });
                    }
                }
            }

            // Lambda expressions
            Expression::Lambda {
                parameters,
                return_types,
                body,
                span,
            } => {
                self.env.push_scope();

                // Bind parameters
                let param_types: Result<Vec<Type>, TypeError> = parameters
                    .iter()
                    .map(|p| {
                        let ty = Type::from_annotation(&p.type_annotation)?;
                        self.env.define(p.name.clone(), ty.clone());
                        Ok(ty)
                    })
                    .collect();

                // Type check body
                let body_type = match body {
                    FunctionBody::Expression(expr) => self.check_expression(expr)?.ty,
                    FunctionBody::Block(stmts) => {
                        let mut last_type = Type::Unit;
                        for stmt in stmts {
                            let typed_stmt = self.check_statement(stmt)?;
                            if let TypedStatement::Expression { expression } = typed_stmt {
                                last_type = expression.ty;
                            }
                        }
                        last_type
                    }
                };

                let return_type_vec = if return_types.is_empty() {
                    vec![body_type]
                } else {
                    let ret_types: Result<Vec<Type>, TypeError> = return_types
                        .iter()
                        .map(|p| Type::from_annotation(&p.type_annotation))
                        .collect();
                    ret_types?
                };

                self.env.pop_scope();

                let func_type = Type::Function {
                    params: param_types?,
                    returns: return_type_vec,
                };

                (func_type, *span)
            }

            // Function calls
            Expression::Call {
                function,
                arguments,
                span,
            } => {
                let func_typed = self.check_expression(function)?;

                match &func_typed.ty {
                    Type::Function { params, returns } => {
                        // Check arity
                        if arguments.len() != params.len() {
                            return Err(TypeError::ArityMismatch {
                                expected: params.len(),
                                found: arguments.len(),
                                span: *span,
                            });
                        }

                        // Check argument types
                        for (arg, param_ty) in arguments.iter().zip(params.iter()) {
                            let arg_typed = self.check_expression(arg)?;
                            if &arg_typed.ty != param_ty {
                                return Err(TypeError::TypeMismatch {
                                    expected: param_ty.clone(),
                                    found: arg_typed.ty,
                                    span: arg.span(),
                                });
                            }
                        }

                        // Return type is first return type or Unit
                        let result_type = returns.first().cloned().unwrap_or(Type::Unit);
                        (result_type, *span)
                    }
                    _ => {
                        return Err(TypeError::TypeMismatch {
                            expected: Type::Function {
                                params: vec![],
                                returns: vec![],
                            },
                            found: func_typed.ty,
                            span: function.span(),
                        });
                    }
                }
            }

            // Node instantiation
            Expression::NodeInstantiation {
                node_type,
                span,
                properties: _,
            } => {
                let ty = self
                    .env
                    .lookup_node(node_type)
                    .ok_or_else(|| TypeError::UndefinedNode {
                        name: node_type.clone(),
                        span: *span,
                    })?
                    .clone();
                (ty, *span)
            }
        };

        Ok(TypedExpression {
            expr: expr.clone(),
            ty,
            span,
        })
    }

    /// Type check a binary operation
    fn check_binary_op(
        &self,
        op: BinOp,
        left: &Type,
        right: &Type,
        span: SimpleSpan,
    ) -> Result<Type, TypeError> {
        match op {
            // Arithmetic operators: both operands same numeric type, result is same type
            BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Mod => {
                if left != right || !left.is_numeric() {
                    return Err(TypeError::InvalidBinaryOp {
                        op,
                        left: left.clone(),
                        right: right.clone(),
                        span,
                    });
                }
                Ok(left.clone())
            }

            // Comparison operators: both operands same numeric type, result is bool
            BinOp::Less | BinOp::LessEq | BinOp::Great | BinOp::GreatEq => {
                if left != right || !left.is_numeric() {
                    return Err(TypeError::InvalidBinaryOp {
                        op,
                        left: left.clone(),
                        right: right.clone(),
                        span,
                    });
                }
                Ok(Type::Bool)
            }

            // Equality operators: both operands same type, result is bool
            BinOp::Eq | BinOp::NotEq => {
                if left != right {
                    return Err(TypeError::InvalidBinaryOp {
                        op,
                        left: left.clone(),
                        right: right.clone(),
                        span,
                    });
                }
                Ok(Type::Bool)
            }

            // Logical operators: both operands bool, result is bool
            BinOp::And | BinOp::Or => {
                if left != &Type::Bool || right != &Type::Bool {
                    return Err(TypeError::InvalidBinaryOp {
                        op,
                        left: left.clone(),
                        right: right.clone(),
                        span,
                    });
                }
                Ok(Type::Bool)
            }

            // Assignment: right must match left type, result is Unit
            BinOp::Assign => {
                if left != right {
                    return Err(TypeError::InvalidBinaryOp {
                        op,
                        left: left.clone(),
                        right: right.clone(),
                        span,
                    });
                }
                Ok(Type::Unit)
            }
        }
    }
}

impl Default for TypeChecker {
    fn default() -> Self {
        Self::new()
    }
}

/// A typed AST with type information attached
#[derive(Debug, Clone)]
pub struct TypedAst {
    pub statements: Vec<TypedStatement>,
}

/// A statement with type information
#[derive(Debug, Clone)]
pub enum TypedStatement {
    Let {
        name: String,
        ty: Type,
        expression: TypedExpression,
    },
    Expression {
        expression: TypedExpression,
    },
    Function(FunctionDefinition),
    Node(NodeDefinition),
    Flow(FlowDefinition),
}

/// An expression with its inferred type
#[derive(Debug, Clone)]
pub struct TypedExpression {
    pub expr: Expression,
    pub ty: Type,
    pub span: SimpleSpan,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::parse_tokens_fragment;
    use crate::lexer::tokenize;

    fn typecheck_src(src: &str) -> Result<TypedAst, Vec<TypeError>> {
        let (tokens, _) = tokenize(src);
        let (ast, _) = parse_tokens_fragment(&tokens, src.len());
        let ast = ast.expect("Parse failed");

        let mut checker = TypeChecker::new();
        checker.check_ast(&ast)
    }

    #[test]
    fn test_simple_let() {
        let result = typecheck_src("let x = 42;");
        assert!(result.is_ok());
        let typed = result.unwrap();
        assert_eq!(typed.statements.len(), 1);

        if let TypedStatement::Let { ty, .. } = &typed.statements[0] {
            assert_eq!(ty, &Type::I32);
        } else {
            panic!("Expected Let statement");
        }
    }

    #[test]
    fn test_typed_let() {
        let result = typecheck_src("let x: i32 = 42;");
        assert!(result.is_ok());
    }

    #[test]
    fn test_type_mismatch() {
        let result = typecheck_src("let x: string = 42;");
        assert!(result.is_err());

        if let Err(errors) = result {
            assert_eq!(errors.len(), 1);
            assert!(matches!(errors[0], TypeError::TypeMismatch { .. }));
        }
    }

    #[test]
    fn test_arithmetic() {
        let result = typecheck_src("let x = 1 + 2;");
        assert!(result.is_ok());

        let typed = result.unwrap();
        if let TypedStatement::Let { ty, .. } = &typed.statements[0] {
            assert_eq!(ty, &Type::I32);
        }
    }

    #[test]
    fn test_comparison() {
        let result = typecheck_src("let x = 1 < 2;");
        assert!(result.is_ok());

        let typed = result.unwrap();
        if let TypedStatement::Let { ty, .. } = &typed.statements[0] {
            assert_eq!(ty, &Type::Bool);
        }
    }

    #[test]
    fn test_list_literal() {
        let result = typecheck_src("let x = [1, 2, 3];");
        assert!(result.is_ok());

        let typed = result.unwrap();
        if let TypedStatement::Let { ty, .. } = &typed.statements[0] {
            assert_eq!(ty, &Type::List(Box::new(Type::I32)));
        }
    }

    #[test]
    fn test_heterogeneous_list() {
        let result = typecheck_src(r#"let x = [1, "hello"];"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_undefined_variable() {
        let result = typecheck_src("let x = y;");
        assert!(result.is_err());

        if let Err(errors) = result {
            assert!(matches!(errors[0], TypeError::UndefinedVariable { .. }));
        }
    }
}
