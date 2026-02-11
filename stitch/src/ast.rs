//! AST node types for stitch programs.

use crate::span::SimpleSpan;

/// A port reference: node or node:port
#[derive(Debug, PartialEq, Clone)]
pub struct PortRef {
    pub node: String,
    pub port: Option<String>,
    pub span: SimpleSpan,
}

/// A type annotation: Type
#[derive(Debug, PartialEq, Clone)]
pub struct TypeAnnotation {
    pub name: String,
    pub span: SimpleSpan,
}

/// A typed parameter in node definition: name: Type
#[derive(Debug, PartialEq, Clone)]
pub struct TypedParameter {
    pub name: String,
    pub type_annotation: TypeAnnotation,
    pub span: SimpleSpan,
}

/// A connection: source -> target
#[derive(Debug, PartialEq, Clone)]
pub struct Connection {
    pub source: PortRef,
    pub target: PortRef,
    pub span: SimpleSpan,
}

/// A property in node instantiation: name = value
#[derive(Debug, PartialEq, Clone)]
pub struct NodeProperty {
    pub name: String,
    pub value: Expression,
    pub span: SimpleSpan,
}

/// Pattern for foreach loop variable binding
#[derive(Debug, PartialEq, Clone)]
pub enum ForEachPattern {
    /// Single variable binding: foreach x in ...
    Single {
        name: String,
        span: SimpleSpan,
    },
    /// Tuple binding: foreach (a, b) in ...
    Tuple {
        names: Vec<String>,
        span: SimpleSpan,
    },
}

/// Statements within a flow body
#[derive(Debug, PartialEq, Clone)]
pub enum FlowStatement {
    Let {
        name: String,
        type_annotation: Option<TypeAnnotation>,
        expression: Expression,
    },
    Connection(Connection),
}

/// A flow definition
#[derive(Debug, PartialEq, Clone)]
pub struct FlowDefinition {
    pub name: String,
    pub body: Vec<FlowStatement>,
    pub span: SimpleSpan,
}

/// A node definition
#[derive(Debug, PartialEq, Clone)]
pub struct NodeDefinition {
    pub name: String,
    pub inputs: Vec<TypedParameter>,
    pub outputs: Vec<TypedParameter>,
    pub body: Vec<Statement>,
    pub span: SimpleSpan,
}

/// Function body: either a single expression or a block of statements
#[derive(Debug, PartialEq, Clone)]
pub enum FunctionBody {
    Expression(Box<Expression>),
    Block(Vec<Statement>),
}

/// A function definition
#[derive(Debug, PartialEq, Clone)]
pub struct FunctionDefinition {
    pub name: String,
    pub parameters: Vec<TypedParameter>,
    pub return_types: Vec<TypedParameter>,
    pub body: FunctionBody,
    pub span: SimpleSpan,
}

#[derive(Default, Debug)]
pub struct Ast {
    pub statements: Vec<Statement>,
}

#[derive(Debug, PartialEq, Clone)]
pub enum Statement {
    Let {
        name: String,
        type_annotation: Option<TypeAnnotation>,
        expression: Expression,
    },

    /// Expression used as a statement (e.g., standalone if, function call)
    Expression { expression: Expression },

    /// Flow definition
    Flow(FlowDefinition),

    /// Node definition
    Node(NodeDefinition),

    /// Function definition
    Function(FunctionDefinition),
}

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum BinOp {
    // Arithmetic
    Add,
    Sub,
    Mul,
    Div,
    Mod,

    // Comparison
    Eq,
    NotEq,
    Less,
    LessEq,
    Great,
    GreatEq,

    // Logical
    And,
    Or,

    // Assignment
    Assign,
}

impl std::fmt::Display for BinOp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            BinOp::Add => write!(f, "+"),
            BinOp::Sub => write!(f, "-"),
            BinOp::Mul => write!(f, "*"),
            BinOp::Div => write!(f, "/"),
            BinOp::Mod => write!(f, "%"),
            BinOp::Eq => write!(f, "=="),
            BinOp::NotEq => write!(f, "!="),
            BinOp::Less => write!(f, "<"),
            BinOp::LessEq => write!(f, "<="),
            BinOp::Great => write!(f, ">"),
            BinOp::GreatEq => write!(f, ">="),
            BinOp::And => write!(f, "and"),
            BinOp::Or => write!(f, "or"),
            BinOp::Assign => write!(f, "="),
        }
    }
}

#[derive(Debug, PartialEq, Clone)]
pub enum Expression {
    Identifier {
        name: String,
        span: SimpleSpan,
    },

    StringLiteral {
        value: String,
        span: SimpleSpan,
    },
    IntLiteral {
        value: i32,
        span: SimpleSpan,
    },
    BooleanLiteral {
        value: bool,
        span: SimpleSpan,
    },

    /// List literal: [expr, expr, ...]
    ListLiteral {
        elements: Vec<Expression>,
        span: SimpleSpan,
    },

    /// Unary negation: -expr
    Negation {
        exp: Box<Expression>,
        span: SimpleSpan,
    },

    /// Logical not: !expr
    Not {
        exp: Box<Expression>,
        span: SimpleSpan,
    },

    /// Binary operation: left op right
    BinaryOp {
        op: BinOp,
        left: Box<Expression>,
        right: Box<Expression>,
        span: SimpleSpan,
    },

    /// Block expression: { stmt; stmt; expr }
    /// Evaluates to the final expression, or unit if empty
    Block {
        statements: Vec<Statement>,
        value: Option<Box<Expression>>,
        span: SimpleSpan,
    },

    /// If expression: if cond { ... } else { ... }
    If {
        condition: Box<Expression>,
        then_branch: Box<Expression>,
        else_branch: Option<Box<Expression>>,
        span: SimpleSpan,
    },

    /// Foreach expression: foreach pattern in iterable { body }
    Foreach {
        pattern: ForEachPattern,
        iterable: Box<Expression>,
        body: Box<Expression>,
        span: SimpleSpan,
    },

    /// Map literal: {"key": expr, ...}
    MapLiteral {
        entries: Vec<(String, Expression)>,
        span: SimpleSpan,
    },

    /// Index/subscript access: expr[expr]
    Index {
        object: Box<Expression>,
        index: Box<Expression>,
        span: SimpleSpan,
    },

    /// Node instantiation: NodeType{} or NodeType { prop = value; ... }
    NodeInstantiation {
        node_type: String,
        properties: Vec<NodeProperty>,
        span: SimpleSpan,
    },

    /// Lambda expression: fn(params): expr or fn(params) -> (returns) { body }
    Lambda {
        parameters: Vec<TypedParameter>,
        return_types: Vec<TypedParameter>,
        body: FunctionBody,
        span: SimpleSpan,
    },

    /// Function call: func(arg1, arg2, ...)
    Call {
        function: Box<Expression>,
        arguments: Vec<Expression>,
        span: SimpleSpan,
    },
}

impl Expression {
    /// Get the span of this expression.
    pub fn span(&self) -> SimpleSpan {
        match self {
            Expression::Identifier { span, .. } => *span,
            Expression::StringLiteral { span, .. } => *span,
            Expression::IntLiteral { span, .. } => *span,
            Expression::BooleanLiteral { span, .. } => *span,
            Expression::ListLiteral { span, .. } => *span,
            Expression::Negation { span, .. } => *span,
            Expression::Not { span, .. } => *span,
            Expression::BinaryOp { span, .. } => *span,
            Expression::Block { span, .. } => *span,
            Expression::If { span, .. } => *span,
            Expression::Foreach { span, .. } => *span,
            Expression::MapLiteral { span, .. } => *span,
            Expression::Index { span, .. } => *span,
            Expression::NodeInstantiation { span, .. } => *span,
            Expression::Lambda { span, .. } => *span,
            Expression::Call { span, .. } => *span,
        }
    }
}
