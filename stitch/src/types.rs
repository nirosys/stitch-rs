//! Type system for Stitch.
//!
//! This module defines the internal type representation used by the type checker.
//! Types include primitives (integers, floats, booleans, strings), generic collections
//! (List<T>, Map<V>), functions, and nodes.

use crate::ast::TypeAnnotation;
use crate::span::SimpleSpan;
use std::fmt;

/// Unique identifier for type variables used in type inference.
pub type TypeVarId = u32;

/// Internal representation of types in the Stitch type system.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Type {
    // Primitive integer types
    I8,
    I16,
    I32,
    I64,

    // Primitive unsigned integer types
    U8,
    U16,
    U32,
    U64,

    // Primitive floating-point types
    F16,
    F32,
    F64,

    // Boolean type
    Bool,

    // String type
    String,

    // Unit type (for statements with no value)
    Unit,

    // Generic list type: List<T>
    List(Box<Type>),

    // Generic map type: Map<String, V> (keys are always strings)
    Map(Box<Type>),

    // Function type with parameters and return types
    Function {
        params: Vec<Type>,
        returns: Vec<Type>,
    },

    // Node type with inputs and outputs
    Node {
        name: String,
        inputs: Vec<Type>,
        outputs: Vec<Type>,
    },

    // Type variable for type inference
    Variable(TypeVarId),

    // Unknown type (used for error recovery)
    Unknown,
}

impl Type {
    /// Convert an AST type annotation to an internal Type.
    ///
    /// Handles primitive types and generic syntax like "List<i32>", "Map<String>".
    pub fn from_annotation(annot: &TypeAnnotation) -> Result<Type, TypeError> {
        let name = &annot.name;

        // Check for generic types (e.g., "List<i32>", "Map<String>")
        if let Some(open_bracket) = name.find('<') {
            let close_bracket = name.rfind('>').ok_or_else(|| TypeError::InvalidType {
                name: name.clone(),
                span: annot.span,
            })?;

            let base = &name[..open_bracket];
            let inner = &name[open_bracket + 1..close_bracket];

            match base {
                "List" => {
                    let inner_type = Self::from_type_name(inner, annot.span)?;
                    Ok(Type::List(Box::new(inner_type)))
                }
                "Map" => {
                    let value_type = Self::from_type_name(inner, annot.span)?;
                    Ok(Type::Map(Box::new(value_type)))
                }
                _ => Err(TypeError::InvalidType {
                    name: name.clone(),
                    span: annot.span,
                }),
            }
        } else {
            // Simple type name
            Self::from_type_name(name, annot.span)
        }
    }

    /// Convert a type name string to a Type.
    fn from_type_name(name: &str, span: SimpleSpan) -> Result<Type, TypeError> {
        match name {
            // Integer types
            "i8" => Ok(Type::I8),
            "i16" => Ok(Type::I16),
            "i32" => Ok(Type::I32),
            "i64" => Ok(Type::I64),

            // Unsigned integer types
            "u8" => Ok(Type::U8),
            "u16" => Ok(Type::U16),
            "u32" => Ok(Type::U32),
            "u64" => Ok(Type::U64),

            // Float types
            "f16" => Ok(Type::F16),
            "f32" => Ok(Type::F32),
            "f64" => Ok(Type::F64),

            // Boolean
            "bool" => Ok(Type::Bool),

            // String
            "string" => Ok(Type::String),

            // Unit (rarely used in annotations, but supported)
            "unit" | "()" => Ok(Type::Unit),

            _ => Err(TypeError::InvalidType {
                name: name.to_string(),
                span,
            }),
        }
    }

    /// Check if this is a numeric type.
    pub fn is_numeric(&self) -> bool {
        matches!(
            self,
            Type::I8 | Type::I16 | Type::I32 | Type::I64
                | Type::U8 | Type::U16 | Type::U32 | Type::U64
                | Type::F16 | Type::F32 | Type::F64
        )
    }

    /// Check if this is an integer type.
    pub fn is_integer(&self) -> bool {
        matches!(
            self,
            Type::I8 | Type::I16 | Type::I32 | Type::I64
                | Type::U8 | Type::U16 | Type::U32 | Type::U64
        )
    }

    /// Check if this is a float type.
    pub fn is_float(&self) -> bool {
        matches!(self, Type::F16 | Type::F32 | Type::F64)
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Type::I8 => write!(f, "i8"),
            Type::I16 => write!(f, "i16"),
            Type::I32 => write!(f, "i32"),
            Type::I64 => write!(f, "i64"),
            Type::U8 => write!(f, "u8"),
            Type::U16 => write!(f, "u16"),
            Type::U32 => write!(f, "u32"),
            Type::U64 => write!(f, "u64"),
            Type::F16 => write!(f, "f16"),
            Type::F32 => write!(f, "f32"),
            Type::F64 => write!(f, "f64"),
            Type::Bool => write!(f, "bool"),
            Type::String => write!(f, "string"),
            Type::Unit => write!(f, "()"),
            Type::List(inner) => write!(f, "List<{}>", inner),
            Type::Map(value) => write!(f, "Map<{}>", value),
            Type::Function { params, returns } => {
                write!(f, "fn(")?;
                for (i, param) in params.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{}", param)?;
                }
                write!(f, ")")?;
                if !returns.is_empty() {
                    write!(f, " -> (")?;
                    for (i, ret) in returns.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{}", ret)?;
                    }
                    write!(f, ")")?;
                }
                Ok(())
            }
            Type::Node { name, .. } => write!(f, "Node<{}>", name),
            Type::Variable(id) => write!(f, "T{}", id),
            Type::Unknown => write!(f, "?"),
        }
    }
}

/// Errors that can occur during type checking.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeError {
    /// Invalid type name in annotation
    InvalidType {
        name: String,
        span: SimpleSpan,
    },

    /// Type mismatch between expected and found types
    TypeMismatch {
        expected: Type,
        found: Type,
        span: SimpleSpan,
    },

    /// Undefined variable reference
    UndefinedVariable {
        name: String,
        span: SimpleSpan,
    },

    /// Undefined function reference
    UndefinedFunction {
        name: String,
        span: SimpleSpan,
    },

    /// Undefined node reference
    UndefinedNode {
        name: String,
        span: SimpleSpan,
    },

    /// Function call with wrong number of arguments
    ArityMismatch {
        expected: usize,
        found: usize,
        span: SimpleSpan,
    },

    /// Invalid binary operation for given types
    InvalidBinaryOp {
        op: crate::ast::BinOp,
        left: Type,
        right: Type,
        span: SimpleSpan,
    },

    /// Invalid unary operation for given type
    InvalidUnaryOp {
        op: String,
        operand: Type,
        span: SimpleSpan,
    },

    /// Index operation on non-indexable type
    InvalidIndexOp {
        object: Type,
        span: SimpleSpan,
    },

    /// Invalid index type (e.g., indexing list with string)
    InvalidIndexType {
        expected: Type,
        found: Type,
        span: SimpleSpan,
    },

    /// Heterogeneous list (elements have different types)
    HeterogeneousList {
        expected: Type,
        found: Type,
        span: SimpleSpan,
    },

    /// Heterogeneous map (values have different types)
    HeterogeneousMap {
        expected: Type,
        found: Type,
        span: SimpleSpan,
    },

    /// If branches have different types
    BranchTypeMismatch {
        then_type: Type,
        else_type: Type,
        span: SimpleSpan,
    },

    /// Non-boolean condition in if expression
    NonBooleanCondition {
        found: Type,
        span: SimpleSpan,
    },
}
