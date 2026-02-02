//! Span types for source location tracking.

pub use chumsky::span::SimpleSpan;

/// A value paired with its span in the source.
pub type Spanned<T> = (T, SimpleSpan);
