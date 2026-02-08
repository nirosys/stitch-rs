/// Determines whether input is complete or needs continuation.
#[derive(Debug, PartialEq)]
pub enum InputState {
    /// Input is complete and ready to parse
    Complete,
    /// Input is incomplete (unbalanced delimiters) and needs more lines
    Incomplete,
}

/// Check if the input has balanced delimiters.
///
/// This is a simple heuristic that counts opening/closing delimiters
/// while tracking whether we're inside a string literal. It catches
/// most incomplete cases without needing to parse.
///
/// Returns:
/// - `InputState::Incomplete` if there are unbalanced delimiters
/// - `InputState::Complete` if all delimiters are balanced
pub fn check_input_completeness(input: &str) -> InputState {
    let mut brace_count = 0;
    let mut bracket_count = 0;
    let mut paren_count = 0;
    let mut in_string = false;
    let mut escape_next = false;

    for ch in input.chars() {
        if escape_next {
            escape_next = false;
            continue;
        }

        if in_string {
            match ch {
                '\\' => escape_next = true,
                '"' => in_string = false,
                _ => {}
            }
        } else {
            match ch {
                '"' => in_string = true,
                '{' => brace_count += 1,
                '}' => brace_count -= 1,
                '[' => bracket_count += 1,
                ']' => bracket_count -= 1,
                '(' => paren_count += 1,
                ')' => paren_count -= 1,
                _ => {}
            }
        }
    }

    // Input is incomplete if any delimiter count is positive
    // (we have unclosed opening delimiters)
    if brace_count > 0 || bracket_count > 0 || paren_count > 0 {
        InputState::Incomplete
    } else {
        InputState::Complete
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_empty_input() {
        assert_eq!(check_input_completeness(""), InputState::Complete);
    }

    #[test]
    fn test_simple_complete_statement() {
        assert_eq!(
            check_input_completeness("let x = 1"),
            InputState::Complete
        );
    }

    #[test]
    fn test_balanced_braces() {
        assert_eq!(
            check_input_completeness("let x = { 1 }"),
            InputState::Complete
        );
    }

    #[test]
    fn test_balanced_brackets() {
        assert_eq!(
            check_input_completeness("let x = [1, 2, 3]"),
            InputState::Complete
        );
    }

    #[test]
    fn test_balanced_parens() {
        assert_eq!(
            check_input_completeness("let x = (1 + 2)"),
            InputState::Complete
        );
    }

    #[test]
    fn test_unbalanced_opening_brace() {
        assert_eq!(
            check_input_completeness("let x = {"),
            InputState::Incomplete
        );
    }

    #[test]
    fn test_unbalanced_opening_bracket() {
        assert_eq!(
            check_input_completeness("let x = ["),
            InputState::Incomplete
        );
    }

    #[test]
    fn test_unbalanced_opening_paren() {
        assert_eq!(
            check_input_completeness("let x = ("),
            InputState::Incomplete
        );
    }

    #[test]
    fn test_too_many_closing_braces() {
        // This is actually complete (balanced = 0), parser will catch the error
        assert_eq!(
            check_input_completeness("let x = }"),
            InputState::Complete
        );
    }

    #[test]
    fn test_string_with_delimiters() {
        assert_eq!(
            check_input_completeness(r#"let x = "hello { world }""#),
            InputState::Complete
        );
    }

    #[test]
    fn test_string_with_escaped_quote() {
        assert_eq!(
            check_input_completeness(r#"let x = "say \"hi\"""#),
            InputState::Complete
        );
    }

    #[test]
    fn test_unclosed_string() {
        // Unclosed string doesn't affect delimiter count
        assert_eq!(
            check_input_completeness(r#"let x = "hello"#),
            InputState::Complete
        );
    }

    #[test]
    fn test_nested_braces() {
        assert_eq!(
            check_input_completeness("let x = { { 1 } }"),
            InputState::Complete
        );
    }

    #[test]
    fn test_nested_incomplete_braces() {
        assert_eq!(
            check_input_completeness("let x = { {"),
            InputState::Incomplete
        );
    }

    #[test]
    fn test_mixed_delimiters_complete() {
        assert_eq!(
            check_input_completeness("let x = { [1, (2 + 3)] }"),
            InputState::Complete
        );
    }

    #[test]
    fn test_mixed_delimiters_incomplete() {
        assert_eq!(
            check_input_completeness("let x = { [1, (2 + 3)"),
            InputState::Incomplete
        );
    }

    #[test]
    fn test_multiline_node_incomplete() {
        let input = "node Add(a: Int, b: Int) -> (sum: Int) {";
        assert_eq!(check_input_completeness(input), InputState::Incomplete);
    }

    #[test]
    fn test_multiline_node_complete() {
        let input = "node Add(a: Int, b: Int) -> (sum: Int) {\n  sum = a + b\n}";
        assert_eq!(check_input_completeness(input), InputState::Complete);
    }

    #[test]
    fn test_multiline_flow_incomplete() {
        let input = "flow main {\n  let reader = Reader{";
        assert_eq!(check_input_completeness(input), InputState::Incomplete);
    }

    #[test]
    fn test_string_with_backslash_at_end() {
        // Backslash before quote escapes the quote
        assert_eq!(
            check_input_completeness(r#"let x = "test\"#),
            InputState::Complete
        );
    }

    #[test]
    fn test_multiple_strings() {
        assert_eq!(
            check_input_completeness(r#"let x = "hello" let y = "world""#),
            InputState::Complete
        );
    }

    #[test]
    fn test_delimiter_after_string() {
        assert_eq!(
            check_input_completeness(r#"let x = "hello" {"#),
            InputState::Incomplete
        );
    }
}
