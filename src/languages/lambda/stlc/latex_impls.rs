//! O LaTeX de `Term` e de `Type` vem dos fragmentos e de `types.rs`.

#[cfg(test)]
mod tests {
    use crate::backbone::ToLatex;
    use crate::languages::lambda::stlc::testing::parse;

    #[test]
    fn booleans_and_conditionals() {
        assert_eq!(parse("true").to_latex(), r"\mathsf{true}");
        assert_eq!(
            parse("if a then true else false").to_latex(),
            r"\mathsf{if}\ a\ \mathsf{then}\ \mathsf{true}\ \mathsf{else}\ \mathsf{false}"
        );
    }

    #[test]
    fn types() {
        assert_eq!(parse("λx:Bool->A. x").to_latex(), r"\lambda x{:}\mathsf{Bool} \to \mathsf{A}.\, x");
    }

    #[test]
    fn multi_letter_variables_are_italic_words() {
        assert_eq!(parse("foo_1").to_latex(), r"\mathit{foo\_1}");
    }
}
