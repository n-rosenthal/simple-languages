pub mod ast;
pub mod check;
pub mod emit;
pub mod lexer;
pub mod parse;

/// Parse, check and emit Rust for one fragment spec.
pub fn generate(src: &str) -> Result<String, Vec<String>> {
    let frag = parse::parse_fragment(src).map_err(|e| vec![e])?;
    let errs = check::check(&frag);
    if !errs.is_empty() {
        return Err(errs);
    }
    emit::emit_rust(&frag).map_err(|e| vec![e])
}
