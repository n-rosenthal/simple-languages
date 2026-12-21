pub mod ast;
pub mod check;
pub mod emit;
pub mod lexer;
pub mod parse;

/// Parse, check and emit Rust for one fragment spec. `resolve` maps a required fragment name to its source.
pub fn generate(src: &str, resolve: &dyn Fn(&str) -> Option<String>) -> Result<String, Vec<String>> {
    let frag = parse::parse_fragment_with(src, resolve).map_err(|e| vec![e])?;
    let errs = check::check(&frag);
    if !errs.is_empty() {
        return Err(errs);
    }
    emit::emit_rust(&frag).map_err(|e| vec![e])
}
