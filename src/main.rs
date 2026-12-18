use simple_languages::backbone::runtime::language::Language;
use simple_languages::backbone::semantics::run;
use simple_languages::languages::lambda::stlc::language::Stlc;

fn main() {
    let source = std::env::args().nth(1).unwrap_or_else(|| {
        eprintln!("usage: simple-languages <source>");
        std::process::exit(2);
    });

    let term = <Stlc as Language>::parse(&source).unwrap_or_else(|e| {
        eprintln!("parse error: {e}");
        std::process::exit(1);
    });

    // `Stlc::Small` is ambiguous: `Small` could be an associated type of
    // `Language`, `Step`, or anything else in scope. Fully qualify it.
    let trace = run::<<Stlc as Language>::Small>(term);
    println!("{:#?}", trace);
}
