use std::process::exit;

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let (spec, out) = match args.as_slice() {
        [s] => (s.clone(), None),
        [s, flag, o] if flag == "-o" => (s.clone(), Some(o.clone())),
        _ => {
            eprintln!("usage: specgen <fragment.spec> [-o out.rs]");
            exit(2);
        }
    };
    let src = std::fs::read_to_string(&spec).unwrap_or_else(|e| {
        eprintln!("cannot read {spec}: {e}");
        exit(2)
    });
    let dir = std::path::Path::new(&spec).parent().unwrap_or(std::path::Path::new(".")).to_path_buf();
    let resolve = move |name: &str| std::fs::read_to_string(dir.join(format!("{name}.spec"))).ok();
    match specgen::generate(&src, &resolve) {
        Ok(code) => match out {
            Some(o) => std::fs::write(&o, code).expect("write output"),
            None => print!("{code}"),
        },
        Err(errs) => {
            for e in errs {
                eprintln!("{spec}: {e}");
            }
            exit(1);
        }
    }
}
