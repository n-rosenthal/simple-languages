//! Golden outputs: every example of every registered language, in every
//! command, plus its report, must print exactly what it printed before the
//! language-family refactor. Each language is pinned by length and FNV-1a hash
//! of its whole output. To refresh after an *intended* change, run with
//! `GOLDEN_PRINT=1 cargo test --test golden -- --nocapture` and paste the rows.

use simple_languages::backbone::runtime::driver::Command;
use simple_languages::registry;

fn fnv1a(text: &str) -> u64 {
    text.bytes().fold(0xcbf29ce484222325, |h, b| (h ^ b as u64).wrapping_mul(0x100000001b3))
}

fn output_of(name: &str) -> String {
    let mut s = registry::session(name).unwrap();
    s.set_fuel(100);
    let mut out = String::new();
    for c in Command::ALL {
        s.set_mode(c);
        for e in s.examples().iter() {
            out += &format!("== {c:?} {}\n{}\n", e.source, s.submit(e.source).text);
        }
    }
    for e in s.examples().iter() {
        out += &format!("== report {}\n{}\n", e.source, registry::report(name, e.source).unwrap());
    }
    out
}

const GOLDEN: &[(&str, usize, u64)] = &[
    ("arith", 48517, 0xc1f20593dd5f6465),
    ("untyped-arith", 53224, 0xdaa58bfa8c0bb1a7),
    ("typed-arith", 60090, 0xf946dca56167598d),
    ("arith-extensions", 351255, 0xd93541a53dca7bb2),
    ("arith-extensions-rtl", 377593, 0xcf5fc2daf0881405),
    ("arith-extensions-mixed", 369664, 0xdba8dc59650a4fc9),
    ("lambda", 422152, 0x1eda902233d3829c),
    ("lambda-rtl", 578047, 0x26f5fd44312f27cb),
    ("lambda-name", 166556, 0x1777033a570ee465),
    ("lambda-normal", 317541, 0x1066082fba75bfb4),
    ("stlc", 293855, 0xf3c8e1121ca4cd90),
    ("stlc-rtl", 304446, 0x634081030c08b80a),
    ("system-f", 287386, 0x3e39b03a84ee85ce),
    ("f-sub", 193967, 0xa91c8523fe10af35),
    ("f-omega", 116281, 0x2388726580d0fa1a),
    ("f-sub-omega", 138677, 0xc7c34cdfdc2963bf),
    ("stlc-ext", 755027, 0x109e989a018e89cf),
    ("nameless", 172159, 0x9e6374b7658a7115),
    ("nameless-name", 58480, 0x5372ef89826fd3a3),
    ("nameless-normal", 58588, 0xbb4bd32750a1da3b),
];

#[test]
fn every_language_prints_what_it_printed_before() {
    let mut actual = Vec::new();
    for name in registry::names() {
        let out = output_of(name);
        actual.push((name.to_string(), out.len(), fnv1a(&out)));
    }
    if std::env::var("GOLDEN_PRINT").is_ok() {
        for (n, l, h) in &actual {
            println!("    ({n:?}, {l}, {h:#018x}),");
        }
    }
    let expected: Vec<_> = GOLDEN.iter().map(|(n, l, h)| (n.to_string(), *l, *h)).collect();
    assert_eq!(actual, expected);
}
