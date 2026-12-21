use crate::ast::*;
use std::collections::HashSet;

/// A nullary constructor that is a value, directly or through a value class (e.g. `0` in `NV`).
pub fn nullary_value(f: &Fragment, p: &Production) -> bool {
    p.params.is_empty()
        && (p.is_value() || f.classes.iter().any(|c| c.value && c.members.iter().any(|(m, a)| *m == p.ctor && a.is_none())))
}

pub fn head(p: &Pat) -> Option<&str> {
    match p {
        Pat::Con(c, _) => Some(c),
        Pat::Var(_) => None,
    }
}

pub fn specificity(p: &Pat) -> usize {
    match p {
        Pat::Var(_) => 0,
        Pat::Con(_, a) => 1 + a.iter().map(specificity).sum::<usize>(),
    }
}

/// `general` matches everything `specific` matches.
pub fn subsumes(general: &Pat, specific: &Pat) -> bool {
    match (general, specific) {
        (Pat::Var(_), _) => true,
        (Pat::Con(a, xs), Pat::Con(b, ys)) => a == b && xs.iter().zip(ys).all(|(x, y)| subsumes(x, y)),
        _ => false,
    }
}

pub fn unifiable(a: &Pat, b: &Pat) -> bool {
    match (a, b) {
        (Pat::Var(_), _) | (_, Pat::Var(_)) => true,
        (Pat::Con(x, xs), Pat::Con(y, ys)) => x == y && xs.iter().zip(ys).all(|(p, q)| unifiable(p, q)),
    }
}

/// Semantic checks; returns every problem found.
pub fn check(f: &Fragment) -> Vec<String> {
    let mut errs = Vec::new();

    // keywords cover every literal token
    for p in &f.prods {
        for it in &p.items {
            if let Item::Tok(t) = it {
                if !f.keywords.contains(t) {
                    errs.push(format!("line {}: token \"{t}\" of `{}` is not a declared keyword", p.line, p.ctor));
                }
            }
        }
        if let Some(Item::Hole(_)) = p.items.first() {
            errs.push(format!("line {}: `{}` starts with a hole (left recursion is not supported yet)", p.line, p.ctor));
        }
    }

    // unique rule names / variants
    let mut seen = HashSet::new();
    for r in &f.rules {
        if !seen.insert(r.name.clone()) {
            errs.push(format!("line {}: duplicate rule `{}`", r.line, r.name));
        }
    }

    // hooks used in `where` exist
    for r in &f.rules {
        for w in &r.wheres {
            if !f.hooks.iter().any(|h| h.name == w.hook) {
                errs.push(format!("line {}: rule `{}` uses undeclared hook `{}`", r.line, r.name, w.hook));
            }
        }
    }
    for h in &f.hooks {
        if h.default != "equal" {
            errs.push(format!("hook `{}`: only `default equal` is supported", h.name));
        }
    }

    // classes refer to own constructors and classes; class variables name a class
    for c in &f.classes {
        for (m, arg) in &c.members {
            match f.prod(m) {
                None => errs.push(format!("class `{}`: unknown constructor `{m}`", c.name)),
                Some(p) if p.params.len() != arg.iter().count() => {
                    errs.push(format!("class `{}`: `{m}` has {} parameters, the class gives {}", c.name, p.params.len(), arg.iter().count()))
                }
                _ => {}
            }
            if let Some(a) = arg {
                if f.class(a).is_none() {
                    errs.push(format!("class `{}`: unknown class `{a}`", c.name));
                }
            }
        }
    }
    for v in &f.vars {
        if let Some(c) = &v.class {
            if f.class(c).is_none() {
                errs.push(format!("variable class `{c}` is not declared"));
            }
        }
    }

    // rules define only the fragment's own constructors
    for r in &f.rules {
        match head(&r.conclusion.lhs) {
            Some(c) if f.prod(c).is_none() => {
                errs.push(format!("line {}: rule `{}` defines behaviour of imported constructor `{c}`", r.line, r.name))
            }
            None => errs.push(format!("line {}: rule `{}` has a variable as its left-hand side", r.line, r.name)),
            _ => {}
        }
    }

    // values have no step rule; every Term constructor has the rules it needs
    let by = |k: JKind, c: &str| -> Vec<&Rule> {
        f.rules.iter().filter(|r| r.conclusion.kind == k && head(&r.conclusion.lhs) == Some(c)).collect()
    };
    for p in f.prods_of(Sort::Term) {
        if p.is_value() || nullary_value(f, p) {
            for r in by(JKind::Step, &p.ctor) {
                errs.push(format!("line {}: `{}` is a value but rule `{}` reduces it", r.line, p.ctor, r.name));
            }
            if !by(JKind::Eval, &p.ctor).is_empty() {
                errs.push(format!("`{}` is a value: its big-step case is the backbone's B-Value, not a local rule", p.ctor));
            }
        } else if !nullary_value(f, p) && by(JKind::Eval, &p.ctor).is_empty() {
            errs.push(format!("line {}: non-value `{}` has no big-step (=>) rule", p.line, p.ctor));
        }
        if by(JKind::Typing, &p.ctor).len() != 1 {
            errs.push(format!("line {}: `{}` needs exactly one typing rule", p.line, p.ctor));
        }
    }

    // determinism of step rules: overlapping left-hand sides must be nested (most specific first)
    let steps: Vec<&Rule> = f.rules.iter().filter(|r| r.conclusion.kind == JKind::Step).collect();
    for (i, a) in steps.iter().enumerate() {
        for b in &steps[i + 1..] {
            let (x, y) = (&a.conclusion.lhs, &b.conclusion.lhs);
            if unifiable(x, y) {
                let (xy, yx) = (subsumes(x, y), subsumes(y, x));
                if xy && yx {
                    errs.push(format!("rules `{}` and `{}` have the same left-hand side", a.name, b.name));
                } else if !xy && !yx {
                    errs.push(format!(
                        "rules `{}` and `{}` overlap without one being more specific: step is not deterministic",
                        a.name, b.name
                    ));
                }
            }
        }
    }
    errs
}
