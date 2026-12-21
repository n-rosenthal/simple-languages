#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Sort {
    Term,
    Type,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Item {
    Tok(String),
    Hole(String),
}

#[derive(Debug, Clone)]
pub struct Production {
    pub sort: Sort,
    pub ctor: String,
    pub params: Vec<String>,
    pub items: Vec<Item>,
    pub attrs: Vec<String>,
    pub line: usize,
}

impl Production {
    pub fn is_value(&self) -> bool {
        self.attrs.iter().any(|a| a == "value")
    }
    pub fn right_open(&self) -> bool {
        self.attrs.iter().any(|a| a == "right-open")
    }
    pub fn level(&self) -> u32 {
        self.attrs
            .iter()
            .find_map(|a| a.strip_prefix("level ").and_then(|n| n.trim().parse().ok()))
            .unwrap_or(0)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Pat {
    Var(String),
    Con(String, Vec<Pat>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum JKind {
    Step,
    Eval,
    Typing,
}

/// One judgment instance. For `Typing`, `lhs` is the term and `rhs` the type
/// (the context is always the judgment's context variable).
#[derive(Debug, Clone)]
pub struct Premise {
    pub kind: JKind,
    pub lhs: Pat,
    pub rhs: Pat,
}

#[derive(Debug, Clone)]
pub struct Where {
    pub var: String,
    pub hook: String,
    pub args: Vec<String>,
}

#[derive(Debug, Clone)]
pub struct Rule {
    pub name: String,
    pub premises: Vec<Premise>,
    pub wheres: Vec<Where>,
    pub conclusion: Premise,
    pub line: usize,
}

impl Rule {
    /// `E-IfTrue` -> `IfTrue`
    pub fn variant(&self) -> String {
        match self.name.split_once('-') {
            Some((_, v)) => v.to_string(),
            None => self.name.clone(),
        }
    }
}

#[derive(Debug, Clone)]
pub struct Judgment {
    pub name: String,
    pub kind: JKind,
    pub placeholders: Vec<String>,
    pub render: String,
}

#[derive(Debug, Clone)]
pub struct Hook {
    pub name: String,
    pub params: Vec<(String, String)>,
    pub default: String,
}

#[derive(Debug, Clone, PartialEq)]
pub enum ExKind {
    Step,
    Eval,
    Typing,
    ParseError,
    Stuck,
    EvalError,
    TypingError,
}

#[derive(Debug, Clone)]
pub struct Example {
    pub src: String,
    pub kind: ExKind,
    pub expect: String,
}

#[derive(Debug, Clone)]
pub struct VarDecl {
    pub names: Vec<String>,
    pub sort: Sort,
    pub value: bool,
    pub class: Option<String>,
}

/// `class NV ::= Zero | Succ(NV)`: a recursively defined set of terms (e.g. numeric values).
#[derive(Debug, Clone)]
pub struct Class {
    pub name: String,
    /// (constructor, class of its single argument if any)
    pub members: Vec<(String, Option<String>)>,
    pub value: bool,
}

#[derive(Debug, Clone, Default)]
pub struct Fragment {
    pub name: String,
    pub over: String,
    pub attrs: Vec<(String, String)>,
    pub extends: Vec<String>,
    pub imports: Vec<Fragment>,
    pub classes: Vec<Class>,
    pub keywords: Vec<String>,
    pub vars: Vec<VarDecl>,
    pub prods: Vec<Production>,
    pub judgments: Vec<Judgment>,
    pub rules: Vec<Rule>,
    pub hooks: Vec<Hook>,
    pub examples: Vec<Example>,
    pub laws: Vec<String>,
}

impl Fragment {
    pub fn attr(&self, k: &str) -> Option<&str> {
        self.attrs.iter().find(|(a, _)| a == k).map(|(_, v)| v.as_str())
    }
    /// Variable lookup; primes are stripped (`t1'` is a `t1`).
    pub fn var(&self, name: &str) -> Option<(&VarDecl, Sort)> {
        let base = name.trim_end_matches('\'');
        self.vars.iter().find(|v| v.names.iter().any(|n| n == base)).map(|v| (v, v.sort))
    }
    pub fn prods_of(&self, sort: Sort) -> impl Iterator<Item = &Production> {
        self.prods.iter().filter(move |p| p.sort == sort)
    }
    /// Own constructor only.
    pub fn prod(&self, ctor: &str) -> Option<&Production> {
        self.prods.iter().find(|p| p.ctor == ctor)
    }
    /// This fragment followed by everything it requires (transitively, deduplicated).
    pub fn scope(&self) -> Vec<&Fragment> {
        let mut out: Vec<&Fragment> = vec![self];
        let mut i = 0;
        while i < out.len() {
            let cur = out[i];
            for im in &cur.imports {
                if !out.iter().any(|f| f.name == im.name) {
                    out.push(im);
                }
            }
            i += 1;
        }
        out
    }
    /// Constructor lookup across the scope; also returns the fragment that owns it.
    pub fn find_prod(&self, ctor: &str) -> Option<(&Production, &Fragment)> {
        self.scope().into_iter().find_map(|f| f.prod(ctor).map(|p| (p, f)))
    }
    pub fn scope_prods(&self, sort: Sort) -> Vec<&Production> {
        self.scope().into_iter().flat_map(|f| f.prods_of(sort)).collect()
    }
    pub fn judgment(&self, kind: JKind) -> Option<&Judgment> {
        self.scope().into_iter().find_map(|f| f.judgments.iter().find(|j| j.kind == kind))
    }
    pub fn class(&self, name: &str) -> Option<&Class> {
        self.classes.iter().find(|c| c.name == name)
    }
    /// Rust enum name of the fragment, e.g. `Bools`.
    pub fn enum_name(&self) -> String {
        self.attr("enum").unwrap_or(&self.name).to_string()
    }
}
