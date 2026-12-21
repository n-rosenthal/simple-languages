//! The arithmetic language of TAPL chapter 3-8, built only by composing the generated
//! `Booleans` and `Nats` fragments, plus property tests of the generated semantics.
use crate::backbone::*;
use crate::booleans::{self, *};
use crate::nats::{self, *};

#[derive(Debug, Clone, PartialEq, Eq)]
enum Term {
    Bool(Bools<Term>),
    Nat(Nats<Term>),
}
impl FamilyTerm for Term {}
impl HasBools for Term {
    fn from_bools(n: Bools<Self>) -> Self {
        Term::Bool(n)
    }
    fn as_bools(&self) -> Option<&Bools<Self>> {
        match self {
            Term::Bool(b) => Some(b),
            _ => None,
        }
    }
}
impl HasNats for Term {
    fn from_nats(n: Nats<Self>) -> Self {
        Term::Nat(n)
    }
    fn as_nats(&self) -> Option<&Nats<Self>> {
        match self {
            Term::Nat(n) => Some(n),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
enum Ty {
    Bool,
    Nat,
}
impl HasBoolsTypes for Ty {
    fn bool_ty() -> Self {
        Ty::Bool
    }
    fn is_bool_ty(&self) -> bool {
        matches!(self, Ty::Bool)
    }
}
impl HasNatsTypes for Ty {
    fn nat_ty() -> Self {
        Ty::Nat
    }
    fn is_nat_ty(&self) -> bool {
        matches!(self, Ty::Nat)
    }
}

// ── parser: each fragment gets a turn ────────────────────────────

struct Cursor {
    toks: Vec<String>,
    i: usize,
}
impl Cursor {
    fn new(src: &str) -> Self {
        Cursor { toks: src.split_whitespace().map(String::from).collect(), i: 0 }
    }
    fn parse_all(mut self) -> ParseResult<Term> {
        let t = self.term(0)?;
        if self.i != self.toks.len() {
            return Err(ParseError(format!("trailing token `{}`", self.toks[self.i])));
        }
        Ok(t)
    }
}
impl Parser for Cursor {
    type Term = Term;
    type Ty = Ty;
    fn pos(&self) -> usize {
        self.i
    }
    fn eat(&mut self, kw: &str) -> ParseResult<bool> {
        if self.toks.get(self.i).map(|s| s == kw).unwrap_or(false) {
            self.i += 1;
            Ok(true)
        } else {
            Ok(false)
        }
    }
    fn expect(&mut self, kw: &str) -> ParseResult<()> {
        if self.eat(kw)? {
            Ok(())
        } else {
            Err(ParseError(format!("expected `{kw}` at token {}", self.i)))
        }
    }
    fn term(&mut self, _level: u32) -> ParseResult<Term> {
        if let Some(t) = booleans::parse_bools_prefix(self)? {
            return Ok(t);
        }
        if let Some(t) = nats::parse_nats_prefix(self)? {
            return Ok(t);
        }
        Err(ParseError(format!("unexpected token at {}", self.i)))
    }
    fn ty(&mut self, _level: u32) -> ParseResult<Ty> {
        if let Some(t) = booleans::parse_bools_type_prefix(self)? {
            return Ok(t);
        }
        nats::parse_nats_type_prefix(self)?.ok_or_else(|| ParseError("unexpected type".into()))
    }
    fn finish<N>(&mut self, _start: usize, node: N) -> ParseResult<N> {
        Ok(node)
    }
}

// ── the language: dispatch to fragments ──────────────────────────

fn print(t: &Term) -> String {
    match t {
        Term::Bool(b) => print_bools(b, &mut |c| print(c)),
        Term::Nat(n) => print_nats(n, &mut |c| print(c)),
    }
}

fn is_value(t: &Term) -> bool {
    match t {
        Term::Bool(b) => is_value_bools(b),
        Term::Nat(n) => is_value_nats(n),
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
enum StepRules {
    Bool(BoolStepRule),
    Nat(NatStepRule),
}
fn step(t: &Term) -> Option<(StepRules, Term, Path)> {
    let mut sub = |c: &Term| step(c).map(|(_, n, p)| (n, p));
    match t {
        Term::Bool(b) => step_bools(b, &mut sub).map(|(r, n, p)| (StepRules::Bool(r), n, p)),
        Term::Nat(n) => step_nats(n, &mut sub).map(|(r, n, p)| (StepRules::Nat(r), n, p)),
    }
}

#[derive(Debug, Clone, Copy)]
enum EvalRules {
    Bool(BoolEvalRule),
    Nat(NatEvalRule),
    Value(ValueRule),
}
impl Rule for EvalRules {}
impl From<BoolEvalRule> for EvalRules {
    fn from(r: BoolEvalRule) -> Self {
        EvalRules::Bool(r)
    }
}
impl From<NatEvalRule> for EvalRules {
    fn from(r: NatEvalRule) -> Self {
        EvalRules::Nat(r)
    }
}
impl From<ValueRule> for EvalRules {
    fn from(r: ValueRule) -> Self {
        EvalRules::Value(r)
    }
}
type EvalD = Derivation<Eval<Term, Term>, EvalRules>;
fn eval(t: &Term) -> Result<EvalD, EvalError<Term>> {
    match t {
        Term::Bool(b) => eval_bools(t, b, &mut |c| eval(c)),
        Term::Nat(n) => eval_nats(t, n, &mut |c| eval(c)),
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
enum TypingRules {
    Bool(BoolTypingRule),
    Nat(NatTypingRule),
}
impl Rule for TypingRules {}
impl From<BoolTypingRule> for TypingRules {
    fn from(r: BoolTypingRule) -> Self {
        TypingRules::Bool(r)
    }
}
impl From<NatTypingRule> for TypingRules {
    fn from(r: NatTypingRule) -> Self {
        TypingRules::Nat(r)
    }
}
type TypeD = Derivation<Typed<Term, Ty>, TypingRules>;
fn typeof_(t: &Term) -> Result<TypeD, TypeError<Ty>> {
    match t {
        Term::Bool(b) => typeof_bools(&(), t, b, &mut |c| typeof_(c)),
        Term::Nat(n) => typeof_nats(&(), t, n, &mut |c| typeof_(c)),
    }
}

fn normalize(t: &Term) -> Term {
    let mut cur = t.clone();
    for _ in 0..200 {
        match step(&cur) {
            Some((_, n, _)) => cur = n,
            None => break,
        }
    }
    cur
}

// ── tests ────────────────────────────────────────────────────────

fn run_example(ex: &Example) {
    let parsed = Cursor::new(ex.src).parse_all();
    if ex.kind == ExampleKind::ParseError {
        assert!(parsed.is_err(), "`{}` should not parse", ex.src);
        return;
    }
    let t = parsed.unwrap_or_else(|e| panic!("`{}` failed to parse: {e:?}", ex.src));
    assert_eq!(print(&t), ex.src, "roundtrip");
    match ex.kind {
        ExampleKind::Step => {
            let (_, next, _) = step(&t).unwrap_or_else(|| panic!("`{}` should step", ex.src));
            assert_eq!(print(&next), ex.expect, "step of `{}`", ex.src);
        }
        ExampleKind::Eval => {
            let d = eval(&t).unwrap_or_else(|e| panic!("`{}` should evaluate: {e:?}", ex.src));
            assert_eq!(print(&d.conclusion.value), ex.expect, "eval of `{}`", ex.src);
        }
        ExampleKind::Typing => {
            let d = typeof_(&t).unwrap_or_else(|e| panic!("`{}` should type: {e:?}", ex.src));
            let name = match d.conclusion.ty {
                Ty::Bool => print_bools_type(&d.conclusion.ty),
                Ty::Nat => print_nats_type(&d.conclusion.ty),
            };
            assert_eq!(name, Some(ex.expect), "type of `{}`", ex.src);
        }
        ExampleKind::Stuck => assert!(step(&t).is_none() && !is_value(&t), "`{}` should be stuck", ex.src),
        ExampleKind::EvalError => assert!(eval(&t).is_err(), "`{}` should not evaluate", ex.src),
        ExampleKind::TypingError => assert!(typeof_(&t).is_err(), "`{}` should not type", ex.src),
        ExampleKind::ParseError => unreachable!(),
    }
}

#[test]
fn examples_of_both_fragments_run_in_the_composed_language() {
    assert!(!booleans::EXAMPLES.is_empty() && !nats::EXAMPLES.is_empty());
    for ex in booleans::EXAMPLES.iter().chain(nats::EXAMPLES) {
        run_example(ex);
    }
}

/// All terms up to the given depth.
fn terms(depth: u32) -> Vec<Term> {
    let atoms = vec![
        Term::Bool(Bools::True),
        Term::Bool(Bools::False),
        Term::Nat(Nats::Zero),
    ];
    if depth == 0 {
        return atoms;
    }
    let prev = terms(depth - 1);
    let mut out = atoms;
    for x in &prev {
        out.push(Term::Nat(Nats::Succ(Box::new(x.clone()))));
        out.push(Term::Nat(Nats::Pred(Box::new(x.clone()))));
        out.push(Term::Nat(Nats::IsZero(Box::new(x.clone()))));
    }
    for a in &prev {
        for b in &prev {
            for c in &prev {
                out.push(Term::Bool(Bools::If(Box::new(a.clone()), Box::new(b.clone()), Box::new(c.clone()))));
            }
        }
    }
    out
}

#[test]
fn printer_and_parser_roundtrip_on_every_small_term() {
    let all = terms(2);
    assert!(all.len() > 50_000);
    for t in &all {
        let s = print(t);
        assert_eq!(Cursor::new(&s).parse_all().unwrap(), *t, "roundtrip of `{s}`");
    }
}

#[test]
fn progress_preservation_and_big_step_agreement() {
    let (mut typed, mut stuck_untyped) = (0, 0);
    for t in terms(2) {
        let s = print(&t);
        let step_now = step(&t);
        if is_value(&t) {
            assert!(step_now.is_none(), "value `{s}` must not step");
        }
        match typeof_(&t) {
            Ok(d) => {
                typed += 1;
                let ty = d.conclusion.ty.clone();
                // progress
                assert!(is_value(&t) || step_now.is_some(), "progress failed for `{s}`");
                // preservation
                if let Some((_, next, _)) = &step_now {
                    let d2 = typeof_(next).unwrap_or_else(|e| panic!("preservation: `{}` lost its type: {e:?}", print(next)));
                    assert_eq!(d2.conclusion.ty, ty, "preservation of `{s}`");
                }
                // a typed term evaluates, and big-step agrees with iterated small-step
                let nf = normalize(&t);
                assert!(is_value(&nf), "normal form of typed `{s}` is not a value");
                let v = eval(&t).unwrap_or_else(|e| panic!("typed `{s}` failed to evaluate: {e:?}")).conclusion.value;
                assert_eq!(v, nf, "big-step vs small-step on `{s}`");
            }
            Err(_) => {
                if step_now.is_none() && !is_value(&t) {
                    stuck_untyped += 1;
                }
            }
        }
        // whenever either semantics produces a value, so does the other, and they agree
        let nf = normalize(&t);
        match eval(&t) {
            Ok(d) => assert_eq!(d.conclusion.value, nf, "eval/normal-form mismatch on `{s}`"),
            Err(_) => assert!(!is_value(&nf), "`{s}` reaches value `{}` by steps but eval fails", print(&nf)),
        }
    }
    assert!(typed > 1000 && stuck_untyped > 100, "typed={typed} stuck_untyped={stuck_untyped}");
}

#[test]
fn derivation_shapes_and_rules() {
    let t = Cursor::new("pred succ succ 0").parse_all().unwrap();
    let (rule, next, path) = step(&t).unwrap();
    assert_eq!(rule, StepRules::Nat(NatStepRule::PredSucc));
    assert_eq!(print(&next), "succ 0");
    assert!(path.is_empty());

    // the redex path goes through the congruence rule
    let t = Cursor::new("succ pred succ 0").parse_all().unwrap();
    let (rule, _, path) = step(&t).unwrap();
    assert_eq!(rule, StepRules::Nat(NatStepRule::Succ));
    assert_eq!(path, vec![0]);

    // numeric values are values, and `succ true` is not
    assert!(is_value(&Cursor::new("succ succ 0").parse_all().unwrap()));
    assert!(!is_value(&Cursor::new("succ true").parse_all().unwrap()));
    assert!(!is_value(&Cursor::new("succ pred 0").parse_all().unwrap()));

    // eval derivation records the premises used
    let d = eval(&Cursor::new("pred succ 0").parse_all().unwrap()).unwrap();
    assert!(matches!(d.rule, EvalRules::Nat(NatEvalRule::PredSucc)));
    assert_eq!(d.premises.len(), 1);

    // typing: the Bool fragment's `join` hook is called from the Bool fragment only
    let d = typeof_(&Cursor::new("if iszero 0 then succ 0 else 0").parse_all().unwrap()).unwrap();
    assert_eq!(d.conclusion.ty, Ty::Nat);
    assert_eq!(d.rule, TypingRules::Bool(BoolTypingRule::If));
}

#[test]
fn derived_latex_for_nats() {
    assert_eq!(NatStepRule::PredSucc.conclusion(), r"\mathsf{pred}\ \mathsf{succ}\ nv_1 \to nv_1");
    assert_eq!(NatStepRule::IsZeroZero.conclusion(), r"\mathsf{iszero}\ \mathsf{0} \to \mathsf{true}");
    assert_eq!(NatEvalRule::PredSucc.premises(), &[r"t_1 \Downarrow \mathsf{succ}\ nv_1"][..]);
    assert_eq!(NatTypingRule::IsZero.conclusion(), r"\Gamma \vdash \mathsf{iszero}\ t_1 : \mathsf{Bool}");
}
