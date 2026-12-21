//! A tiny concrete language built from the generated `Booleans` fragment alone.
use crate::backbone::*;
use crate::booleans::*;

#[derive(Debug, Clone, PartialEq, Eq)]
enum Term {
    Bool(Bools<Term>),
}
impl FamilyTerm for Term {}
impl HasBools for Term {
    fn from_bools(n: Bools<Self>) -> Self {
        Term::Bool(n)
    }
    fn as_bools(&self) -> Option<&Bools<Self>> {
        let Term::Bool(b) = self;
        Some(b)
    }
}

#[derive(Debug, Clone, PartialEq)]
enum Ty {
    Bool,
}
impl HasBoolsTypes for Ty {
    fn bool_ty() -> Self {
        Ty::Bool
    }
    fn is_bool_ty(&self) -> bool {
        true
    }
}

struct Cursor {
    toks: Vec<String>,
    i: usize,
    spans: Vec<(usize, usize)>,
}
impl Cursor {
    fn new(src: &str) -> Self {
        Cursor { toks: src.split_whitespace().map(String::from).collect(), i: 0, spans: vec![] }
    }
    fn parse_all(mut self) -> ParseResult<(Term, Vec<(usize, usize)>)> {
        let t = self.term(0)?;
        if self.i != self.toks.len() {
            return Err(ParseError(format!("trailing token `{}`", self.toks[self.i])));
        }
        Ok((t, self.spans))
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
        parse_bools_prefix(self)?.ok_or_else(|| ParseError(format!("unexpected token at {}", self.i)))
    }
    fn ty(&mut self, _level: u32) -> ParseResult<Ty> {
        parse_bools_type_prefix(self)?.ok_or_else(|| ParseError(format!("unexpected type token at {}", self.i)))
    }
    fn finish<N>(&mut self, start: usize, node: N) -> ParseResult<N> {
        self.spans.push((start, self.i));
        Ok(node)
    }
}

fn print(t: &Term) -> String {
    let Term::Bool(b) = t;
    print_bools(b, &mut |c| print(c))
}

fn step(t: &Term) -> Option<(BoolStepRule, Term, Path)> {
    let Term::Bool(b) = t;
    step_bools(b, &mut |c| step(c).map(|(_, n, p)| (n, p)))
}

#[derive(Debug, Clone, Copy)]
enum EvalRules {
    Bool(BoolEvalRule),
    Value(ValueRule),
}
impl Rule for EvalRules {}
impl From<BoolEvalRule> for EvalRules {
    fn from(r: BoolEvalRule) -> Self {
        EvalRules::Bool(r)
    }
}
impl From<ValueRule> for EvalRules {
    fn from(r: ValueRule) -> Self {
        EvalRules::Value(r)
    }
}

fn eval(t: &Term) -> Result<Derivation<Eval<Term, Term>, EvalRules>, EvalError<Term>> {
    let Term::Bool(b) = t;
    eval_bools(t, b, &mut |c| eval(c))
}

fn typeof_(t: &Term) -> Result<Derivation<Typed<Term, Ty>, BoolTypingRule>, TypeError<Ty>> {
    let Term::Bool(b) = t;
    typeof_bools(&(), t, b, &mut |c| typeof_(c))
}

#[test]
fn examples_from_spec() {
    assert!(!EXAMPLES.is_empty());
    for ex in EXAMPLES {
        let parsed = Cursor::new(ex.src).parse_all();
        if ex.kind == ExampleKind::ParseError {
            assert!(parsed.is_err(), "`{}` should not parse", ex.src);
            continue;
        }
        let (t, _) = parsed.unwrap_or_else(|e| panic!("`{}` failed to parse: {e:?}", ex.src));
        // law roundtrip
        assert_eq!(print(&t), ex.src, "roundtrip");
        match ex.kind {
            ExampleKind::Step => {
                let (_, next, _) = step(&t).expect("a step");
                assert_eq!(print(&next), ex.expect, "step of `{}`", ex.src);
            }
            ExampleKind::Eval => {
                let d = eval(&t).expect("evaluates");
                assert_eq!(print(&d.conclusion.value), ex.expect, "eval of `{}`", ex.src);
            }
            ExampleKind::Typing => {
                let d = typeof_(&t).expect("types");
                assert_eq!(print_bools_type(&d.conclusion.ty), Some(ex.expect));
            }
            _ => unreachable!(),
        }
    }
}

#[test]
fn values_do_not_step_and_paths_point_at_redex() {
    let (t, _) = Cursor::new("true").parse_all().unwrap();
    assert!(step(&t).is_none());
    let (t, _) = Cursor::new("if if true then false else true then false else true").parse_all().unwrap();
    let (rule, _, path) = step(&t).unwrap();
    assert_eq!(rule, BoolStepRule::If);
    assert_eq!(path, vec![0]);
}

#[test]
fn derivation_shapes() {
    let (t, _) = Cursor::new("if true then false else true").parse_all().unwrap();
    let d = eval(&t).unwrap();
    assert!(matches!(d.rule, EvalRules::Bool(BoolEvalRule::IfTrue)));
    assert_eq!(d.premises.len(), 2);
    let ty = typeof_(&t).unwrap();
    assert_eq!(ty.rule, BoolTypingRule::If);
    assert_eq!(ty.premises.len(), 3);
}

#[test]
fn spans_cover_nodes() {
    let (_, spans) = Cursor::new("if true then false else true").parse_all().unwrap();
    assert!(spans.contains(&(0, 6)), "{spans:?}");
}

#[test]
fn derived_latex_matches_the_hand_written_tables() {
    assert_eq!(
        BoolStepRule::IfTrue.conclusion(),
        r"\mathsf{if}\ \mathsf{true}\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to t_2"
    );
    assert_eq!(
        BoolStepRule::If.premises(),
        &[r"t_1 \to t_1'"][..]
    );
    assert_eq!(
        BoolStepRule::If.conclusion(),
        r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to \mathsf{if}\ t_1'\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3"
    );
    assert_eq!(
        BoolEvalRule::IfTrue.premises(),
        &[r"t_1 \Downarrow \mathsf{true}", r"t_2 \Downarrow v_2"][..]
    );
    assert_eq!(
        BoolTypingRule::If.premises(),
        &[
            r"\Gamma \vdash t_1 : \mathsf{Bool}",
            r"\Gamma \vdash t_2 : T_2",
            r"\Gamma \vdash t_3 : T_3",
            r"T = \mathsf{join}(T_2, T_3)"
        ][..]
    );
    assert_eq!(BoolTypingRule::True.conclusion(), r"\Gamma \vdash \mathsf{true} : \mathsf{Bool}");
}
