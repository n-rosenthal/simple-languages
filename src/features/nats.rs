//! O fragmento dos números naturais (TAPL, caps. 3 e 8): `0`, `succ`, `pred`
//! e `iszero`. Um numeral `n` é açúcar para `succ^n 0`.
//!
//! Herda `Bools`: `iszero` produz `true`/`false`, então o termo final precisa
//! conter os dois fragmentos.

use std::fmt;

use crate::backbone::machine::{code, Instr, Prim};
use crate::backbone::render::latex::ToLatex;
use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::syntax::context::Context;
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::frontend::{parse_integer, ParseError, TokenStream};
use crate::backbone::syntax::source::Span;

use super::bools::{Bools, HasBools};
use super::core::{EvalError, TypeError, TypingDer, ValueRule};
use super::term::FamilyTerm;
use super::types::NatType;

/// O maior valor que as operações aritméticas produzem (a conta satura).
pub const MAX_NAT: usize = 256;

/// O maior numeral aceito pelo parser: `n` vira `n` nós `succ`.
pub const MAX_NUMERAL: i64 = 100;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Nats<T> {
    Zero,
    Succ(Box<T>),
    Pred(Box<T>),
    IsZero(Box<T>),
}

pub trait HasNats: HasBools {
    fn from_nats(node: Nats<Self>) -> Self;
    fn as_nats(&self) -> Option<&Nats<Self>>;
}

/// O `n` de um valor numérico `succ^n 0`.
pub fn numeral_value<T: HasNats>(term: &T) -> Option<usize> {
    let mut n = 0;
    let mut current = term;
    loop {
        match current.as_nats()? {
            Nats::Zero => return Some(n),
            Nats::Succ(inner) => {
                n += 1;
                current = inner;
            }
            _ => return None,
        }
    }
}

/// O numeral `n`: `succ (... (succ 0))`.
pub fn numeral<T: HasNats>(n: usize) -> T {
    (0..n).fold(T::from_nats(Nats::Zero), |t, _| T::from_nats(Nats::Succ(Box::new(t))))
}

fn node_numeral<T: HasNats>(node: &Nats<T>) -> Option<usize> {
    match node {
        Nats::Zero => Some(0),
        Nats::Succ(t) => numeral_value(&**t).map(|n| n + 1),
        _ => None,
    }
}

// =============================================================================
// Regras
// =============================================================================

crate::rules! {
    pub enum NatStepRule {
        Succ => "E-Succ" { [r"t_1 \to t_1'"] => r"\mathsf{succ}\ t_1 \to \mathsf{succ}\ t_1'" },
        PredZero => "E-PredZero" { [] => r"\mathsf{pred}\ 0 \to 0" },
        PredSucc => "E-PredSucc" {
            [] => r"\mathsf{pred}\ (\mathsf{succ}\ nv_1) \to nv_1"
        },
        Pred => "E-Pred" { [r"t_1 \to t_1'"] => r"\mathsf{pred}\ t_1 \to \mathsf{pred}\ t_1'" },
        IsZeroZero => "E-IszeroZero" { [] => r"\mathsf{iszero}\ 0 \to \mathsf{true}" },
        IsZeroSucc => "E-IszeroSucc" {
            [] => r"\mathsf{iszero}\ (\mathsf{succ}\ nv_1) \to \mathsf{false}"
        },
        IsZero => "E-IsZero" {
            [r"t_1 \to t_1'"] => r"\mathsf{iszero}\ t_1 \to \mathsf{iszero}\ t_1'"
        },
    }
}

crate::rules! {
    pub enum NatEvalRule {
        Succ => "B-Succ" {
            [r"t_1 \Downarrow nv_1"] => r"\mathsf{succ}\ t_1 \Downarrow \mathsf{succ}\ nv_1"
        },
        PredZero => "B-PredZero" {
            [r"t_1 \Downarrow 0"] => r"\mathsf{pred}\ t_1 \Downarrow 0"
        },
        PredSucc => "B-PredSucc" {
            [r"t_1 \Downarrow \mathsf{succ}\ nv_1"] => r"\mathsf{pred}\ t_1 \Downarrow nv_1"
        },
        IsZeroZero => "B-IszeroZero" {
            [r"t_1 \Downarrow 0"] => r"\mathsf{iszero}\ t_1 \Downarrow \mathsf{true}"
        },
        IsZeroSucc => "B-IszeroSucc" {
            [r"t_1 \Downarrow \mathsf{succ}\ nv_1"] => r"\mathsf{iszero}\ t_1 \Downarrow \mathsf{false}"
        },
    }
}

crate::rules! {
    pub enum NatTypingRule {
        Zero => "T-Zero" { [] => r"\vdash 0 : \mathsf{Nat}" },
        Succ => "T-Succ" {
            [r"\vdash t_1 : \mathsf{Nat}"] => r"\vdash \mathsf{succ}\ t_1 : \mathsf{Nat}"
        },
        Pred => "T-Pred" {
            [r"\vdash t_1 : \mathsf{Nat}"] => r"\vdash \mathsf{pred}\ t_1 : \mathsf{Nat}"
        },
        IsZero => "T-IsZero" {
            [r"\vdash t_1 : \mathsf{Nat}"] => r"\vdash \mathsf{iszero}\ t_1 : \mathsf{Bool}"
        },
    }
}

// =============================================================================
// Semântica estrutural
// =============================================================================

pub fn step_nats<T: HasNats>(
    node: &Nats<T>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(NatStepRule, T, Path)> {
    let mut under = |child: &T, wrap: fn(Box<T>) -> Nats<T>, rule| {
        let (inner, mut path) = sub(child)?;
        path.insert(0, 0);
        Some((rule, T::from_nats(wrap(Box::new(inner))), path))
    };

    match node {
        Nats::Zero => None,
        Nats::Succ(t) => under(t, Nats::Succ, NatStepRule::Succ),
        Nats::Pred(t) => match t.as_nats() {
            Some(Nats::Zero) => Some((NatStepRule::PredZero, T::from_nats(Nats::Zero), vec![])),
            Some(Nats::Succ(nv)) if numeral_value(&**nv).is_some() => {
                Some((NatStepRule::PredSucc, (**nv).clone(), vec![]))
            }
            _ => under(t, Nats::Pred, NatStepRule::Pred),
        },
        Nats::IsZero(t) => match t.as_nats() {
            Some(Nats::Zero) => {
                Some((NatStepRule::IsZeroZero, T::from_bools(Bools::True), vec![]))
            }
            Some(Nats::Succ(nv)) if numeral_value(&**nv).is_some() => {
                Some((NatStepRule::IsZeroSucc, T::from_bools(Bools::False), vec![]))
            }
            _ => under(t, Nats::IsZero, NatStepRule::IsZero),
        },
    }
}

// =============================================================================
// Semântica natural
// =============================================================================

pub fn eval_nats<T, R, E>(
    term: &T,
    node: &Nats<T>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasNats,
    R: Rule + From<NatEvalRule> + From<ValueRule>,
    E: From<EvalError<T>>,
{
    let mut numeric = |operand: &T, operator: &'static str| {
        let derivation = sub(operand).map_err(|e| e.under(0))?;
        match numeral_value(&derivation.conclusion.value) {
            Some(n) => Ok((derivation, n)),
            None => Err(Located::at(
                EvalError::ExpectedNat { operator, found: derivation.conclusion.value }.into(),
                vec![0],
            )),
        }
    };
    let node_of = |value: T, rule: NatEvalRule, inner| {
        Derivation::node(Eval { term: term.clone(), value }, rule.into(), vec![inner])
    };

    match node {
        Nats::Zero => Ok(Derivation::axiom(
            Eval { term: term.clone(), value: term.clone() },
            ValueRule::Value.into(),
        )),
        Nats::Succ(t) => {
            let (inner, n) = numeric(t, "succ")?;
            Ok(node_of(numeral(n + 1), NatEvalRule::Succ, inner))
        }
        Nats::Pred(t) => {
            let (inner, n) = numeric(t, "pred")?;
            Ok(match n {
                0 => node_of(numeral(0), NatEvalRule::PredZero, inner),
                _ => node_of(numeral(n - 1), NatEvalRule::PredSucc, inner),
            })
        }
        Nats::IsZero(t) => {
            let (inner, n) = numeric(t, "iszero")?;
            Ok(match n {
                0 => node_of(T::from_bools(Bools::True), NatEvalRule::IsZeroZero, inner),
                _ => node_of(T::from_bools(Bools::False), NatEvalRule::IsZeroSucc, inner),
            })
        }
    }
}

// =============================================================================
// Tipagem
// =============================================================================

pub fn type_nats<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Nats<T>,
    sub: &mut dyn FnMut(&T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasNats,
    Ty: NatType,
    R: Rule + From<NatTypingRule>,
    E: From<TypeError<Ty>>,
{
    let closed = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    let mut unary = |operand: &T, operator, rule: NatTypingRule, result: Ty| {
        let inner = sub(operand).map_err(|e| e.under(0))?;
        if !inner.conclusion.ty.is_subtype_of(&Ty::nat()) {
            return Err(Located::at(
TypeError::ExpectedNat { operator, found: inner.conclusion.ty }.into(),
                vec![0],
            ));
        }
        Ok(Derivation::node(closed(result), rule.into(), vec![inner]))
    };

    match node {
        Nats::Zero => Ok(Derivation::axiom(closed(Ty::nat()), NatTypingRule::Zero.into())),
        Nats::Succ(t) => unary(t, "succ", NatTypingRule::Succ, Ty::nat()),
        Nats::Pred(t) => unary(t, "pred", NatTypingRule::Pred, Ty::nat()),
        Nats::IsZero(t) => unary(t, "iszero", NatTypingRule::IsZero, Ty::bool()),
    }
}

// =============================================================================
// Compilação, impressão, AST
// =============================================================================

pub fn compile_nats<T>(
    node: &Nats<T>,
    sub: &mut dyn FnMut(&T, &mut Vec<Instr>),
    out: &mut Vec<Instr>,
) {
    match node {
        Nats::Zero => out.push(Instr::Int(0)),
        Nats::Succ(t) => {
            sub(t, out);
            out.push(Instr::Int(1));
            out.push(Instr::Prim(Prim::Add));
        }
        Nats::IsZero(t) => {
            sub(t, out);
            out.push(Instr::Int(0));
            out.push(Instr::Prim(Prim::Eq));
        }
        Nats::Pred(t) => {
            // closure: o operando é usado duas vezes, mas avaliado uma só
            let body = vec![
                Instr::Access(0),
                Instr::Int(0),
                Instr::Prim(Prim::Eq),
                Instr::Branch(
                    code(vec![Instr::Int(0)]),
                    code(vec![Instr::Access(0), Instr::Int(1), Instr::Prim(Prim::Sub)]),
                ),
            ];
            out.push(Instr::Closure(code(body)));
            sub(t, out);
            out.push(Instr::Apply);
        }
    }
}

fn operand<T: FamilyTerm>(f: &mut fmt::Formatter<'_>, term: &T) -> fmt::Result {
    if term.is_atom() {
        write!(f, "{term}")
    } else {
        write!(f, "({term})")
    }
}

pub fn fmt_nats<T: HasNats>(node: &Nats<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    if let Some(n) = node_numeral(node) {
        return write!(f, "{n}");
    }
    let (keyword, t) = match node {
        Nats::Succ(t) => ("succ", t),
        Nats::Pred(t) => ("pred", t),
        Nats::IsZero(t) => ("iszero", t),
        Nats::Zero => unreachable!("zero is a numeral"),
    };
    write!(f, "{keyword} ")?;
    operand(f, &**t)
}

pub fn latex_nats<T: HasNats>(node: &Nats<T>) -> String {
    if let Some(n) = node_numeral(node) {
        return n.to_string();
    }
    let (keyword, t) = match node {
        Nats::Succ(t) => ("succ", t),
        Nats::Pred(t) => ("pred", t),
        Nats::IsZero(t) => ("iszero", t),
        Nats::Zero => unreachable!("zero is a numeral"),
    };
    let inner = if t.is_atom() { t.to_latex() } else { format!("({})", t.to_latex()) };
    format!(r"\mathsf{{{keyword}}}\ {inner}")
}

pub fn outline_nats<T>(node: &Nats<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Nats::Zero => Outline::leaf("0"),
        Nats::Succ(t) => Outline::new("succ", vec![sub(t)]),
        Nats::Pred(t) => Outline::new("pred", vec![sub(t)]),
        Nats::IsZero(t) => Outline::new("iszero", vec![sub(t)]),
    }
}

// =============================================================================
// Parser
// =============================================================================

pub trait NatTokens: Copy + Eq {
    const INTEGER: Self;
    const SUCC: Self;
    const PRED: Self;
    const ISZERO: Self;
}

pub trait NatNode: Sized {
    /// `start` é o span do token da construção; um numeral `n` usa o seu
    /// span em todos os `n + 1` nós.
    fn nats(node: Nats<Self>, start: Span) -> Self;
}

type Grammar<'a, N, K> = &'a dyn Fn(&mut TokenStream<'_, K>) -> Result<N, ParseError<K>>;

/// Um numeral; `None` se o próximo token não é um.
pub fn parse_nat_atom<N: NatNode, K: NatTokens>(
    stream: &mut TokenStream<'_, K>,
) -> Option<Result<N, ParseError<K>>> {
    if stream.peek_kind()? != K::INTEGER {
        return None;
    }
    Some((|| {
        let token = stream.advance()?;
        let n = parse_integer(&token)?;
        if n > MAX_NUMERAL {
            return Err(ParseError::IntegerTooLarge {
                lexeme: token.lexeme,
                span: token.span,
                max: MAX_NUMERAL,
            });
        }
        let mut node = N::nats(Nats::Zero, token.span);
        for _ in 0..n {
            node = N::nats(Nats::Succ(Box::new(node)), token.span);
        }
        Ok(node)
    })())
}

/// `succ`, `pred` ou `iszero` seguido do seu operando (`operand` é a gramática
/// dos operandos prefixos: outro prefixo ou um átomo); `None` se o próximo
/// token não é um deles.
pub fn parse_nat_prefixed<N: NatNode, K: NatTokens>(
    stream: &mut TokenStream<'_, K>,
    operand: Grammar<'_, N, K>,
) -> Option<Result<N, ParseError<K>>> {
    let kind = stream.peek_kind()?;
    let wrap: fn(Box<N>) -> Nats<N> = if kind == K::SUCC {
        Nats::Succ
    } else if kind == K::PRED {
        Nats::Pred
    } else if kind == K::ISZERO {
        Nats::IsZero
    } else {
        return None;
    };
    Some((|| {
        let start = stream.advance()?.span;
        let inner = operand(stream)?;
        Ok(N::nats(wrap(Box::new(inner)), start))
    })())
}

#[cfg(test)]
mod tests {
    //! `NatTerm` contém `Bools` e `Nats`. Ela herda as funções de `bools`
    //! sem copiá-las: só acrescenta o despacho do segundo fragmento.

    use super::*;
    use crate::backbone::semantics::{BigStep, EvalDerivation, Order, Step, Transition, Typing};
    use crate::backbone::syntax::frontend::{delimited, lex, parse_complete, LexSpec, Words};
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::Scanner;
    use crate::features::bools::*;

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum NatTerm {
        Bool(Bools<NatTerm>),
        Nat(Nats<NatTerm>),
    }

    impl fmt::Display for NatTerm {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Bool(n) => fmt_bools(n, f),
                Self::Nat(n) => fmt_nats(n, f),
            }
        }
    }
    impl ToLatex for NatTerm {
        fn to_latex(&self) -> String {
            match self {
                Self::Bool(n) => latex_bools(n),
                Self::Nat(n) => latex_nats(n),
            }
        }
    }
    impl FamilyTerm for NatTerm {
        fn is_value(&self) -> bool {
            matches!(self, Self::Bool(Bools::True | Bools::False)) || numeral_value(self).is_some()
        }
        fn is_atom(&self) -> bool {
            self.is_value()
        }
    }
    impl HasBools for NatTerm {
        fn from_bools(node: Bools<Self>) -> Self {
            Self::Bool(node)
        }
        fn as_bools(&self) -> Option<&Bools<Self>> {
            match self {
                Self::Bool(n) => Some(n),
                _ => None,
            }
        }
    }
    impl HasNats for NatTerm {
        fn from_nats(node: Nats<Self>) -> Self {
            Self::Nat(node)
        }
        fn as_nats(&self) -> Option<&Nats<Self>> {
            match self {
                Self::Nat(n) => Some(n),
                _ => None,
            }
        }
    }
    impl BoolNode for NatTerm {
        fn bools(node: Bools<Self>, _: Span) -> Self {
            Self::Bool(node)
        }
    }
    impl NatNode for NatTerm {
        fn nats(node: Nats<Self>, _: Span) -> Self {
            Self::Nat(node)
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    enum Tok {
        True,
        False,
        If,
        Then,
        Else,
        Integer,
        Succ,
        Pred,
        IsZero,
        LParen,
        RParen,
    }
    impl BoolTokens for Tok {
        const TRUE: Self = Tok::True;
        const FALSE: Self = Tok::False;
        const IF: Self = Tok::If;
        const THEN: Self = Tok::Then;
        const ELSE: Self = Tok::Else;
    }
    impl NatTokens for Tok {
        const INTEGER: Self = Tok::Integer;
        const SUCC: Self = Tok::Succ;
        const PRED: Self = Tok::Pred;
        const ISZERO: Self = Tok::IsZero;
    }

    const SPEC: LexSpec<Tok> = LexSpec {
        keywords: &[
            ("true", Tok::True),
            ("false", Tok::False),
            ("if", Tok::If),
            ("then", Tok::Then),
            ("else", Tok::Else),
            ("succ", Tok::Succ),
            ("pred", Tok::Pred),
            ("iszero", Tok::IsZero),
        ],
        symbols: &[("(", Tok::LParen), (")", Tok::RParen)],
        integer: Some(Tok::Integer),
        words: Words::Reject("no variables"),
        ..LexSpec::EMPTY
    };

    type Stream<'a> = TokenStream<'a, Tok>;
    type PErr = ParseError<Tok>;

    fn term(stream: &mut Stream<'_>) -> Result<NatTerm, PErr> {
        prefixed(stream)
    }

    fn prefixed(stream: &mut Stream<'_>) -> Result<NatTerm, PErr> {
        if let Some(parsed) = parse_nat_prefixed(stream, &prefixed) {
            return parsed;
        }
        atom(stream)
    }

    fn atom(stream: &mut Stream<'_>) -> Result<NatTerm, PErr> {
        if let Some(parsed) = parse_bool_atom(stream, &term) {
            return parsed;
        }
        if let Some(parsed) = parse_nat_atom(stream) {
            return parsed;
        }
        match stream.peek_kind() {
            Some(Tok::LParen) => delimited(stream, Tok::LParen, Tok::RParen, term),
            _ => Err(stream.unexpected()),
        }
    }

    fn parse(source: &str) -> Result<NatTerm, PErr> {
        let lines = LineScanner::scan(source).unwrap();
        let tokens = lex(&SPEC, &lines).unwrap();
        parse_complete(&tokens, term)
    }

    fn t(source: &str) -> NatTerm {
        parse(source).unwrap()
    }

    crate::compose_rules! { enum StepRule { Bool(BoolStepRule), Nat(NatStepRule) } }
    crate::compose_rules! { enum EvalRule { Value(ValueRule), Bool(BoolEvalRule), Nat(NatEvalRule) } }
    crate::compose_rules! { enum TypingRule { Bool(BoolTypingRule), Nat(NatTypingRule) } }

    struct Small;
    impl Step for Small {
        type State = NatTerm;
        type Rule = StepRule;
        fn is_final(t: &NatTerm) -> bool {
            t.is_value()
        }
        fn step(t: &NatTerm) -> Option<Transition<StepRule, NatTerm>> {
            fn reduce(t: &NatTerm) -> Option<(StepRule, NatTerm, Path)> {
                let mut sub = |s: &NatTerm| reduce(s).map(|(_, t, p)| (t, p));
                match t {
                    NatTerm::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
                    NatTerm::Nat(n) => step_nats(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
                }
            }
            let (rule, next, path) = reduce(t)?;
            Some(Transition::new(rule, t.clone(), next).at(path))
        }
    }

    struct Big;
    impl BigStep for Big {
        type Term = NatTerm;
        type Value = NatTerm;
        type Rule = EvalRule;
        type Error = EvalError<NatTerm>;
        fn evaluate(term: &NatTerm) -> Result<EvalDerivation<Self>, Self::Error> {
            let mut sub = |s: &NatTerm| Self::evaluate(s).map_err(|e| Located::at(e, Vec::new()));
            match term {
                NatTerm::Bool(n) => eval_bools(term, n, &mut sub),
                NatTerm::Nat(n) => eval_nats(term, n, &mut sub),
            }
            .map_err(|l| l.error)
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    enum Ty {
        Bool,
        Nat,
    }
    impl fmt::Display for Ty {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "{self:?}")
        }
    }
    impl crate::features::types::Subtyping for Ty {}
    impl BoolType for Ty {
        fn bool() -> Self {
            Ty::Bool
        }
    }
    impl NatType for Ty {
        fn nat() -> Self {
            Ty::Nat
        }
    }
    use super::super::types::BoolType;

    struct Typ;
    type Der = TypingDer<NatTerm, Ty, TypingRule>;
    impl Typ {
        fn locate(t: &NatTerm) -> Result<Der, Located<TypeError<Ty>>> {
            let mut sub = |s: &NatTerm| Self::locate(s);
            match t {
                NatTerm::Bool(n) => type_bools(t, &Context::empty(), n, Order::LeftToRight, &mut sub),
                NatTerm::Nat(n) => type_nats(t, &Context::empty(), n, &mut sub),
            }
        }
    }
    impl Typing for Typ {
        type Term = NatTerm;
        type Type = Ty;
        type Rule = TypingRule;
        type Error = TypeError<Ty>;
        fn check(t: &NatTerm) -> Result<Der, Self::Error> {
            Self::locate(t).map_err(|l| l.error)
        }
    }

    #[test]
    fn iszero_of_pred_of_succ_zero_is_a_bool_that_evaluates_to_true() {
        let term = t("iszero (pred (succ 0))");
        assert_eq!(Typ::type_of(&term).unwrap(), Ty::Bool);
        assert_eq!(Big::evaluate(&term).unwrap().conclusion.value, t("true"));
    }

    #[test]
    fn succ_true_is_ill_typed_and_stuck() {
        let term = t("succ true");
        assert_eq!(Typ::check(&term).unwrap_err().to_string(), "`succ` expects a Nat, found `Bool`");
        assert!(Small::step(&term).is_none() && !term.is_value());
        assert_eq!(
            Big::evaluate(&term).unwrap_err().to_string(),
            "`succ` expects a number, found `true`"
        );
    }

    #[test]
    fn small_step_walks_pred_succ_to_a_value() {
        let step = Small::step(&t("pred (succ (succ 0))")).unwrap();
        assert_eq!(step.rule.name(), "E-PredSucc");
        assert_eq!(step.to, t("1"));
    }

    #[test]
    fn numerals_print_as_numbers_and_prefixes_parenthesise() {
        assert_eq!(t("3").to_string(), "3");
        assert_eq!(t("pred (succ true)").to_string(), "pred (succ true)");
        assert_eq!(t("succ succ 0").to_string(), "2");
    }

    #[test]
    fn a_numeral_over_the_limit_is_a_parse_error() {
        assert!(matches!(parse("101"), Err(ParseError::IntegerTooLarge { max: 100, .. })));
        assert!(parse("100").is_ok());
    }

    #[test]
    fn composed_rules_keep_the_books_order() {
        let step: Vec<_> = StepRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(&step[..4], ["E-IfTrue", "E-IfFalse", "E-If", "E-Succ"]);
        let eval: Vec<_> = EvalRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(&eval[..4], ["B-Value", "B-IfTrue", "B-IfFalse", "B-Succ"]);
    }
}
