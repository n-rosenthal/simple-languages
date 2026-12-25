//! O fragmento `Pairs`: pares e projeções (TAPL, cap. 11.6).
//!
//! `t ::= {t, t} | t.1 | t.2` (aqui escritos `(t, t)`, `t.1`, `t.2`). Um par é
//! valor quando os dois componentes são valores: quem diz é `FamilyTerm::is_value`
//! da linguagem. O parser fica para a linguagem, porque `(` também agrupa.

use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::term::FamilyTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Pairs<T> {
    /// `(a, b)`
    Pair(Box<T>, Box<T>),
    /// `t.1`
    Fst(Box<T>),
    /// `t.2`
    Snd(Box<T>),
}

pub trait HasPairs: FamilyTerm {
    fn from_pairs(node: Pairs<Self>) -> Self;
    fn as_pairs(&self) -> Option<&Pairs<Self>>;
}

/// O que o tipo da linguagem precisa ter para tipar pares: `T1 × T2`.
pub trait ProdType: Clone + PartialEq + fmt::Display {
    fn prod(first: Self, second: Self) -> Self;
    fn as_prod(&self) -> Option<(&Self, &Self)>;
}

crate::rules! {
    pub enum PairStepRule {
        PairBeta1 => "E-PairBeta1" { [] => r"\{v_1, v_2\}.1 \to v_1" },
        PairBeta2 => "E-PairBeta2" { [] => r"\{v_1, v_2\}.2 \to v_2" },
        Proj1 => "E-Proj1" { [r"t_1 \to t_1'"] => r"t_1.1 \to t_1'.1" },
        Proj2 => "E-Proj2" { [r"t_1 \to t_1'"] => r"t_1.2 \to t_1'.2" },
        Pair1 => "E-Pair1" { [r"t_1 \to t_1'"] => r"\{t_1, t_2\} \to \{t_1', t_2\}" },
        Pair2 => "E-Pair2" { [r"t_2 \to t_2'"] => r"\{v_1, t_2\} \to \{v_1, t_2'\}" },
    }
}

crate::rules! {
    pub enum PairEvalRule {
        Pair => "E-Pair" {
            [r"t_1 \Downarrow v_1", r"t_2 \Downarrow v_2"] => r"\{t_1, t_2\} \Downarrow \{v_1, v_2\}"
        },
        Proj1 => "E-Proj1" { [r"t \Downarrow \{v_1, v_2\}"] => r"t.1 \Downarrow v_1" },
        Proj2 => "E-Proj2" { [r"t \Downarrow \{v_1, v_2\}"] => r"t.2 \Downarrow v_2" },
    }
}

crate::rules! {
    pub enum PairTypingRule {
        Pair => "T-Pair" {
            [r"\Gamma \vdash t_1 : T_1", r"\Gamma \vdash t_2 : T_2"]
                => r"\Gamma \vdash \{t_1, t_2\} : T_1 \times T_2"
        },
        Proj1 => "T-Proj1" {
            [r"\Gamma \vdash t_1 : T_{11} \times T_{12}"] => r"\Gamma \vdash t_1.1 : T_{11}"
        },
        Proj2 => "T-Proj2" {
            [r"\Gamma \vdash t_1 : T_{11} \times T_{12}"] => r"\Gamma \vdash t_1.2 : T_{12}"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PairEvalError<T> {
    /// `fst`/`snd` de um valor que não é par.
    ExpectedPair { operator: &'static str, found: T },
}

impl<T: fmt::Display> fmt::Display for PairEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::ExpectedPair { operator, found } = self;
        write!(f, "`{operator}` expects a pair, found `{found}`")
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PairTypeError<Ty> {
    ExpectedProduct { operator: &'static str, found: Ty },
}

impl<Ty: fmt::Display> fmt::Display for PairTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::ExpectedProduct { operator, found } = self;
        write!(f, "`{operator}` expects a product type, found `{found}`")
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for PairEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for PairTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_pairs<T>(node: &Pairs<T>) -> Vec<&T> {
    match node {
        Pairs::Pair(a, b) => vec![a, b],
        Pairs::Fst(t) | Pairs::Snd(t) => vec![t],
    }
}

pub fn rebuild_pairs<T: HasPairs>(node: &Pairs<T>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    let mut next = |what: &str| Box::new(kids.next().unwrap_or_else(|| panic!("missing child: {what}")));
    T::from_pairs(match node {
        Pairs::Pair(..) => Pairs::Pair(next("first"), next("second")),
        Pairs::Fst(_) => Pairs::Fst(next("operand")),
        Pairs::Snd(_) => Pairs::Snd(next("operand")),
    })
}

pub fn same_node_pairs<T>(a: &Pairs<T>, b: &Pairs<T>) -> bool {
    std::mem::discriminant(a) == std::mem::discriminant(b)
}

// --- semântica estrutural ------------------------------------------------------

pub fn step_pairs<T: HasPairs>(
    node: &Pairs<T>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(PairStepRule, T, Path)> {
    fn through<T>(index: usize, (inner, mut path): (T, Path)) -> (T, Path) {
        path.insert(0, index);
        (inner, path)
    }
    match node {
        Pairs::Pair(a, b) => {
            if !a.is_value() {
                let (inner, path) = through(0, sub(a)?);
                return Some((PairStepRule::Pair1, T::from_pairs(Pairs::Pair(Box::new(inner), b.clone())), path));
            }
            let (inner, path) = through(1, sub(b)?);
            Some((PairStepRule::Pair2, T::from_pairs(Pairs::Pair(a.clone(), Box::new(inner))), path))
        }
        Pairs::Fst(t) | Pairs::Snd(t) => {
            let first = matches!(node, Pairs::Fst(_));
            if let Some(Pairs::Pair(a, b)) = t.as_pairs() {
                if a.is_value() && b.is_value() {
                    return Some(if first {
                        (PairStepRule::PairBeta1, (**a).clone(), vec![])
                    } else {
                        (PairStepRule::PairBeta2, (**b).clone(), vec![])
                    });
                }
            }
            let (inner, path) = through(0, sub(t)?);
            Some(if first {
                (PairStepRule::Proj1, T::from_pairs(Pairs::Fst(Box::new(inner))), path)
            } else {
                (PairStepRule::Proj2, T::from_pairs(Pairs::Snd(Box::new(inner))), path)
            })
        }
    }
}

// --- semântica natural ---------------------------------------------------------

pub fn eval_pairs<T, R, E>(
    term: &T,
    node: &Pairs<T>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasPairs,
    R: Rule + From<PairEvalRule>,
    E: From<PairEvalError<T>>,
{
    match node {
        Pairs::Pair(a, b) => {
            let a = sub(a).map_err(|e| e.under(0))?;
            let b = sub(b).map_err(|e| e.under(1))?;
            let value = T::from_pairs(Pairs::Pair(
                Box::new(a.conclusion.value.clone()),
                Box::new(b.conclusion.value.clone()),
            ));
            Ok(Derivation::node(
                Eval { term: term.clone(), value },
                PairEvalRule::Pair.into(),
                vec![a, b],
            ))
        }
        Pairs::Fst(t) | Pairs::Snd(t) => {
            let first = matches!(node, Pairs::Fst(_));
            let operator = if first { "fst" } else { "snd" };
            let inner = sub(t).map_err(|e| e.under(0))?;
            let value = match inner.conclusion.value.as_pairs() {
                Some(Pairs::Pair(a, b)) => (**if first { a } else { b }).clone(),
                _ => {
                    return Err(Located::at(
                        PairEvalError::ExpectedPair { operator, found: inner.conclusion.value.clone() }
                            .into(),
                        vec![0],
                    ))
                }
            };
            let rule = if first { PairEvalRule::Proj1 } else { PairEvalRule::Proj2 };
            Ok(Derivation::node(Eval { term: term.clone(), value }, rule.into(), vec![inner]))
        }
    }
}

// --- tipagem -------------------------------------------------------------------

pub fn type_pairs<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Pairs<T>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasPairs,
    Ty: ProdType,
    R: Rule + From<PairTypingRule>,
    E: From<PairTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Pairs::Pair(a, b) => {
            let a = sub(ctx, a).map_err(|e| e.under(0))?;
            let b = sub(ctx, b).map_err(|e| e.under(1))?;
            let ty = Ty::prod(a.conclusion.ty.clone(), b.conclusion.ty.clone());
            Ok(Derivation::node(judgement(ty), PairTypingRule::Pair.into(), vec![a, b]))
        }
        Pairs::Fst(t) | Pairs::Snd(t) => {
            let first = matches!(node, Pairs::Fst(_));
            let operator = if first { "fst" } else { "snd" };
            let inner = sub(ctx, t).map_err(|e| e.under(0))?;
            let ty = match inner.conclusion.ty.as_prod() {
                Some((a, b)) => (if first { a } else { b }).clone(),
                None => {
                    return Err(Located::at(
                        PairTypeError::ExpectedProduct { operator, found: inner.conclusion.ty.clone() }
                            .into(),
                        vec![0],
                    ))
                }
            };
            let rule = if first { PairTypingRule::Proj1 } else { PairTypingRule::Proj2 };
            Ok(Derivation::node(judgement(ty), rule.into(), vec![inner]))
        }
    }
}

// --- impressão, AST ------------------------------------------------------------

/// A projeção só dispensa parênteses no operando se ele for átomo.
fn operand<T: FamilyTerm>(t: &T) -> String {
    if t.is_atom() { t.to_string() } else { format!("({t})") }
}

pub fn fmt_pairs<T: FamilyTerm>(node: &Pairs<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Pairs::Pair(a, b) => write!(f, "({a}, {b})"),
        Pairs::Fst(t) => write!(f, "{}.1", operand(&**t)),
        Pairs::Snd(t) => write!(f, "{}.2", operand(&**t)),
    }
}

pub fn latex_pairs<T: FamilyTerm>(node: &Pairs<T>) -> String {
    let wrap = |t: &T| if t.is_atom() { t.to_latex() } else { format!("({})", t.to_latex()) };
    match node {
        Pairs::Pair(a, b) => format!(r"\{{{}, {}\}}", a.to_latex(), b.to_latex()),
        Pairs::Fst(t) => format!("{}.1", wrap(t)),
        Pairs::Snd(t) => format!("{}.2", wrap(t)),
    }
}

pub fn outline_pairs<T>(node: &Pairs<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Pairs::Pair(a, b) => Outline::new("pair", vec![sub(a), sub(b)]),
        Pairs::Fst(t) => Outline::new("fst", vec![sub(t)]),
        Pairs::Snd(t) => Outline::new("snd", vec![sub(t)]),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::Rule;
    use crate::backbone::syntax::binders::Syntax;
    use crate::features::toy::*;

    fn pair_of_bools() -> Toy {
        pair(if_(tru(), fls(), tru()), unit())
    }

    #[test]
    fn prints_pairs_and_projections() {
        assert_eq!(pair_of_bools().to_string(), "(if true then false else true, unit)");
        assert_eq!(fst(var("p")).to_string(), "p.1");
        assert_eq!(snd(app(var("f"), var("x"))).to_string(), "(f x).2");
    }

    #[test]
    fn a_pair_is_a_value_when_both_components_are() {
        assert!(pair(tru(), unit()).is_value());
        assert!(!pair_of_bools().is_value());
    }

    #[test]
    fn small_step_reduces_left_then_right_then_projects() {
        let t = fst(pair(if_(tru(), fls(), tru()), if_(fls(), tru(), unit())));
        let (rules, last) = run(t);
        assert_eq!(rules, ["E-Proj1", "E-Proj1", "E-PairBeta1"]);
        assert_eq!(last, fls());
    }

    #[test]
    fn the_second_component_waits_for_the_first() {
        let t = pair(if_(tru(), fls(), tru()), if_(fls(), tru(), unit()));
        let (rule, _, path) = step(&t).unwrap();
        assert_eq!((rule.name(), path), ("E-Pair1", vec![0]));
        let t = pair(fls(), if_(fls(), tru(), unit()));
        let (rule, _, path) = step(&t).unwrap();
        assert_eq!((rule.name(), path), ("E-Pair2", vec![1]));
    }

    #[test]
    fn projecting_a_non_pair_is_stuck() {
        assert!(step(&fst(tru())).is_none());
    }

    #[test]
    fn big_step_evaluates_both_components() {
        let d = eval(&snd(pair(tru(), if_(tru(), fls(), tru())))).unwrap();
        assert_eq!(d.conclusion.value, fls());
        assert_eq!(d.rule.name(), "E-Proj2");
        assert_eq!(d.premises[0].rule.name(), "E-Pair");
    }

    #[test]
    fn big_step_blames_the_operand_that_is_not_a_pair() {
        let err = eval(&fst(tru())).unwrap_err();
        assert_eq!(err.path, vec![0]);
        assert!(matches!(
            err.error,
            Failure::Pair(PairEvalError::ExpectedPair { operator: "fst", .. })
        ));
    }

    #[test]
    fn typing_gives_the_product_and_its_components() {
        assert_eq!(type_of(&pair(tru(), unit())), Ok(Ty::Prod(Box::new(Ty::Bool), Box::new(Ty::Unit))));
        assert_eq!(type_of(&fst(pair(tru(), unit()))), Ok(Ty::Bool));
        assert_eq!(type_of(&snd(pair(tru(), unit()))), Ok(Ty::Unit));
    }

    #[test]
    fn a_projection_of_a_non_product_is_located_at_the_operand() {
        let err = type_of(&snd(tru())).unwrap_err();
        assert_eq!(err.path, vec![0]);
        assert_eq!(
            err.error,
            TFailure::Pair(PairTypeError::ExpectedProduct { operator: "snd", found: Ty::Bool })
        );
        assert_eq!(
            PairTypeError::ExpectedProduct { operator: "snd", found: Ty::Bool }.to_string(),
            "`snd` expects a product type, found `Bool`"
        );
    }

    #[test]
    fn an_error_inside_a_component_carries_its_index() {
        let err = type_of(&pair(tru(), fst(unit()))).unwrap_err();
        assert_eq!(err.path, vec![1, 0]);
    }

    #[test]
    fn a_projected_function_can_be_applied() {
        let id = abs("x", Ty::Bool, var("x"));
        let t = app(fst(pair(id, unit())), tru());
        assert_eq!(type_of(&t), Ok(Ty::Bool));
        assert_eq!(eval(&t).unwrap().conclusion.value, tru());
        assert_eq!(run(t).1, tru());
    }

    #[test]
    fn substitution_goes_into_pairs() {
        let t = pair(var("x"), var("y")).substitute("x", &tru());
        assert_eq!(t, pair(tru(), var("y")));
    }

    #[test]
    fn rule_names_follow_the_book() {
        let names: Vec<_> = PairStepRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(names, ["E-PairBeta1", "E-PairBeta2", "E-Proj1", "E-Proj2", "E-Pair1", "E-Pair2"]);
    }
}
