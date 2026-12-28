//! O fragmento `Fix`: o operador de ponto fixo (TAPL, cap. 11.11).
//!
//! `t ::= fix t`. `fix (λx:T. t) → [x ↦ fix (λx:T. t)] t`: o corpo recebe a própria
//! `fix`, que se desdobra de novo quando é usada. A recursão é call-by-value, então
//! `fix (λf:A->B. λx:A. …)` funciona (o desdobramento é uma abstração, um valor), mas
//! `fix (λx:T. x)` diverge: o passo pequeno gasta o combustível, e o grande desiste
//! ao aninhar demais.
//!
//! O `letrec f : T = t1 in t2` do `stlc-ext` não é um nó: o parser o escreve como
//! `let f = fix (λf:T. t1) in t2`.
//!
//! **Tipos.** `fix t` tem o tipo `B` se `t : A -> B` e `B <: A` (com a política de
//! subtipos padrão, `A = B`: `T-Fix`, `t : T -> T`).

use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::lambda::{Annotation, ArrowType, HasLambda, Lambda};
use super::term::FamilyTerm;
use super::types::Subtyping;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Fix<T> {
    /// `fix t`
    Fix(Box<T>),
}

pub trait HasFix: FamilyTerm {
    fn from_fix(node: Fix<Self>) -> Self;
    fn as_fix(&self) -> Option<&Fix<Self>>;
}

crate::rules! {
    pub enum FixStepRule {
        Beta => "E-FixBeta" {
            [] => r"\mathsf{fix}\ (\lambda x{:}T_1.\, t_2) \to [x \mapsto \mathsf{fix}\ (\lambda x{:}T_1.\, t_2)]\, t_2"
        },
        Fix => "E-Fix" {
            [r"t_1 \to t_1'"] => r"\mathsf{fix}\ t_1 \to \mathsf{fix}\ t_1'"
        },
    }
}

crate::rules! {
    pub enum FixEvalRule {
        Beta => "E-FixBeta" {
            [r"t_1 \Downarrow \lambda x{:}T_1.\, t_2",
             r"[x \mapsto \mathsf{fix}\ (\lambda x{:}T_1.\, t_2)]\, t_2 \Downarrow v"]
                => r"\mathsf{fix}\ t_1 \Downarrow v"
        },
    }
}

crate::rules! {
    pub enum FixTypingRule {
        Fix => "T-Fix" {
            [r"\Gamma \vdash t_1 : T_1 \to T_1"] => r"\Gamma \vdash \mathsf{fix}\ t_1 : T_1"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FixEvalError<T> {
    /// `fix` de um valor que não é uma abstração.
    ExpectedAbstraction { found: T },
}

impl<T: fmt::Display> fmt::Display for FixEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::ExpectedAbstraction { found } = self;
        write!(f, "`fix` expects a function, found `{found}`")
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FixTypeError<Ty> {
    /// O argumento de `fix` não é uma função.
    ExpectedFunction { found: Ty },
    /// O argumento de `fix` não devolve o que recebe.
    NotEndomorphism { argument: Ty, result: Ty },
}

impl<Ty: fmt::Display> fmt::Display for FixTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ExpectedFunction { found } => write!(f, "`fix` expects a function, found `{found}`"),
            Self::NotEndomorphism { argument, result } => write!(
                f,
                "`fix` expects a function from `T` to `T`, but this one takes `{argument}` and returns `{result}`"
            ),
        }
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for FixEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for FixTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_fix<T>(node: &Fix<T>) -> Vec<&T> {
    let Fix::Fix(t) = node;
    vec![t]
}

pub fn rebuild_fix<T: HasFix>(_: &Fix<T>, children: Vec<T>) -> T {
    T::from_fix(Fix::Fix(Box::new(children.into_iter().next().expect("missing child: operand"))))
}

pub fn same_node_fix<T>(_: &Fix<T>, _: &Fix<T>) -> bool {
    true
}

// --- semântica estrutural ------------------------------------------------------

/// `fix (λx:T. body)` com a `fix` inteira no lugar de `x` no corpo.
fn unfold_once<T, A>(whole: &T, function: &T) -> Option<T>
where
    T: HasFix + HasLambda<A>,
    A: Annotation,
{
    match function.as_lambda() {
        Some(Lambda::Abs { param, body, .. }) => Some(body.substitute(param, whole)),
        _ => None,
    }
}

pub fn step_fix<T, A>(
    node: &Fix<T>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(FixStepRule, T, Path)>
where
    T: HasFix + HasLambda<A>,
    A: Annotation,
{
    let Fix::Fix(t) = node;
    if t.is_value() {
        let whole = T::from_fix(node.clone());
        return Some((FixStepRule::Beta, unfold_once::<T, A>(&whole, t)?, vec![]));
    }
    let (inner, mut path) = sub(t)?;
    path.insert(0, 0);
    Some((FixStepRule::Fix, T::from_fix(Fix::Fix(Box::new(inner))), path))
}

// --- semântica natural ---------------------------------------------------------

pub fn eval_fix<T, A, R, E>(
    term: &T,
    node: &Fix<T>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasFix + HasLambda<A>,
    A: Annotation,
    R: Rule + From<FixEvalRule>,
    E: From<FixEvalError<T>>,
{
    let Fix::Fix(t) = node;
    let function = sub(t).map_err(|e| e.under(0))?;
    let whole = T::from_fix(Fix::Fix(Box::new(function.conclusion.value.clone())));
    let Some(unfolded) = unfold_once::<T, A>(&whole, &function.conclusion.value) else {
        return Err(Located::at(
            FixEvalError::ExpectedAbstraction { found: function.conclusion.value.clone() }.into(),
            vec![0],
        ));
    };
    // o corpo desdobrado não é filho de ninguém: um erro dentro dele é do `fix`
    let body = sub(&unfolded).map_err(|e| Located::at(e.error, vec![]))?;
    Ok(Derivation::node(
        Eval { term: term.clone(), value: body.conclusion.value.clone() },
        FixEvalRule::Beta.into(),
        vec![function, body],
    ))
}

// --- tipagem -------------------------------------------------------------------

pub fn type_fix<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Fix<T>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasFix,
    Ty: ArrowType + Subtyping,
    R: Rule + From<FixTypingRule>,
    E: From<FixTypeError<Ty>>,
{
    let Fix::Fix(t) = node;
    let inner = sub(ctx, t).map_err(|e| e.under(0))?;
    let found = inner.conclusion.ty.clone();
    let Some((argument, result)) = found.as_arrow() else {
        return Err(Located::at(FixTypeError::ExpectedFunction { found }.into(), vec![0]));
    };
    if !result.is_subtype_of(argument) {
        let (argument, result) = (argument.clone(), result.clone());
        return Err(Located::at(FixTypeError::NotEndomorphism { argument, result }.into(), vec![0]));
    }
    let ty = result.clone();
    Ok(Derivation::node(Typed::new(ctx.clone(), term.clone(), ty), FixTypingRule::Fix.into(), vec![inner]))
}

// --- impressão, AST ------------------------------------------------------------

pub fn fmt_fix<T: FamilyTerm>(node: &Fix<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let Fix::Fix(t) = node;
    if t.is_atom() { write!(f, "fix {t}") } else { write!(f, "fix ({t})") }
}

pub fn latex_fix<T: FamilyTerm>(node: &Fix<T>) -> String {
    let Fix::Fix(t) = node;
    if t.is_atom() {
        format!(r"\mathsf{{fix}}\ {}", t.to_latex())
    } else {
        format!(r"\mathsf{{fix}}\ ({})", t.to_latex())
    }
}

pub fn outline_fix<T>(node: &Fix<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    let Fix::Fix(t) = node;
    Outline::new("fix", vec![sub(t)])
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::Rule;
    use crate::features::toy::*;

    fn bb() -> Ty {
        Ty::Arrow(Box::new(Ty::Bool), Box::new(Ty::Bool))
    }

    /// `Nat = μN. <zero: Unit, succ: N>`
    fn nat() -> Ty {
        mu("N", variant_ty(vec![("zero", Ty::Unit), ("succ", tvar("N"))]))
    }
    fn nat_body() -> Ty {
        variant_ty(vec![("zero", Ty::Unit), ("succ", nat())])
    }
    fn number(n: usize) -> Toy {
        let mut t = fold(nat(), tag("zero", unit(), nat_body()));
        for _ in 0..n {
            t = fold(nat(), tag("succ", t, nat_body()));
        }
        t
    }
    /// `fix (λeven:Nat->Bool. λn:Nat. case unfold n of <zero=u> => true | <succ=m> => if even m then false else true)`
    fn even() -> Toy {
        let nat_bool = Ty::Arrow(Box::new(nat()), Box::new(Ty::Bool));
        let body = case(
            unfold(nat(), var("n")),
            vec![
                arm("zero", "u", tru()),
                arm("succ", "m", if_(app(var("even"), var("m")), fls(), tru())),
            ],
        );
        fix(abs("even", nat_bool, abs("n", nat(), body)))
    }

    #[test]
    fn fix_unfolds_by_substituting_itself() {
        let f = abs("f", bb(), abs("x", Ty::Bool, app(var("f"), var("x"))));
        let t = fix(f.clone());
        let (rule, next, path) = step(&t).unwrap();
        assert_eq!(rule.name(), "E-FixBeta");
        assert!(path.is_empty());
        // `λx. f x` com `f := fix (λf. …)`
        assert_eq!(next, abs("x", Ty::Bool, app(t.clone(), var("x"))));
        assert!(next.is_value());
    }

    #[test]
    fn fix_waits_for_its_argument() {
        let t = fix(if_(tru(), abs("x", Ty::Bool, var("x")), abs("x", Ty::Bool, var("x"))));
        let (rule, next, path) = step(&t).unwrap();
        assert_eq!((rule.name(), &path[..]), ("E-Fix", &[0usize][..]));
        assert_eq!(next, fix(abs("x", Ty::Bool, var("x"))));
        assert!(!t.is_value());
    }

    #[test]
    fn a_recursive_function_computes() {
        let (rules, last) = run(app(even(), number(0)));
        assert_eq!(last, tru());
        // o `fix` está na posição de função: `run` mostra a regra mais externa
        assert_eq!(rules.first(), Some(&"E-App1"));
        assert_eq!(run(app(even(), number(1))).1, fls());
        assert_eq!(run(app(even(), number(4))).1, tru());
        assert_eq!(run(app(even(), number(5))).1, fls());
    }

    #[test]
    fn a_function_that_never_stops_taking_steps() {
        let t = fix(abs("x", Ty::Bool, var("x")));
        let (_, next, _) = step(&t).unwrap();
        assert_eq!(next, t); // `fix (λx. x)` → `fix (λx. x)`
    }

    #[test]
    fn typing() {
        assert_eq!(type_of(&even()).unwrap(), Ty::Arrow(Box::new(nat()), Box::new(Ty::Bool)));
        assert_eq!(type_of(&app(even(), number(3))).unwrap(), Ty::Bool);
        assert_eq!(type_of(&fix(abs("f", bb(), abs("x", Ty::Bool, var("x"))))).unwrap(), bb());
    }

    #[test]
    fn typing_errors() {
        use crate::features::toy::TFailure;
        let e = type_of(&fix(tru())).unwrap_err();
        assert!(matches!(e.error, TFailure::Fix(FixTypeError::ExpectedFunction { .. })));
        assert_eq!(e.path, vec![0]);
        // `λx:Bool. unit : Bool -> Unit`: devolve o que não recebe
        let e = type_of(&fix(abs("x", Ty::Bool, unit()))).unwrap_err();
        assert!(matches!(e.error, TFailure::Fix(FixTypeError::NotEndomorphism { .. })));
    }

    #[test]
    fn big_step_unfolds_and_evaluates_the_body() {
        let d = eval(&app(even(), number(2))).unwrap();
        assert_eq!(d.conclusion.value, tru());
        let d = eval(&even()).unwrap();
        assert_eq!(d.rule.name(), "E-FixBeta");
        assert_eq!(d.premises.len(), 2);
        // ill-typed: `fix true`
        let e = eval(&fix(tru())).unwrap_err();
        assert!(matches!(e.error, crate::features::toy::Failure::Fix(FixEvalError::ExpectedAbstraction { .. })));
        assert_eq!(e.path, vec![0]);
    }

    #[test]
    fn prints_with_parentheses_where_needed() {
        assert_eq!(fix(var("f")).to_string(), "fix f");
        assert_eq!(fix(app(var("f"), var("x"))).to_string(), "fix (f x)");
        assert_eq!(app(fix(var("f")), var("x")).to_string(), "(fix f) x");
    }
}
