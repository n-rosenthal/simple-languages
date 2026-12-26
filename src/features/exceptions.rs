//! O fragmento `Exceptions`: `raise` e `try ... catch ...` (TAPL, cap. 14).
//!
//! `t ::= raise t | try t catch t`. A forma é a do `stlc-ext`: o tratador é um termo
//! que substitui o `try` quando o corpo levanta (o valor levantado é descartado).
//!
//! **A propagação é escrita uma vez, fora dos outros fragmentos.** No passo
//! pequeno, `raise v` (com `v` valor) é um termo travado: quem o enxerga como filho
//! na posição que está avaliando fica sem passo. A linguagem usa [`raised_value`]
//! na recursão `sub` que entrega a cada fragmento; se algum filho levantou e o
//! fragmento não achou passo, o termo inteiro vira `raise v` ([`propagate`]). Nenhum
//! fragmento precisa de regras `E-AppRaise1/2`, `E-IfRaise` etc.: a ordem de avaliação
//! de cada um decide, sozinha, qual filho é visto. No passo grande o `raise` é o erro
//! `Raised` (localizado no `raise`): ele sobe pelos `?` como qualquer erro, e só o
//! `try` o captura ([`Uncaught`]).
//!
//! **Tipos.** `raise t : ⊥` para qualquer `t` bem tipado; o `try` une os tipos do
//! corpo e do tratador com [`ExceptionType::join`]. Sem subtipos, `⊥` só une com o
//! próprio `⊥` ou com o outro lado; quem tiver subtipos sobrescreve `join`. Os
//! outros fragmentos ainda comparam tipos por igualdade, então um `raise` só
//! tipa dentro de um `try` ou onde o tipo `⊥` é aceito.

use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::term::FamilyTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Exceptions<T> {
    /// `raise t`
    Raise(Box<T>),
    /// `try body catch handler`
    Try { body: Box<T>, handler: Box<T> },
}

pub trait HasExceptions: FamilyTerm {
    fn from_exceptions(node: Exceptions<Self>) -> Self;
    fn as_exceptions(&self) -> Option<&Exceptions<Self>>;
}

/// O que o tipo da linguagem precisa ter para tipar exceções.
pub trait ExceptionType: Clone + PartialEq + fmt::Display {
    /// O tipo de `raise t` (`⊥`).
    fn bottom() -> Self;
    fn is_bottom(&self) -> bool;
    /// O tipo de um termo que pode ter qualquer um dos dois tipos (o `try`).
    /// Sem subtipos: o mesmo tipo, ou um lado `⊥`.
    fn join(a: &Self, b: &Self) -> Option<Self> {
        if a == b || b.is_bottom() {
            Some(a.clone())
        } else if a.is_bottom() {
            Some(b.clone())
        } else {
            None
        }
    }
}

/// Um erro de avaliação que sabe dizer se é uma exceção levantada.
pub trait Uncaught<T> {
    fn raised(&self) -> Option<&T>;
}

crate::rules! {
    pub enum ExceptionStepRule {
        Raise => "E-Raise" {
            [r"t_1 \to t_1'"] => r"\mathsf{raise}\ t_1 \to \mathsf{raise}\ t_1'"
        },
        TryV => "E-TryV" {
            [] => r"\mathsf{try}\ v_1\ \mathsf{catch}\ t_2 \to v_1"
        },
        TryRaise => "E-TryRaise" {
            [] => r"\mathsf{try}\ (\mathsf{raise}\ v_{11})\ \mathsf{catch}\ t_2 \to t_2"
        },
        Try => "E-Try" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{try}\ t_1\ \mathsf{catch}\ t_2 \to \mathsf{try}\ t_1'\ \mathsf{catch}\ t_2"
        },
        Propagate => "E-Propagate" {
            [r"t_i = \mathsf{raise}\ v"] => r"C[t_i] \to \mathsf{raise}\ v"
        },
    }
}

crate::rules! {
    pub enum ExceptionEvalRule {
        TryV => "E-TryV" {
            [r"t_1 \Downarrow v_1"] => r"\mathsf{try}\ t_1\ \mathsf{catch}\ t_2 \Downarrow v_1"
        },
        TryRaise => "E-TryRaise" {
            [r"t_1\ \mathsf{raises}", r"t_2 \Downarrow v_2"]
                => r"\mathsf{try}\ t_1\ \mathsf{catch}\ t_2 \Downarrow v_2"
        },
    }
}

crate::rules! {
    pub enum ExceptionTypingRule {
        Raise => "T-Raise" {
            [r"\Gamma \vdash t_1 : T_{exn}"] => r"\Gamma \vdash \mathsf{raise}\ t_1 : \bot"
        },
        Try => "T-Try" {
            [r"\Gamma \vdash t_1 : T", r"\Gamma \vdash t_2 : T"]
                => r"\Gamma \vdash \mathsf{try}\ t_1\ \mathsf{catch}\ t_2 : T"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExceptionEvalError<T> {
    /// Um `raise` que nenhum `try` capturou.
    Raised { value: T },
}

impl<T: fmt::Display> fmt::Display for ExceptionEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::Raised { value } = self;
        write!(f, "uncaught exception `{value}`")
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExceptionTypeError<Ty> {
    /// O corpo e o tratador de um `try` não têm um tipo comum.
    TryMismatch { body: Ty, handler: Ty },
}

impl<Ty: fmt::Display> fmt::Display for ExceptionTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::TryMismatch { body, handler } = self;
        write!(f, "`try` body has type `{body}`, but the handler has type `{handler}`")
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for ExceptionEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for ExceptionTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_exceptions<T>(node: &Exceptions<T>) -> Vec<&T> {
    match node {
        Exceptions::Raise(t) => vec![t],
        Exceptions::Try { body, handler } => vec![body, handler],
    }
}

pub fn rebuild_exceptions<T: HasExceptions>(node: &Exceptions<T>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    let mut next = |what: &str| Box::new(kids.next().unwrap_or_else(|| panic!("missing child: {what}")));
    T::from_exceptions(match node {
        Exceptions::Raise(_) => Exceptions::Raise(next("payload")),
        Exceptions::Try { .. } => Exceptions::Try { body: next("body"), handler: next("handler") },
    })
}

pub fn same_node_exceptions<T>(a: &Exceptions<T>, b: &Exceptions<T>) -> bool {
    std::mem::discriminant(a) == std::mem::discriminant(b)
}

// --- semântica estrutural ------------------------------------------------------

/// O valor de `raise v` (com `v` valor): o termo que nenhum passo reduz e que sobe.
pub fn raised_value<T: HasExceptions>(t: &T) -> Option<&T> {
    match t.as_exceptions() {
        Some(Exceptions::Raise(v)) if v.is_value() => Some(v),
        _ => None,
    }
}

/// O passo de propagação: o contexto inteiro vira `raise v`, no redex em `[]`.
pub fn propagate<T: HasExceptions>(value: T) -> (ExceptionStepRule, T, Path) {
    (ExceptionStepRule::Propagate, T::from_exceptions(Exceptions::Raise(Box::new(value))), vec![])
}

pub fn step_exceptions<T: HasExceptions>(
    node: &Exceptions<T>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(ExceptionStepRule, T, Path)> {
    match node {
        Exceptions::Raise(t) => {
            if t.is_value() {
                return None; // `raise v` é o sinal: quem o contém é que o propaga
            }
            let (inner, mut path) = sub(t)?;
            path.insert(0, 0);
            Some((ExceptionStepRule::Raise, T::from_exceptions(Exceptions::Raise(Box::new(inner))), path))
        }
        Exceptions::Try { body, handler } => {
            if body.is_value() {
                return Some((ExceptionStepRule::TryV, (**body).clone(), vec![]));
            }
            if raised_value(&**body).is_some() {
                return Some((ExceptionStepRule::TryRaise, (**handler).clone(), vec![]));
            }
            let (inner, mut path) = sub(body)?;
            path.insert(0, 0);
            let next = T::from_exceptions(Exceptions::Try { body: Box::new(inner), handler: handler.clone() });
            Some((ExceptionStepRule::Try, next, path))
        }
    }
}

// --- semântica natural ---------------------------------------------------------

pub fn eval_exceptions<T, R, E>(
    term: &T,
    node: &Exceptions<T>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasExceptions,
    R: Rule + From<ExceptionEvalRule>,
    E: From<ExceptionEvalError<T>> + Uncaught<T>,
{
    match node {
        Exceptions::Raise(t) => {
            let inner = sub(t).map_err(|e| e.under(0))?;
            Err(Located::at(ExceptionEvalError::Raised { value: inner.conclusion.value }.into(), vec![]))
        }
        Exceptions::Try { body, handler } => match sub(body) {
            Ok(body) => Ok(Derivation::node(
                Eval { term: term.clone(), value: body.conclusion.value.clone() },
                ExceptionEvalRule::TryV.into(),
                vec![body],
            )),
            Err(e) if e.error.raised().is_some() => {
                let handler = sub(handler).map_err(|e| e.under(1))?;
                Ok(Derivation::node(
                    Eval { term: term.clone(), value: handler.conclusion.value.clone() },
                    ExceptionEvalRule::TryRaise.into(),
                    vec![handler],
                ))
            }
            Err(e) => Err(e.under(0)),
        },
    }
}

// --- tipagem -------------------------------------------------------------------

pub fn type_exceptions<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Exceptions<T>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasExceptions,
    Ty: ExceptionType,
    R: Rule + From<ExceptionTypingRule>,
    E: From<ExceptionTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Exceptions::Raise(t) => {
            let inner = sub(ctx, t).map_err(|e| e.under(0))?;
            Ok(Derivation::node(judgement(Ty::bottom()), ExceptionTypingRule::Raise.into(), vec![inner]))
        }
        Exceptions::Try { body, handler } => {
            let body = sub(ctx, body).map_err(|e| e.under(0))?;
            let handler = sub(ctx, handler).map_err(|e| e.under(1))?;
            let Some(ty) = Ty::join(&body.conclusion.ty, &handler.conclusion.ty) else {
                return Err(Located::at(
                    ExceptionTypeError::TryMismatch {
                        body: body.conclusion.ty.clone(),
                        handler: handler.conclusion.ty.clone(),
                    }
                    .into(),
                    vec![1],
                ));
            };
            Ok(Derivation::node(judgement(ty), ExceptionTypingRule::Try.into(), vec![body, handler]))
        }
    }
}

// --- impressão, AST ------------------------------------------------------------

pub fn fmt_exceptions<T: FamilyTerm>(node: &Exceptions<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Exceptions::Raise(t) if t.is_atom() => write!(f, "raise {t}"),
        Exceptions::Raise(t) => write!(f, "raise ({t})"),
        Exceptions::Try { body, handler } => write!(f, "try {body} catch {handler}"),
    }
}

pub fn latex_exceptions<T: FamilyTerm>(node: &Exceptions<T>) -> String {
    match node {
        Exceptions::Raise(t) if t.is_atom() => format!(r"\mathsf{{raise}}\ {}", t.to_latex()),
        Exceptions::Raise(t) => format!(r"\mathsf{{raise}}\ ({})", t.to_latex()),
        Exceptions::Try { body, handler } => format!(
            r"\mathsf{{try}}\ {}\ \mathsf{{catch}}\ {}",
            body.to_latex(),
            handler.to_latex()
        ),
    }
}

pub fn outline_exceptions<T>(node: &Exceptions<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Exceptions::Raise(t) => Outline::new("raise", vec![sub(t)]),
        Exceptions::Try { body, handler } => Outline::new("try", vec![sub(body), sub(handler)]),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::Rule;
    use crate::backbone::syntax::binders::Syntax;
    use crate::features::lets::Lets;
    use crate::features::toy::*;

    #[test]
    fn prints_raise_and_try() {
        assert_eq!(raise(unit()).to_string(), "raise unit");
        assert_eq!(raise(app(var("f"), var("x"))).to_string(), "raise (f x)");
        assert_eq!(try_catch(var("a"), var("b")).to_string(), "try a catch b");
        assert_eq!(app(try_catch(var("a"), var("b")), var("c")).to_string(), "(try a catch b) c");
    }

    #[test]
    fn raise_waits_for_its_payload_then_is_stuck() {
        let (rules, last) = run(raise(if_(tru(), fls(), tru())));
        assert_eq!(rules, ["E-Raise"]);
        assert_eq!(last, raise(fls()));
        assert!(!last.is_value());
    }

    #[test]
    fn try_returns_a_value_body() {
        let (rules, last) = run(try_catch(tru(), fls()));
        assert_eq!(rules, ["E-TryV"]);
        assert_eq!(last, tru());
    }

    #[test]
    fn try_runs_the_handler_when_the_body_raises() {
        let (rules, last) = run(try_catch(raise(unit()), fls()));
        assert_eq!(rules, ["E-TryRaise"]);
        assert_eq!(last, fls());
    }

    #[test]
    fn a_raise_propagates_one_level_per_step_through_other_fragments() {
        // fst (true, raise unit) -> fst (raise unit) -> raise unit
        let t = fst(pair(tru(), raise(unit())));
        let (rule, next, path) = step(&t).unwrap();
        assert_eq!((rule.name(), &path[..]), ("E-Proj1", &[0usize][..]));
        assert_eq!(next, fst(raise(unit())));
        let (rules, last) = run(t);
        assert_eq!(rules, ["E-Proj1", "E-Propagate"]);
        assert_eq!(last, raise(unit()));
    }

    #[test]
    fn propagation_follows_each_fragments_evaluation_order() {
        // `if` só olha a condição; o ramo `raise` não é avaliado.
        let (_, last) = run(if_(tru(), fls(), raise(unit())));
        assert_eq!(last, fls());
        // a aplicação avalia a função antes do argumento
        let t = app(raise(tru()), raise(fls()));
        assert_eq!(run(t).1, raise(tru()));
        // um valor à esquerda deixa o `raise` da direita subir
        let t = pair(tru(), raise(fls()));
        assert_eq!(run(t).1, raise(fls()));
        // `let` só avalia o termo ligado
        let t = Toy::Let(Lets::Let { binder: "x".into(), bound: Box::new(raise(unit())), body: Box::new(raise(tru())) });
        assert_eq!(run(t).1, raise(unit()));
    }

    #[test]
    fn a_raise_inside_a_lambda_body_does_not_fire_until_applied() {
        let f = abs("x", Ty::Bool, raise(var("x")));
        assert!(step(&f).is_none());
        let (_, last) = run(try_catch(app(f, tru()), fls()));
        assert_eq!(last, fls());
    }

    #[test]
    fn a_nested_raise_is_caught_by_the_nearest_try() {
        let inner = try_catch(pair(tru(), raise(unit())), unit());
        let t = try_catch(inner, fls());
        let (rules, last) = run(t);
        assert_eq!(last, unit());
        // o `try` de dentro captura (visto de fora como a congruência `E-Try`);
        // o de fora só devolve o valor do tratador
        assert_eq!(rules.last(), Some(&"E-TryV"));
    }

    #[test]
    fn the_raised_value_is_what_the_raise_carries() {
        let t = raise(raise(tru()));
        assert_eq!(run(t).1, raise(tru()));
    }

    #[test]
    fn big_step_catches_and_returns_the_handler() {
        let d = eval(&try_catch(pair(tru(), raise(unit())), fls())).unwrap();
        assert_eq!(d.conclusion.value, fls());
        assert_eq!(d.rule.name(), "E-TryRaise");
        let d = eval(&try_catch(tru(), fls())).unwrap();
        assert_eq!(d.rule.name(), "E-TryV");
    }

    #[test]
    fn big_step_uncaught_raise_is_a_located_error() {
        let t = pair(tru(), raise(if_(tru(), fls(), tru())));
        let e = eval(&t).unwrap_err();
        assert_eq!(e.path, vec![1]);
        assert_eq!(e.error, Failure::Exception(ExceptionEvalError::Raised { value: fls() }));
    }

    #[test]
    fn big_step_errors_other_than_raise_are_not_caught() {
        let t = try_catch(fst(tru()), fls());
        let e = eval(&t).unwrap_err();
        assert_eq!(e.path, vec![0, 0]);
        assert!(matches!(e.error, Failure::Pair(_)));
    }

    #[test]
    fn small_and_big_step_agree() {
        let t = try_catch(snd(pair(raise(tru()), fls())), unit());
        let (_, small) = run(t.clone());
        assert_eq!(eval(&t).unwrap().conclusion.value, small);
    }

    #[test]
    fn types_raise_as_bottom_and_try_as_the_join() {
        assert_eq!(type_of(&raise(unit())).unwrap(), Ty::Bot);
        assert_eq!(type_of(&try_catch(tru(), fls())).unwrap(), Ty::Bool);
        assert_eq!(type_of(&try_catch(raise(unit()), fls())).unwrap(), Ty::Bool);
        assert_eq!(type_of(&try_catch(tru(), raise(unit()))).unwrap(), Ty::Bool);
        let d = typ(&Context::empty(), &try_catch(tru(), fls())).unwrap();
        assert_eq!(d.rule.name(), "T-Try");
    }

    #[test]
    fn try_with_incompatible_branches_is_located_at_the_handler() {
        let e = type_of(&try_catch(tru(), unit())).unwrap_err();
        assert_eq!(e.path, vec![1]);
        assert!(matches!(e.error, TFailure::Exception(ExceptionTypeError::TryMismatch { .. })));
    }

    #[test]
    fn the_payload_is_type_checked() {
        let e = type_of(&raise(var("nope"))).unwrap_err();
        assert_eq!(e.path, vec![0]);
    }

    #[test]
    fn substitution_goes_through_try() {
        let t = try_catch(var("x"), raise(var("x")));
        assert_eq!(t.substitute("x", &tru()), try_catch(tru(), raise(tru())));
    }
}
