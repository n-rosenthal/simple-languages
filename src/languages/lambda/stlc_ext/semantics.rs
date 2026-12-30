//! Executar o `stlc-ext`: tipar, avaliar com combustível sobre um armazenamento, e
//! dizer em palavras o que deu errado e onde.

use std::fmt;

use crate::backbone::render::outline::Located;
use crate::backbone::syntax::binders::Syntax;
use crate::features::exceptions::raised_value;
use crate::features::refs::Store;
use crate::features::term::FamilyTerm;

use super::term::*;

/// O armazenamento `μ` do `stlc-ext`.
pub type ExtStore = Store<Term>;

/// Como uma execução termina.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Outcome {
    /// Um valor.
    Value(Term),
    /// Uma exceção que nenhum `try` capturou, com o valor levantado.
    Raised(Term),
    /// Nem valor nem passo: o termo está travado (um termo mal tipado).
    Stuck(Term),
    OutOfFuel,
}

impl fmt::Display for Outcome {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Outcome::Value(v) => write!(f, "{v}"),
            Outcome::Raised(v) => write!(f, "uncaught exception: {v}"),
            Outcome::Stuck(t) => write!(f, "stuck at: {t}"),
            Outcome::OutOfFuel => write!(f, "out of fuel"),
        }
    }
}

/// Passos pequenos até um valor, uma exceção sem tratador, um termo travado ou o
/// fim do combustível (um passo gasta uma unidade).
pub fn eval_with_fuel(term: &Term, store: &mut ExtStore, mut fuel: usize) -> Outcome {
    let mut current = term.clone();
    loop {
        if current.is_value() {
            return Outcome::Value(current);
        }
        if let Some(v) = raised_value(&current) {
            return Outcome::Raised(v.clone());
        }
        if fuel == 0 {
            return Outcome::OutOfFuel;
        }
        fuel -= 1;
        match step_in(&current, store) {
            Some((_, next, _)) => current = next,
            None => return Outcome::Stuck(current),
        }
    }
}

/// O subtermo de `term` no caminho de índices de filhos.
pub fn subterm_at<'a>(term: &'a Term, path: &[usize]) -> Option<&'a Term> {
    path.iter().try_fold(term, |t, &i| t.children().get(i).copied())
}

/// A mensagem de um erro localizado, com o trecho do termo que o causou.
pub fn describe<E: fmt::Display>(error: &Located<E>, term: &Term) -> String {
    match subterm_at(term, &error.path) {
        Some(culprit) if !error.path.is_empty() => format!("{}\n  at: {culprit}", error.error),
        _ => error.error.to_string(),
    }
}

/// Como [`describe`], mas, havendo o texto `source` de onde `term` veio, aponta
/// o culpado no texto (a linha e um `^`) em vez de imprimir o subtermo.
pub fn describe_in<E: fmt::Display>(source: &str, error: &Located<E>, term: &Term) -> String {
    if let Some(text) = super::spans::locate(source, term, &error.path, &error.error.to_string()) {
        return text;
    }
    describe(error, term)
}

/// Tipa e avalia: `(tipo, resultado)`, ou a mensagem do erro de tipo.
pub fn check_and_eval(term: &Term, store: &mut ExtStore, fuel: usize) -> Result<(Ty, Outcome), String> {
    check_and_eval_in("", term, store, fuel)
}

/// Como [`check_and_eval`], com o texto de onde veio o termo, para apontar o erro nele.
pub fn check_and_eval_in(
    source: &str,
    term: &Term,
    store: &mut ExtStore,
    fuel: usize,
) -> Result<(Ty, Outcome), String> {
    let ty = type_of(term).map_err(|e| describe_in(source, &e, term))?;
    Ok((ty, eval_with_fuel(term, store, fuel)))
}

/// Como [`check_and_eval`], num armazenamento novo.
pub fn run_term(term: &Term, fuel: usize) -> Result<(Ty, Outcome), String> {
    check_and_eval(term, &mut ExtStore::new(), fuel)
}

/// Texto → tipo e resultado, com as mensagens de erro prontas.
pub fn run_source(source: &str, fuel: usize) -> Result<(Ty, Outcome), String> {
    let term = super::syntax::parse_ext_source(source)?;
    check_and_eval_in(source, &term, &mut ExtStore::new(), fuel)
}

// --- mensagens -------------------------------------------------------------------

impl fmt::Display for EvalFailure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Lambda(e) => e.fmt(f),
            Self::Core(e) => e.fmt(f),
            Self::Pair(e) => e.fmt(f),
            Self::Record(e) => e.fmt(f),
            Self::Variant(e) => e.fmt(f),
            Self::Ref(e) => e.fmt(f),
            Self::Exception(e) => e.fmt(f),
            Self::Recursive(e) => e.fmt(f),
            Self::Fix(e) => e.fmt(f),
            Self::List(e) => e.fmt(f),
            Self::TooDeep { limit } => write!(
                f,
                "big-step evaluation nested more than {limit} levels deep: the term probably diverges (small-step shows it with a fuel limit)"
            ),
        }
    }
}

impl fmt::Display for TypeFailure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Lambda(e) => e.fmt(f),
            Self::Core(e) => e.fmt(f),
            Self::Pair(e) => e.fmt(f),
            Self::Record(e) => e.fmt(f),
            Self::Variant(e) => e.fmt(f),
            Self::Ref(e) => e.fmt(f),
            Self::Exception(e) => e.fmt(f),
            Self::Recursive(e) => e.fmt(f),
            Self::Fix(e) => e.fmt(f),
            Self::List(e) => e.fmt(f),
        }
    }
}
