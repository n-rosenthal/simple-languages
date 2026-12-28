//! O sistema de tipos: o julgamento `Γ ⊢ t : T`.
//!
//! Cada linguagem implementa [`Typing`]. O resultado de uma checagem
//! bem-sucedida é uma [`Derivation`] completa, não só o tipo: a ordem
//! pós-fixada das regras e a árvore em LaTeX saem dela.
//!
//! Se nenhuma derivação existe, o resultado é um erro de tipo. Isso é o
//! oposto da semântica estrutural, em que "nenhuma regra se aplica" é um
//! resultado normal (um termo travado).

use std::convert::Infallible;
use std::fmt;
use std::marker::PhantomData;

use crate::backbone::ToLatex;

use super::derivation::{Derivation, Typed};
use super::Rule;

/// A derivação de tipagem de uma linguagem `T`.
pub type TypingDerivation<T> = Derivation<
    Typed<<T as Typing>::Term, <T as Typing>::Type>,
    <T as Typing>::Rule,
>;

pub trait Typing {
    /// A linguagem tem sistema de tipos? Falso nos marcadores ([`NoTyping`]).
    const DEFINED: bool = true;

    type Term: Clone;
    type Type: Clone;
    type Rule: Rule;
    type Error: std::error::Error;

    /// Deriva `⊢ t : T` para um termo fechado (Γ vazio).
    ///
    /// Linguagens com contexto mantêm um `check_in` próprio, que estende Γ,
    /// e chamam-no a partir daqui com Γ vazio.
    fn check(term: &Self::Term) -> Result<TypingDerivation<Self>, Self::Error>;

    /// Onde (caminho de filhos, como em `Outline`) está o subtermo culpado
    /// pelo erro de tipo de `term`; `None` se a linguagem não localiza erros.
    fn error_path(_term: &Self::Term) -> Option<Vec<usize>> {
        None
    }

    /// Só o tipo, descartando a derivação.
    fn type_of(term: &Self::Term) -> Result<Self::Type, Self::Error> {
        Self::check(term).map(|derivation| derivation.conclusion.ty)
    }

    /// O termo é bem tipado?
    fn is_well_typed(term: &Self::Term) -> bool {
        Self::check(term).is_ok()
    }

    /// O tipo depois de um passo (`after`) serve no lugar do de antes (`before`)?
    /// Preservação (TAPL 9.3.9) pede igualdade; com subtipos, pede `after <: before`
    /// (um `if` de tipo `{a: Bool}` pode passar a um registro com mais campos).
    fn preserves(before: &Self::Type, after: &Self::Type) -> bool
    where
        Self::Type: PartialEq,
    {
        before == after
    }

    /// As regras de tipagem aplicadas em ordem pós-fixada.
    fn rules() -> &'static [Self::Rule] { <Self::Rule as Rule>::all() }
}

// =============================================================================
// Linguagens sem tipos
// =============================================================================

/// O único tipo de uma linguagem não-tipada.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Untyped;

impl fmt::Display for Untyped {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("Untyped")
    }
}

impl ToLatex for Untyped {
    fn to_latex(&self) -> String {
        r"\mathsf{Untyped}".to_string()
    }
}

crate::rules! {
    pub enum NoTypingRule {
        Any => "T-Any" { [] => r"\vdash t : \mathsf{Untyped}" },
    }
}

/// `Typing` para linguagens sem sistema de tipos. Para o código genérico (as
/// leis, o driver) a tipagem simplesmente não existe (`DEFINED` é falso); se
/// alguém a chamar assim mesmo, todo termo é bem tipado, com o tipo
/// [`Untyped`]. Escreve-se `type Typing = NoTyping<Term>`.
pub struct NoTyping<T>(PhantomData<fn() -> T>);

impl<T: Clone> Typing for NoTyping<T> {
    const DEFINED: bool = false;

    type Term = T;
    type Type = Untyped;
    type Rule = NoTypingRule;
    type Error = Infallible;

    fn check(term: &T) -> Result<TypingDerivation<Self>, Infallible> {
        Ok(Derivation::axiom(
            Typed::closed(term.clone(), Untyped),
            NoTypingRule::Any,
        ))
    }
}
