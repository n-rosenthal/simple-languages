//! Semântica natural (big-step): o julgamento `t ⇓ v`.
//!
//! Não há iteração: a avaliação é recursiva e produz uma [`Derivation`]
//! completa. Por isso não existe a noção de "travado". Se nenhuma
//! derivação existe, o resultado é um erro. Em big-step, um termo que
//! trava e um que diverge são indistinguíveis (TAPL, cap. 3); ambos
//! simplesmente não têm derivação.

use std::marker::PhantomData;

use super::capability::NotDefined;
use super::derivation::{Derivation, Eval};
use super::Rule;

/// A derivação de avaliação de uma linguagem `B`.
pub type EvalDerivation<B> = Derivation<
    Eval<<B as BigStep>::Term, <B as BigStep>::Value>,
    <B as BigStep>::Rule,
>;

pub trait BigStep {
    /// A linguagem tem esta semântica? Falso em [`NoBigStep`].
    const DEFINED: bool = true;

    type Term: Clone;
    type Value: Clone;
    type Rule: Rule;
    type Error: std::error::Error;

    /// Deriva `t ⇓ v`.
    fn evaluate(term: &Self::Term) -> Result<EvalDerivation<Self>, Self::Error>;

    /// Onde (caminho de filhos, como em `Outline`) está o subtermo culpado
    /// pelo erro de avaliação de `term`; `None` se a linguagem não localiza
    /// erros ou se avaliar tem sucesso. Quando a falha acontece dentro de um
    /// corpo já instanciado (que não existe no texto), o culpado é a
    /// aplicação que o instanciou.
    fn error_path(_term: &Self::Term) -> Option<Vec<usize>> {
        None
    }

    /// Só o valor, descartando a derivação.
    fn value_of(term: &Self::Term) -> Result<Self::Value, Self::Error> {
        Self::evaluate(term).map(|derivation| derivation.conclusion.value)
    }

    fn rules() -> &'static [Self::Rule] { <Self::Rule as Rule>::all() }
}

crate::rules! {
    pub enum NoBigStepRule {
        Undefined => "E-Undefined",
    }
}

/// O marcador de uma linguagem sem semântica natural: avaliar sempre falha
/// com [`NotDefined`]. Escreve-se `type Big = NoBigStep<Term, Value>`.
pub struct NoBigStep<T, V>(PhantomData<fn() -> (T, V)>);

impl<T: Clone, V: Clone> BigStep for NoBigStep<T, V> {
    const DEFINED: bool = false;

    type Term = T;
    type Value = V;
    type Rule = NoBigStepRule;
    type Error = NotDefined;

    fn evaluate(_: &T) -> Result<EvalDerivation<Self>, NotDefined> {
        Err(NotDefined)
    }
}