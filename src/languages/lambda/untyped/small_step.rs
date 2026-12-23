//! Semântica estrutural de `lambda`: três estratégias (TAPL, cap. 5.3).
//!
//! **Call-by-value** (valores: as abstrações):
//!
//! ```text
//!   t1 → t1'            ⟹  t1 t2 → t1' t2            (E-App1)
//!   t2 → t2'            ⟹  v1 t2 → v1 t2'            (E-App2)
//!   (λx. t12) v2 → [x ↦ v2] t12                      (E-AppAbs)
//! ```
//!
//! A ordem em que a aplicação visita função e argumento é uma política
//! ([`OrderPolicy`]): `CallByValue<RightToLeft>` avalia o argumento primeiro,
//! com `E-App2` à frente de `E-App1`:
//!
//! ```text
//!   t2 → t2'            ⟹  t1 t2 → t1 t2'            (E-App2)
//!   t1 → t1'            ⟹  t1 v2 → t1' v2            (E-App1)
//!   (λx. t12) v2 → [x ↦ v2] t12                      (E-AppAbs)
//! ```
//!
//! **Call-by-name**: o argumento não é avaliado antes da chamada.
//!
//! ```text
//!   t1 → t1'            ⟹  t1 t2 → t1' t2            (E-App1)
//!   (λx. t12) t2 → [x ↦ t2] t12                      (E-AppAbs)
//! ```
//!
//! **Ordem normal**: o redex mais externo e mais à esquerda, inclusive sob λ.
//! Com `a` um termo que não é abstração e `n` uma forma neutra (`x` ou `n nf`):
//!
//! ```text
//!   a1 → a1'            ⟹  a1 t2 → a1' t2            (E-App1)
//!   t2 → t2'            ⟹  n1 t2 → n1 t2'            (E-App2)
//!   (λx. t12) t2 → [x ↦ t2] t12                      (E-AppAbs)
//!   t → t'              ⟹  λx. t → λx. t'            (E-Abs)
//! ```
//!
//! Uma variável livre, ou `x v`, é uma forma normal que não é valor (travada)
//! no call-by-value e no call-by-name. Na ordem normal o alvo da avaliação é a
//! forma normal, e essas são finais.

use std::marker::PhantomData;

use crate::backbone::semantics::{LeftToRight, OrderPolicy, Path, RightToLeft, Step, Transition};

use crate::features::lambda::{step_lambda, LamStep as Kind, Strategy};
use crate::features::term::FamilyTerm;

use super::terms::{Construct, Term};

crate::rules! {
    pub enum ByValueRule {
        App1 => "E-App1" { [r"t_1 \to t_1'"] => r"t_1\ t_2 \to t_1'\ t_2" },
        App2 => "E-App2" { [r"t_2 \to t_2'"] => r"v_1\ t_2 \to v_1\ t_2'" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ v_2 \to [x \mapsto v_2]\, t_{12}"
        },
    }
}

crate::rules! {
    pub enum ByValueRtlRule {
        App1 => "E-App1" { [r"t_1 \to t_1'"] => r"t_1\ v_2 \to t_1'\ v_2" },
        App2 => "E-App2" { [r"t_2 \to t_2'"] => r"t_1\ t_2 \to t_1\ t_2'" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ v_2 \to [x \mapsto v_2]\, t_{12}"
        },
    }
}

crate::rules! {
    pub enum ByNameRule {
        App1 => "E-App1" { [r"t_1 \to t_1'"] => r"t_1\ t_2 \to t_1'\ t_2" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ t_2 \to [x \mapsto t_2]\, t_{12}"
        },
    }
}

crate::rules! {
    pub enum NormalOrderRule {
        App1 => "E-App1" { [r"a_1 \to a_1'"] => r"a_1\ t_2 \to a_1'\ t_2" },
        App2 => "E-App2" { [r"t_2 \to t_2'"] => r"n_1\ t_2 \to n_1\ t_2'" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ t_2 \to [x \mapsto t_2]\, t_{12}"
        },
        Abs => "E-Abs" { [r"t \to t'"] => r"\lambda x.\, t \to \lambda x.\, t'" },
    }
}

/// A regra aplicada, sem nome de estratégia: cada estratégia converte para a sua.
fn reduce(strategy: Strategy, term: &Term) -> Option<(Kind, Term, Path)> {
    let mut sub = |child: &Term| reduce(strategy, child).map(|(_, next, path)| (next, path));
    step_lambda(term.node(), strategy, &mut sub)
}

type Mode = Strategy;

pub struct CallByValue<O = LeftToRight>(PhantomData<fn() -> O>);

impl<O: OrderPolicy<Construct>> CallByValue<O> {
    fn mode() -> Mode {
        Strategy::Value { left_first: O::order(&Construct::App).left_first() }
    }
}

impl Step for CallByValue<LeftToRight> {
    type State = Term;
    type Rule = ByValueRule;

    fn is_final(term: &Term) -> bool {
        term.is_value()
    }

    fn step(term: &Term) -> Option<Transition<ByValueRule, Term>> {
        let (kind, next, path) = reduce(Self::mode(), term)?;
        let rule = match kind {
            Kind::App1 => ByValueRule::App1,
            Kind::App2 => ByValueRule::App2,
            Kind::AppAbs | Kind::Abs => ByValueRule::AppAbs,
        };
        Some(Transition::new(rule, term.clone(), next).at(path))
    }
}

impl Step for CallByValue<RightToLeft> {
    type State = Term;
    type Rule = ByValueRtlRule;

    fn is_final(term: &Term) -> bool {
        term.is_value()
    }

    fn step(term: &Term) -> Option<Transition<ByValueRtlRule, Term>> {
        let (kind, next, path) = reduce(Self::mode(), term)?;
        let rule = match kind {
            Kind::App1 => ByValueRtlRule::App1,
            Kind::App2 => ByValueRtlRule::App2,
            Kind::AppAbs | Kind::Abs => ByValueRtlRule::AppAbs,
        };
        Some(Transition::new(rule, term.clone(), next).at(path))
    }
}

pub struct CallByName;

impl Step for CallByName {
    type State = Term;
    type Rule = ByNameRule;

    fn is_final(term: &Term) -> bool {
        term.is_value()
    }

    fn step(term: &Term) -> Option<Transition<ByNameRule, Term>> {
        let (kind, next, path) = reduce(Strategy::Name, term)?;
        let rule = match kind {
            Kind::App1 | Kind::App2 => ByNameRule::App1,
            Kind::AppAbs | Kind::Abs => ByNameRule::AppAbs,
        };
        Some(Transition::new(rule, term.clone(), next).at(path))
    }
}

pub struct NormalOrder;

impl Step for NormalOrder {
    type State = Term;
    type Rule = NormalOrderRule;

    /// Uma forma normal: nenhuma regra se aplica.
    fn is_final(term: &Term) -> bool {
        reduce(Strategy::Normal, term).is_none()
    }

    fn step(term: &Term) -> Option<Transition<NormalOrderRule, Term>> {
        let (kind, next, path) = reduce(Strategy::Normal, term)?;
        let rule = match kind {
            Kind::App1 => NormalOrderRule::App1,
            Kind::App2 => NormalOrderRule::App2,
            Kind::AppAbs => NormalOrderRule::AppAbs,
            Kind::Abs => NormalOrderRule::Abs,
        };
        Some(Transition::new(rule, term.clone(), next).at(path))
    }
}
