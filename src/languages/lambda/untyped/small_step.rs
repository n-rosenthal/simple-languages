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
#[derive(Clone, Copy)]
enum Kind {
    App1,
    App2,
    AppAbs,
    Abs,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Mode {
    /// Call-by-value; `left_first` diz se a função é avaliada antes do argumento.
    Value { left_first: bool },
    Name,
    Normal,
}

/// A regra mais externa, o termo seguinte e o caminho do redex (índices de
/// filho: λ → corpo `0`; aplicação → função `0`, argumento `1`), sem montar
/// a `Transition`.
fn reduce(mode: Mode, term: &Term) -> Option<(Kind, Term, Path)> {
    // o redex de um filho, com o índice dele na frente do caminho
    fn through(index: usize, (_, inner, mut path): (Kind, Term, Path)) -> (Term, Path) {
        path.insert(0, index);
        (inner, path)
    }

    match term {
        Term::Var(_) => None,

        // só a ordem normal reduz sob λ
        Term::Lambda { param, body } => {
            if mode != Mode::Normal {
                return None;
            }
            let (inner, path) = through(0, reduce(mode, body)?);
            Some((Kind::Abs, Term::lambda(param.clone(), inner), path))
        }

        Term::App { func, arg } => match mode {
            Mode::Value { left_first } => {
                // o filho visitado primeiro, até virar valor; depois o outro
                let func_pending = !func.is_value();
                let arg_pending = !arg.is_value();
                let reduce_func = func_pending && (left_first || !arg_pending);
                let reduce_arg = arg_pending && (!left_first || !func_pending);

                if reduce_func {
                    let (inner, path) = through(0, reduce(mode, func)?); // função travada: o termo todo trava
                    return Some((Kind::App1, Term::app(inner, (**arg).clone()), path));
                }
                if reduce_arg {
                    let (inner, path) = through(1, reduce(mode, arg)?);
                    return Some((Kind::App2, Term::app((**func).clone(), inner), path));
                }
                match &**func {
                    Term::Lambda { param, body } => {
                        Some((Kind::AppAbs, body.substitute(param, arg), vec![]))
                    }
                    _ => None,
                }
            }

            Mode::Name | Mode::Normal => {
                if let Term::Lambda { param, body } = &**func {
                    return Some((Kind::AppAbs, body.substitute(param, arg), vec![]));
                }
                if let Some(step) = reduce(mode, func) {
                    let (inner, path) = through(0, step);
                    return Some((Kind::App1, Term::app(inner, (**arg).clone()), path));
                }
                // a função é neutra: só a ordem normal continua pelo argumento
                if mode == Mode::Normal {
                    let (inner, path) = through(1, reduce(mode, arg)?);
                    return Some((Kind::App2, Term::app((**func).clone(), inner), path));
                }
                None
            }
        },
    }
}

/// Call-by-value, com a ordem `O` de visita da aplicação (função e argumento).
pub struct CallByValue<O = LeftToRight>(PhantomData<fn() -> O>);

impl<O: OrderPolicy<Construct>> CallByValue<O> {
    fn mode() -> Mode {
        Mode::Value { left_first: O::order(&Construct::App).left_first() }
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
        let (kind, next, path) = reduce(Mode::Name, term)?;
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
        reduce(Mode::Normal, term).is_none()
    }

    fn step(term: &Term) -> Option<Transition<NormalOrderRule, Term>> {
        let (kind, next, path) = reduce(Mode::Normal, term)?;
        let rule = match kind {
            Kind::App1 => NormalOrderRule::App1,
            Kind::App2 => NormalOrderRule::App2,
            Kind::AppAbs => NormalOrderRule::AppAbs,
            Kind::Abs => NormalOrderRule::Abs,
        };
        Some(Transition::new(rule, term.clone(), next).at(path))
    }
}
