//! Sistemas de transição: o julgamento `s → s'`.
//!
//! [`Step`] descreve *um* passo. Para a semântica estrutural (small-step)
//! o estado é o próprio termo; para uma máquina abstrata (ver
//! [`super::machine`]) é uma configuração. O driver [`run`] itera os
//! passos e diz como a execução terminou:
//!
//! - [`Outcome::Final`]: chegou a um estado final (um valor, ou uma
//!   máquina que parou);
//! - [`Outcome::Stuck`]: não é final e nenhuma regra se aplica. Um termo
//!   travado é uma forma normal que não é valor (TAPL, cap. 3), um
//!   resultado *normal*, não um erro;
//! - [`Outcome::OutOfFuel`]: o limite de passos acabou (provável
//!   divergência).
//!
//! O contraste com [`super::big_step`] e [`super::typing`] é de
//! propósito: lá, "nenhuma regra se aplica" significa que não há
//! derivação, e o resultado é um erro.

use std::fmt;
use std::marker::PhantomData;

use crate::backbone::ToLatex;

use super::derivation::Reduces;
use super::Rule;

/// Limite de passos de [`run`]. Use [`run_with_fuel`] para outro valor.
///
/// É pequeno de propósito: a máquina clona a configuração a cada passo, e
/// um termo divergente (ω) deve falhar rápido num REPL ou numa página web.
pub const DEFAULT_FUEL: usize = 10_000;

// =============================================================================
// Transition
// =============================================================================

/// Um passo `from → to`, justificado por `rule`.
///
/// `rule` é a regra *mais externa*; as regras de congruência das
/// premissas (E-Bin1, E-If, ...) não ficam registradas aqui.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Transition<R, S> {
    pub rule: R,
    pub from: S,
    pub to: S,
    /// Onde, em `from`, a regra foi aplicada: a lista de índices de filho
    /// (na ordem de [`Outline`](crate::backbone::render::outline::Outline)) da raiz até
    /// o redex. Vazio = a raiz. `None` nas semânticas que não registram isso.
    pub redex: Option<Path>,
}

/// Um caminho da raiz de um termo até um subtermo: índices de filho.
pub type Path = Vec<usize>;

impl<R, S> Transition<R, S> {
    pub fn new(rule: R, from: S, to: S) -> Self {
        Self { rule, from, to, redex: None }
    }

    /// Registra onde (em `from`) a regra foi aplicada.
    pub fn at(mut self, path: Path) -> Self {
        self.redex = Some(path);
        self
    }
}

impl<R, S: Clone> Transition<R, S> {
    /// O julgamento `from → to`, para uso em derivações.
    pub fn judgment(&self) -> Reduces<S> {
        Reduces { from: self.from.clone(), to: self.to.clone() }
    }
}

// =============================================================================
// Step
// =============================================================================

pub trait Step {
    /// A linguagem tem esta semântica? Falso em [`NoSmallStep`].
    const DEFINED: bool = true;

    type State: Clone;
    type Rule: Rule;

    /// O passo a partir de `state`, ou `None` se nenhuma regra se aplica.
    /// É uma função (não uma relação): a semântica é determinística.
    fn step(state: &Self::State) -> Option<Transition<Self::Rule, Self::State>>;

    /// Estado final: um valor (small-step) ou uma máquina parada.
    /// Estados finais não dão passos (ver `laws::final_states_do_not_step`).
    fn is_final(state: &Self::State) -> bool;

    /// As regras de avaliação aplicadas em ordem pós-fixada.
    fn rules() -> &'static [Self::Rule] { <Self::Rule as Rule>::all() }
}

// =============================================================================
// Sem semântica estrutural
// =============================================================================

crate::rules! {
    pub enum NoStepRule {
        Undefined => "E-Undefined",
    }
}

/// O marcador de uma linguagem sem semântica estrutural: nenhum termo dá
/// passo e nenhum é final. Escreve-se `type Small = NoSmallStep<Term>`.
pub struct NoSmallStep<T>(PhantomData<fn() -> T>);

impl<T: Clone> Step for NoSmallStep<T> {
    const DEFINED: bool = false;

    type State = T;
    type Rule = NoStepRule;

    fn step(_: &T) -> Option<Transition<NoStepRule, T>> {
        None
    }

    fn is_final(_: &T) -> bool {
        false
    }
}

// =============================================================================
// Outcome e Trace
// =============================================================================

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
    Final,
    Stuck,
    OutOfFuel,
}

impl fmt::Display for Outcome {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Outcome::Final => "final",
            Outcome::Stuck => "stuck",
            Outcome::OutOfFuel => "out of fuel",
        })
    }
}

/// O histórico de uma execução.
///
/// Os impls de `Debug` e `Clone` são manuais: o `derive` exigiria que o
/// tipo marcador `S` (por exemplo `ArithSmallStep`) também os tivesse.
pub struct Trace<S: Step> {
    pub start: S::State,
    pub steps: Vec<Transition<S::Rule, S::State>>,
    pub final_state: S::State,
    pub outcome: Outcome,
}

impl<S: Step> Trace<S> {
    pub fn is_final(&self) -> bool {
        self.outcome == Outcome::Final
    }

    pub fn is_stuck(&self) -> bool {
        self.outcome == Outcome::Stuck
    }

    pub fn is_out_of_fuel(&self) -> bool {
        self.outcome == Outcome::OutOfFuel
    }

    /// Número de passos dados.
    pub fn len(&self) -> usize {
        self.steps.len()
    }

    pub fn is_empty(&self) -> bool {
        self.steps.is_empty()
    }

    /// As regras aplicadas, na ordem.
    pub fn rules(&self) -> Vec<S::Rule> {
        self.steps.iter().map(|t| t.rule).collect()
    }
}

impl<S: Step> Clone for Trace<S> {
    fn clone(&self) -> Self {
        Self {
            start: self.start.clone(),
            steps: self.steps.clone(),
            final_state: self.final_state.clone(),
            outcome: self.outcome,
        }
    }
}

impl<S: Step> fmt::Debug for Trace<S>
where
    S::State: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Trace")
            .field("start", &self.start)
            .field("steps", &self.steps)
            .field("final_state", &self.final_state)
            .field("outcome", &self.outcome)
            .finish()
    }
}

impl<S: Step> Trace<S>
where
    S::State: fmt::Display,
{
    /// Uma linha por passo, com a regra entre colchetes.
    pub fn to_text(&self) -> String {
        self.to_text_limited(usize::MAX)
    }

    /// Como [`Trace::to_text`], mas mostra no máximo `max_steps` passos
    /// (traces de termos divergentes têm milhares de linhas).
    pub fn to_text_limited(&self, max_steps: usize) -> String {
        let mut out = format!("{}\n", self.start);
        let shown = self.steps.len().min(max_steps);

        for t in &self.steps[..shown] {
            out.push_str(&format!("→ {}  [{}]\n", t.to, t.rule));
        }
        if self.steps.len() > shown {
            out.push_str(&format!(
                "… {} more steps omitted; last state:\n→ {}\n",
                self.steps.len() - shown,
                self.final_state
            ));
        }
        if self.outcome != Outcome::Final {
            out.push_str(&format!("({})\n", self.outcome));
        }
        out
    }
}

impl<S: Step> Trace<S>
where
    S::State: ToLatex,
{
    /// Uma cadeia `t0 →[r1] t1 →[r2] t2`, alinhada (requer `amsmath`).
    pub fn to_latex(&self) -> String {
        self.to_latex_limited(usize::MAX)
    }

    /// Como [`Trace::to_latex`], mostrando no máximo `max_steps` passos.
    pub fn to_latex_limited(&self, max_steps: usize) -> String {
        self.chain(max_steps, |rule| rule.to_latex())
    }

    /// A mesma cadeia para o KaTeX (que não tem `\textsc`).
    pub fn to_katex_limited(&self, max_steps: usize) -> String {
        self.chain(max_steps, |rule| rule.to_katex())
    }

    fn chain(&self, max_steps: usize, label: impl Fn(&S::Rule) -> String) -> String {
        if self.steps.is_empty() && self.outcome == Outcome::Final {
            return self.start.to_latex();
        }

        let shown = self.steps.len().min(max_steps);
        let mut rows: Vec<String> = self.steps[..shown]
            .iter()
            .enumerate()
            .map(|(i, t)| {
                let arrow = format!(r"&\xrightarrow{{{}}} {}", label(&t.rule), t.to.to_latex());
                if i == 0 {
                    format!("{} {}", self.start.to_latex(), arrow)
                } else {
                    arrow
                }
            })
            .collect();

        if shown == 0 {
            rows.push(self.start.to_latex());
        }
        if self.steps.len() > shown {
            rows.push(format!(r"&\ \cdots\ {}", self.final_state.to_latex()));
        }
        if self.outcome != Outcome::Final {
            rows.push(format!(r"&\ \text{{\small ({})}}", self.outcome));
        }

        format!("\\begin{{aligned}}{}\\end{{aligned}}", rows.join(" \\\\\n"))
    }
}

// =============================================================================
// Drivers
// =============================================================================

/// Itera `step` até um estado final, um estado travado, ou `fuel` passos.
///
/// A ordem das checagens importa: um estado final nunca é "sem fuel", e um
/// estado travado é reportado como travado mesmo se o fuel acabou.
pub fn run_with_fuel<S: Step>(start: S::State, fuel: usize) -> Trace<S> {
    let mut current = start.clone();
    let mut steps = Vec::new();

    let outcome = loop {
        if S::is_final(&current) {
            break Outcome::Final;
        }

        match S::step(&current) {
            None => break Outcome::Stuck,
            Some(_) if steps.len() >= fuel => break Outcome::OutOfFuel,
            Some(transition) => {
                current = transition.to.clone();
                steps.push(transition);
            }
        }
    };

    Trace { start, steps, final_state: current, outcome }
}

/// [`run_with_fuel`] com [`DEFAULT_FUEL`].
pub fn run<S: Step>(start: S::State) -> Trace<S> {
    run_with_fuel::<S>(start, DEFAULT_FUEL)
}

/// Os passos de forma preguiçosa (para um REPL "passo a passo").
/// Termina em um estado final ou travado; não há limite de fuel.
pub struct Steps<S: Step> {
    current: S::State,
}

pub fn steps<S: Step>(start: S::State) -> Steps<S> {
    Steps { current: start }
}

impl<S: Step> Iterator for Steps<S> {
    type Item = Transition<S::Rule, S::State>;

    fn next(&mut self) -> Option<Self::Item> {
        if S::is_final(&self.current) {
            return None;
        }
        let transition = S::step(&self.current)?;
        self.current = transition.to.clone();
        Some(transition)
    }
}
