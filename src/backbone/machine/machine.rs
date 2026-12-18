//! Máquinas abstratas.
//!
//! Uma máquina é um [`Step`] cujo estado é uma *configuração* (código,
//! pilha, ambiente, memória, ...) em vez de um termo. [`Machine`] só
//! acrescenta a ponte entre os dois mundos:
//!
//! - [`Machine::load`]: termo → configuração inicial (a "compilação");
//! - [`Machine::unload`]: configuração final → valor.
//!
//! Com isso é possível verificar a correção da máquina contra a semântica
//! natural (ver `laws::machine_agrees_with_big_step`).
//!
//! Máquinas com referências (cap. 13) guardam uma [`crate::backbone::Store`]
//! dentro do próprio estado.

use crate::backbone::semantics::{run_with_fuel, Step, Trace, DEFAULT_FUEL};

/// O resultado de executar um termo em uma máquina.
pub struct Execution<M: Machine> {
    pub trace: Trace<M>,
    /// `Some` só se a execução terminou em um estado final do qual
    /// `unload` extrai um valor.
    pub value: Option<M::Value>,
}

pub trait Machine: Step {
    type Term;
    type Value;

    /// A configuração inicial para `term`.
    fn load(term: &Self::Term) -> Self::State;

    /// O valor de uma configuração final. `None` para uma configuração
    /// que não é final, ou final mas malformada (pilha com sobras, por
    /// exemplo, que normalmente indica um erro na máquina).
    fn unload(state: &Self::State) -> Option<Self::Value>;

    /// Carrega `term`, executa e extrai o valor.
    fn execute(term: &Self::Term) -> Execution<Self>
    where
        Self: Sized,
    {
        Self::execute_with_fuel(term, DEFAULT_FUEL)
    }

    fn execute_with_fuel(term: &Self::Term, fuel: usize) -> Execution<Self>
    where
        Self: Sized,
    {
        let trace = run_with_fuel::<Self>(Self::load(term), fuel);

        let value = if trace.is_final() {
            Self::unload(&trace.final_state)
        } else {
            None
        };

        Execution { trace, value }
    }
}
