//! Os traits de semântica: regras, derivações, passos, big-step,
//! máquinas e tipagem. Cada linguagem os implementa.

pub mod capability;
pub mod rule;
pub mod derivation;
pub mod step;
pub mod big_step;
pub mod typing;
pub mod laws;
pub mod order;
pub mod substitution;

#[cfg(test)]
pub(crate) mod toy;

pub use big_step::{BigStep, EvalDerivation, NoBigStep, NoBigStepRule};
pub use capability::NotDefined;
pub use derivation::{Derivation, Eval, Reduces, Typed};
pub use rule::{Rule, Schema};
pub use step::{
    run, run_with_fuel, steps, NoSmallStep, NoStepRule, Outcome, Path, Step, Trace, Transition,
    DEFAULT_FUEL,
};
pub use typing::{NoTyping, NoTypingRule, Typing, TypingDerivation, Untyped};
pub use order::{Fixed, LeftToRight, Order, OrderPolicy, RightToLeft};
pub use substitution::{
    DeBruijnSubstitution, DefinitionSupport, NamedDefinitions, NamedSubstitutionTerm, NoDefinitions,
};
