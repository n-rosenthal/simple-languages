//! Fragmentos: cada construção de uma linguagem (booleanos, naturais,
//! operadores...) com a sua sintaxe e as suas regras, escritas uma só vez e
//! genéricas sobre o termo final. Uma linguagem *herda* um fragmento
//! compondo-o no seu termo; ver `docs/superpowers/specs`.

pub mod core;
pub mod term;
pub mod types;
pub mod bools;
pub mod nats;
pub mod lambda;
pub mod lets;
pub mod pairs;
pub mod records;
pub mod variants;
pub mod refs;
pub mod ty;
pub mod exceptions;
pub mod fix;
pub mod lists;
pub mod recursive;
pub mod poly;
pub mod exist;
#[cfg(test)]
pub(crate) mod toy;
pub mod operators;
pub mod spans;
