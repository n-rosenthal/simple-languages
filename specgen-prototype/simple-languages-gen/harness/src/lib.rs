#![allow(dead_code)]
#[macro_use]
pub mod backbone;
#[allow(unused_imports, unused_variables, unreachable_code)]
pub mod booleans {
    include!("generated/booleans.rs");
}

#[allow(unused_imports, unused_variables, unreachable_code)]
pub mod nats {
    include!("generated/nats.rs");
}

#[cfg(test)]
mod tests;
#[cfg(test)]
mod arith;
