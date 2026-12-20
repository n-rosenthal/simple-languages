#![allow(dead_code)]
#[macro_use]
pub mod backbone;
#[allow(unused_imports, unused_variables, unreachable_code)]
pub mod booleans {
    include!("generated/booleans.rs");
}

#[cfg(test)]
mod tests;
