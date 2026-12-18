//! Aritmética (TAPL, caps. 3 e 8): duas linguagens e uma família de variantes.
//!
//! * [`integer`]: inteiros de 64 bits e booleanos, com `+ - * < == && ||` e
//!   `if`. É a linguagem `arith`.
//! * [`natural`]: a aritmética do livro, com `true`, `false`, `0`, `succ`,
//!   `pred`, `iszero` e `if`, mais as extensões `not` e `+ - * < == && ||`
//!   sobre naturais. Uma família de linguagens, escolhida por
//!   [`Variant`](natural::Variant): `untyped-arith`, `typed-arith`,
//!   `arith-extensions` e as suas ordens de avaliação.
//! * [`operator`]: o que as duas compartilham, os operadores binários.
//!
//! As duas não compartilham o termo: um numeral do livro é uma cadeia de
//! `succ`, e um inteiro é um literal de máquina; imprimem, tipam e reduzem de
//! formas diferentes.

pub mod integer;
pub mod natural;
pub mod operator;

pub use integer::Arith;
pub use natural::{
    ArithExtensions, ArithExtensionsMixed, ArithExtensionsRtl, Family, TypedArith, UntypedArith,
};
pub use operator::BinaryOp;
