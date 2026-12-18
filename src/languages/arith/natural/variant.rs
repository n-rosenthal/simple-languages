//! As variantes da família: o que muda de uma linguagem para outra.
//!
//! A família `typed-arith` tem um núcleo (termos, parser, as três
//! semânticas e a compilação, em `terms`, `parser`, `typing`, `small_step`,
//! `big_step`, `compile`) e uma [`Variant`] diz o que cada linguagem escolhe:
//!
//! | linguagem                | extensões | tipos | ordem de avaliação / tipagem |
//! |--------------------------|-----------|-------|------------------------------|
//! | `untyped-arith`          | não       | não   | esquerda → direita           |
//! | `typed-arith`            | não       | sim   | esquerda → direita           |
//! | `arith-extensions`       | sim       | sim   | esquerda → direita           |
//! | `arith-extensions-rtl`   | sim       | sim   | direita → esquerda           |
//! | `arith-extensions-mixed` | sim       | sim   | uma ordem por operador       |
//!
//! Para acrescentar uma linguagem: um tipo marcador, um `impl Variant` e uma
//! linha no `registry`.

use std::fmt::Display;
use std::marker::PhantomData;

use crate::backbone::runtime::language::Example;
use crate::backbone::semantics::{
    LeftToRight, NoTyping, Order, OrderPolicy, RightToLeft, Typing, Untyped,
};
use crate::backbone::ToLatex;

use super::terms::{Construct, Term};
use super::typing::TypedArithTyping;
use super::types::Type;

pub trait Variant: Sized + 'static {
    const AXES: &'static [crate::backbone::runtime::language::AxisValue];
    /// O nome da linguagem no CLI.
    const NAME: &'static str;
    const DESCRIPTION: &'static str;

    /// A linguagem aceita as extensões (`not` e os operadores binários)?
    const EXTENDED: bool;

    /// A ordem de avaliação: das semânticas estrutural e natural e da
    /// compilação. Vale para os operadores binários.
    type Eval: OrderPolicy<Construct>;

    /// A ordem em que a tipagem examina os subtermos.
    type Check: OrderPolicy<Construct>;

    type Type: Clone + PartialEq + Display + ToLatex;
    type Typing: Typing<Term = Term, Type = Self::Type>;

    fn examples() -> &'static [Example];
}

/// O núcleo, sem tipos (TAPL, cap. 3): só `untyped-arith`.
pub struct Plain;

/// O núcleo com tipos (TAPL, cap. 8).
pub struct Typed;

/// O núcleo com tipos e as extensões, com ordens de avaliação `E` e de tipagem `C`.
pub struct Extended<E, C>(PhantomData<fn() -> (E, C)>);

/// Uma ordem por operador: `+` e `*` da direita para a esquerda, as
/// comparações e os operadores booleanos da esquerda para a direita, e a
/// tipagem do `if` examina os ramos antes da condição.
pub struct Mixed;

impl OrderPolicy<Construct> for Mixed {
    fn order(construct: &Construct) -> Order {
        match construct {
            Construct::Add | Construct::Mul => Order::RightToLeft,
            Construct::If => Order::Custom(&[1, 2, 0]),
            _ => Order::LeftToRight,
        }
    }
}

const BASE_EXAMPLES: &[Example] = &[
    Example { title: "Um numeral", source: "3" },
    Example { title: "Sucessor e predecessor", source: "pred (succ (succ 0))" },
    Example { title: "Predecessor de zero", source: "pred 0" },
    Example { title: "Teste de zero", source: "iszero (pred (succ 0))" },
    Example { title: "Condicional", source: "if iszero 0 then succ 0 else 0" },
    Example { title: "Só o ramo escolhido executa", source: "if true then 1 else succ true" },
    Example { title: "Mal tipado e travado", source: "succ true" },
    Example { title: "Condição que não é Bool", source: "if 0 then true else false" },
    Example { title: "Ramos de tipos diferentes", source: "if true then 0 else false" },
    Example { title: "Mal tipado, mas ainda assim avalia", source: "if true then 0 else iszero 0" },
    Example { title: "Travado dentro de um valor", source: "succ (pred true)" },
];

const EXTENDED_EXAMPLES: &[Example] = &[
    Example { title: "Soma e produto", source: "(2 + 3) * 4" },
    Example { title: "Precedência", source: "1 + 2 * 3 - 4" },
    Example { title: "Subtração truncada em zero", source: "2 - 5" },
    Example { title: "Comparação", source: "if 1 < 2 then 10 else 20" },
    Example { title: "Lógica", source: "not (1 == 2) && (2 < 3 || false)" },
    Example { title: "Satura em 256 (a máquina também)", source: "100 * 100" },
    Example {
        title: "A ordem importa: esquerda → direita trava de imediato",
        source: "(succ true) + (pred (succ 0))",
    },
    Example {
        title: "A ordem importa: o primeiro erro de tipo",
        source: "(succ true) + (iszero 0)",
    },
    Example { title: "Operandos de tipos errados", source: "true + 1" },
    Example { title: "Só o ramo escolhido executa", source: "if true then 1 else 2 + true" },
    Example { title: "Mal tipado e travado", source: "succ (not 0)" },
];

impl Variant for Plain {
    const NAME: &'static str = "untyped-arith";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = &[
        crate::backbone::runtime::language::AxisValue::new("domain", "natural"),
        crate::backbone::runtime::language::AxisValue::new("typing", "untyped"),
        crate::backbone::runtime::language::AxisValue::new("extensions", "none"),
        crate::backbone::runtime::language::AxisValue::new("order", "left-to-right"),
    ];
    const DESCRIPTION: &'static str =
        "untyped booleans and naturals (TAPL ch. 3): true, false, if, 0, succ, pred, iszero; a numeral n is sugar for succ^n 0";
    const EXTENDED: bool = false;

    type Eval = LeftToRight;
    type Check = LeftToRight;
    type Type = Untyped;
    type Typing = NoTyping<Term>;

    fn examples() -> &'static [Example] {
        BASE_EXAMPLES
    }
}

impl Variant for Typed {
    const NAME: &'static str = "typed-arith";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = &[
        crate::backbone::runtime::language::AxisValue::new("domain", "natural"),
        crate::backbone::runtime::language::AxisValue::new("typing", "typed"),
        crate::backbone::runtime::language::AxisValue::new("extensions", "none"),
        crate::backbone::runtime::language::AxisValue::new("order", "left-to-right"),
    ];
    const DESCRIPTION: &'static str =
        "typed booleans and naturals (TAPL chs. 3 and 8): true, false, if, 0, succ, pred, iszero; a numeral n is sugar for succ^n 0";
    const EXTENDED: bool = false;

    type Eval = LeftToRight;
    type Check = LeftToRight;
    type Type = Type;
    type Typing = TypedArithTyping<Self>;

    fn examples() -> &'static [Example] {
        BASE_EXAMPLES
    }
}

impl Variant for Extended<LeftToRight, LeftToRight> {
    const NAME: &'static str = "arith-extensions";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = &[
        crate::backbone::runtime::language::AxisValue::new("domain", "natural"),
        crate::backbone::runtime::language::AxisValue::new("typing", "typed"),
        crate::backbone::runtime::language::AxisValue::new("extensions", "full"),
        crate::backbone::runtime::language::AxisValue::new("order", "left-to-right"),
    ];
    const DESCRIPTION: &'static str =
        "typed-arith plus not, + - * < == && ||; operands are evaluated and type-checked left to right";
    const EXTENDED: bool = true;

    type Eval = LeftToRight;
    type Check = LeftToRight;
    type Type = Type;
    type Typing = TypedArithTyping<Self>;

    fn examples() -> &'static [Example] {
        EXTENDED_EXAMPLES
    }
}

impl Variant for Extended<RightToLeft, RightToLeft> {
    const NAME: &'static str = "arith-extensions-rtl";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = &[
        crate::backbone::runtime::language::AxisValue::new("domain", "natural"),
        crate::backbone::runtime::language::AxisValue::new("typing", "typed"),
        crate::backbone::runtime::language::AxisValue::new("extensions", "full"),
        crate::backbone::runtime::language::AxisValue::new("order", "right-to-left"),
    ];
    const DESCRIPTION: &'static str =
        "typed-arith plus not, + - * < == && ||; operands are evaluated and type-checked right to left";
    const EXTENDED: bool = true;

    type Eval = RightToLeft;
    type Check = RightToLeft;
    type Type = Type;
    type Typing = TypedArithTyping<Self>;

    fn examples() -> &'static [Example] {
        EXTENDED_EXAMPLES
    }
}

impl Variant for Extended<Mixed, Mixed> {
    const NAME: &'static str = "arith-extensions-mixed";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = &[
        crate::backbone::runtime::language::AxisValue::new("domain", "natural"),
        crate::backbone::runtime::language::AxisValue::new("typing", "typed"),
        crate::backbone::runtime::language::AxisValue::new("extensions", "full"),
        crate::backbone::runtime::language::AxisValue::new("order", "mixed"),
    ];
    const DESCRIPTION: &'static str =
        "typed-arith plus not, + - * < == && ||; one order per operator: + and * right to left, the rest left to right; if is checked branches first";
    const EXTENDED: bool = true;

    type Eval = Mixed;
    type Check = Mixed;
    type Type = Type;
    type Typing = TypedArithTyping<Self>;

    fn examples() -> &'static [Example] {
        EXTENDED_EXAMPLES
    }
}
