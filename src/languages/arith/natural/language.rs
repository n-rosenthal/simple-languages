//! A família `typed-arith` como instâncias de [`Language`]: uma por [`Variant`].

use std::marker::PhantomData;

use crate::backbone::syntax::frontend::{parse_source, FrontendError};
use crate::backbone::runtime::language::{Example, Language, Syntax};
use crate::backbone::semantics::substitution::NoDefinitions;
use crate::backbone::semantics::Typing;

use super::big_step::TypedArithBigStep;
use super::compile::TypedArithCompiler;
use super::lexer::{ExtendedLexer, LexError, TypedArithLexer};
use super::parser::{ParseError, TypedArithParser};
use super::small_step::TypedArithSmallStep;
use super::terms::Term;
use super::variant::{Typed, Variant};
use super::{ScanError, TypedArithScanner};

/// O erro de qualquer estágio do front-end.
pub type SyntaxError = FrontendError<ScanError, LexError, ParseError>;

/// A linguagem da família escolhida pela variante `V`.
pub struct Family<V>(PhantomData<fn() -> V>);

/// `typed-arith`, a linguagem do capítulo 8.
pub type TypedArith = Family<Typed>;

const CORE_SYNTAX: &[Syntax] = &[
    Syntax {
        title: "termos",
        meta: "t",
        productions: &[
            r"\mathsf{true}",
            r"\mathsf{false}",
            r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3",
            r"0",
            r"\mathsf{succ}\ t_1",
            r"\mathsf{pred}\ t_1",
            r"\mathsf{iszero}\ t_1",
        ],
    },
    Syntax {
        title: "valores",
        meta: "v",
        productions: &[r"\mathsf{true}", r"\mathsf{false}", r"nv"],
    },
    Syntax {
        title: "valores numéricos",
        meta: "nv",
        productions: &[r"0", r"\mathsf{succ}\ nv"],
    },
    Syntax { title: "tipos", meta: "T", productions: &[r"\mathsf{Bool}", r"\mathsf{Nat}"] },
];

const UNTYPED_SYNTAX: &[Syntax] = &[
    CORE_SYNTAX[0],
    CORE_SYNTAX[1],
    CORE_SYNTAX[2],
];

const EXTENDED_SYNTAX: &[Syntax] = &[
    Syntax {
        title: "termos",
        meta: "t",
        productions: &[
            r"\mathsf{true}",
            r"\mathsf{false}",
            r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3",
            r"0",
            r"\mathsf{succ}\ t_1",
            r"\mathsf{pred}\ t_1",
            r"\mathsf{iszero}\ t_1",
            r"\mathsf{not}\ t_1",
            r"t_1 + t_2",
            r"t_1 \times t_2",
            r"t_1 - t_2",
            r"t_1 < t_2",
            r"t_1 = t_2",
            r"t_1 \wedge t_2",
            r"t_1 \vee t_2",
        ],
    },
    CORE_SYNTAX[1],
    CORE_SYNTAX[2],
    CORE_SYNTAX[3],
];

impl<V: Variant> Language for Family<V> {
    fn spans(source: &str) -> Option<crate::backbone::render::outline::SpanTree> {
        super::parser::spans(source, V::EXTENDED)
    }

    fn outline(term: &Self::Term) -> Option<crate::backbone::render::outline::Outline> {
        Some(term.outline())
    }

    const NAME: &'static str = V::NAME;
    const FAMILY: &'static str = "arith";
    const FAMILY_TITLE: &'static str = "Arithmetic and Booleans";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = V::AXES;
    const DESCRIPTION: &'static str = V::DESCRIPTION;

    type Term = Term;
    type Type = V::Type;
    type Value = Term;

    type SyntaxError = SyntaxError;

    type Typing = V::Typing;
    type Small = TypedArithSmallStep<V>;
    type Big = TypedArithBigStep<V>;
    type Compiler = TypedArithCompiler<V>;

    type Definitions = NoDefinitions;

    fn parse(source: &str) -> Result<Term, SyntaxError> {
        if V::EXTENDED {
            parse_source::<TypedArithScanner, ExtendedLexer, TypedArithParser>(source)
        } else {
            parse_source::<TypedArithScanner, TypedArithLexer, TypedArithParser>(source)
        }
    }

    fn examples() -> &'static [Example] {
        V::examples()
    }

    fn syntax() -> &'static [Syntax] {
        if V::EXTENDED {
            EXTENDED_SYNTAX
        } else if <V::Typing as Typing>::DEFINED {
            CORE_SYNTAX
        } else {
            UNTYPED_SYNTAX
        }
    }
}
