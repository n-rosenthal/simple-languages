//! `lambda` como instância de [`Language`].

use crate::backbone::syntax::frontend::{parse_source, FrontendError};
use crate::backbone::runtime::language::{Example, Language, Syntax};
use crate::backbone::semantics::substitution::NamedDefinitions;

use std::marker::PhantomData;

use crate::backbone::semantics::{LeftToRight, OrderPolicy, RightToLeft, Step};

use super::big_step::StlcBigStepBy;
use super::compile::StlcCompilerBy;
use super::lexer::{StlcLexer, LexError};
use super::parser::{StlcParser, ParseError};
use super::scanner::{StlcScanner, ScanError};
use super::small_step::StlcSmallStepBy;
use super::terms::{Construct, Term};
use super::typing::StlcTypingBy;
use super::types::Type;

/// O erro de qualquer estágio do front-end.
pub type SyntaxError = FrontendError<ScanError, LexError, ParseError>;

/// A ordem de avaliação de uma aplicação: o nome da linguagem e a semântica
/// estrutural (as regras `E-App1`/`E-App2` mudam de premissas com a ordem).
pub trait Flavor: OrderPolicy<Construct> {
    const AXES: &'static [crate::backbone::runtime::language::AxisValue];
    const NAME: &'static str;
    const DESCRIPTION: &'static str;
    type Small: Step<State = Term>;
}

impl Flavor for LeftToRight {
    const NAME: &'static str = "stlc";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = &[
        crate::backbone::runtime::language::AxisValue::new("representation", "named"),
        crate::backbone::runtime::language::AxisValue::new("order", "left-to-right"),
    ];
    const DESCRIPTION: &'static str =
        "simply typed lambda calculus with Bool, call-by-value (TAPL chs. 9-10); type λ or a backslash";
    type Small = StlcSmallStepBy<LeftToRight>;
}

impl Flavor for RightToLeft {
    const NAME: &'static str = "stlc-rtl";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = &[
        crate::backbone::runtime::language::AxisValue::new("representation", "named"),
        crate::backbone::runtime::language::AxisValue::new("order", "right-to-left"),
    ];
    const DESCRIPTION: &'static str =
        "simply typed lambda calculus with Bool, call-by-value, argument evaluated before the function";
    type Small = StlcSmallStepBy<RightToLeft>;
}

/// O cálculo λ simplesmente tipado com booleanos (TAPL, caps. 9 e 10),
/// call-by-value, com a ordem de avaliação `O`.
pub struct StlcBy<O>(PhantomData<fn() -> O>);

pub type Stlc = StlcBy<LeftToRight>;
pub type StlcRtl = StlcBy<RightToLeft>;

const EXAMPLES: &[Example] = &[
    Example { title: "Identidade", source: "λx:A. x" },
    Example { title: "Negação", source: "λb:Bool. if b then false else true" },
    Example { title: "Aplicando a negação", source: "(λb:Bool. if b then false else true) true" },
    Example { title: "Só o ramo escolhido executa", source: "if true then false else (true true)" },
    Example { title: "Aplicação", source: "(λf:A->A. λx:A. f x) (λy:A. y)" },
    Example {
        title: "Aplicar duas vezes",
        source: "(λf:Bool->Bool. λb:Bool. f (f b)) (λb:Bool. if b then false else true) true",
    },
    Example {
        title: "Programa: definições e uso (instruções separadas por `;;`)",
        source: "not = λb:Bool. if b then false else true ;; twice = λf:Bool->Bool. λb:Bool. f (f b) ;; twice not true",
    },
    Example { title: "Substituição sem captura (só sob λ: renomeia o binder)", source: "λy:A. (λx:A. λy:A. x) y" },
    Example { title: "Erro de tipo", source: "(λx:Bool. x) (λy:Bool. y)" },
    Example { title: "Condição que não é Bool", source: "if (λx:Bool. x) then true else false" },
    Example { title: "Aplicar um booleano (trava)", source: "true false" },
    Example { title: "Variável livre (trava)", source: "x (λy:A. y)" },
    Example { title: "ω: diverge", source: "(λx:A. x x) (λx:A. x x)" },
];

const SYNTAX: &[Syntax] = &[
    Syntax {
        title: "termos",
        meta: "t",
        productions: &[
            r"x",
            r"\mathsf{true}",
            r"\mathsf{false}",
            r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3",
            r"\lambda x{:}T.\, t",
            r"t_1\ t_2",
        ],
    },
    Syntax {
        title: "valores",
        meta: "v",
        productions: &[r"\mathsf{true}", r"\mathsf{false}", r"\lambda x{:}T.\, t"],
    },
    Syntax {
        title: "tipos",
        meta: "T",
        productions: &[r"\mathsf{Bool}", r"A", r"T_1 \to T_2"],
    },
    Syntax { title: "contextos", meta: r"\Gamma", productions: &[r"\emptyset", r"\Gamma,\, x{:}T"] },
];

impl<O: Flavor> Language for StlcBy<O> {
    const NAME: &'static str = O::NAME;
    const FAMILY: &'static str = "lambda";
    const FAMILY_TITLE: &'static str = "Simply Typed Lambda Calculus";
    const AXES: &'static [crate::backbone::runtime::language::AxisValue] = O::AXES;
    const DESCRIPTION: &'static str = O::DESCRIPTION;
    const SUPPORTS_DEFINITIONS: bool = true;

    type Term = Term;
    type Type = Type;
    type Value = Term;

    type SyntaxError = SyntaxError;

    type Typing = StlcTypingBy<O>;
    type Small = O::Small;
    type Big = StlcBigStepBy<O>;
    type Compiler = StlcCompilerBy<O>;

    type Definitions = NamedDefinitions;

    fn parse(source: &str) -> Result<Term, SyntaxError> {
        parse_source::<StlcScanner, StlcLexer, StlcParser>(source)
    }

    fn examples() -> &'static [Example] {
        EXAMPLES
    }

    fn syntax() -> &'static [Syntax] {
        SYNTAX
    }

    fn outline(term: &Term) -> Option<crate::backbone::render::outline::Outline> {
        Some(term.outline())
    }

    fn spans(source: &str) -> Option<crate::backbone::render::outline::SpanTree> {
        super::spans::spans(source)
    }

    fn highlights(source: &str) -> Option<Vec<crate::backbone::render::outline::Highlight>> {
        super::spans::highlights(source)
    }

    fn substitute(term: &Term, name: &str, value: &Term) -> Term {
        term.substitute(name, value)
    }
}
