//! `f-sub-omega` como instância de [`Language`].

use crate::backbone::runtime::language::{AxisValue, Example, Language, Syntax};
use crate::backbone::semantics::substitution::NamedDefinitions;
use crate::backbone::syntax::frontend::parse_source;
use crate::backbone::syntax::source::LineScanner;

use crate::languages::lambda::system_f::big_step::SystemFBigStep;
use crate::languages::lambda::system_f::language::SyntaxError;
use crate::languages::lambda::system_f::lexer::SfLexer;
use crate::languages::lambda::system_f::parser::SfParser;
use crate::languages::lambda::system_f::small_step::SystemFSmallStep;
use crate::languages::lambda::system_f::terms::Term;
use crate::languages::lambda::system_f::typing::FSubOmegaTyping;
use crate::languages::lambda::system_f::types::Type;

/// F<:ω (TAPL, cap. 31): Fω com subtipagem. O limite de `∀X<:T` é um tipo de qualquer kind
/// (`∀F<:G`, com `G :: *->*`), `∀X::K` é o mesmo que `∀X<:Top_K`, e `F U <: G U` quando
/// `F <: G`. A sintaxe e a semântica operacional são as de `system-f`; muda a disciplina de
/// tipos (kinding, equivalência módulo β e subtipagem).
pub struct FSubOmega;

const SYNTAX: &[Syntax] = &[
    Syntax {
        title: "kinds",
        meta: "K",
        productions: &[r"\star", r"K_1 \Rightarrow K_2"],
    },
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
            r"\Lambda X{<:}T.\, t",
            r"\Lambda X{::}K.\, t",
            r"t\ [T]",
            r"\{{*}T,\, t\}\ \mathsf{as}\ T",
            r"\mathsf{let}\ \{X, x\} = t_1\ \mathsf{in}\ t_2",
            r"\mathsf{nil}[T]",
            r"\mathsf{cons}[T]\ t_1\ t_2",
            r"\mathsf{isnil}[T]\ t",
            r"\mathsf{head}[T]\ t",
            r"\mathsf{tail}[T]\ t",
        ],
    },
    Syntax {
        title: "valores",
        meta: "v",
        productions: &[
            r"\mathsf{true}",
            r"\mathsf{false}",
            r"\lambda x{:}T.\, t",
            r"\Lambda X{<:}T.\, t",
            r"\Lambda X{::}K.\, t",
            r"\{{*}T,\, v\}\ \mathsf{as}\ T",
            r"\mathsf{nil}[T]",
            r"\mathsf{cons}[T]\ v_1\ v_2",
        ],
    },
    Syntax {
        title: "tipos",
        meta: "T",
        productions: &[
            r"X",
            r"\top",
            r"\mathsf{Bool}",
            r"T_1 \to T_2",
            r"\forall X{<:}T_1.\, T_2",
            r"\forall X{::}K.\, T",
            r"\exists X{<:}T_1.\, T_2",
            r"\exists X{::}K.\, T",
            r"\lambda X{::}K.\, T",
            r"T_1\ T_2",
            r"\mathsf{List}\ T",
        ],
    },
    Syntax {
        title: "contextos",
        meta: r"\Gamma",
        productions: &[r"\emptyset", r"\Gamma,\, x{:}T", r"\Gamma,\, X{<:}T", r"\Gamma,\, X{::}K"],
    },
];

const EXAMPLES: &[Example] = &[
    Example { title: "F<: é F<:ω: limite de um tipo próprio", source: "ΛX<:Bool. λx:X. if x then false else true" },
    Example {
        title: "Um limite que é um operador: F Bool é uma função",
        source: "ΛF<:(λX::*. X->X). λf:F Bool. f true",
    },
    Example {
        title: "Instanciando com o próprio operador",
        source: "(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. X->X] (λb:Bool. b)",
    },
    Example {
        title: "…ou com um operador menor (λX. Top->X <: λX. X->X)",
        source: "(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. Top->X] (λb:Top. true)",
    },
    Example {
        title: "S-App: F Bool <: G Bool quando F <: G",
        source: "ΛG::*->*. ΛF<:G. λf:F Bool. (λg:G Bool. g) f",
    },
    Example {
        title: "Quantificando sobre um operador sem limite (Top_(*->*))",
        source: "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)",
    },
    Example {
        title: "Um existencial limitado por um operador",
        source: "let {F, x} = ({*λX::*. X->X, λb:Bool. b} as ∃F<:(λX::*. X->X). F Bool) in true",
    },
    Example { title: "Argumento de kind errado", source: "(ΛF<:(λX::*. X->X). λx:F Bool. x) [Bool]" },
    Example { title: "Argumento que não é subtipo do limite", source: "(ΛF<:(λX::*. X->X). λx:F Bool. x) [λX::*. Bool]" },
    Example { title: "O limite é um operador, e X herda o kind", source: "ΛX<:(λY::*. Y). λx:X. x" },
    Example { title: "Listas e limites de operadores", source: "ΛF<:(λX::*. X->X). λl:List (F Bool). l" },
    Example { title: "A lista de um operador menor é uma lista do maior", source: "(λl:List (Bool->Bool). l) (cons [Top->Bool] (λb:Top. true) nil [Top->Bool])" },
];

impl Language for FSubOmega {
    const NAME: &'static str = "f-sub-omega";
    const FAMILY: &'static str = "lambda";
    const FAMILY_TITLE: &'static str = "Simply Typed Lambda Calculus";
    const AXES: &'static [AxisValue] = &[
        AxisValue::new("representation", "named"),
        AxisValue::new("polymorphism", "bounded-higher-kinded"),
    ];
    const DESCRIPTION: &'static str =
        "F<:ω (TAPL ch. 31): Fω with subtyping and bounded quantification over type operators, ∀F<:G. T with G of any kind, and F U <: G U when F <: G; write <: for a bound and :: for a kind";
    const SUPPORTS_DEFINITIONS: bool = true;

    type Term = Term;
    type Type = Type;
    type Value = Term;

    type SyntaxError = SyntaxError;

    type Typing = FSubOmegaTyping;
    type Small = SystemFSmallStep;
    type Big = SystemFBigStep;
    type Compiler = crate::languages::lambda::system_f::compile::SystemFCompiler;

    type Definitions = NamedDefinitions;

    fn parse(source: &str) -> Result<Term, SyntaxError> {
        parse_source::<LineScanner, SfLexer, SfParser>(source)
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
        crate::languages::lambda::system_f::spans::spans(source)
    }

    fn highlights(source: &str) -> Option<Vec<crate::backbone::render::outline::Highlight>> {
        crate::languages::lambda::system_f::spans::highlights(source)
    }

    fn substitute(term: &Term, name: &str, value: &Term) -> Term {
        term.substitute(name, value)
    }
}
