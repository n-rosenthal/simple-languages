//! `f-sub` como instância de [`Language`].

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
use crate::languages::lambda::system_f::typing::FSubTyping;
use crate::languages::lambda::system_f::types::Type;

/// F<: (TAPL, cap. 26): System F com subtipagem, o tipo `Top` e quantificação
/// limitada, `ΛX<:B. t` e `∀X<:B. T`. A sintaxe e a semântica operacional são as de
/// `system-f`; muda a disciplina de tipos.
pub struct FSub;

const EXAMPLES: &[Example] = &[
    Example { title: "Identidade limitada", source: "ΛX<:Bool. λx:X. x" },
    Example { title: "Instanciando dentro do limite", source: "(ΛX<:Bool. λx:X. x) [Bool] true" },
    Example { title: "Sem limite, `Top`", source: "(ΛX. λx:X. x) [Top]" },
    Example {
        title: "Subsunção na aplicação: Top->Top serve onde se espera Bool->Top",
        source: "(λf:Bool->Top. f true) (λx:Top. x)",
    },
    Example {
        title: "Uma variável vale o seu limite",
        source: "ΛX<:Bool->Bool. λf:X. f true",
    },
    Example {
        title: "O limite de uma variável pode ser outra variável",
        source: "(ΛX. ΛY<:X. λy:Y. y) [Top] [Bool] true",
    },
    Example { title: "Um pacote existencial", source: "{*Bool, true} as ∃X. X" },
    Example {
        title: "Abrindo um pacote: o tipo escondido é abstrato",
        source: "let {X, x} = ({*Bool, λb:Bool. b} as ∃X. X->Bool) in x",
    },
    Example {
        title: "Um TAD contador (∃X com as operações codificadas)",
        source: "counter = {*Bool, ΛR. λk:Bool->(Bool->Bool)->(Bool->Bool)->R. k false (λb:Bool. if b then false else true) (λb:Bool. b)} as ∃X. ∀R. (X->(X->X)->(X->Bool)->R)->R ;; let {X, c} = counter in c [Bool] (λn:X. λinc:X->X. λget:X->Bool. get (inc n))",
    },
    Example {
        title: "Existencial limitado: a testemunha respeita o limite",
        source: "{*Bool, true} as ∃X<:Bool. X",
    },
    Example { title: "Testemunha fora do limite", source: "{*Bool->Bool, λb:Bool. b} as ∃X<:Bool. X" },
    Example { title: "Argumento de tipo fora do limite", source: "(ΛX<:Bool->Bool. λf:X. f) [Bool]" },
    Example { title: "Top não é subtipo de Bool", source: "(λx:Bool. x) ((λy:Top. y) true)" },
    Example { title: "Variável sem limite não tem `Bool`", source: "ΛX. λx:X. (λb:Bool. b) x" },
    Example { title: "O tipo abstrato não escapa do unpack", source: "let {X, x} = ({*Bool, true} as ∃X. X) in x" },
    Example { title: "O pacote não cumpre o seu tipo", source: "{*Bool, λb:Bool. b} as ∃X. X" },
    Example { title: "Listas são covariantes: List Bool <: List Top", source: "(λl:List Top. l) (cons [Bool] true nil [Bool])" },
    Example { title: "A cabeça sai com o tipo do limite", source: "ΛX<:Bool. λl:List X. head [X] l" },
    Example { title: "Uma lista de Top não é uma lista de Bool", source: "(λl:List Bool. l) (cons [Top] true nil [Top])" },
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
            r"\Lambda X{<:}T.\, t",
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
            r"\{{*}T,\, v\}\ \mathsf{as}\ T",
            r"\mathsf{nil}[T]",
            r"\mathsf{cons}[T]\ v_1\ v_2",
        ],
    },
    Syntax {
        title: "tipos",
        meta: "T",
        productions: &[r"X", r"\mathsf{Bool}", r"\top", r"T_1 \to T_2", r"\forall X{<:}T_1.\, T_2", r"\exists X{<:}T_1.\, T_2", r"\mathsf{List}\ T"],
    },
    Syntax {
        title: "contextos",
        meta: r"\Gamma",
        productions: &[r"\emptyset", r"\Gamma,\, x{:}T", r"\Gamma,\, X{<:}T"],
    },
];

impl Language for FSub {
    const NAME: &'static str = "f-sub";
    const FAMILY: &'static str = "lambda";
    const FAMILY_TITLE: &'static str = "Simply Typed Lambda Calculus";
    const AXES: &'static [AxisValue] = &[
        AxisValue::new("representation", "named"),
        AxisValue::new("polymorphism", "bounded"),
        AxisValue::new("subtyping", "kernel"),
    ];
    const DESCRIPTION: &'static str =
        "F<: (TAPL ch. 26): System F with Top, subtyping and bounded quantification ΛX<:B. t and ∀X<:B. T (kernel rule), with bounded existentials ∃X<:B. T; write <: for the bound";
    const SUPPORTS_DEFINITIONS: bool = true;

    type Term = Term;
    type Type = Type;
    type Value = Term;

    type SyntaxError = SyntaxError;

    type Typing = FSubTyping;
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
