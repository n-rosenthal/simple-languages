//! `f-omega` como instância de [`Language`].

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
use crate::languages::lambda::system_f::typing::FOmegaTyping;
use crate::languages::lambda::system_f::types::Type;

/// Fω (TAPL, cap. 29): System F com operadores de tipo, `λX::K. T` e `T T`, e a
/// quantificação sobre eles, `∀F::*->*. T`. A sintaxe e a semântica operacional são as de
/// `system-f`; mudam a disciplina de tipos (kinding e equivalência módulo β) e a escrita
/// do kind, `::K`, depois da variável de tipo.
pub struct FOmega;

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
            r"\mathsf{Bool}",
            r"T_1 \to T_2",
            r"\forall X{::}K.\, T",
            r"\exists X{::}K.\, T",
            r"\lambda X{::}K.\, T",
            r"T_1\ T_2",
            r"\mathsf{List}\ T",
        ],
    },
    Syntax {
        title: "contextos",
        meta: r"\Gamma",
        productions: &[r"\emptyset", r"\Gamma,\, x{:}T", r"\Gamma,\, X{::}K"],
    },
];

const EXAMPLES: &[Example] = &[
    Example { title: "System F é Fω: identidade polimórfica", source: "ΛX. λx:X. x" },
    Example {
        title: "Um operador de tipo aplicado: o tipo é Bool->Bool",
        source: "λf:(λX::*. X->X) Bool. f true",
    },
    Example {
        title: "Quantificando sobre um operador",
        source: "ΛF::*->*. λx:F Bool. x",
    },
    Example {
        title: "Instanciando o operador com uma função de tipos",
        source: "(ΛF::*->*. λx:F Bool. x) [λX::*. X->X] (λb:Bool. b)",
    },
    Example {
        title: "Composição de operadores (kind (*->*)->(*->*)->*->*)",
        source: "Twice = λF::*->*. λX::*. F (F X) ;; (ΛT::(*->*)->*->*. λf:T (λY::*. Y->Y) Bool. f) [Twice] (λb:Bool. b)",
    },
    Example {
        title: "Quantificação de kind alto no argumento",
        source: "(λid:∀F::*->*. ∀X. F X->F X. id [λY::*. Y] [Bool] true) (ΛF::*->*. ΛX. λx:F X. x)",
    },
    Example {
        title: "Um existencial sobre operadores",
        source: "let {F, x} = ({*λX::*. X->X, λb:Bool. b} as ∃F::*->*. F Bool) in true",
    },
    Example { title: "Argumento de tipo com kind errado", source: "(ΛF::*->*. λx:F Bool. x) [Bool]" },
    Example { title: "Um operador não é um tipo próprio", source: "λx:(λX::*. X). x" },
    Example { title: "Aplicar um tipo próprio", source: "ΛX. λx:X Bool. x" },
    Example { title: "Listas de um tipo operador", source: "(ΛF::*->*. λl:List (F Bool). l) [λX::*. X] (cons [Bool] true nil [Bool])" },
    Example { title: "List exige um tipo próprio", source: "λl:List (λX::*. X). l" },
];

impl Language for FOmega {
    const NAME: &'static str = "f-omega";
    const FAMILY: &'static str = "lambda";
    const FAMILY_TITLE: &'static str = "Simply Typed Lambda Calculus";
    const AXES: &'static [AxisValue] = &[
        AxisValue::new("representation", "named"),
        AxisValue::new("polymorphism", "higher-kinded"),
    ];
    const DESCRIPTION: &'static str =
        "Fω (TAPL ch. 29): System F with type operators λX::K. T and T T, kinds * and K->K, and quantification over operators ∀F::*->*. T; types are equal up to β; write :: for the kind";
    const SUPPORTS_DEFINITIONS: bool = true;

    type Term = Term;
    type Type = Type;
    type Value = Term;

    type SyntaxError = SyntaxError;

    type Typing = FOmegaTyping;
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
