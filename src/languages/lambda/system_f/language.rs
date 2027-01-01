//! `system-f` como instância de [`Language`].

use crate::backbone::runtime::language::{AxisValue, Example, Language, Syntax};
use crate::backbone::semantics::substitution::NamedDefinitions;
use crate::backbone::syntax::frontend::{parse_source, FrontendError};

use super::big_step::SystemFBigStep;
use super::lexer::{LexError, SfLexer};
use super::parser::{ParseError, SfParser};
use super::small_step::SystemFSmallStep;
use super::terms::Term;
use super::typing::SystemFTyping;
use super::types::Type;
use crate::backbone::syntax::source::{LineScanner, ScanError};

pub type SyntaxError = FrontendError<ScanError, LexError, ParseError>;

/// System F (TAPL, cap. 23): o cálculo λ simplesmente tipado com `Bool`, mais
/// abstração de tipo `ΛX. t`, aplicação de tipo `t [T]` e o quantificador `∀`.
pub struct SystemF;

const EXAMPLES: &[Example] = &[
    Example { title: "Identidade polimórfica", source: "ΛX. λx:X. x" },
    Example { title: "Instanciando no Bool", source: "(ΛX. λx:X. x) [Bool]" },
    Example { title: "Instância aplicada", source: "(ΛX. λx:X. x) [Bool] true" },
    Example {
        title: "Um argumento polimórfico usado em dois tipos",
        source: "(λf:∀X. X->X. if f [Bool] true then (f [Bool->Bool] (λb:Bool. b)) true else false) (ΛX. λx:X. x)",
    },
    Example {
        title: "Booleanos de Church: true, false e a conjunção",
        source: "tru = ΛX. λt:X. λf:X. t ;; fls = ΛX. λt:X. λf:X. f ;; and = λa:∀X. X->X->X. λb:∀X. X->X->X. ΛX. λt:X. λf:X. a [X] (b [X] t f) f ;; and tru tru [Bool] true false",
    },
    Example {
        title: "Composição polimórfica",
        source: "compose = ΛA. ΛB. ΛC. λf:B->C. λg:A->B. λx:A. f (g x) ;; not = λb:Bool. if b then false else true ;; compose [Bool] [Bool] [Bool] not not true",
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
    Example { title: "Nada se reduz sob Λ", source: "ΛX. (λx:X->X. x) (λy:X. y)" },
    Example { title: "Variável de tipo fora de escopo", source: "λx:X. x" },
    Example { title: "Instância errada", source: "(ΛX. λx:X. x) [Bool] (λb:Bool. b)" },
    Example { title: "Aplicar um booleano a um tipo (trava)", source: "true [Bool]" },
    Example { title: "O tipo abstrato não escapa do unpack", source: "let {X, x} = ({*Bool, true} as ∃X. X) in x" },
    Example { title: "O pacote não cumpre o seu tipo", source: "{*Bool, λb:Bool. b} as ∃X. X" },
    Example { title: "Uma lista de booleanos e o seu primeiro elemento", source: "head [Bool] (cons [Bool] true (cons [Bool] false nil [Bool]))" },
    Example { title: "Listas polimórficas: o singleton", source: "(ΛX. λx:X. cons [X] x nil [X]) [Bool] true" },
    Example { title: "head de uma lista vazia trava", source: "head [Bool] nil [Bool]" },
    Example { title: "A cabeça com o tipo errado", source: "cons [Bool] (λb:Bool. b) nil [Bool]" },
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
            r"\Lambda X.\, t",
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
            r"\Lambda X.\, t",
            r"\{{*}T,\, v\}\ \mathsf{as}\ T",
            r"\mathsf{nil}[T]",
            r"\mathsf{cons}[T]\ v_1\ v_2",
        ],
    },
    Syntax {
        title: "tipos",
        meta: "T",
        productions: &[r"X", r"\mathsf{Bool}", r"T_1 \to T_2", r"\forall X.\, T", r"\exists X.\, T", r"\mathsf{List}\ T"],
    },
    Syntax {
        title: "contextos",
        meta: r"\Gamma",
        productions: &[r"\emptyset", r"\Gamma,\, x{:}T", r"\Gamma,\, X"],
    },
];

impl Language for SystemF {
    const NAME: &'static str = "system-f";
    const FAMILY: &'static str = "lambda";
    const FAMILY_TITLE: &'static str = "Simply Typed Lambda Calculus";
    const AXES: &'static [AxisValue] = &[
        AxisValue::new("representation", "named"),
        AxisValue::new("polymorphism", "universal"),
    ];
    const DESCRIPTION: &'static str =
        "System F (TAPL ch. 23): λ with Bool plus type abstraction ΛX. t, type application t [T] and ∀, and existential types ∃X. T with pack {*T, t} as ∃X. T and let {X, x} = t in t; type Λ or /\\, ∀ or forall, ∃ or exists";
    const SUPPORTS_DEFINITIONS: bool = true;

    type Term = Term;
    type Type = Type;
    type Value = Term;

    type SyntaxError = SyntaxError;

    type Typing = SystemFTyping;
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
        super::spans::spans(source)
    }

    fn highlights(source: &str) -> Option<Vec<crate::backbone::render::outline::Highlight>> {
        super::spans::highlights(source)
    }

    fn substitute(term: &Term, name: &str, value: &Term) -> Term {
        term.substitute(name, value)
    }
}
