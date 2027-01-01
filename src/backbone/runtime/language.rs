//! ## trait [`Language`]
//!
//! `Language` é um *pacote*: um tipo marcador por linguagem cujos tipos
//! associados apontam para os marcadores de cada semântica (`Typing`,
//! `Step`, `BigStep`, `Compile`). Com isso o driver, o CLI e o conjunto
//! de leis são escritos uma vez, para qualquer linguagem.
//!
//! `Type` e `Value` aparecem *duas vezes* de propósito: como tipos do
//! pacote (onde declaramos `Display + ToLatex`) e como parâmetros das
//! semânticas (`Typing<Type = Self::Type>`). O compilador só propaga
//! limites declarados em tipos associados do próprio `Self`.
//!
//! Linguagem sem tipos: use `type Typing = NoTyping<Self::Term>`.

use std::fmt::Display;

// `Diagnostic` faz parte do pacote de erros (sintaxe, tipo etc) com posição
use crate::backbone::render::diagnostic::Diagnostic;

//  `document` é responsável pela produção de documentos externos (à web)
use crate::backbone::render::document::Block;

// `machine_language` contem as regras de avaliação e compilação da linguagem
//  para linguagem de máquina abstrata
use crate::backbone::machine::machine_language::{compilation_is_correct, Compile, MachineRule};

//  leis às quais devem seguir toda linguagem?
use crate::backbone::semantics::laws::{
    final_states_do_not_step, preservation, small_step_agrees_with_big_step,
    trace_is_connected, well_typed_evaluates, well_typed_never_gets_stuck,
};

//  categorias genéricas de semântica formal para linguagens
use crate::backbone::semantics::{run, BigStep, Rule, Step, Typing};

//  suporte à definições globais e substituição de variáveis
use crate::backbone::semantics::substitution::DefinitionSupport;

//  produção de expressões latex a partir de termos e tipos
use crate::backbone::ToLatex;

/// Um termo de exemplo, com um título, para o REPL e para a página web.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Example {
    pub title: &'static str,
    pub source: &'static str,
}

/// Uma categoria sintática: `t ::= x | λx:T. t | ...` (em LaTeX, modo matemático).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Syntax {
    /// O nome da categoria, para leitores: `termos`, `valores`, `tipos`.
    pub title: &'static str,
    /// A metavariável: `t`, `v`, `T`.
    pub meta: &'static str,
    pub productions: &'static [&'static str],
}

/// Coordenada de uma variante num eixo de variação da família
/// (ex.: `domain = "natural"`, `strategy = "call-by-value"`, `order = "rtl"`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AxisValue {
    pub axis: &'static str,
    pub value: &'static str,
}

impl AxisValue {
    pub const fn new(axis: &'static str, value: &'static str) -> Self {
        Self { axis, value }
    }
}

pub trait Language {
    /// Nome usado no CLI (`tapl lambda ...`).
    const NAME: &'static str;

    /// Identificador da família a que a linguagem pertence (ex.: `"arith"`, `"lambda"`, `"stlc"`).
    const FAMILY: &'static str = Self::NAME;

    /// Título legível da família para o CLI e a interface web.
    const FAMILY_TITLE: &'static str = Self::NAME;

    /// Coordenadas desta variante nos eixos ortogonais da família.
    const AXES: &'static [AxisValue] = &[];

    /// Uma linha descrevendo a linguagem.
    const DESCRIPTION: &'static str = "";

    /// A linguagem tem variáveis livres, de modo que o interpretador pode
    /// oferecer definições (`nome = termo`)?
    const SUPPORTS_DEFINITIONS: bool = false;

    ///  termos e tipos da linguagem
    type Term: Clone + PartialEq + Display + ToLatex;
    type Type: Clone + PartialEq + Display + ToLatex;

    /// valores da linguagem
    /// O valor da semântica natural. Converte-se em termo para que se possa
    /// compará-lo ao resultado da semântica estrutural.
    type Value: Clone + Display + ToLatex + Into<Self::Term>;
    
    //  erros de sintaxe
    type SyntaxError: std::error::Error + Diagnostic;

    //  semântica de tipos
    type Typing: Typing<Term = Self::Term, Type = Self::Type>;

    //  avaliação small-step
    type Small: Step<State = Self::Term>;

    //  avaliação big-step
    type Big: BigStep<Term = Self::Term, Value = Self::Value>;

    //  compilação para linguagem de máquina
    type Compiler: Compile<Source = Self::Term, Value = Self::Value>;

    /// suporte à definições globais e à substituição de variáveis
    type Definitions: DefinitionSupport<Self::Term>;

    /// `[name ↦ value] term`: usada pelo interpretador para expandir
    /// definições. O padrão não substitui nada (linguagens sem variáveis).
    fn substitute(term: &Self::Term, _name: &str, _value: &Self::Term) -> Self::Term {
        term.clone()
    }


    /// Texto → termo (scanner, lexer e parser da linguagem).
    fn parse(source: &str) -> Result<Self::Term, Self::SyntaxError>;


    /// --- web ---
    /// Exemplos mostrados no REPL (`:examples`) e na página web.
    fn examples() -> &'static [Example] {
        &[]
    }

    /// A gramática da linguagem, mostrada por `:syntax` e na página web.
    fn syntax() -> &'static [Syntax] {
        &[]
    }


        /// O AST de `term` (rótulos e filhos na ordem do texto), para a página
    /// mostrar a árvore e destacar o redex de cada passo. O padrão é não
    /// oferecer a visão.
    fn outline(_term: &Self::Term) -> Option<crate::backbone::render::outline::Outline> {
        None
    }

    /// Onde cada subtermo de `source` está no texto (mesma forma que
    /// [`Language::outline`]), para mostrar erros de tipo sob o trecho
    /// culpado. O padrão não oferece posições.
    fn spans(_source: &str) -> Option<crate::backbone::render::outline::SpanTree> {
        None
    }

    /// Os trechos de `source` com o seu papel (palavra-chave, operador,
    /// variável...), para a página colorir o texto. O padrão não colore.
    fn highlights(_source: &str) -> Option<Vec<crate::backbone::render::outline::Highlight>> {
        None
    }

    /// Pares `(caminho_do_binder, caminho_da_ocorrencia)` para linguagens com `Syntax`.
    fn bindings(_term: &Self::Term) -> Option<Vec<(Vec<usize>, Vec<usize>)>> {
        None
    }
}


/// O que uma linguagem define: quais semânticas existem (as demais são
/// marcadores `NoTyping`, `NoSmallStep`, `NoBigStep` e `NoCompile`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Capabilities {
    pub typing: bool,
    pub small_step: bool,
    pub big_step: bool,
    pub compile: bool,
}

pub fn capabilities<L: Language>() -> Capabilities {
    Capabilities {
        typing: <L::Typing as Typing>::DEFINED,
        small_step: <L::Small as Step>::DEFINED,
        big_step: <L::Big as BigStep>::DEFINED,
        compile: <L::Compiler as Compile>::AVAILABLE,
    }
}

/// Roda as leis genéricas que se aplicam à linguagem sobre `term` e devolve os
/// nomes das que *falham* (vazio = tudo certo). Cada lei relaciona duas ou
/// mais semânticas e só roda se todas existirem. As que supõem um termo bem
/// tipado valem vacuamente para os que não são.
pub fn law_violations<L: Language>(term: &L::Term) -> Vec<&'static str> {
    let caps = capabilities::<L>();
    let mut violated = Vec::new();
    let mut check = |name: &'static str, holds: bool| {
        if !holds {
            violated.push(name);
        }
    };

    if caps.small_step {
        check(
            "final states do not step",
            final_states_do_not_step::<L::Small>(term),
        );
        check(
            "small-step traces are connected",
            trace_is_connected(&run::<L::Small>(term.clone())),
        );
    }
    if caps.small_step && caps.big_step {
        check(
            "small-step agrees with big-step",
            small_step_agrees_with_big_step::<L::Small, L::Big>(term),
        );
    }
    if caps.typing && caps.big_step {
        check(
            "well-typed terms evaluate (big-step)",
            well_typed_evaluates::<L::Typing, L::Big>(term),
        );
    }
    if caps.typing && caps.small_step {
        check(
            "progress",
            well_typed_never_gets_stuck::<L::Typing, L::Small>(term),
        );
        check("preservation", preservation::<L::Typing, L::Small>(term));
    }
    let may_compile = !<L::Compiler as Compile>::WELL_TYPED_ONLY || L::Typing::is_well_typed(term);
    if caps.compile && caps.big_step && may_compile {
        check(
            "compilation is correct",
            compilation_is_correct::<L::Compiler, L::Big>(term),
        );
    }

    violated
}

/// Quantas leis se aplicam a `L` (as de `law_violations`).
pub fn applicable_laws<L: Language>() -> usize {
    let caps = capabilities::<L>();
    let mut count = 0;
    if caps.small_step {
        count += 2;
    }
    if caps.small_step && caps.big_step {
        count += 1;
    }
    if caps.typing && caps.big_step {
        count += 1;
    }
    if caps.typing && caps.small_step {
        count += 2;
    }
    if caps.compile && caps.big_step {
        count += 1;
    }
    count
}

// =============================================================================
// Referência: sintaxe e regras
// =============================================================================

/// A gramática como uma tabela `array` alinhada em `::=`.
fn syntax_latex(items: &[Syntax]) -> String {
    let mut out = String::from(r"\begin{array}{llcl}");

    for (i, item) in items.iter().enumerate() {
        for (j, production) in item.productions.iter().enumerate() {
            let (title, meta, separator) = if j == 0 {
                (format!(r"\text{{{}}}", item.title), item.meta.to_string(), "::=")
            } else {
                (String::new(), String::new(), r"\mid")
            };

            let end = j + 1 == item.productions.len();
            let last_group = i + 1 == items.len();
            let line_break = match (end, last_group) {
                (true, true) => "",
                (true, false) => r" \\[0.7em]",
                (false, _) => r" \\",
            };

            out.push_str(&format!("\n{title} & {meta} & {separator} & {production}{line_break}"));
        }
    }

    out.push_str("\n\\end{array}");
    out
}

/// A gramática de `L`, como blocos para o terminal e para a página.
pub fn syntax_blocks<L: Language>() -> Vec<Block> {
    let items = L::syntax();
    if items.is_empty() {
        return Vec::new();
    }

    let latex = syntax_latex(items);
    vec![
        Block::Heading("sintaxe".to_string()),
        Block::math(latex.clone(), latex.clone(), latex),
    ]
}

fn rule_group<R: Rule>(out: &mut Vec<Block>, title: &str, judgment: &str, rules: &[R]) {
    if rules.is_empty() {
        return;
    }

    out.push(Block::Heading(title.to_string()));
    out.push(Block::math(judgment, judgment, judgment));

    for rule in rules {
        let (web, tex) = match rule.schema() {
            Some(schema) => (schema.to_katex(rule.name()), schema.to_latex(rule.name())),
            None => (rule.to_katex(), rule.to_latex()),
        };
        out.push(Block::math(tex.clone(), web, tex));
    }
}

/// As regras de `L`, agrupadas por julgamento: tipagem, as duas semânticas e
/// a máquina virtual (compartilhada por todas as linguagens).
pub fn rule_blocks<L: Language>() -> Vec<Block> {
    let caps = capabilities::<L>();
    let mut out = Vec::new();

    if caps.typing {
        rule_group(
            &mut out,
            "tipagem",
            r"\Gamma \vdash t : T",
            <L::Typing as Typing>::rules(),
        );
    }
    if caps.small_step {
        rule_group(
            &mut out,
            "semântica estrutural (small-step)",
            r"t \to t'",
            <L::Small as Step>::rules(),
        );
    }
    if caps.big_step {
        rule_group(
            &mut out,
            "semântica natural (big-step)",
            r"t \Downarrow v",
            <L::Big as BigStep>::rules(),
        );
    }
    if caps.compile {
        rule_group(
            &mut out,
            "máquina virtual (memória μ omitida onde não é usada)",
            r"\langle c,\ s,\ e,\ f \rangle \to \langle c',\ s',\ e',\ f' \rangle",
            MachineRule::all(),
        );
    }

    out
}