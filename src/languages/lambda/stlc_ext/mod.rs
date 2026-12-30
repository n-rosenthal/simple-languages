//! `stlc-ext`: o cálculo λ simplesmente tipado com unit, `let`, pares, registros,
//! variantes, referências, exceções, tipos recursivos, ponto fixo e subtipos, montado dos fragmentos de
//! `crate::features`.

pub mod term;
pub mod syntax;
pub mod semantics;
pub mod spans;
pub mod ext_language;
pub mod program;
pub mod language;

pub use semantics::{check_and_eval, eval_with_fuel, run_source, run_term, ExtStore, Outcome};
pub use syntax::parse_ext_source;
pub use term::{Term, Ty};

/// Termos de exemplo para o REPL e a página web.
pub const EXAMPLES: &[crate::backbone::runtime::language::Example] = &[
    crate::backbone::runtime::language::Example { title: "Unit e sequência com let", source: "let _ = unit in unit" },
    crate::backbone::runtime::language::Example {
        title: "Let com sombreamento de ligador",
        source: "let x = {a = unit, b = (unit, unit)} in let x = x.b in x.1",
    },
    crate::backbone::runtime::language::Example {
        title: "Pares e projeções (.1 / .2)",
        source: "let p = (unit, (unit, unit)) in (p.2).1",
    },
    crate::backbone::runtime::language::Example {
        title: "Registros e projeção por rótulo",
        source: "let r = {ok = unit, flag = unit} in r.ok",
    },
    crate::backbone::runtime::language::Example {
        title: "Variantes e casamento de padrões (case)",
        source: "case <ok = unit> as <ok: Unit, err: Unit> of <ok = x> => x | <err = e> => raise e",
    },
    crate::backbone::runtime::language::Example {
        title: "Referências: alocação, atribuição e leitura",
        source: "let r = ref unit in let _ = (r := unit) in !r",
    },
    crate::backbone::runtime::language::Example {
        title: "Exceções: raise e recuperação com try/catch",
        source: "try (raise unit) catch unit",
    },
    crate::backbone::runtime::language::Example {
        title: "Funções e subtipos de registros",
        source: "(λr:{a: Bool}. r.a) {a = true, b = unit}",
    },
    crate::backbone::runtime::language::Example {
        title: "Naturais com tipo recursivo (fold e unfold)",
        source: "let zero = fold [μN. <zero: Unit, succ: N>] <zero = unit> as <zero: Unit, succ: μN. <zero: Unit, succ: N>> in let isz = λn:μN. <zero: Unit, succ: N>. case unfold [μN. <zero: Unit, succ: N>] n of <zero = u> => true | <succ = m> => false in isz zero",
    },
    crate::backbone::runtime::language::Example {
        title: "Recursão com letrec (par ou ímpar sobre naturais)",
        source: "letrec even : (μN. <zero: Unit, succ: N>) -> Bool = λn:μN. <zero: Unit, succ: N>. case unfold [μN. <zero: Unit, succ: N>] n of <zero = u> => true | <succ = m> => if even m then false else true in even (fold [μN. <zero: Unit, succ: N>] <succ = fold [μN. <zero: Unit, succ: N>] <zero = unit> as <zero: Unit, succ: μN. <zero: Unit, succ: N>>> as <zero: Unit, succ: μN. <zero: Unit, succ: N>>)",
    },
    crate::backbone::runtime::language::Example {
        title: "Listas: map com letrec",
        source: "letrec map : (Bool -> Bool) -> List Bool -> List Bool = λf:Bool -> Bool. λl:List Bool. if isnil [Bool] l then nil [Bool] else cons [Bool] (f (head [Bool] l)) (map f (tail [Bool] l)) in map (λb:Bool. if b then false else true) (cons [Bool] true (cons [Bool] false nil [Bool]))",
    },
    crate::backbone::runtime::language::Example {
        title: "Erro de tipo com o trecho culpado",
        source: "let r = {a = unit} in r.inexistente",
    },
];
