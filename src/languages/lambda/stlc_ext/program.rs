//! O estado de uma execução de `stlc-ext`: o termo e o armazenamento `μ`.
//!
//! O trait genérico [`Language`](crate::backbone::runtime::language::Language) pede
//! passos sobre um único tipo de estado, e o `stlc-ext` tem estado além do termo.
//! Como em TAPL (cap. 13), o estado é o par `t | μ`: um [`Program`] é o "termo" da
//! linguagem. O texto fonte dá `t | ∅`; cada passo devolve o termo e o armazenamento
//! novos; um valor é um `Program` cujo termo é um valor.
//!
//! O `Program` guarda também `Σ`, o tipo de cada endereço, que a tipagem de
//! `@l` precisa (T-Loc). Ele é *derivado* (cada alocação o estende com o tipo do
//! valor guardado), então a igualdade ignora `Σ`.

use std::fmt;

use crate::backbone::ToLatex;
use crate::backbone::syntax::context::Context;
use crate::features::exceptions::raised_value;
use crate::features::term::FamilyTerm;

use crate::backbone::render::outline::Outline;
use crate::backbone::syntax::binders::Syntax;
use crate::features::bools::outline_bools;
use crate::features::exceptions::outline_exceptions;
use crate::features::fix::outline_fix;
use crate::features::lists::outline_lists;
use crate::features::lambda::outline_lambda;
use crate::features::lets::outline_lets;
use crate::features::pairs::outline_pairs;
use crate::features::records::outline_records;
use crate::features::recursive::outline_recursive;
use crate::features::refs::outline_refs;
use crate::features::variants::outline_variants;

use super::semantics::ExtStore;
use super::term::{typ_in, Term, Ty};

#[derive(Debug, Clone)]
pub struct Program {
    pub term: Term,
    pub store: ExtStore,
    /// O tipo de cada endereço do armazenamento.
    pub sigma: Vec<Ty>,
}

impl PartialEq for Program {
    fn eq(&self, other: &Self) -> bool {
        self.term == other.term && self.store == other.store
    }
}

impl Eq for Program {}

impl Program {
    /// `t | ∅`
    pub fn new(term: Term) -> Self {
        Self { term, store: ExtStore::new(), sigma: Vec::new() }
    }

    /// O mesmo termo, sem armazenamento: o que mostram os nós de uma derivação (o
    /// armazenamento só aparece na raiz).
    pub fn bare(term: Term) -> Self {
        Self::new(term)
    }

    /// `term | store`, com `Σ` estendido pelas células novas (as que `base` não tinha).
    pub fn extend(term: Term, store: ExtStore, base: &[Ty]) -> Self {
        let sigma = infer_sigma(&store, base);
        Self { term, store, sigma }
    }

    /// O termo é um valor, ou uma exceção que nenhum `try` captura?
    pub fn is_final(&self) -> bool {
        self.term.is_value() || raised_value(&self.term).is_some()
    }
}

/// `Σ` para um armazenamento que estende o de `base`: cada célula nova tem o tipo do
/// seu valor. Uma célula pode apontar para outra (`@1` guarda `@0`) ou, depois de uma
/// atribuição, para uma posterior; por isso o tipo das células novas é refinado até
/// estabilizar. O que nunca tipa (um termo mal tipado) fica `Top`.
fn infer_sigma(store: &ExtStore, base: &[Ty]) -> Vec<Ty> {
    let mut sigma: Vec<Ty> = base.to_vec();
    sigma.resize(store.len(), Ty::Top);
    for _ in 0..=store.len() {
        let mut changed = false;
        for i in base.len()..store.len() {
            let ty = store
                .read(i)
                .and_then(|value| typ_in(&Context::empty(), &sigma, value).ok())
                .map(|derivation| derivation.conclusion.ty)
                .unwrap_or(Ty::Top);
            if sigma[i] != ty {
                sigma[i] = ty;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    sigma
}

impl fmt::Display for Program {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.term)?;
        if !self.store.is_empty() {
            let cells: Vec<String> =
                self.store.cells().iter().enumerate().map(|(i, v)| format!("@{i} = {v}")).collect();
            write!(f, " | {}", cells.join(", "))?;
        }
        Ok(())
    }
}

impl ToLatex for Program {
    fn to_latex(&self) -> String {
        if self.store.is_empty() {
            return self.term.to_latex();
        }
        let cells: Vec<String> = self
            .store
            .cells()
            .iter()
            .enumerate()
            .map(|(i, v)| format!(r"l_{{{i}}} \mapsto {}", v.to_latex()))
            .collect();
        format!(r"{} \mid \{{{}\}}", self.term.to_latex(), cells.join(r",\ "))
    }
}

impl From<Program> for Term {
    fn from(program: Program) -> Term {
        program.term
    }
}

/// O rótulo de um nó (o que o fragmento imprime nele); os filhos vêm de
/// `Syntax::children`, a forma que os caminhos dos erros e dos redexes usam.
pub fn outline(term: &Term) -> Outline {
    let none = |_: &Term| Outline::leaf("");
    let label = match term {
        Term::Lam(n) => outline_lambda(n, &none).label,
        Term::Bool(n) => outline_bools(n, &none).label,
        Term::Let(n) => outline_lets(n, &none).label,
        Term::Pair(n) => outline_pairs(n, &none).label,
        Term::Rec(n) => outline_records(n, &none).label,
        Term::Var(n) => outline_variants(n, &none).label,
        Term::Ref(n) => outline_refs(n, &none).label,
        Term::Exc(n) => outline_exceptions(n, &none).label,
        Term::Mu(n) => outline_recursive(n, &none).label,
        Term::Fixp(n) => outline_fix(n, &none).label,
        Term::Lst(n) => outline_lists(n, &none).label,
    };
    Outline::new(label, term.children().into_iter().map(outline).collect())
}
