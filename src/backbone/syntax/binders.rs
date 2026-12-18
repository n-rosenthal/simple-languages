
//! Binders como serviço.
//!
//! Variáveis livres, substituição sem captura e α-equivalência dependem só
//! de *como o termo se liga*, não de que construções ele tem. Uma linguagem
//! descreve isso uma vez, com [`Syntax`] (quais são os filhos, qual nó liga
//! um nome e em quais filhos), e ganha os três serviços de graça.
//!
//! ```text
//! λx. body            binder: x, escopo: [0]
//! let x = e1 in e2    binder: x, escopo: [1]   (e1 fica fora do escopo)
//! f a                 sem binder
//! ```
//!
//! Estender uma linguagem com `let`, pares, registros ou variants passa a ser
//! só declarar `children`, `rebuild` e `binder` para a construção nova.

use std::collections::BTreeSet;

/// Um nó que liga `name` nos filhos `scope` (índices em `children`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Binder<'a> {
    pub name: &'a str,
    pub scope: &'static [usize],
}

/// Termos com variáveis nomeadas e binders.
pub trait Syntax: Sized + Clone {
    /// O nome, se este nó é uma variável.
    fn as_var(&self) -> Option<&str>;

    /// Uma variável chamada `name` (usada ao renomear binders).
    fn var(name: String) -> Self;

    /// Os filhos, na ordem do texto.
    fn children(&self) -> Vec<&Self>;

    /// O nó que liga um nome, se houver.
    fn binder(&self) -> Option<Binder<'_>>;

    /// Este nó com novos filhos (mesmo número e ordem que `children`). Se o
    /// nó liga um nome, `binder` traz o nome a usar (possivelmente
    /// renomeado); caso contrário é `None`. Anotações (tipos, por exemplo)
    /// são mantidas.
    fn rebuild(&self, binder: Option<String>, children: Vec<Self>) -> Self;

    /// Mesma construção e mesmas anotações, ignorando nomes ligados e filhos.
    /// Variáveis nunca são do mesmo nó que não variáveis; duas variáveis
    /// são comparadas por `alpha_eq`, não aqui.
    fn same_node(&self, other: &Self) -> bool;

    /// Variáveis livres.
    fn free_vars(&self) -> BTreeSet<String> {
        if let Some(name) = self.as_var() {
            return BTreeSet::from([name.to_string()]);
        }
        let binder = self.binder();
        let mut vars = BTreeSet::new();
        for (i, child) in self.children().into_iter().enumerate() {
            let mut inner = child.free_vars();
            if let Some(b) = binder {
                if b.scope.contains(&i) {
                    inner.remove(b.name);
                }
            }
            vars.extend(inner);
        }
        vars
    }

    /// `[name ↦ replacement] self`, evitando captura: se um binder
    /// capturaria uma variável livre de `replacement`, ele é renomeado.
    fn substitute(&self, name: &str, replacement: &Self) -> Self {
        if let Some(x) = self.as_var() {
            return if x == name { replacement.clone() } else { self.clone() };
        }
        let kids = self.children();

        let Some(binder) = self.binder() else {
            let children = kids.iter().map(|k| k.substitute(name, replacement)).collect();
            return self.rebuild(None, children);
        };
        let in_scope = |i: usize| binder.scope.contains(&i);

        // `name` está sombreado, ou nem ocorre livre no escopo: só o que
        // está fora do escopo muda.
        let active = binder.name != name
            && binder.scope.iter().any(|&i| kids[i].free_vars().contains(name));
        if !active {
            let children = kids
                .iter()
                .enumerate()
                .map(|(i, k)| if in_scope(i) { (*k).clone() } else { k.substitute(name, replacement) })
                .collect();
            return self.rebuild(Some(binder.name.to_string()), children);
        }

        let replacement_vars = replacement.free_vars();
        if replacement_vars.contains(binder.name) {
            // renomeia o binder para um nome que não colida com nada
            let mut avoid = replacement_vars;
            for &i in binder.scope {
                avoid.extend(kids[i].free_vars());
            }
            avoid.insert(name.to_string());

            let fresh = fresh_name(binder.name, &avoid);
            let renamed = Self::var(fresh.clone());
            let children = kids
                .iter()
                .enumerate()
                .map(|(i, k)| {
                    if in_scope(i) {
                        k.substitute(binder.name, &renamed).substitute(name, replacement)
                    } else {
                        k.substitute(name, replacement)
                    }
                })
                .collect();
            self.rebuild(Some(fresh), children)
        } else {
            let children = kids.iter().map(|k| k.substitute(name, replacement)).collect();
            self.rebuild(Some(binder.name.to_string()), children)
        }
    }

    /// Igualdade módulo renomeação de variáveis ligadas (α-equivalência).
    fn alpha_eq(&self, other: &Self) -> bool {
        alpha_eq_in(self, other, &mut Vec::new(), &mut Vec::new())
    }

    /// Extrai todos os pares `(caminho_do_binder, caminho_da_ocorrencia)` respeitando
    /// sombreamento léxico e os índices de escopo declarados em `binder()`.
    fn bindings(&self) -> Vec<(Vec<usize>, Vec<usize>)> {
        use std::collections::HashMap;

        fn go<T: Syntax + ?Sized>(
            node: &T,
            path: &mut Vec<usize>,
            active: &mut HashMap<String, Vec<Vec<usize>>>,
            out: &mut Vec<(Vec<usize>, Vec<usize>)>,
        ) {
            if let Some(name) = node.as_var() {
                if let Some(binder_path) = active.get(name).and_then(|stack| stack.last()) {
                    out.push((binder_path.clone(), path.clone()));
                }
                return;
            }

            let binder = node.binder();
            let binder_path = path.clone();

            for (i, child) in node.children().into_iter().enumerate() {
                let enters_scope = binder
                    .as_ref()
                    .is_some_and(|b| b.scope.contains(&i));
                if enters_scope {
                    let b_name = binder.as_ref().expect("checked Some").name.to_string();
                    active.entry(b_name).or_default().push(binder_path.clone());
                }

                path.push(i);
                go(child, path, active, out);
                path.pop();

                if enters_scope {
                    let b_name = binder.as_ref().expect("checked Some").name.to_string();
                    if let Some(stack) = active.get_mut(&b_name) {
                        stack.pop();
                        if stack.is_empty() {
                            active.remove(&b_name);
                        }
                    }
                }
            }
        }

        let mut out = Vec::new();
        go(self, &mut Vec::new(), &mut HashMap::new(), &mut out);
        out
    }
}


fn alpha_eq_in<T: Syntax>(a: &T, b: &T, env_a: &mut Vec<String>, env_b: &mut Vec<String>) -> bool {
    match (a.as_var(), b.as_var()) {
        (Some(x), Some(y)) => {
            let i = env_a.iter().rposition(|n| n == x);
            let j = env_b.iter().rposition(|n| n == y);
            match (i, j) {
                (Some(i), Some(j)) => i == j,
                (None, None) => x == y,
                _ => false,
            }
        }
        (Some(_), None) | (None, Some(_)) => false,
        (None, None) => {
            if !a.same_node(b) {
                return false;
            }
            let (ka, kb) = (a.children(), b.children());
            if ka.len() != kb.len() {
                return false;
            }
            let (ba, bb) = (a.binder(), b.binder());
            ka.iter().zip(&kb).enumerate().all(|(i, (x, y))| {
                let bound = match (ba, bb) {
                    (Some(p), Some(q)) => p.scope.contains(&i) && q.scope.contains(&i),
                    _ => false,
                };
                if bound {
                    env_a.push(ba.expect("bound").name.to_string());
                    env_b.push(bb.expect("bound").name.to_string());
                }
                let equal = alpha_eq_in(*x, *y, env_a, env_b);
                if bound {
                    env_a.pop();
                    env_b.pop();
                }
                equal
            })
        }
    }
}

/// `base1`, `base2`, ... o primeiro que não está em `avoid`.
pub fn fresh_name(base: &str, avoid: &BTreeSet<String>) -> String {
    (1..)
        .map(|n| format!("{base}{n}"))
        .find(|candidate| !avoid.contains(candidate))
        .expect("infinite iterator")
}
