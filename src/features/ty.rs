//! O tipo padrão das linguagens montadas com os fragmentos: `Unit`, `Bool`,
//! `Top`/`Bot`, flechas, produtos, registros, variantes e `Ref`, com a política de
//! subtipos de TAPL (cap. 15 e 16). Cada fragmento pede só o trait que usa
//! (`ArrowType`, `RecordType`, ...); aqui estão todos juntos, para o `stlc-ext` e
//! para a linguagem de teste.
//!
//! Registros e variantes guardam os campos ordenados por rótulo, então a ordem
//! escrita não importa para a igualdade.

use std::fmt;

use crate::backbone::ToLatex;

use super::exceptions::ExceptionType;
use super::lambda::{Annotation, ArrowType};
use super::pairs::ProdType;
use super::recursive::RecursiveType;
use super::records::RecordType;
use super::refs::RefType;
use super::types::{BoolType, Subtyping, UnitType};
use super::variants::VariantType;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Ty {
    Bool,
    Unit,
    Arrow(Box<Ty>, Box<Ty>),
    Prod(Box<Ty>, Box<Ty>),
    /// A ordem dos campos não importa para a igualdade (campos ordenados).
    Record(Vec<(String, Ty)>),
    /// Alternativas ordenadas por etiqueta.
    Variant(Vec<(String, Ty)>),
    Ref(Box<Ty>),
    /// O tipo de `raise` (⊥), abaixo de todos.
    Bot,
    /// Acima de todos.
    Top,
    /// Uma variável de tipo, ligada por um `Mu` (TAPL, cap. 20).
    Var(String),
    /// `μX. T`: o tipo recursivo (iso-recursivo: não é igual ao seu desdobramento).
    Mu(String, Box<Ty>),
}

impl fmt::Display for Ty {
    /// A sintaxe concreta do `stlc-ext`: `A -> B` (à direita), `A * B` (à esquerda,
    /// mais forte), `ref T`, `{l: T}` e `<l: T>`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let list = |items: &[(String, Ty)]| {
            items.iter().map(|(l, t)| format!("{l}:{t}")).collect::<Vec<_>>().join(", ")
        };
        match self {
            Ty::Bool => write!(f, "Bool"),
            Ty::Unit => write!(f, "Unit"),
            Ty::Top => write!(f, "Top"),
            Ty::Bot => write!(f, "Bot"),
            Ty::Var(name) => write!(f, "{name}"),
            // o `μ` vai tão à direita quanto der: à esquerda de `->` e de `*` precisa de parênteses
            Ty::Mu(name, body) => write!(f, "μ{name}. {body}"),
            Ty::Arrow(a, b) if matches!(**a, Ty::Arrow(..) | Ty::Mu(..)) => write!(f, "({a}) -> {b}"),
            Ty::Arrow(a, b) => write!(f, "{a} -> {b}"),
            Ty::Prod(a, b) => {
                let left =
                    if matches!(**a, Ty::Arrow(..) | Ty::Mu(..)) { format!("({a})") } else { a.to_string() };
                let right = if matches!(**b, Ty::Arrow(..) | Ty::Prod(..) | Ty::Mu(..)) {
                    format!("({b})")
                } else {
                    b.to_string()
                };
                write!(f, "{left} * {right}")
            }
            Ty::Ref(t) if matches!(**t, Ty::Arrow(..) | Ty::Prod(..) | Ty::Mu(..)) => write!(f, "ref ({t})"),
            Ty::Ref(t) => write!(f, "ref {t}"),
            Ty::Record(fields) => write!(f, "{{{}}}", list(fields)),
            Ty::Variant(alts) => write!(f, "<{}>", list(alts)),
        }
    }
}
impl Annotation for Ty {
    fn plain(&self) -> String {
        format!(":{self}")
    }
    fn latex(&self) -> String {
        format!("{{:}}{self}")
    }
}
impl ArrowType for Ty {
    fn applied(&self) -> Option<Self> {
        matches!(self, Ty::Bot).then_some(Ty::Bot)
    }
    fn arrow(from: Self, to: Self) -> Self {
        Ty::Arrow(Box::new(from), Box::new(to))
    }
    fn as_arrow(&self) -> Option<(&Self, &Self)> {
        match self {
            Ty::Arrow(a, b) => Some((a, b)),
            _ => None,
        }
    }
}
impl BoolType for Ty {
    fn bool() -> Self {
        Ty::Bool
    }
}
impl UnitType for Ty {
    fn unit() -> Self {
        Ty::Unit
    }
}
impl ProdType for Ty {
    fn prod(a: Self, b: Self) -> Self {
        Ty::Prod(Box::new(a), Box::new(b))
    }
    fn as_prod(&self) -> Option<(&Self, &Self)> {
        match self {
            Ty::Prod(a, b) => Some((a, b)),
            _ => None,
        }
    }
}
impl RecordType for Ty {
    fn record(mut fields: Vec<(String, Self)>) -> Self {
        fields.sort_by(|a, b| a.0.cmp(&b.0));
        Ty::Record(fields)
    }
    fn field(&self, label: &str) -> Option<&Self> {
        match self {
            Ty::Record(fields) => fields.iter().find(|(l, _)| l == label).map(|(_, t)| t),
            _ => None,
        }
    }
    fn is_record(&self) -> bool {
        matches!(self, Ty::Record(_))
    }
}

impl ToLatex for Ty {
    fn to_latex(&self) -> String {
        self.to_string()
    }
}
impl VariantType for Ty {
    fn alternatives(&self) -> Option<&[(String, Self)]> {
        match self {
            Ty::Variant(alts) => Some(alts),
            _ => None,
        }
    }
}
impl RefType for Ty {
    fn reference(target: Self) -> Self {
        Ty::Ref(Box::new(target))
    }
    fn as_ref_type(&self) -> Option<&Self> {
        match self {
            Ty::Ref(t) => Some(t),
            _ => None,
        }
    }
}
impl RecursiveType for Ty {
    fn unfolded(&self) -> Option<Self> {
        match self {
            Ty::Mu(name, body) if self.free_vars().is_empty() => Some(body.substitute(name, self)),
            _ => None,
        }
    }
}
impl ExceptionType for Ty {
    fn bottom() -> Self {
        Ty::Bot
    }
}

fn field<'a>(fields: &'a [(String, Ty)], label: &str) -> Option<&'a Ty> {
    fields.iter().find(|(l, _)| l == label).map(|(_, t)| t)
}

impl Ty {
    /// As variáveis de tipo livres.
    pub fn free_vars(&self) -> std::collections::BTreeSet<String> {
        use Ty::*;
        match self {
            Var(x) => [x.clone()].into(),
            Mu(x, body) => {
                let mut vars = body.free_vars();
                vars.remove(x);
                vars
            }
            Arrow(a, b) | Prod(a, b) => a.free_vars().union(&b.free_vars()).cloned().collect(),
            Ref(t) => t.free_vars(),
            Record(fields) | Variant(fields) => fields.iter().flat_map(|(_, t)| t.free_vars()).collect(),
            Bool | Unit | Bot | Top => Default::default(),
        }
    }

    /// `[name ↦ replacement] self`. `replacement` é fechado quando vem de um
    /// desdobramento, então nenhum `μ` captura nada.
    pub fn substitute(&self, name: &str, replacement: &Ty) -> Ty {
        use Ty::*;
        let go = |t: &Ty| Box::new(t.substitute(name, replacement));
        match self {
            Var(x) if x == name => replacement.clone(),
            Mu(x, _) if x == name => self.clone(),
            Mu(x, body) => Mu(x.clone(), go(body)),
            Arrow(a, b) => Arrow(go(a), go(b)),
            Prod(a, b) => Prod(go(a), go(b)),
            Ref(t) => Ref(go(t)),
            Record(fields) => Record(fields.iter().map(|(l, t)| (l.clone(), t.substitute(name, replacement))).collect()),
            Variant(alts) => Variant(alts.iter().map(|(l, t)| (l.clone(), t.substitute(name, replacement))).collect()),
            Var(_) | Bool | Unit | Bot | Top => self.clone(),
        }
    }

    /// Igualdade a menos de renomear as variáveis ligadas por `μ`.
    pub fn alpha_eq(&self, other: &Ty) -> bool {
        fn go<'a>(a: &'a Ty, b: &'a Ty, env: &mut Vec<(&'a str, &'a str)>) -> bool {
            use Ty::*;
            match (a, b) {
                (Var(x), Var(y)) => match env.iter().rev().find(|(l, r)| l == x || r == y) {
                    Some((l, r)) => l == x && r == y,
                    None => x == y,
                },
                (Mu(x, s), Mu(y, t)) => {
                    env.push((x, y));
                    let same = go(s, t, env);
                    env.pop();
                    same
                }
                (Arrow(a1, a2), Arrow(b1, b2)) | (Prod(a1, a2), Prod(b1, b2)) => {
                    go(a1, b1, env) && go(a2, b2, env)
                }
                (Ref(s), Ref(t)) => go(s, t, env),
                (Record(x), Record(y)) | (Variant(x), Variant(y)) => {
                    x.len() == y.len()
                        && x.iter().zip(y).all(|((l, s), (m, t))| l == m && go(s, t, env))
                }
                (Bool, Bool) | (Unit, Unit) | (Bot, Bot) | (Top, Top) => true,
                _ => false,
            }
        }
        go(self, other, &mut Vec::new())
    }

    /// O maior tipo que serve onde qualquer um dos dois serve (o `∧` de TAPL 16.3).
    pub fn meet(a: &Ty, b: &Ty) -> Option<Ty> {
        use Ty::*;
        Some(match (a, b) {
            (Top, t) | (t, Top) => t.clone(),
            (Bot, _) | (_, Bot) => Bot,
            (Arrow(a1, a2), Arrow(b1, b2)) => {
                Arrow(Box::new(Ty::join(a1, b1)?), Box::new(Ty::meet(a2, b2)?))
            }
            (Prod(a1, a2), Prod(b1, b2)) => {
                Prod(Box::new(Ty::meet(a1, b1)?), Box::new(Ty::meet(a2, b2)?))
            }
            (Record(x), Record(y)) => {
                let mut fields = Vec::new();
                for (l, t) in x {
                    fields.push((l.clone(), match field(y, l) {
                        Some(u) => Ty::meet(t, u)?,
                        None => t.clone(),
                    }));
                }
                for (l, u) in y {
                    if field(x, l).is_none() {
                        fields.push((l.clone(), u.clone()));
                    }
                }
                fields.sort_by(|a, b| a.0.cmp(&b.0));
                Record(fields)
            }
            (Variant(x), Variant(y)) => {
                let mut alts = Vec::new();
                for (l, t) in x {
                    if let Some(u) = field(y, l) {
                        alts.push((l.clone(), Ty::meet(t, u)?));
                    }
                }
                if alts.is_empty() {
                    return None;
                }
                Variant(alts)
            }
            _ if a == b => a.clone(),
            _ => return None,
        })
    }
}

/// Subtipos de TAPL cap. 15: `Top`/`Bot`, largura e profundidade de registros,
/// variantes covariantes (menos alternativas é subtipo), flechas contravariantes
/// na entrada, `Ref` invariante.
impl Subtyping for Ty {
    fn is_subtype_of(&self, other: &Self) -> bool {
        use Ty::*;
        match (self, other) {
            (a, b) if a == b || a.alpha_eq(b) => true,
            (_, Top) | (Bot, _) => true,
            (Arrow(a1, a2), Arrow(b1, b2)) => b1.is_subtype_of(a1) && a2.is_subtype_of(b2),
            (Prod(a1, a2), Prod(b1, b2)) => a1.is_subtype_of(b1) && a2.is_subtype_of(b2),
            (Record(x), Record(y)) => y
                .iter()
                .all(|(l, u)| field(x, l).is_some_and(|t| t.is_subtype_of(u))),
            (Variant(x), Variant(y)) => x
                .iter()
                .all(|(l, t)| field(y, l).is_some_and(|u| t.is_subtype_of(u))),
            (Ref(a), Ref(b)) => a.is_subtype_of(b) && b.is_subtype_of(a),
            _ => false,
        }
    }

    fn join(a: &Self, b: &Self) -> Option<Self> {
        use Ty::*;
        if a.is_subtype_of(b) {
            return Some(b.clone());
        }
        if b.is_subtype_of(a) {
            return Some(a.clone());
        }
        Some(match (a, b) {
            (Arrow(a1, a2), Arrow(b1, b2)) => match Ty::meet(a1, b1) {
                Some(m) => Arrow(Box::new(m), Box::new(Ty::join(a2, b2)?)),
                None => Top,
            },
            (Prod(a1, a2), Prod(b1, b2)) => {
                Prod(Box::new(Ty::join(a1, b1)?), Box::new(Ty::join(a2, b2)?))
            }
            (Record(x), Record(y)) => {
                let mut fields = Vec::new();
                for (l, t) in x {
                    if let Some(u) = field(y, l) {
                        fields.push((l.clone(), Ty::join(t, u)?));
                    }
                }
                Record(fields)
            }
            (Variant(x), Variant(y)) => {
                let mut alts = Vec::new();
                for (l, t) in x {
                    alts.push((l.clone(), match field(y, l) {
                        Some(u) => Ty::join(t, u)?,
                        None => t.clone(),
                    }));
                }
                for (l, u) in y {
                    if field(x, l).is_none() {
                        alts.push((l.clone(), u.clone()));
                    }
                }
                alts.sort_by(|a, b| a.0.cmp(&b.0));
                Variant(alts)
            }
            // Escolha daqui, não do livro (que diria `Top`): duas referências a tipos
            // distintos não têm união. Um `Top` não se lê nem se escreve; o erro de
            // ramos diferentes (`BranchTypeMismatch`, `ArmTypeMismatch`,
            // `TryMismatch`) ajuda mais.
            (Ref(_), Ref(_)) => return None,
            _ => Top,
        })
    }
}
/// `μname. body`
pub fn mu(name: &str, body: Ty) -> Ty {
    Ty::Mu(name.to_string(), Box::new(body))
}

/// A variável de tipo `name`.
pub fn tvar(name: &str) -> Ty {
    Ty::Var(name.to_string())
}

pub fn variant_ty(mut alts: Vec<(&str, Ty)>) -> Ty {
    alts.sort_by(|a, b| a.0.cmp(b.0));
    Ty::Variant(alts.into_iter().map(|(l, t)| (l.to_string(), t)).collect())
}

