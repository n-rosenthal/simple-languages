//! O fragmento `Records`: registros e projeção de campo (TAPL, cap. 11.8).
//!
//! `t ::= {l = t, ...} | t.l`. Um registro é valor quando todos os campos são
//! valores (`FamilyTerm::is_value`, da linguagem). A ordem dos campos é a do
//! texto; se ela importa para a igualdade de tipos é decisão do tipo da
//! linguagem (`RecordType`).

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::term::FamilyTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Records<T> {
    /// `{l1 = t1, ..., ln = tn}`
    Record(Vec<(String, T)>),
    /// `t.l`
    Proj(Box<T>, String),
}

pub trait HasRecords: FamilyTerm {
    fn from_records(node: Records<Self>) -> Self;
    fn as_records(&self) -> Option<&Records<Self>>;
}

/// O que o tipo da linguagem precisa ter para tipar registros.
pub trait RecordType: Clone + PartialEq + fmt::Display {
    fn record(fields: Vec<(String, Self)>) -> Self;
    /// O tipo do campo `label`, se este é um tipo de registro que o tem.
    fn field(&self, label: &str) -> Option<&Self>;
    fn is_record(&self) -> bool;
}

crate::rules! {
    pub enum RecordStepRule {
        ProjRcd => "E-ProjRcd" { [] => r"\{l_i = v_i\}.l_j \to v_j" },
        Proj => "E-Proj" { [r"t_1 \to t_1'"] => r"t_1.l \to t_1'.l" },
        Rcd => "E-Rcd" {
            [r"t_j \to t_j'"]
                => r"\{l_i = v_i, l_j = t_j, l_k = t_k\} \to \{l_i = v_i, l_j = t_j', l_k = t_k\}"
        },
    }
}

crate::rules! {
    pub enum RecordEvalRule {
        Rcd => "E-Rcd" {
            [r"t_i \Downarrow v_i"] => r"\{l_i = t_i\} \Downarrow \{l_i = v_i\}"
        },
        Proj => "E-Proj" { [r"t \Downarrow \{l_i = v_i\}"] => r"t.l_j \Downarrow v_j" },
    }
}

crate::rules! {
    pub enum RecordTypingRule {
        Rcd => "T-Rcd" {
            [r"\Gamma \vdash t_i : T_i"] => r"\Gamma \vdash \{l_i = t_i\} : \{l_i : T_i\}"
        },
        Proj => "T-Proj" {
            [r"\Gamma \vdash t_1 : \{l_i : T_i\}"] => r"\Gamma \vdash t_1.l_j : T_j"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RecordEvalError<T> {
    ExpectedRecord { label: String, found: T },
    MissingField { label: String, found: T },
}

impl<T: fmt::Display> fmt::Display for RecordEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ExpectedRecord { label, found } => {
                write!(f, "projection `.{label}` expects a record, found `{found}`")
            }
            Self::MissingField { label, found } => {
                write!(f, "field `{label}` is missing from `{found}`")
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RecordTypeError<Ty> {
    DuplicateLabel { label: String },
    ExpectedRecord { label: String, found: Ty },
    MissingField { label: String, found: Ty },
}

impl<Ty: fmt::Display> fmt::Display for RecordTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::DuplicateLabel { label } => write!(f, "duplicate field `{label}` in record"),
            Self::ExpectedRecord { label, found } => {
                write!(f, "projection `.{label}` expects a record, found `{found}`")
            }
            Self::MissingField { label, found } => {
                write!(f, "field `{label}` is missing from the record type `{found}`")
            }
        }
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for RecordEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for RecordTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_records<T>(node: &Records<T>) -> Vec<&T> {
    match node {
        Records::Record(fields) => fields.iter().map(|(_, t)| t).collect(),
        Records::Proj(t, _) => vec![t],
    }
}

pub fn rebuild_records<T: HasRecords>(node: &Records<T>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    T::from_records(match node {
        Records::Record(fields) => Records::Record(
            fields
                .iter()
                .map(|(label, _)| (label.clone(), kids.next().expect("a field has a term")))
                .collect(),
        ),
        Records::Proj(_, label) => {
            Records::Proj(Box::new(kids.next().expect("a projection has an operand")), label.clone())
        }
    })
}

/// Dois registros só são o mesmo nó se tiverem os mesmos rótulos, na mesma ordem.
pub fn same_node_records<T>(a: &Records<T>, b: &Records<T>) -> bool {
    match (a, b) {
        (Records::Record(x), Records::Record(y)) => {
            x.len() == y.len() && x.iter().zip(y).all(|((l, _), (m, _))| l == m)
        }
        (Records::Proj(_, l), Records::Proj(_, m)) => l == m,
        _ => false,
    }
}

// --- semântica estrutural ------------------------------------------------------

pub fn step_records<T: HasRecords>(
    node: &Records<T>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(RecordStepRule, T, Path)> {
    match node {
        // reduz o campo mais à esquerda que ainda não é valor
        Records::Record(fields) => {
            let index = fields.iter().position(|(_, t)| !t.is_value())?;
            let (inner, mut path) = sub(&fields[index].1)?;
            path.insert(0, index);
            let mut next = fields.clone();
            next[index].1 = inner;
            Some((RecordStepRule::Rcd, T::from_records(Records::Record(next)), path))
        }
        Records::Proj(t, label) => {
            if let Some(Records::Record(fields)) = t.as_records() {
                if fields.iter().all(|(_, f)| f.is_value()) {
                    let (_, value) = fields.iter().find(|(l, _)| l == label)?;
                    return Some((RecordStepRule::ProjRcd, value.clone(), vec![]));
                }
            }
            let (inner, mut path) = sub(t)?;
            path.insert(0, 0);
            let next = T::from_records(Records::Proj(Box::new(inner), label.clone()));
            Some((RecordStepRule::Proj, next, path))
        }
    }
}

// --- semântica natural ---------------------------------------------------------

pub fn eval_records<T, R, E>(
    term: &T,
    node: &Records<T>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasRecords,
    R: Rule + From<RecordEvalRule>,
    E: From<RecordEvalError<T>>,
{
    match node {
        Records::Record(fields) => {
            let mut premises = Vec::with_capacity(fields.len());
            let mut values = Vec::with_capacity(fields.len());
            for (i, (label, t)) in fields.iter().enumerate() {
                let derivation = sub(t).map_err(|e| e.under(i))?;
                values.push((label.clone(), derivation.conclusion.value.clone()));
                premises.push(derivation);
            }
            let value = T::from_records(Records::Record(values));
            Ok(Derivation::node(Eval { term: term.clone(), value }, RecordEvalRule::Rcd.into(), premises))
        }
        Records::Proj(t, label) => {
            let inner = sub(t).map_err(|e| e.under(0))?;
            let found = inner.conclusion.value.clone();
            let value = match found.as_records() {
                Some(Records::Record(fields)) => match fields.iter().find(|(l, _)| l == label) {
                    Some((_, v)) => v.clone(),
                    None => {
                        return Err(Located::at(
                            RecordEvalError::MissingField { label: label.clone(), found }.into(),
                            vec![0],
                        ))
                    }
                },
                _ => {
                    return Err(Located::at(
                        RecordEvalError::ExpectedRecord { label: label.clone(), found }.into(),
                        vec![0],
                    ))
                }
            };
            Ok(Derivation::node(Eval { term: term.clone(), value }, RecordEvalRule::Proj.into(), vec![inner]))
        }
    }
}

// --- tipagem -------------------------------------------------------------------

pub fn type_records<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Records<T>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasRecords,
    Ty: RecordType,
    R: Rule + From<RecordTypingRule>,
    E: From<RecordTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Records::Record(fields) => {
            let mut seen = BTreeSet::new();
            let mut premises = Vec::with_capacity(fields.len());
            let mut types = Vec::with_capacity(fields.len());
            for (i, (label, t)) in fields.iter().enumerate() {
                if !seen.insert(label.clone()) {
                    return Err(Located::at(
                        RecordTypeError::DuplicateLabel { label: label.clone() }.into(),
                        vec![i],
                    ));
                }
                let derivation = sub(ctx, t).map_err(|e| e.under(i))?;
                types.push((label.clone(), derivation.conclusion.ty.clone()));
                premises.push(derivation);
            }
            Ok(Derivation::node(judgement(Ty::record(types)), RecordTypingRule::Rcd.into(), premises))
        }
        Records::Proj(t, label) => {
            let inner = sub(ctx, t).map_err(|e| e.under(0))?;
            let found = inner.conclusion.ty.clone();
            let ty = match found.field(label) {
                Some(ty) => ty.clone(),
                None if found.is_record() => {
                    return Err(Located::at(
                        RecordTypeError::MissingField { label: label.clone(), found }.into(),
                        vec![0],
                    ))
                }
                None => {
                    return Err(Located::at(
                        RecordTypeError::ExpectedRecord { label: label.clone(), found }.into(),
                        vec![0],
                    ))
                }
            };
            Ok(Derivation::node(judgement(ty), RecordTypingRule::Proj.into(), vec![inner]))
        }
    }
}

// --- impressão, AST ------------------------------------------------------------

pub fn fmt_records<T: FamilyTerm>(node: &Records<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Records::Record(fields) => {
            write!(f, "{{")?;
            for (i, (label, t)) in fields.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{label} = {t}")?;
            }
            write!(f, "}}")
        }
        Records::Proj(t, label) => {
            if t.is_atom() {
                write!(f, "{t}.{label}")
            } else {
                write!(f, "({t}).{label}")
            }
        }
    }
}

pub fn latex_records<T: FamilyTerm>(node: &Records<T>) -> String {
    use crate::backbone::render::latex::ident;
    match node {
        Records::Record(fields) => {
            let inner: Vec<String> =
                fields.iter().map(|(l, t)| format!("{} = {}", ident(l), t.to_latex())).collect();
            format!(r"\{{{}\}}", inner.join(", "))
        }
        Records::Proj(t, label) => {
            let operand = if t.is_atom() { t.to_latex() } else { format!("({})", t.to_latex()) };
            format!("{operand}.{}", ident(label))
        }
    }
}

pub fn outline_records<T>(node: &Records<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Records::Record(fields) => Outline::new(
            "record",
            fields.iter().map(|(l, t)| Outline::new(l.clone(), vec![sub(t)])).collect(),
        ),
        Records::Proj(t, label) => Outline::new(format!(".{label}"), vec![sub(t)]),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::Rule;
    use crate::backbone::syntax::binders::Syntax;
    use crate::features::toy::*;

    fn rec() -> Toy {
        record(vec![("a", if_(tru(), fls(), tru())), ("b", unit())])
    }

    #[test]
    fn prints_records_and_projections() {
        assert_eq!(rec().to_string(), "{a = if true then false else true, b = unit}");
        assert_eq!(proj(var("r"), "a").to_string(), "r.a");
        assert_eq!(proj(app(var("f"), var("x")), "a").to_string(), "(f x).a");
    }

    #[test]
    fn a_record_is_a_value_when_every_field_is() {
        assert!(record(vec![("a", tru()), ("b", unit())]).is_value());
        assert!(!rec().is_value());
    }

    #[test]
    fn small_step_reduces_the_leftmost_field_that_is_not_a_value() {
        let t = record(vec![
            ("a", tru()),
            ("b", if_(tru(), fls(), tru())),
            ("c", if_(fls(), tru(), unit())),
        ]);
        let (rule, next, path) = step(&t).unwrap();
        assert_eq!((rule.name(), path), ("E-Rcd", vec![1]));
        assert_eq!(
            next,
            record(vec![("a", tru()), ("b", fls()), ("c", if_(fls(), tru(), unit()))])
        );
    }

    #[test]
    fn projection_picks_the_field_once_all_fields_are_values() {
        let (rules, last) = run(proj(rec(), "b"));
        assert_eq!(rules, ["E-Proj", "E-ProjRcd"]);
        assert_eq!(last, unit());
    }

    #[test]
    fn projecting_a_missing_field_is_stuck() {
        assert!(step(&proj(record(vec![("a", tru())]), "z")).is_none());
    }

    #[test]
    fn big_step_evaluates_every_field_in_order() {
        let d = eval(&proj(rec(), "a")).unwrap();
        assert_eq!(d.conclusion.value, fls());
        assert_eq!(d.rule.name(), "E-Proj");
        assert_eq!(d.premises[0].rule.name(), "E-Rcd");
        assert_eq!(d.premises[0].premises.len(), 2);
    }

    #[test]
    fn big_step_errors_are_located_at_the_operand() {
        let err = eval(&proj(tru(), "a")).unwrap_err();
        assert_eq!(err.path, vec![0]);
        assert!(matches!(err.error, Failure::Record(RecordEvalError::ExpectedRecord { .. })));
        let err = eval(&proj(record(vec![("a", tru())]), "z")).unwrap_err();
        assert!(matches!(err.error, Failure::Record(RecordEvalError::MissingField { .. })));
    }

    #[test]
    fn typing_a_record_and_a_projection() {
        let t = record(vec![("b", unit()), ("a", tru())]);
        assert_eq!(
            type_of(&t),
            Ok(Ty::Record(vec![("a".into(), Ty::Bool), ("b".into(), Ty::Unit)]))
        );
        assert_eq!(type_of(&proj(t, "b")), Ok(Ty::Unit));
    }

    #[test]
    fn typing_errors_are_located_and_distinguish_the_cause() {
        let err = type_of(&record(vec![("a", tru()), ("a", unit())])).unwrap_err();
        assert_eq!(err.path, vec![1]);
        assert_eq!(err.error, TFailure::Record(RecordTypeError::DuplicateLabel { label: "a".into() }));

        let err = type_of(&proj(record(vec![("a", tru())]), "z")).unwrap_err();
        assert!(matches!(err.error, TFailure::Record(RecordTypeError::MissingField { .. })));

        let err = type_of(&proj(tru(), "a")).unwrap_err();
        assert!(matches!(err.error, TFailure::Record(RecordTypeError::ExpectedRecord { .. })));
        assert_eq!(err.path, vec![0]);
    }

    #[test]
    fn an_error_inside_a_field_carries_the_field_index() {
        let err = type_of(&record(vec![("a", tru()), ("b", var("zz"))])).unwrap_err();
        assert_eq!(err.path, vec![1]);
    }

    #[test]
    fn records_with_different_labels_are_different_nodes() {
        let a = record(vec![("a", tru())]);
        let b = record(vec![("b", tru())]);
        assert!(!a.alpha_eq(&b));
        assert!(a.alpha_eq(&record(vec![("a", tru())])));
    }

    #[test]
    fn substitution_goes_into_every_field() {
        let t = record(vec![("a", var("x")), ("b", var("x"))]).substitute("x", &tru());
        assert_eq!(t, record(vec![("a", tru()), ("b", tru())]));
    }

    #[test]
    fn rule_names_follow_the_book() {
        let names: Vec<_> = RecordStepRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(names, ["E-ProjRcd", "E-Proj", "E-Rcd"]);
    }
}
