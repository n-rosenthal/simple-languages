//! O fragmento `Variants`: variantes e `case` (TAPL, cap. 11.10).
//!
//! `t ::= <l = t> as T | case t of <l = x> => t | ...`. O `case` liga um nome
//! por ramo, mas o serviço de binders permite um por nó: então cada ramo é um
//! nó (`Arm`), filho do `case`. Os filhos do `case` são o escrutínio e depois os
//! ramos, na ordem do texto; o binder de cada ramo liga só o seu corpo.
//!
//! A anotação `A` é o tipo da variante (`as T`): é o que torna o tipo de uma
//! etiqueta único (TAPL, 11.10). O `case` tem de ser exaustivo, sem ramos
//! repetidos nem sobrando.

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::latex::ident;
use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::syntax::context::Context;
use crate::backbone::ToLatex;

use super::core::TypingDer;
use super::term::FamilyTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Variants<T, A> {
    /// `<label = payload> as ann`
    Tag { label: String, payload: Box<T>, ann: A },
    /// `case scrutinee of arms`: `scrutinee` e depois só nós `Arm`.
    Case { scrutinee: Box<T>, arms: Vec<T> },
    /// `<label = binder> => body`: só existe como filho de um `Case`.
    Arm { label: String, binder: String, body: Box<T> },
}

pub trait HasVariants<A>: FamilyTerm + Syntax {
    fn from_variants(node: Variants<Self, A>) -> Self;
    fn as_variants(&self) -> Option<&Variants<Self, A>>;
}

/// O que o tipo da linguagem precisa ter para tipar variantes: `<l1:T1, ...>`.
pub trait VariantType: Clone + PartialEq + fmt::Display + super::types::Subtyping {
    /// As alternativas na ordem do texto, se este é um tipo variante.
    fn alternatives(&self) -> Option<&[(String, Self)]>;
}

crate::rules! {
    pub enum VariantStepRule {
        CaseVariant => "E-CaseVariant" {
            [] => r"\mathsf{case}\ (\langle l_j = v_j \rangle\ \mathsf{as}\ T)\ \mathsf{of}\ \langle l_i = x_i \rangle \Rightarrow t_i \to [x_j \mapsto v_j]\, t_j"
        },
        Case => "E-Case" {
            [r"t_0 \to t_0'"]
                => r"\mathsf{case}\ t_0\ \mathsf{of}\ \dots \to \mathsf{case}\ t_0'\ \mathsf{of}\ \dots"
        },
        Variant => "E-Variant" {
            [r"t_i \to t_i'"]
                => r"\langle l_i = t_i \rangle\ \mathsf{as}\ T \to \langle l_i = t_i' \rangle\ \mathsf{as}\ T"
        },
    }
}

crate::rules! {
    pub enum VariantEvalRule {
        Variant => "E-Variant" {
            [r"t \Downarrow v"]
                => r"\langle l = t \rangle\ \mathsf{as}\ T \Downarrow \langle l = v \rangle\ \mathsf{as}\ T"
        },
        Case => "E-Case" {
            [r"t_0 \Downarrow \langle l_j = v_j \rangle\ \mathsf{as}\ T", r"[x_j \mapsto v_j]\, t_j \Downarrow v"]
                => r"\mathsf{case}\ t_0\ \mathsf{of}\ \dots \Downarrow v"
        },
    }
}

crate::rules! {
    pub enum VariantTypingRule {
        Variant => "T-Variant" {
            [r"\Gamma \vdash t_j : T_j"]
                => r"\Gamma \vdash \langle l_j = t_j \rangle\ \mathsf{as}\ \langle l_i : T_i \rangle : \langle l_i : T_i \rangle"
        },
        Case => "T-Case" {
            [r"\Gamma \vdash t_0 : \langle l_i : T_i \rangle", r"\Gamma,\, x_i{:}T_i \vdash t_i : T"]
                => r"\Gamma \vdash \mathsf{case}\ t_0\ \mathsf{of}\ \langle l_i = x_i \rangle \Rightarrow t_i : T"
        },
    }
}

// --- erros ---------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum VariantEvalError<T> {
    /// O escrutínio não avaliou para uma variante.
    ExpectedVariant { found: T },
    /// A variante tem uma etiqueta que nenhum ramo trata.
    NoArm { label: String },
    /// Um ramo fora de um `case`.
    StrayArm,
}

impl<T: fmt::Display> fmt::Display for VariantEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ExpectedVariant { found } => {
                write!(f, "`case` expects a variant, found `{found}`")
            }
            Self::NoArm { label } => write!(f, "no arm of `case` handles `{label}`"),
            Self::StrayArm => write!(f, "a `case` arm outside a `case`"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum VariantTypeError<Ty> {
    /// O tipo da anotação `as` não é um tipo variante.
    AnnotationNotVariant { found: Ty },
    /// A etiqueta não está no tipo da anotação.
    UnknownLabel { label: String, annotation: Ty },
    PayloadMismatch { label: String, expected: Ty, found: Ty },
    /// O escrutínio de um `case` não é uma variante.
    ExpectedVariant { found: Ty },
    EmptyCase,
    /// Um ramo para uma etiqueta que o tipo do escrutínio não tem.
    UnknownArm { label: String },
    DuplicateArm { label: String },
    /// Falta um ramo para uma etiqueta do tipo (o `case` não é exaustivo).
    MissingArm { label: String },
    ArmTypeMismatch { label: String, expected: Ty, found: Ty },
    StrayArm,
}

impl<Ty: fmt::Display> fmt::Display for VariantTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::AnnotationNotVariant { found } => {
                write!(f, "`as` on a variant expects a variant type, found `{found}`")
            }
            Self::UnknownLabel { label, annotation } => {
                write!(f, "label `{label}` is not in the variant type `{annotation}`")
            }
            Self::PayloadMismatch { label, expected, found } => write!(
                f,
                "payload of `{label}` has type `{found}`, but the variant type expects `{expected}`"
            ),
            Self::ExpectedVariant { found } => {
                write!(f, "`case` expects a variant type, found `{found}`")
            }
            Self::EmptyCase => write!(f, "`case` needs at least one arm"),
            Self::UnknownArm { label } => write!(f, "arm `{label}` is not in the variant type"),
            Self::DuplicateArm { label } => write!(f, "duplicate arm `{label}` in `case`"),
            Self::MissingArm { label } => write!(f, "`case` has no arm for `{label}`"),
            Self::ArmTypeMismatch { label, expected, found } => write!(
                f,
                "arm `{label}` has type `{found}`, but the other arms have type `{expected}`"
            ),
            Self::StrayArm => write!(f, "a `case` arm outside a `case`"),
        }
    }
}

impl<T: fmt::Debug + fmt::Display> std::error::Error for VariantEvalError<T> {}
impl<Ty: fmt::Debug + fmt::Display> std::error::Error for VariantTypeError<Ty> {}

// --- binders -------------------------------------------------------------------

pub fn children_variants<T, A>(node: &Variants<T, A>) -> Vec<&T> {
    match node {
        Variants::Tag { payload, .. } => vec![payload],
        Variants::Case { scrutinee, arms } => {
            let mut children = vec![&**scrutinee];
            children.extend(arms.iter());
            children
        }
        Variants::Arm { body, .. } => vec![body],
    }
}

/// Só o ramo liga um nome, e só no seu corpo.
pub fn binder_variants<T, A>(node: &Variants<T, A>) -> Option<Binder<'_>> {
    match node {
        Variants::Arm { binder, .. } => Some(Binder { name: binder, scope: &[0] }),
        _ => None,
    }
}

pub fn rebuild_variants<T: HasVariants<A>, A: Clone>(
    node: &Variants<T, A>,
    binder: Option<String>,
    children: Vec<T>,
) -> T {
    let mut kids = children.into_iter();
    T::from_variants(match node {
        Variants::Tag { label, ann, .. } => Variants::Tag {
            label: label.clone(),
            payload: Box::new(kids.next().expect("a tag has a payload")),
            ann: ann.clone(),
        },
        Variants::Case { .. } => Variants::Case {
            scrutinee: Box::new(kids.next().expect("a case has a scrutinee")),
            arms: kids.collect(),
        },
        Variants::Arm { label, binder: old, .. } => Variants::Arm {
            label: label.clone(),
            binder: binder.unwrap_or_else(|| old.clone()),
            body: Box::new(kids.next().expect("an arm has a body")),
        },
    })
}

/// Etiqueta e anotação iguais (`<a = x> as T` e `<a = x> as U` diferem); um `case`
/// é o mesmo nó se tiver o mesmo número de ramos.
pub fn same_node_variants<T, A: PartialEq>(a: &Variants<T, A>, b: &Variants<T, A>) -> bool {
    match (a, b) {
        (Variants::Tag { label: l, ann: x, .. }, Variants::Tag { label: m, ann: y, .. }) => {
            l == m && x == y
        }
        (Variants::Case { arms: x, .. }, Variants::Case { arms: y, .. }) => x.len() == y.len(),
        (Variants::Arm { label: l, .. }, Variants::Arm { label: m, .. }) => l == m,
        _ => false,
    }
}

// --- semântica estrutural ------------------------------------------------------

fn arm_of<'a, T: HasVariants<A> + 'a, A: 'a>(
    arms: &'a [T],
    wanted: &str,
) -> Option<(&'a str, &'a T)> {
    arms.iter().find_map(|arm| match arm.as_variants() {
        Some(Variants::Arm { label, binder, body }) if label == wanted => {
            Some((binder.as_str(), &**body))
        }
        _ => None,
    })
}

pub fn step_variants<T: HasVariants<A>, A: Clone>(
    node: &Variants<T, A>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(VariantStepRule, T, Path)> {
    match node {
        Variants::Tag { label, payload, ann } => {
            let (inner, mut path) = sub(payload)?;
            path.insert(0, 0);
            let next = T::from_variants(Variants::Tag {
                label: label.clone(),
                payload: Box::new(inner),
                ann: ann.clone(),
            });
            Some((VariantStepRule::Variant, next, path))
        }
        Variants::Case { scrutinee, arms } => {
            if let Some(Variants::Tag { label, payload, .. }) = scrutinee.as_variants() {
                if payload.is_value() {
                    let (binder, body) = arm_of(arms, label)?;
                    return Some((VariantStepRule::CaseVariant, body.substitute(binder, payload), vec![]));
                }
            }
            let (inner, mut path) = sub(scrutinee)?;
            path.insert(0, 0);
            let next = T::from_variants(Variants::Case { scrutinee: Box::new(inner), arms: arms.clone() });
            Some((VariantStepRule::Case, next, path))
        }
        Variants::Arm { .. } => None,
    }
}

// --- semântica natural ---------------------------------------------------------

/// O corpo instanciado não existe no texto: o culpado de um erro nele é o `case`.
pub fn eval_variants<T, A, R, E>(
    term: &T,
    node: &Variants<T, A>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasVariants<A>,
    A: Clone,
    R: Rule + From<VariantEvalRule>,
    E: From<VariantEvalError<T>>,
{
    match node {
        Variants::Tag { label, payload, ann } => {
            let inner = sub(payload).map_err(|e| e.under(0))?;
            let value = T::from_variants(Variants::Tag {
                label: label.clone(),
                payload: Box::new(inner.conclusion.value.clone()),
                ann: ann.clone(),
            });
            Ok(Derivation::node(
                Eval { term: term.clone(), value },
                VariantEvalRule::Variant.into(),
                vec![inner],
            ))
        }
        Variants::Case { scrutinee, arms } => {
            let scrutinee = sub(scrutinee).map_err(|e| e.under(0))?;
            let found = scrutinee.conclusion.value.clone();
            let Some(Variants::Tag { label, payload, .. }) = found.as_variants() else {
                return Err(Located::at(VariantEvalError::ExpectedVariant { found }.into(), vec![0]));
            };
            let Some((binder, body)) = arm_of(arms, label) else {
                return Err(Located::at(VariantEvalError::NoArm { label: label.clone() }.into(), vec![]));
            };
            let instantiated = body.substitute(binder, payload);
            let body = match sub(&instantiated) {
                Ok(derivation) => derivation,
                Err(e) => return Err(Located::at(e.error, vec![])),
            };
            Ok(Derivation::node(
                Eval { term: term.clone(), value: body.conclusion.value.clone() },
                VariantEvalRule::Case.into(),
                vec![scrutinee, body],
            ))
        }
        Variants::Arm { .. } => Err(Located::at(VariantEvalError::StrayArm.into(), vec![])),
    }
}

// --- tipagem -------------------------------------------------------------------

pub fn type_variants<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Variants<T, Ty>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasVariants<Ty>,
    Ty: VariantType,
    R: Rule + From<VariantTypingRule>,
    E: From<VariantTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Variants::Tag { label, payload, ann } => {
            let inner = sub(ctx, payload).map_err(|e| e.under(0))?;
            let Some(alternatives) = ann.alternatives() else {
                return Err(Located::at(
                    VariantTypeError::AnnotationNotVariant { found: ann.clone() }.into(),
                    vec![],
                ));
            };
            let Some((_, expected)) = alternatives.iter().find(|(l, _)| l == label) else {
                return Err(Located::at(
                    VariantTypeError::UnknownLabel { label: label.clone(), annotation: ann.clone() }.into(),
                    vec![],
                ));
            };
            if !inner.conclusion.ty.is_subtype_of(expected) {
                return Err(Located::at(
                    VariantTypeError::PayloadMismatch {
                        label: label.clone(),
                        expected: expected.clone(),
                        found: inner.conclusion.ty.clone(),
                    }
                    .into(),
                    vec![0],
                ));
            }
            Ok(Derivation::node(judgement(ann.clone()), VariantTypingRule::Variant.into(), vec![inner]))
        }

        Variants::Case { scrutinee, arms } => {
            let scrutinee_derivation = sub(ctx, scrutinee).map_err(|e| e.under(0))?;
            let scrutinee_ty = scrutinee_derivation.conclusion.ty.clone();
            let Some(alternatives) = scrutinee_ty.alternatives() else {
                return Err(Located::at(
                    VariantTypeError::ExpectedVariant { found: scrutinee_ty }.into(),
                    vec![0],
                ));
            };
            if arms.is_empty() {
                return Err(Located::at(VariantTypeError::EmptyCase.into(), vec![]));
            }

            let mut seen = BTreeSet::new();
            let mut result: Option<(String, Ty)> = None;
            let mut premises = vec![scrutinee_derivation];
            for (i, arm) in arms.iter().enumerate() {
                let index = i + 1;
                let Some(Variants::Arm { label, binder, body }) = arm.as_variants() else {
                    return Err(Located::at(VariantTypeError::StrayArm.into(), vec![index]));
                };
                let Some((_, payload_ty)) = alternatives.iter().find(|(l, _)| l == label) else {
                    return Err(Located::at(
                        VariantTypeError::UnknownArm { label: label.clone() }.into(),
                        vec![index],
                    ));
                };
                if !seen.insert(label.clone()) {
                    return Err(Located::at(
                        VariantTypeError::DuplicateArm { label: label.clone() }.into(),
                        vec![index],
                    ));
                }
                let inner = ctx.extend(binder.clone(), payload_ty.clone());
                let body = sub(&inner, body).map_err(|e| e.under(0).under(index))?;
                result = Some(match result.take() {
                    None => (label.clone(), body.conclusion.ty.clone()),
                    Some((first, expected)) => match Ty::join(&expected, &body.conclusion.ty) {
                        Some(ty) => (first, ty),
                        None => {
                            return Err(Located::at(
                                VariantTypeError::ArmTypeMismatch {
                                    label: label.clone(),
                                    expected,
                                    found: body.conclusion.ty.clone(),
                                }
                                .into(),
                                vec![index],
                            ))
                        }
                    },
                });
                premises.push(body);
            }
            if let Some((label, _)) = alternatives.iter().find(|(l, _)| !seen.contains(l)) {
                return Err(Located::at(VariantTypeError::MissingArm { label: label.clone() }.into(), vec![]));
            }
            let (_, ty) = result.expect("a case has at least one arm");
            Ok(Derivation::node(judgement(ty), VariantTypingRule::Case.into(), premises))
        }

        Variants::Arm { .. } => Err(Located::at(VariantTypeError::StrayArm.into(), vec![])),
    }
}

// --- impressão, AST ------------------------------------------------------------

pub fn fmt_variants<T: FamilyTerm, A: fmt::Display>(
    node: &Variants<T, A>,
    f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
    match node {
        Variants::Tag { label, payload, ann } => write!(f, "<{label} = {payload}> as {ann}"),
        Variants::Case { scrutinee, arms } => {
            write!(f, "case {scrutinee} of")?;
            for (i, arm) in arms.iter().enumerate() {
                write!(f, "{}{arm}", if i == 0 { " " } else { " | " })?;
            }
            Ok(())
        }
        Variants::Arm { label, binder, body } => write!(f, "<{label} = {binder}> => {body}"),
    }
}

pub fn latex_variants<T: FamilyTerm, A: ToLatex>(node: &Variants<T, A>) -> String {
    match node {
        Variants::Tag { label, payload, ann } => format!(
            r"\langle {} = {} \rangle\ \mathsf{{as}}\ {}",
            ident(label),
            payload.to_latex(),
            ann.to_latex()
        ),
        Variants::Case { scrutinee, arms } => {
            let arms: Vec<String> = arms.iter().map(|a| a.to_latex()).collect();
            format!(r"\mathsf{{case}}\ {}\ \mathsf{{of}}\ {}", scrutinee.to_latex(), arms.join(r" \mid "))
        }
        Variants::Arm { label, binder, body } => format!(
            r"\langle {} = {} \rangle \Rightarrow {}",
            ident(label),
            ident(binder),
            body.to_latex()
        ),
    }
}

pub fn outline_variants<T, A: fmt::Display>(
    node: &Variants<T, A>,
    sub: &dyn Fn(&T) -> Outline,
) -> Outline {
    match node {
        Variants::Tag { label, payload, ann } => {
            Outline::new(format!("<{label}> as {ann}"), vec![sub(payload)])
        }
        Variants::Case { scrutinee, arms } => {
            let mut children = vec![sub(scrutinee)];
            children.extend(arms.iter().map(sub));
            Outline::new("case", children)
        }
        Variants::Arm { label, binder, body } => {
            Outline::new(format!("<{label} = {binder}>"), vec![sub(body)])
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::semantics::Rule;
    use crate::features::toy::*;

    fn opt() -> Ty {
        variant_ty(vec![("none", Ty::Unit), ("some", Ty::Bool)])
    }
    fn some(t: Toy) -> Toy {
        tag("some", t, opt())
    }
    fn none() -> Toy {
        tag("none", unit(), opt())
    }
    /// `case s of <none = u> => false | <some = b> => b`
    fn unwrap_or_false(s: Toy) -> Toy {
        case(s, vec![arm("none", "u", fls()), arm("some", "b", var("b"))])
    }

    #[test]
    fn prints_tags_and_cases() {
        assert_eq!(some(tru()).to_string(), "<some = true> as <none:Unit, some:Bool>");
        assert_eq!(
            unwrap_or_false(var("s")).to_string(),
            "case s of <none = u> => false | <some = b> => b"
        );
    }

    #[test]
    fn a_tag_is_a_value_when_its_payload_is() {
        assert!(some(tru()).is_value());
        assert!(!some(if_(tru(), fls(), tru())).is_value());
    }

    #[test]
    fn small_step_picks_the_arm_by_label_and_substitutes() {
        let (rule, next, path) = step(&unwrap_or_false(some(tru()))).unwrap();
        assert_eq!(rule.name(), "E-CaseVariant");
        assert_eq!(next, tru());
        assert!(path.is_empty());
        assert_eq!(step(&unwrap_or_false(none())).unwrap().1, fls());
    }

    #[test]
    fn small_step_reduces_the_payload_then_the_scrutinee() {
        let t = unwrap_or_false(some(if_(tru(), fls(), tru())));
        let (rule, _, path) = step(&t).unwrap();
        assert_eq!(rule.name(), "E-Case");
        assert_eq!(path, vec![0, 0]);
        let (rules, last) = run(t);
        assert_eq!(rules, vec!["E-Case", "E-CaseVariant"]);
        assert_eq!(last, fls());
    }

    #[test]
    fn a_case_without_the_arm_is_stuck() {
        let t = case(some(tru()), vec![arm("none", "u", fls())]);
        assert!(step(&t).is_none());
    }

    #[test]
    fn big_step_evaluates_the_chosen_arm() {
        let d = eval(&unwrap_or_false(some(tru()))).unwrap();
        assert_eq!(d.conclusion.value, tru());
        assert_eq!(d.rule.name(), "E-Case");
    }

    #[test]
    fn big_step_errors_are_located() {
        let t = case(tru(), vec![arm("none", "u", fls())]);
        let e = eval(&t).unwrap_err();
        assert_eq!(e.path, vec![0]);
        assert!(matches!(e.error, Failure::Variant(VariantEvalError::ExpectedVariant { .. })));
        let t = case(some(tru()), vec![arm("none", "u", fls())]);
        let e = eval(&t).unwrap_err();
        assert!(e.path.is_empty());
        assert!(matches!(e.error, Failure::Variant(VariantEvalError::NoArm { .. })));
    }

    #[test]
    fn the_arm_binds_only_its_body() {
        // `x` livre fora do ramo, mas ligado no corpo do ramo que o declara.
        let t = unwrap_or_false(var("x"));
        assert!(t.free_vars().contains("x"));
        let t = case(some(tru()), vec![arm("none", "u", var("u")), arm("some", "b", var("b"))]);
        assert!(t.free_vars().is_empty());
        // `u` não vale no ramo `some`.
        let t = case(some(tru()), vec![arm("none", "u", fls()), arm("some", "b", var("u"))]);
        assert!(t.free_vars().contains("u"));
    }

    #[test]
    fn types_tags_and_cases() {
        assert_eq!(type_of(&some(tru())).unwrap(), opt());
        assert_eq!(type_of(&unwrap_or_false(some(tru()))).unwrap(), Ty::Bool);
        let d = typ(&Context::empty(), &unwrap_or_false(none())).unwrap();
        assert_eq!(d.rule.name(), "T-Case");
        assert_eq!(d.premises.len(), 3);
    }

    #[test]
    fn typing_a_tag_checks_the_annotation_and_payload() {
        let e = type_of(&tag("some", tru(), Ty::Bool)).unwrap_err();
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::AnnotationNotVariant { .. })));
        let e = type_of(&tag("many", tru(), opt())).unwrap_err();
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::UnknownLabel { .. })));
        let e = type_of(&tag("some", unit(), opt())).unwrap_err();
        assert_eq!(e.path, vec![0]);
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::PayloadMismatch { .. })));
    }

    #[test]
    fn typing_a_case_is_exhaustive_and_consistent() {
        let missing = case(none(), vec![arm("none", "u", fls())]);
        let e = type_of(&missing).unwrap_err();
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::MissingArm { ref label }) if label == "some"));

        let dup = case(none(), vec![arm("none", "u", fls()), arm("none", "v", tru()), arm("some", "b", var("b"))]);
        let e = type_of(&dup).unwrap_err();
        assert_eq!(e.path, vec![2]);
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::DuplicateArm { .. })));

        let extra = case(none(), vec![arm("none", "u", fls()), arm("some", "b", var("b")), arm("other", "z", fls())]);
        let e = type_of(&extra).unwrap_err();
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::UnknownArm { .. })));

        let mismatch = case(none(), vec![arm("none", "u", new_ref(tru())), arm("some", "b", new_ref(unit()))]);
        let e = type_of(&mismatch).unwrap_err();
        assert_eq!(e.path, vec![2]);
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::ArmTypeMismatch { .. })));

        let e = type_of(&case(tru(), vec![arm("none", "u", fls())])).unwrap_err();
        assert_eq!(e.path, vec![0]);
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::ExpectedVariant { .. })));

        let e = type_of(&case(none(), vec![])).unwrap_err();
        assert!(matches!(e.error, TFailure::Variant(VariantTypeError::EmptyCase)));
    }

    #[test]
    fn an_error_inside_an_arm_body_is_located_under_the_arm() {
        let t = case(none(), vec![arm("none", "u", var("nope")), arm("some", "b", var("b"))]);
        let e = type_of(&t).unwrap_err();
        assert_eq!(e.path, vec![1, 0]);
    }

    #[test]
    fn arm_binders_get_the_alternative_type() {
        // `some` liga `b : Bool`; `none` liga `u : Unit`.
        let t = case(some(tru()), vec![arm("none", "u", if_(var("b0"), fls(), tru())), arm("some", "b", var("b"))]);
        assert!(type_of(&t).is_err());
        let t = case(some(tru()), vec![arm("none", "u", fls()), arm("some", "b", if_(var("b"), fls(), tru()))]);
        assert_eq!(type_of(&t).unwrap(), Ty::Bool);
    }

    #[test]
    fn substitution_does_not_capture_through_arms() {
        // [x -> y] (case x of <a = y> => x) renomeia o binder do ramo.
        let t = case(var("x"), vec![arm("a", "y", var("x"))]);
        let r = t.substitute("x", &var("y"));
        let Some(Variants::Case { scrutinee, arms }) = r.as_variants() else { panic!() };
        assert_eq!(**scrutinee, var("y"));
        let Some(Variants::Arm { binder, body, .. }) = arms[0].as_variants() else { panic!() };
        assert_ne!(binder, "y");
        assert_eq!(**body, var("y"));
    }

    #[test]
    fn latex_of_a_case_mentions_every_arm() {
        let l = unwrap_or_false(var("s")).to_latex();
        assert!(l.contains(r"\mathsf{case}"));
        assert_eq!(l.matches(r"\Rightarrow").count(), 2);
    }
}
