//! O fragmento `Polymorphism`: abstração e aplicação de tipos (TAPL, cap. 23).
//!
//! `t ::= ΛX. t | t [T]` e, nos tipos, `T ::= ∀X. T`. A semântica é call-by-value:
//! `ΛX. t` é um valor (a avaliação não entra sob a abstração de tipo) e
//!
//! ```text
//!   t1 → t1'                 ⟹  t1 [T2] → t1' [T2]            (E-TApp)
//!   (ΛX. t12) [T2]  →  [X ↦ T2] t12                           (E-TAppTAbs)
//! ```
//!
//! A tipagem acompanha, além de Γ, o conjunto dos *tipos variáveis* em escopo:
//!
//! ```text
//!   Γ ⊢ t : T                       Γ ⊢ t1 : ∀X. T12
//!   -------------------  (T-TAbs)   ----------------------------  (T-TApp)
//!   Γ ⊢ ΛX. t : ∀X. T               Γ ⊢ t1 [T2] : [X ↦ T2] T12
//! ```
//!
//! **Variáveis de tipo ligam como as de termo.** O fragmento precisa então de uma
//! segunda substituição, de tipos em termos, `[X ↦ T] t`. O que a faz depender da
//! linguagem é só *onde há anotações de tipo*: o trait [`TypeSyntax`] (vizinho
//! do `Syntax` do backbone, que não muda) diz quais são as anotações de um nó, e
//! a substituição — com a captura e a sombra de `ΛX` — vem pronta.

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::binders::{fresh_name, Syntax};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::lambda::Annotation;
use super::term::FamilyTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Poly<T, A> {
    /// `ΛX. t`
    TyAbs { param: String, body: Box<T> },
    /// `t [T]`
    TyApp { func: Box<T>, arg: A },
}

pub trait HasPoly<A>: FamilyTerm + Syntax {
    fn from_poly(node: Poly<Self, A>) -> Self;
    fn as_poly(&self) -> Option<&Poly<Self, A>>;
}

/// O que o fragmento exige do tipo da linguagem: o quantificador `∀`, as
/// variáveis de tipo e a substituição sem captura.
pub trait PolyType: Annotation + fmt::Display {
    fn tvar(name: String) -> Self;
    fn forall(param: String, body: Self) -> Self;
    fn as_forall(&self) -> Option<(&str, &Self)>;
    /// As variáveis de tipo livres.
    fn free_tyvars(&self) -> BTreeSet<String>;
    /// `[x ↦ with] self`, sem captura.
    fn substitute_ty(&self, x: &str, with: &Self) -> Self;
    /// Igualdade módulo renomeação de variáveis ligadas.
    fn alpha_eq(&self, other: &Self) -> bool;
}

/// Os termos que têm anotações de tipo. Os nós sem anotações usam o padrão
/// (`own_types` vazio e `map_own_types` clona).
pub trait TypeSyntax<A: PolyType>: HasPoly<A> {
    /// As anotações do nó (não as dos filhos).
    fn own_types(&self) -> Vec<&A>;
    /// O nó com cada anotação própria trocada por `f(anotação)`; os filhos ficam como estão.
    fn map_own_types(&self, f: &dyn Fn(&A) -> A) -> Self;

    /// `[x ↦ ty] self`: troca a variável de tipo `x` em todas as anotações.
    /// Uma `ΛX` que liga `x` faz sombra; uma que liga uma variável livre em
    /// `ty` é renomeada antes (sem captura).
    fn substitute_type(&self, x: &str, ty: &A) -> Self {
        if let Some(Poly::TyAbs { param, body }) = self.as_poly() {
            if param == x {
                return self.clone();
            }
            let (param, body) = if ty.free_tyvars().contains(param) {
                let mut avoid = ty.free_tyvars();
                avoid.extend(type_names(&**body));
                avoid.insert(param.clone());
                avoid.insert(x.to_string());
                let fresh = fresh_name(param, &avoid);
                (fresh.clone(), body.substitute_type(param, &A::tvar(fresh)))
            } else {
                (param.clone(), (**body).clone())
            };
            return Self::from_poly(Poly::TyAbs {
                param,
                body: Box::new(body.substitute_type(x, ty)),
            });
        }
        let mapped = self.map_own_types(&|annotation| annotation.substitute_ty(x, ty));
        let children = self.children().into_iter().map(|c| c.substitute_type(x, ty)).collect();
        mapped.rebuild(None, children)
    }
}

/// Todo nome de variável de tipo que aparece no termo (livre ou ligado).
pub fn type_names<T: TypeSyntax<A>, A: PolyType>(term: &T) -> BTreeSet<String> {
    let mut names = BTreeSet::new();
    if let Some(Poly::TyAbs { param, .. }) = term.as_poly() {
        names.insert(param.clone());
    }
    for annotation in term.own_types() {
        names.extend(annotation.free_tyvars());
    }
    for child in term.children() {
        names.extend(type_names(child));
    }
    names
}

/// `ty` só usa variáveis de tipo em `scope`?
pub fn well_formed<A: PolyType>(ty: &A, scope: &[String]) -> Result<(), String> {
    match ty.free_tyvars().into_iter().find(|name| !scope.contains(name)) {
        Some(name) => Err(name),
        None => Ok(()),
    }
}

// --- regras ----------------------------------------------------------------------

crate::rules! {
    pub enum PolyStepRule {
        TApp => "E-TApp" {
            [r"t_1 \to t_1'"] => r"t_1\ [T_2] \to t_1'\ [T_2]"
        },
        TAppTAbs => "E-TAppTAbs" {
            [] => r"(\Lambda X.\, t_{12})\ [T_2] \to [X \mapsto T_2]\, t_{12}"
        },
    }
}

crate::rules! {
    pub enum PolyEvalRule {
        TAbs => "E-TAbs" { [] => r"\Lambda X.\, t \Downarrow \Lambda X.\, t" },
        TApp => "E-TApp" {
            [r"t_1 \Downarrow \Lambda X.\, t_{12}", r"[X \mapsto T_2]\, t_{12} \Downarrow v"]
                => r"t_1\ [T_2] \Downarrow v"
        },
    }
}

crate::rules! {
    pub enum PolyTypingRule {
        TAbs => "T-TAbs" {
            [r"\Gamma \vdash t_2 : T_2"] => r"\Gamma \vdash \Lambda X.\, t_2 : \forall X.\, T_2"
        },
        TApp => "T-TApp" {
            [r"\Gamma \vdash t_1 : \forall X.\, T_{12}"]
                => r"\Gamma \vdash t_1\ [T_2] : [X \mapsto T_2]\, T_{12}"
        },
    }
}

// --- erros -------------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PolyEvalError<T> {
    /// `t [T]` com `t` que não avaliou para uma abstração de tipo.
    NotATypeAbstraction { found: T },
}

impl<T: fmt::Display> fmt::Display for PolyEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::NotATypeAbstraction { found } = self;
        write!(f, "cannot apply `{found}` to a type: not a type abstraction")
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PolyTypeError<Ty> {
    /// `t [T]` com `t` que não tem tipo `∀X. T`.
    NotPolymorphic { found: Ty },
    /// Uma variável de tipo que nenhuma `ΛX` (nem `∀X`) liga.
    UnboundTypeVariable { name: String },
}

impl<Ty: fmt::Display> fmt::Display for PolyTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotPolymorphic { found } => {
                write!(f, "cannot apply a term of type `{found}` to a type; expected `∀X. T`")
            }
            Self::UnboundTypeVariable { name } => write!(f, "unbound type variable `{name}`"),
        }
    }
}

// --- semântica estrutural ------------------------------------------------------------

/// Um passo de `node`. `ΛX. t` é um valor: nunca reduz.
pub fn step_poly<T, A>(
    node: &Poly<T, A>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(PolyStepRule, T, Path)>
where
    T: TypeSyntax<A>,
    A: PolyType,
{
    let Poly::TyApp { func, arg } = node else { return None };
    if !func.is_value() {
        let (inner, mut path) = sub(func)?;
        path.insert(0, 0);
        let next = T::from_poly(Poly::TyApp { func: Box::new(inner), arg: arg.clone() });
        return Some((PolyStepRule::TApp, next, path));
    }
    match func.as_poly() {
        Some(Poly::TyAbs { param, body }) => {
            Some((PolyStepRule::TAppTAbs, body.substitute_type(param, arg), vec![]))
        }
        _ => None,
    }
}

// --- semântica natural -----------------------------------------------------------------

pub fn eval_poly<T, A, R, E>(
    term: &T,
    node: &Poly<T, A>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: TypeSyntax<A>,
    A: PolyType,
    R: Rule + From<PolyEvalRule>,
    E: From<PolyEvalError<T>>,
{
    match node {
        Poly::TyAbs { .. } => Ok(Derivation::axiom(
            Eval { term: term.clone(), value: term.clone() },
            PolyEvalRule::TAbs.into(),
        )),
        Poly::TyApp { func, arg } => {
            let func_derivation = sub(func).map_err(|e| e.under(0))?;
            let (param, body) = match func_derivation.conclusion.value.as_poly() {
                Some(Poly::TyAbs { param, body }) => (param.clone(), body.clone()),
                _ => {
                    return Err(Located::at(
                        PolyEvalError::NotATypeAbstraction {
                            found: func_derivation.conclusion.value.clone(),
                        }
                        .into(),
                        vec![0],
                    ))
                }
            };
            // o corpo instanciado não existe no texto: o culpado é a aplicação
            let instantiated = body.substitute_type(&param, arg);
            let body_derivation = match sub(&instantiated) {
                Ok(derivation) => derivation,
                Err(e) => return Err(Located::at(e.error, vec![])),
            };
            Ok(Derivation::node(
                Eval { term: term.clone(), value: body_derivation.conclusion.value.clone() },
                PolyEvalRule::TApp.into(),
                vec![func_derivation, body_derivation],
            ))
        }
    }
}

// --- tipagem ------------------------------------------------------------------------------

/// `Γ ⊢ t : T` para um nó de `Poly`; `tyvars` são as variáveis de tipo em escopo.
/// `sub` tipa um subtermo, com as variáveis de tipo em escopo para ele.
pub fn type_poly<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    tyvars: &[String],
    node: &Poly<T, Ty>,
    sub: &mut dyn FnMut(&[String], &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: TypeSyntax<Ty>,
    Ty: PolyType,
    R: Rule + From<PolyTypingRule>,
    E: From<PolyTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Poly::TyAbs { param, body } => {
            // `ΛX` que faz sombra a um `X` em escopo: o corpo usa outro nome
            let (param, body) = if tyvars.contains(param) {
                let mut avoid: BTreeSet<String> = type_names(&**body);
                avoid.extend(tyvars.iter().cloned());
                avoid.insert(param.clone());
                let fresh = fresh_name(param, &avoid);
                (fresh.clone(), body.substitute_type(param, &Ty::tvar(fresh)))
            } else {
                (param.clone(), (**body).clone())
            };
            let mut inner_vars = tyvars.to_vec();
            inner_vars.push(param.clone());
            let body = sub(&inner_vars, &body).map_err(|e| e.under(0))?;
            let ty = Ty::forall(param, body.conclusion.ty.clone());
            Ok(Derivation::node(judgement(ty), PolyTypingRule::TAbs.into(), vec![body]))
        }
        Poly::TyApp { func, arg } => {
            let func_derivation = sub(tyvars, func).map_err(|e| e.under(0))?;
            if let Err(name) = well_formed(arg, tyvars) {
                return Err(Located::at(PolyTypeError::UnboundTypeVariable { name }.into(), vec![]));
            }
            let result = match func_derivation.conclusion.ty.as_forall() {
                Some((x, body)) => body.substitute_ty(x, arg),
                None => {
                    return Err(Located::at(
                        PolyTypeError::NotPolymorphic { found: func_derivation.conclusion.ty.clone() }
                            .into(),
                        vec![0],
                    ))
                }
            };
            Ok(Derivation::node(judgement(result), PolyTypingRule::TApp.into(), vec![func_derivation]))
        }
    }
}

// --- binders, impressão e AST ------------------------------------------------------------------

pub fn children_poly<T, A>(node: &Poly<T, A>) -> Vec<&T> {
    match node {
        Poly::TyAbs { body, .. } => vec![body],
        Poly::TyApp { func, .. } => vec![func],
    }
}

pub fn rebuild_poly<T: HasPoly<A>, A: Clone>(node: &Poly<T, A>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    let child = Box::new(kids.next().expect("a type abstraction or application has one child"));
    T::from_poly(match node {
        Poly::TyAbs { param, .. } => Poly::TyAbs { param: param.clone(), body: child },
        Poly::TyApp { arg, .. } => Poly::TyApp { func: child, arg: arg.clone() },
    })
}

/// `ΛX. t` e `ΛY. t` só são "o mesmo nó" com o mesmo nome (a α-equivalência de
/// *termos* não renomeia variáveis de tipo); as aplicações, com o mesmo argumento.
pub fn same_node_poly<T, A: PartialEq>(a: &Poly<T, A>, b: &Poly<T, A>) -> bool {
    match (a, b) {
        (Poly::TyAbs { param: x, .. }, Poly::TyAbs { param: y, .. }) => x == y,
        (Poly::TyApp { arg: x, .. }, Poly::TyApp { arg: y, .. }) => x == y,
        _ => false,
    }
}

pub fn fmt_poly<T: HasPoly<A>, A: PolyType>(node: &Poly<T, A>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Poly::TyAbs { param, body } => write!(f, "Λ{param}. {body}"),
        Poly::TyApp { func, arg } => {
            // `ΛX. t` e os outros termos abertos se estenderiam sobre o `[T]`
            if func.is_open() {
                write!(f, "({func})")?;
            } else {
                write!(f, "{func}")?;
            }
            write!(f, " [{arg}]")
        }
    }
}

pub fn latex_poly<T: HasPoly<A>, A: PolyType + crate::backbone::ToLatex>(node: &Poly<T, A>) -> String {
    use crate::backbone::ToLatex;
    match node {
        Poly::TyAbs { param, body } => format!(r"\Lambda {param}.\, {}", body.to_latex()),
        Poly::TyApp { func, arg } => {
            let func_tex = if func.is_open() {
                format!("({})", func.to_latex())
            } else {
                func.to_latex()
            };
            format!(r"{func_tex}\ [{}]", arg.to_latex())
        }
    }
}

pub fn outline_poly<T, A: PolyType>(node: &Poly<T, A>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Poly::TyAbs { param, body } => Outline::new(format!("Λ{param}"), vec![sub(body)]),
        Poly::TyApp { func, arg } => Outline::new(format!("[{arg}]"), vec![sub(func)]),
    }
}

/// As anotações próprias de um nó `Poly`: o argumento de `t [T]`.
pub fn own_types_poly<T, A>(node: &Poly<T, A>) -> Vec<&A> {
    match node {
        Poly::TyApp { arg, .. } => vec![arg],
        Poly::TyAbs { .. } => vec![],
    }
}

/// O nó `Poly` com o argumento de tipo trocado por `f(argumento)`.
pub fn map_own_types_poly<T: HasPoly<A> + Clone, A: Clone>(node: &Poly<T, A>, f: &dyn Fn(&A) -> A) -> T {
    T::from_poly(match node {
        Poly::TyApp { func, arg } => Poly::TyApp { func: func.clone(), arg: f(arg) },
        Poly::TyAbs { param, body } => Poly::TyAbs { param: param.clone(), body: body.clone() },
    })
}
