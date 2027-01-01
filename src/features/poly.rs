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
    /// `ΛX. t`, ou `ΛX<:B. t` (o limite `B` só existe em linguagens com subtipagem)
    TyAbs { param: String, bound: Option<A>, body: Box<T> },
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
    /// `∀X<:bound. body`; o limite de um `∀X. T` comum é [`PolyType::top`].
    fn forall(param: String, bound: Self, body: Self) -> Self;
    /// `(X, limite, corpo)`.
    fn as_forall(&self) -> Option<(&str, &Self, &Self)>;
    /// O tipo `Top`, o limite de uma variável sem limite.
    /// O que separa a variável do seu limite: `<:`, ou `::` quando o "limite" é um kind (Fω).
    fn annotation_marker(&self) -> &'static str {
        "<:"
    }
    /// O mesmo, em LaTeX.
    fn latex_marker(&self) -> &'static str {
        "<:"
    }
    fn top() -> Self;
    fn is_top(&self) -> bool;
    /// As variáveis de tipo livres.
    fn free_tyvars(&self) -> BTreeSet<String>;
    /// `[x ↦ with] self`, sem captura.
    fn substitute_ty(&self, x: &str, with: &Self) -> Self;
    /// Igualdade módulo renomeação de variáveis ligadas.
    fn alpha_eq(&self, other: &Self) -> bool;
}

/// O ambiente de tipos Δ: as variáveis de tipo em escopo, cada uma com o seu limite
/// (`Top` para as que não têm).
pub type TyEnv<A> = [(String, A)];

/// O que a tipagem de `Poly` pergunta à disciplina de tipos da linguagem: como se
/// comparam o argumento de `t [T]` e o limite, e o que é o tipo de um termo
/// quando se olha para a sua forma (uma variável `X <: B` "é" um `B`).
pub trait BoundPolicy<A: PolyType> {
    /// `Δ ⊢ s <: t`.
    fn subtype(env: &TyEnv<A>, s: &A, t: &A) -> bool;
    /// Troca uma variável de tipo pelo seu limite, enquanto for uma variável
    /// (a *promoção*, TAPL 26.3). Sem subtipagem, é a identidade.
    fn expose(env: &TyEnv<A>, ty: &A) -> A;
}

/// Os termos que têm anotações de tipo. Os nós sem anotações usam o padrão
/// (`own_types` vazio e `map_own_types` clona).
pub trait TypeSyntax<A: PolyType>: HasPoly<A> {
    /// As anotações do nó (não as dos filhos).
    fn own_types(&self) -> Vec<&A>;
    /// O nó com cada anotação própria trocada por `f(anotação)`; os filhos ficam como estão.
    fn map_own_types(&self, f: &dyn Fn(&A) -> A) -> Self;

    /// A variável de tipo que o nó liga (fora a `ΛX` do próprio [`Poly`]) e os filhos
    /// em que ela vale, como o `unpack` de `Exist`. Padrão: nenhuma.
    fn type_binder(&self) -> Option<(&str, &'static [usize])> {
        None
    }
    /// O nó com a variável de tipo que liga renomeada para `name`; os filhos não mudam.
    fn rename_type_binder(&self, _name: String) -> Self {
        self.clone()
    }

    /// `[x ↦ ty] self`: troca a variável de tipo `x` em todas as anotações.
    /// Uma `ΛX` que liga `x` faz sombra; uma que liga uma variável livre em
    /// `ty` é renomeada antes (sem captura).
    fn substitute_type(&self, x: &str, ty: &A) -> Self {
        if let Some(Poly::TyAbs { param, bound, body }) = self.as_poly() {
            // o limite está fora do alcance de `ΛX`: é trocado mesmo quando há sombra
            let bound = bound.as_ref().map(|b| b.substitute_ty(x, ty));
            if param == x {
                return Self::from_poly(Poly::TyAbs { param: param.clone(), bound, body: body.clone() });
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
                bound,
                body: Box::new(body.substitute_type(x, ty)),
            });
        }
        let mapped = self.map_own_types(&|annotation| annotation.substitute_ty(x, ty));
        if let Some((binder, scope)) = self.type_binder() {
            let binder = binder.to_string();
            let kids = self.children();
            // as anotações do próprio nó e os filhos fora do escopo veem o `x` de fora
            let outside = |i: usize, kid: &Self| {
                if scope.contains(&i) { kid.clone() } else { kid.substitute_type(x, ty) }
            };
            if binder == x {
                let children = kids.iter().enumerate().map(|(i, k)| outside(i, k)).collect();
                return mapped.rebuild(None, children);
            }
            if ty.free_tyvars().contains(&binder) {
                let mut avoid = ty.free_tyvars();
                for kid in &kids {
                    avoid.extend(type_names(*kid));
                }
                avoid.insert(binder.clone());
                avoid.insert(x.to_string());
                let fresh = fresh_name(&binder, &avoid);
                let renamed = mapped.rename_type_binder(fresh.clone());
                let children = kids
                    .iter()
                    .enumerate()
                    .map(|(i, k)| {
                        if scope.contains(&i) {
                            k.substitute_type(&binder, &A::tvar(fresh.clone())).substitute_type(x, ty)
                        } else {
                            k.substitute_type(x, ty)
                        }
                    })
                    .collect();
                return renamed.rebuild(None, children);
            }
        }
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
    if let Some((binder, _)) = term.type_binder() {
        names.insert(binder.to_string());
    }
    for annotation in term.own_types() {
        names.extend(annotation.free_tyvars());
    }
    for child in term.children() {
        names.extend(type_names(child));
    }
    names
}

/// `ty` só usa variáveis de tipo do ambiente `env`?
pub fn well_formed<A: PolyType>(ty: &A, env: &TyEnv<A>) -> Result<(), String> {
    match ty.free_tyvars().into_iter().find(|name| !env.iter().any(|(bound, _)| bound == name)) {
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
    /// `t [T]` em que `T` não é subtipo do limite de `X`.
    BoundViolation { arg: Ty, bound: Ty },
}

impl<Ty: fmt::Display> fmt::Display for PolyTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotPolymorphic { found } => {
                write!(f, "cannot apply a term of type `{found}` to a type; expected `∀X. T`")
            }
            Self::UnboundTypeVariable { name } => write!(f, "unbound type variable `{name}`"),
            Self::BoundViolation { arg, bound } => {
                write!(f, "type argument `{arg}` is not a subtype of the bound `{bound}`")
            }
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
        Some(Poly::TyAbs { param, body, .. }) => {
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
                Some(Poly::TyAbs { param, body, .. }) => (param.clone(), body.clone()),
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

/// `Γ; Δ ⊢ t : T` para um nó de `Poly`; `env` é Δ, as variáveis de tipo em escopo
/// com os seus limites. `sub` tipa um subtermo, com o Δ dele.
///
/// ```text
///   Γ; Δ, X<:B ⊢ t : T                 Γ; Δ ⊢ t1 : ∀X<:B. T12     Δ ⊢ T2 <: B
///   ------------------------ (T-TAbs)  ---------------------------------- (T-TApp)
///   Γ; Δ ⊢ ΛX<:B. t : ∀X<:B. T          Γ; Δ ⊢ t1 [T2] : [X ↦ T2] T12
/// ```
///
/// Sem limite, `B` é `Top` e a segunda premissa de T-TApp é vazia.
pub fn type_poly<T, Ty, P, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    env: &TyEnv<Ty>,
    node: &Poly<T, Ty>,
    sub: &mut dyn FnMut(&TyEnv<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: TypeSyntax<Ty>,
    Ty: PolyType,
    P: BoundPolicy<Ty>,
    R: Rule + From<PolyTypingRule>,
    E: From<PolyTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Poly::TyAbs { param, bound, body } => {
            let bound = bound.clone().unwrap_or_else(Ty::top);
            // o limite é escrito fora do alcance de `ΛX`
            if let Err(name) = well_formed(&bound, env) {
                return Err(Located::at(PolyTypeError::UnboundTypeVariable { name }.into(), vec![]));
            }
            // `ΛX` que faz sombra a um `X` em escopo: o corpo usa outro nome
            let (param, body) = if env.iter().any(|(name, _)| name == param) {
                let mut avoid: BTreeSet<String> = type_names(&**body);
                avoid.extend(env.iter().map(|(name, _)| name.clone()));
                avoid.extend(bound.free_tyvars());
                avoid.insert(param.clone());
                let fresh = fresh_name(param, &avoid);
                (fresh.clone(), body.substitute_type(param, &Ty::tvar(fresh)))
            } else {
                (param.clone(), (**body).clone())
            };
            let mut inner = env.to_vec();
            inner.push((param.clone(), bound.clone()));
            let body = sub(&inner, &body).map_err(|e| e.under(0))?;
            let ty = Ty::forall(param, bound, body.conclusion.ty.clone());
            Ok(Derivation::node(judgement(ty), PolyTypingRule::TAbs.into(), vec![body]))
        }
        Poly::TyApp { func, arg } => {
            let func_derivation = sub(env, func).map_err(|e| e.under(0))?;
            if let Err(name) = well_formed(arg, env) {
                return Err(Located::at(PolyTypeError::UnboundTypeVariable { name }.into(), vec![]));
            }
            let exposed = P::expose(env, &func_derivation.conclusion.ty);
            let Some((x, bound, body)) = exposed.as_forall() else {
                return Err(Located::at(
                    PolyTypeError::NotPolymorphic { found: func_derivation.conclusion.ty.clone() }.into(),
                    vec![0],
                ));
            };
            if !P::subtype(env, arg, bound) {
                return Err(Located::at(
                    PolyTypeError::BoundViolation { arg: arg.clone(), bound: bound.clone() }.into(),
                    vec![],
                ));
            }
            let result = body.substitute_ty(x, arg);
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
        Poly::TyAbs { param, bound, .. } => Poly::TyAbs { param: param.clone(), bound: bound.clone(), body: child },
        Poly::TyApp { arg, .. } => Poly::TyApp { func: child, arg: arg.clone() },
    })
}

/// `ΛX. t` e `ΛY. t` só são "o mesmo nó" com o mesmo nome e o mesmo limite (a α-equivalência de
/// *termos* não renomeia variáveis de tipo); as aplicações, com o mesmo argumento.
pub fn same_node_poly<T, A: PartialEq>(a: &Poly<T, A>, b: &Poly<T, A>) -> bool {
    match (a, b) {
        (Poly::TyAbs { param: x, bound: bx, .. }, Poly::TyAbs { param: y, bound: by, .. }) => x == y && bx == by,
        (Poly::TyApp { arg: x, .. }, Poly::TyApp { arg: y, .. }) => x == y,
        _ => false,
    }
}

pub fn fmt_poly<T: HasPoly<A>, A: PolyType>(node: &Poly<T, A>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Poly::TyAbs { param, bound: None, body } => write!(f, "Λ{param}. {body}"),
        Poly::TyAbs { param, bound: Some(bound), body } => {
            write!(f, "Λ{param}{}{bound}. {body}", bound.annotation_marker())
        }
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
        Poly::TyAbs { param, bound: None, body } => format!(r"\Lambda {param}.\, {}", body.to_latex()),
        Poly::TyAbs { param, bound: Some(bound), body } => {
            format!(r"\Lambda {param}{{{}}}{}.\, {}", bound.latex_marker(), bound.to_latex(), body.to_latex())
        }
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
        Poly::TyAbs { param, bound: None, body } => Outline::new(format!("Λ{param}"), vec![sub(body)]),
        Poly::TyAbs { param, bound: Some(bound), body } => {
            Outline::new(format!("Λ{param}{}{bound}", bound.annotation_marker()), vec![sub(body)])
        }
        Poly::TyApp { func, arg } => Outline::new(format!("[{arg}]"), vec![sub(func)]),
    }
}

/// As anotações próprias de um nó `Poly`: o argumento de `t [T]` e o limite de `ΛX<:B`.
pub fn own_types_poly<T, A>(node: &Poly<T, A>) -> Vec<&A> {
    match node {
        Poly::TyApp { arg, .. } => vec![arg],
        Poly::TyAbs { bound, .. } => bound.iter().collect(),
    }
}

/// O nó `Poly` com o argumento (ou o limite) de tipo trocado por `f(argumento)`.
pub fn map_own_types_poly<T: HasPoly<A> + Clone, A: Clone>(node: &Poly<T, A>, f: &dyn Fn(&A) -> A) -> T {
    T::from_poly(match node {
        Poly::TyApp { func, arg } => Poly::TyApp { func: func.clone(), arg: f(arg) },
        Poly::TyAbs { param, bound, body } => {
            Poly::TyAbs { param: param.clone(), bound: bound.as_ref().map(f), body: body.clone() }
        }
    })
}

// --- compilação -------------------------------------------------------------------------------

/// Os tipos são apagados, mas `ΛX. t` continua sendo um valor que só executa quando
/// instanciado: compila-se como uma função de um argumento que ninguém usa (o `Unit` que
/// `t [T]` passa). `names` ganha um nome vazio, que nenhuma variável do programa tem, para que os
/// índices de De Bruijn do corpo contem esse binder.
///
/// ```text
///   ΛX. t   ⟿   closure { t }          t [T]   ⟿   t; unit; apply
/// ```
pub fn compile_poly<T, A, E>(
    node: &Poly<T, A>,
    names: &mut Vec<String>,
    sub: &mut dyn FnMut(&T, &mut Vec<String>, &mut Vec<crate::backbone::machine::Instr>) -> Result<(), Located<E>>,
    out: &mut Vec<crate::backbone::machine::Instr>,
) -> Result<(), Located<E>> {
    use crate::backbone::machine::{code, Instr};
    match node {
        Poly::TyAbs { body, .. } => {
            let mut inner = Vec::new();
            names.push(String::new());
            let result = sub(body, names, &mut inner);
            names.pop();
            result.map_err(|e| e.under(0))?;
            out.push(Instr::Closure(code(inner)));
        }
        Poly::TyApp { func, .. } => {
            sub(func, names, out).map_err(|e| e.under(0))?;
            out.push(Instr::Unit);
            out.push(Instr::Apply);
        }
    }
    Ok(())
}
