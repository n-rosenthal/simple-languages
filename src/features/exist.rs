//! O fragmento `Exist`: tipos existenciais, `pack` e `unpack` (TAPL, cap. 24).
//!
//! ```text
//! t ::= {*T, t} as T          (pack: a testemunha, o valor, o tipo ∃X. T)
//!     | let {X, x} = t in t   (unpack: abre o pacote, liga X e x no corpo)
//! T ::= ∃X. T
//! ```
//!
//! Um pacote esconde o tipo `T1` que o implementa: quem o abre só enxerga uma
//! variável de tipo `X` *abstrata* (um tipo de dados abstrato, TAD). A semântica é
//! call-by-value:
//!
//! ```text
//!   t → t'                                       t1 → t1'
//!   ------------------------------ (E-Pack)     -------------------------------------- (E-Unpack)
//!   {*T, t} as U → {*T, t'} as U                 let {X,x}=t1 in t2 → let {X,x}=t1' in t2
//!
//!   let {X, x} = ({*T11, v12} as T1) in t2  →  [X ↦ T11] [x ↦ v12] t2        (E-UnpackPack)
//! ```
//!
//! e a tipagem, com Γ e o ambiente Δ de variáveis de tipo (ver [`super::poly`]):
//!
//! ```text
//!   Δ ⊢ U <: B     Γ; Δ ⊢ t2 : [X ↦ U] T2           Γ; Δ ⊢ t1 : ∃X<:B. T11
//!   ------------------------------------ (T-Pack)   Γ, x:T11; Δ, X<:B ⊢ t2 : T2     X ∉ FV(T2)
//!   Γ; Δ ⊢ {*U, t2} as ∃X<:B. T2 : ∃X<:B. T2        ------------------------------------------ (T-Unpack)
//!                                                     Γ; Δ ⊢ let {X, x} = t1 in t2 : T2
//! ```
//!
//! A condição `X ∉ FV(T2)` é a que faz o tipo abstrato ser abstrato: o resultado
//! de abrir um pacote não pode mencionar o tipo escondido.
//!
//! As variáveis de tipo, o ambiente Δ e os limites vêm de [`super::poly`]: o `unpack`
//! liga uma variável de tipo (o gancho [`TypeSyntax::type_binder`]), e `∃X<:B` com
//! limite só existe numa linguagem com subtipagem.

use std::collections::BTreeSet;
use std::fmt;

use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::binders::{fresh_name, Binder, Syntax};
use crate::backbone::syntax::context::Context;

use super::core::TypingDer;
use super::poly::{type_names, well_formed, BoundPolicy, PolyType, TyEnv, TypeSyntax};
use super::term::FamilyTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Exist<T, A> {
    /// `{*witness, body} as ann`, em que `ann` é `∃X. T`
    Pack { witness: A, body: Box<T>, ann: A },
    /// `let {ty_param, param} = scrutinee in body`
    Unpack { ty_param: String, param: String, scrutinee: Box<T>, body: Box<T> },
}

pub trait HasExist<A>: FamilyTerm + Syntax {
    fn from_exist(node: Exist<Self, A>) -> Self;
    fn as_exist(&self) -> Option<&Exist<Self, A>>;
}

/// O que o fragmento exige do tipo da linguagem, além do que `Poly` já exige.
pub trait ExistType: PolyType {
    /// `∃X<:bound. body`; o limite de um `∃X. T` comum é [`PolyType::top`].
    fn exists(param: String, bound: Self, body: Self) -> Self;
    /// `(X, limite, corpo)`.
    fn as_exists(&self) -> Option<(&str, &Self, &Self)>;
}

// --- regras ---------------------------------------------------------------------

crate::rules! {
    pub enum ExistStepRule {
        Pack => "E-Pack" {
            [r"t_2 \to t_2'"]
                => r"\{{*}T_1,\, t_2\}\ \mathsf{as}\ T \to \{{*}T_1,\, t_2'\}\ \mathsf{as}\ T"
        },
        Unpack => "E-Unpack" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{let}\ \{X, x\} = t_1\ \mathsf{in}\ t_2 \to \mathsf{let}\ \{X, x\} = t_1'\ \mathsf{in}\ t_2"
        },
        UnpackPack => "E-UnpackPack" {
            [] => r"\mathsf{let}\ \{X, x\} = (\{{*}T_{11},\, v_{12}\}\ \mathsf{as}\ T_1)\ \mathsf{in}\ t_2 \to [X \mapsto T_{11}]\, [x \mapsto v_{12}]\, t_2"
        },
    }
}

crate::rules! {
    pub enum ExistEvalRule {
        Pack => "E-Pack" {
            [r"t_2 \Downarrow v_2"]
                => r"\{{*}T_1,\, t_2\}\ \mathsf{as}\ T \Downarrow \{{*}T_1,\, v_2\}\ \mathsf{as}\ T"
        },
        Unpack => "E-Unpack" {
            [r"t_1 \Downarrow \{{*}T_{11},\, v_{12}\}\ \mathsf{as}\ T_1", r"[X \mapsto T_{11}]\, [x \mapsto v_{12}]\, t_2 \Downarrow v"]
                => r"\mathsf{let}\ \{X, x\} = t_1\ \mathsf{in}\ t_2 \Downarrow v"
        },
    }
}

crate::rules! {
    pub enum ExistTypingRule {
        Pack => "T-Pack" {
            [r"\Gamma \vdash t_2 : [X \mapsto U]\, T_2"]
                => r"\Gamma \vdash \{{*}U,\, t_2\}\ \mathsf{as}\ \exists X.\, T_2 : \exists X.\, T_2"
        },
        Unpack => "T-Unpack" {
            [r"\Gamma \vdash t_1 : \exists X.\, T_{11}", r"\Gamma,\, x{:}T_{11} \vdash t_2 : T_2"]
                => r"\Gamma \vdash \mathsf{let}\ \{X, x\} = t_1\ \mathsf{in}\ t_2 : T_2"
        },
    }
}

// --- erros ------------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExistEvalError<T> {
    /// `let {X, x} = t1 in t2` com `t1` que não avaliou para um pacote.
    NotAPackage { found: T },
}

impl<T: fmt::Display> fmt::Display for ExistEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::NotAPackage { found } = self;
        write!(f, "cannot open `{found}`: not a package")
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExistTypeError<Ty> {
    /// `{*U, t} as T` com `T` que não é `∃X. T2`, ou `unpack` de um termo que não tem tipo `∃X. T`.
    NotExistential { found: Ty },
    /// Uma variável de tipo que nenhuma `ΛX`, `∀X`, `∃X` nem `unpack` liga.
    UnboundTypeVariable { name: String },
    /// A testemunha não é subtipo do limite de `X`.
    BoundViolation { arg: Ty, bound: Ty },
    /// O valor do pacote não tem o tipo que a testemunha prometeu.
    PackMismatch { expected: Ty, found: Ty },
    /// O resultado do `unpack` menciona o tipo abstrato.
    TypeEscape { name: String, found: Ty },
}

impl<Ty: fmt::Display> fmt::Display for ExistTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotExistential { found } => {
                write!(f, "expected an existential type `∃X. T`, found `{found}`")
            }
            Self::UnboundTypeVariable { name } => write!(f, "unbound type variable `{name}`"),
            Self::BoundViolation { arg, bound } => {
                write!(f, "witness `{arg}` is not a subtype of the bound `{bound}`")
            }
            Self::PackMismatch { expected, found } => {
                write!(f, "the package holds a `{found}`, but its type promises `{expected}`")
            }
            Self::TypeEscape { name, found } => write!(
                f,
                "the abstract type `{name}` escapes its scope: the result has type `{found}`"
            ),
        }
    }
}

// --- semântica estrutural ------------------------------------------------------------

pub fn step_exist<T, A>(
    node: &Exist<T, A>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(ExistStepRule, T, Path)>
where
    T: HasExist<A> + TypeSyntax<A>,
    A: ExistType,
{
    match node {
        Exist::Pack { witness, body, ann } => {
            if body.is_value() {
                return None;
            }
            let (inner, mut path) = sub(body)?;
            path.insert(0, 0);
            let next = T::from_exist(Exist::Pack { witness: witness.clone(), body: Box::new(inner), ann: ann.clone() });
            Some((ExistStepRule::Pack, next, path))
        }
        Exist::Unpack { ty_param, param, scrutinee, body } => {
            if !scrutinee.is_value() {
                let (inner, mut path) = sub(scrutinee)?;
                path.insert(0, 0);
                let next = T::from_exist(Exist::Unpack {
                    ty_param: ty_param.clone(),
                    param: param.clone(),
                    scrutinee: Box::new(inner),
                    body: body.clone(),
                });
                return Some((ExistStepRule::Unpack, next, path));
            }
            match scrutinee.as_exist() {
                Some(Exist::Pack { witness, body: value, .. }) => Some((
                    ExistStepRule::UnpackPack,
                    body.substitute_type(ty_param, witness).substitute(param, value),
                    vec![],
                )),
                _ => None,
            }
        }
    }
}

// --- semântica natural -----------------------------------------------------------------

pub fn eval_exist<T, A, R, E>(
    term: &T,
    node: &Exist<T, A>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasExist<A> + TypeSyntax<A>,
    A: ExistType,
    R: Rule + From<ExistEvalRule>,
    E: From<ExistEvalError<T>>,
{
    match node {
        Exist::Pack { witness, body, ann } => {
            let body_derivation = sub(body).map_err(|e| e.under(0))?;
            let value = T::from_exist(Exist::Pack {
                witness: witness.clone(),
                body: Box::new(body_derivation.conclusion.value.clone()),
                ann: ann.clone(),
            });
            Ok(Derivation::node(
                Eval { term: term.clone(), value },
                ExistEvalRule::Pack.into(),
                vec![body_derivation],
            ))
        }
        Exist::Unpack { ty_param, param, scrutinee, body } => {
            let package = sub(scrutinee).map_err(|e| e.under(0))?;
            let (witness, value) = match package.conclusion.value.as_exist() {
                Some(Exist::Pack { witness, body, .. }) => (witness.clone(), (**body).clone()),
                _ => {
                    return Err(Located::at(
                        ExistEvalError::NotAPackage { found: package.conclusion.value.clone() }.into(),
                        vec![0],
                    ))
                }
            };
            // o corpo instanciado não existe no texto: o culpado é o `unpack`
            let instantiated = body.substitute_type(ty_param, &witness).substitute(param, &value);
            let body_derivation = match sub(&instantiated) {
                Ok(derivation) => derivation,
                Err(e) => return Err(Located::at(e.error, vec![])),
            };
            Ok(Derivation::node(
                Eval { term: term.clone(), value: body_derivation.conclusion.value.clone() },
                ExistEvalRule::Unpack.into(),
                vec![package, body_derivation],
            ))
        }
    }
}

// --- tipagem ------------------------------------------------------------------------------

/// `Γ; Δ ⊢ t : T` para um nó de `Exist`. `sub` tipa um subtermo, com o Γ e o Δ dele.
pub fn type_exist<T, Ty, P, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    env: &TyEnv<Ty>,
    node: &Exist<T, Ty>,
    sub: &mut dyn FnMut(&Context<Ty>, &TyEnv<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasExist<Ty> + TypeSyntax<Ty>,
    Ty: ExistType,
    P: BoundPolicy<Ty>,
    R: Rule + From<ExistTypingRule>,
    E: From<ExistTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    let unbound = |name| Located::at(ExistTypeError::UnboundTypeVariable { name }.into(), vec![]);
    match node {
        Exist::Pack { witness, body, ann } => {
            well_formed(witness, env).map_err(unbound)?;
            well_formed(ann, env).map_err(unbound)?;
            let Some((x, bound, inner)) = ann.as_exists() else {
                return Err(Located::at(ExistTypeError::NotExistential { found: ann.clone() }.into(), vec![]));
            };
            if !P::subtype(env, witness, bound) {
                return Err(Located::at(
                    ExistTypeError::BoundViolation { arg: witness.clone(), bound: bound.clone() }.into(),
                    vec![],
                ));
            }
            let expected = inner.substitute_ty(x, witness);
            let body_derivation = sub(ctx, env, body).map_err(|e| e.under(0))?;
            if !P::subtype(env, &body_derivation.conclusion.ty, &expected) {
                return Err(Located::at(
                    ExistTypeError::PackMismatch { expected, found: body_derivation.conclusion.ty.clone() }.into(),
                    vec![0],
                ));
            }
            Ok(Derivation::node(judgement(ann.clone()), ExistTypingRule::Pack.into(), vec![body_derivation]))
        }
        Exist::Unpack { ty_param, param, scrutinee, body } => {
            let package = sub(ctx, env, scrutinee).map_err(|e| e.under(0))?;
            let exposed = P::expose(env, &package.conclusion.ty);
            let Some((x, bound, opened)) = exposed.as_exists() else {
                return Err(Located::at(
                    ExistTypeError::NotExistential { found: package.conclusion.ty.clone() }.into(),
                    vec![0],
                ));
            };
            // um `X` que faz sombra a outro em escopo: o corpo usa outro nome
            let (ty_param, body) = if env.iter().any(|(name, _)| name == ty_param) {
                let mut avoid: BTreeSet<String> = type_names(&**body);
                avoid.extend(env.iter().map(|(name, _)| name.clone()));
                avoid.extend(exposed.free_tyvars());
                avoid.insert(ty_param.clone());
                let fresh = fresh_name(ty_param, &avoid);
                (fresh.clone(), body.substitute_type(ty_param, &Ty::tvar(fresh)))
            } else {
                (ty_param.clone(), (**body).clone())
            };
            // o `X` do tipo `∃X. T11` passa a ser o `X` do `unpack`
            let opened = opened.substitute_ty(x, &Ty::tvar(ty_param.clone()));
            let mut inner_env = env.to_vec();
            inner_env.push((ty_param.clone(), bound.clone()));
            let inner_ctx = ctx.extend(param.clone(), opened);
            let body_derivation = sub(&inner_ctx, &inner_env, &body).map_err(|e| e.under(1))?;
            let result = body_derivation.conclusion.ty.clone();
            if result.free_tyvars().contains(&ty_param) {
                return Err(Located::at(
                    ExistTypeError::TypeEscape { name: ty_param, found: result }.into(),
                    vec![1],
                ));
            }
            Ok(Derivation::node(
                judgement(result),
                ExistTypingRule::Unpack.into(),
                vec![package, body_derivation],
            ))
        }
    }
}

// --- binders, impressão e AST ---------------------------------------------------------------

pub fn children_exist<T, A>(node: &Exist<T, A>) -> Vec<&T> {
    match node {
        Exist::Pack { body, .. } => vec![body],
        Exist::Unpack { scrutinee, body, .. } => vec![scrutinee, body],
    }
}

/// O `unpack` liga `x` (variável de termo) no corpo, filho 1; o `X` é da tipagem
/// (ver [`type_binder_exist`]).
pub fn binder_exist<T, A>(node: &Exist<T, A>) -> Option<Binder<'_>> {
    match node {
        Exist::Pack { .. } => None,
        Exist::Unpack { param, .. } => Some(Binder { name: param, scope: &[1] }),
    }
}

/// A variável de tipo que o `unpack` liga, no corpo (filho 1).
pub fn type_binder_exist<T, A>(node: &Exist<T, A>) -> Option<(&str, &'static [usize])> {
    match node {
        Exist::Pack { .. } => None,
        Exist::Unpack { ty_param, .. } => Some((ty_param, &[1])),
    }
}

pub fn rename_type_binder_exist<T: HasExist<A> + Clone, A: Clone>(node: &Exist<T, A>, name: String) -> T {
    T::from_exist(match node {
        Exist::Pack { .. } => node.clone(),
        Exist::Unpack { param, scrutinee, body, .. } => Exist::Unpack {
            ty_param: name,
            param: param.clone(),
            scrutinee: scrutinee.clone(),
            body: body.clone(),
        },
    })
}

pub fn rebuild_exist<T: HasExist<A>, A: Clone>(node: &Exist<T, A>, binder: Option<String>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    T::from_exist(match node {
        Exist::Pack { witness, ann, .. } => Exist::Pack {
            witness: witness.clone(),
            body: Box::new(kids.next().expect("a package has a body")),
            ann: ann.clone(),
        },
        Exist::Unpack { ty_param, param, .. } => Exist::Unpack {
            ty_param: ty_param.clone(),
            param: binder.unwrap_or_else(|| param.clone()),
            scrutinee: Box::new(kids.next().expect("an unpack has a scrutinee")),
            body: Box::new(kids.next().expect("an unpack has a body")),
        },
    })
}

/// Dois `pack` são "o mesmo nó" com a mesma testemunha e o mesmo tipo; dois `unpack`, com
/// o mesmo nome de tipo (a α-equivalência de *termos* não renomeia variáveis de tipo).
pub fn same_node_exist<T, A: PartialEq>(a: &Exist<T, A>, b: &Exist<T, A>) -> bool {
    match (a, b) {
        (Exist::Pack { witness: w1, ann: a1, .. }, Exist::Pack { witness: w2, ann: a2, .. }) => w1 == w2 && a1 == a2,
        (Exist::Unpack { ty_param: x, .. }, Exist::Unpack { ty_param: y, .. }) => x == y,
        _ => false,
    }
}

pub fn fmt_exist<T: HasExist<A>, A: ExistType>(node: &Exist<T, A>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Exist::Pack { witness, body, ann } => write!(f, "{{*{witness}, {body}}} as {ann}"),
        Exist::Unpack { ty_param, param, scrutinee, body } => {
            write!(f, "let {{{ty_param}, {param}}} = {scrutinee} in {body}")
        }
    }
}

pub fn latex_exist<T: HasExist<A>, A: ExistType + crate::backbone::ToLatex>(node: &Exist<T, A>) -> String {
    use crate::backbone::ToLatex;
    match node {
        Exist::Pack { witness, body, ann } => format!(
            r"\{{{{*}}{},\, {}\}}\ \mathsf{{as}}\ {}",
            witness.to_latex(),
            body.to_latex(),
            ann.to_latex()
        ),
        Exist::Unpack { ty_param, param, scrutinee, body } => format!(
            r"\mathsf{{let}}\ \{{{ty_param}, {param}\}} = {}\ \mathsf{{in}}\ {}",
            scrutinee.to_latex(),
            body.to_latex()
        ),
    }
}

pub fn outline_exist<T, A: ExistType>(node: &Exist<T, A>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Exist::Pack { witness, body, ann } => Outline::new(format!("pack {{*{witness}}} as {ann}"), vec![sub(body)]),
        Exist::Unpack { ty_param, param, scrutinee, body } => {
            Outline::new(format!("unpack {{{ty_param}, {param}}}"), vec![sub(scrutinee), sub(body)])
        }
    }
}

/// As anotações próprias de um nó `Exist`: a testemunha e o tipo do pacote.
pub fn own_types_exist<T, A>(node: &Exist<T, A>) -> Vec<&A> {
    match node {
        Exist::Pack { witness, ann, .. } => vec![witness, ann],
        Exist::Unpack { .. } => vec![],
    }
}

pub fn map_own_types_exist<T: HasExist<A> + Clone, A: Clone>(node: &Exist<T, A>, f: &dyn Fn(&A) -> A) -> T {
    T::from_exist(match node {
        Exist::Pack { witness, body, ann } => {
            Exist::Pack { witness: f(witness), body: body.clone(), ann: f(ann) }
        }
        other => other.clone(),
    })
}

// --- compilação -----------------------------------------------------------------------------

/// Sem tipos, um pacote é o seu valor, e `let {X, x} = t1 in t2` é `(λx. t2) t1`: o `t1`
/// avalia antes de `t2`, como no passo pequeno.
///
/// ```text
///   {*S, t} as T   ⟿   t          let {X, x} = t1 in t2   ⟿   closure { t2 }; t1; apply
/// ```
pub fn compile_exist<T, A, E>(
    node: &Exist<T, A>,
    names: &mut Vec<String>,
    sub: &mut dyn FnMut(&T, &mut Vec<String>, &mut Vec<crate::backbone::machine::Instr>) -> Result<(), Located<E>>,
    out: &mut Vec<crate::backbone::machine::Instr>,
) -> Result<(), Located<E>> {
    use crate::backbone::machine::{code, Instr};
    match node {
        Exist::Pack { body, .. } => sub(body, names, out).map_err(|e| e.under(0))?,
        Exist::Unpack { param, scrutinee, body, .. } => {
            let mut inner = Vec::new();
            names.push(param.clone());
            let result = sub(body, names, &mut inner);
            names.pop();
            result.map_err(|e| e.under(1))?;
            out.push(Instr::Closure(code(inner)));
            sub(scrutinee, names, out).map_err(|e| e.under(0))?;
            out.push(Instr::Apply);
        }
    }
    Ok(())
}
