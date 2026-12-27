//! O fragmento `Lambda`: variáveis, abstração e aplicação (TAPL, fig. 5-3).
//!
//! `t ::= x | λx. t | t t`. As variáveis ligadas ficam por conta do serviço de
//! binders do backbone ([`Syntax`]): o fragmento só diz quais são os filhos de
//! cada nó, qual liga um nome e como se reconstrói, e a linguagem que o contém
//! implementa `Syntax` chamando [`children_lambda`], [`binder_lambda`] e
//! [`rebuild_lambda`]. A estratégia de redução é uma *política* ([`Strategy`]),
//! não uma extensão: o mesmo fragmento serve a call-by-value (nas duas ordens),
//! call-by-name e à ordem normal.

use std::fmt;

use crate::backbone::machine::{code, Instr};
use crate::backbone::render::latex::ident;
use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::context::Context;
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::syntax::frontend::{left_chain, ParseError, TokenStream};
use crate::backbone::syntax::source::Span;

use super::core::TypingDer;
use super::term::{FamilyTerm, Grouped};

/// A anotação de um binder: `()` no λ sem tipos, o tipo do parâmetro no λ
/// tipado (`λx:T. t`). O fragmento só precisa copiá-la, compará-la e imprimi-la.
pub trait Annotation: Clone + PartialEq {
    /// O que vem logo depois do nome do parâmetro: `""` ou `":T"`.
    fn plain(&self) -> String;
    /// O mesmo em LaTeX, ao lado do parâmetro.
    fn latex(&self) -> String;
}

impl Annotation for () {
    fn plain(&self) -> String {
        String::new()
    }
    fn latex(&self) -> String {
        String::new()
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Lambda<T, A = ()> {
    /// `x`
    Var(String),
    /// `λx. body`, ou `λx:A. body`
    Abs { param: String, ann: A, body: Box<T> },
    /// `f x`
    App { func: Box<T>, arg: Box<T> },
}

pub trait HasLambda<A = ()>: FamilyTerm + Syntax {
    fn from_lambda(node: Lambda<Self, A>) -> Self;
    fn as_lambda(&self) -> Option<&Lambda<Self, A>>;
}

fn is_abs<T: HasLambda<A>, A>(term: &T) -> bool {
    matches!(term.as_lambda(), Some(Lambda::Abs { .. }))
}

// =============================================================================
// Binders (para `impl Syntax`)
// =============================================================================

pub fn as_var_lambda<T, A>(node: &Lambda<T, A>) -> Option<&str> {
    match node {
        Lambda::Var(x) => Some(x),
        _ => None,
    }
}

pub fn children_lambda<T, A>(node: &Lambda<T, A>) -> Vec<&T> {
    match node {
        Lambda::Var(_) => vec![],
        Lambda::Abs { body, .. } => vec![body],
        Lambda::App { func, arg } => vec![func, arg],
    }
}

pub fn binder_lambda<T, A>(node: &Lambda<T, A>) -> Option<Binder<'_>> {
    match node {
        Lambda::Abs { param, .. } => Some(Binder { name: param, scope: &[0] }),
        _ => None,
    }
}

pub fn rebuild_lambda<T: HasLambda<A>, A: Annotation>(
    node: &Lambda<T, A>,
    binder: Option<String>,
    children: Vec<T>,
) -> T {
    let mut kids = children.into_iter();
    T::from_lambda(match node {
        Lambda::Var(x) => Lambda::Var(x.clone()),
        Lambda::Abs { param, ann, .. } => Lambda::Abs {
            param: binder.unwrap_or_else(|| param.clone()),
            ann: ann.clone(),
            body: Box::new(kids.next().expect("a lambda has a body")),
        },
        Lambda::App { .. } => Lambda::App {
            func: Box::new(kids.next().expect("an application has a function")),
            arg: Box::new(kids.next().expect("an application has an argument")),
        },
    })
}

/// Duas abstrações só são "o mesmo nó" se a anotação for a mesma: `λx:A. x` e
/// `λx:B. x` não são α-equivalentes.
pub fn same_node_lambda<T, A: Annotation>(a: &Lambda<T, A>, b: &Lambda<T, A>) -> bool {
    match (a, b) {
        (Lambda::Abs { ann: x, .. }, Lambda::Abs { ann: y, .. }) => x == y,
        (Lambda::App { .. }, Lambda::App { .. }) => true,
        _ => false,
    }
}

// =============================================================================
// Semântica estrutural
// =============================================================================

/// A estratégia de redução.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Strategy {
    /// Call-by-value: reduz o filho visitado primeiro, depois o outro, depois
    /// aplica; só as abstrações são valores.
    Value { left_first: bool },
    /// Call-by-name: reduz só a função, e aplica sem reduzir o argumento.
    Name,
    /// Ordem normal: como call-by-name, mas continua sob λ e pelo argumento.
    Normal,
}

/// Qual forma de regra produziu o passo (cada estratégia tem a sua tabela).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LamStep {
    App1,
    App2,
    AppAbs,
    Abs,
}

/// Um passo de `node`; `sub` reduz um subtermo e diz onde.
pub fn step_lambda<T: HasLambda<A>, A: Annotation>(
    node: &Lambda<T, A>,
    strategy: Strategy,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(LamStep, T, Path)> {
    // o redex de um filho, com o índice dele na frente do caminho
    fn through<T>(index: usize, (inner, mut path): (T, Path)) -> (T, Path) {
        path.insert(0, index);
        (inner, path)
    }
    fn app<T: HasLambda<A>, A>(func: T, arg: T) -> T {
        T::from_lambda(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
    }

    match node {
        Lambda::Var(_) => None,

        // só a ordem normal reduz sob λ
        Lambda::Abs { param, ann, body } => {
            if strategy != Strategy::Normal {
                return None;
            }
            let (inner, path) = through(0, sub(body)?);
            let next = T::from_lambda(Lambda::Abs {
                param: param.clone(),
                ann: ann.clone(),
                body: Box::new(inner),
            });
            Some((LamStep::Abs, next, path))
        }

        Lambda::App { func, arg } => match strategy {
            Strategy::Value { left_first } => {
                // o filho visitado primeiro, até virar valor; depois o outro
                let func_pending = !func.is_value();
                let arg_pending = !arg.is_value();
                let reduce_func = func_pending && (left_first || !arg_pending);
                let reduce_arg = arg_pending && (!left_first || !func_pending);

                if reduce_func {
                    let (inner, path) = through(0, sub(func)?); // função travada: o termo todo trava
                    return Some((LamStep::App1, app(inner, (**arg).clone()), path));
                }
                if reduce_arg {
                    let (inner, path) = through(1, sub(arg)?);
                    return Some((LamStep::App2, app((**func).clone(), inner), path));
                }
                match func.as_lambda() {
                    Some(Lambda::Abs { param, body, .. }) => {
                        Some((LamStep::AppAbs, body.substitute(param, arg), vec![]))
                    }
                    _ => None,
                }
            }

            Strategy::Name | Strategy::Normal => {
                if let Some(Lambda::Abs { param, body, .. }) = func.as_lambda() {
                    return Some((LamStep::AppAbs, body.substitute(param, arg), vec![]));
                }
                if let Some(step) = sub(func) {
                    let (inner, path) = through(0, step);
                    return Some((LamStep::App1, app(inner, (**arg).clone()), path));
                }
                // a função é neutra: só a ordem normal continua pelo argumento
                if strategy == Strategy::Normal {
                    let (inner, path) = through(1, sub(arg)?);
                    return Some((LamStep::App2, app((**func).clone(), inner), path));
                }
                None
            }
        },
    }
}

// --- as regras de cada estratégia ---------------------------------------------

crate::rules! {
    pub enum ByValueRule {
        App1 => "E-App1" { [r"t_1 \to t_1'"] => r"t_1\ t_2 \to t_1'\ t_2" },
        App2 => "E-App2" { [r"t_2 \to t_2'"] => r"v_1\ t_2 \to v_1\ t_2'" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ v_2 \to [x \mapsto v_2]\, t_{12}"
        },
    }
}

crate::rules! {
    pub enum ByValueRtlRule {
        App1 => "E-App1" { [r"t_1 \to t_1'"] => r"t_1\ v_2 \to t_1'\ v_2" },
        App2 => "E-App2" { [r"t_2 \to t_2'"] => r"t_1\ t_2 \to t_1\ t_2'" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ v_2 \to [x \mapsto v_2]\, t_{12}"
        },
    }
}

crate::rules! {
    pub enum ByNameRule {
        App1 => "E-App1" { [r"t_1 \to t_1'"] => r"t_1\ t_2 \to t_1'\ t_2" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ t_2 \to [x \mapsto t_2]\, t_{12}"
        },
    }
}

crate::rules! {
    pub enum NormalOrderRule {
        App1 => "E-App1" { [r"a_1 \to a_1'"] => r"a_1\ t_2 \to a_1'\ t_2" },
        App2 => "E-App2" { [r"t_2 \to t_2'"] => r"n_1\ t_2 \to n_1\ t_2'" },
        AppAbs => "E-AppAbs" {
            [] => r"(\lambda x.\, t_{12})\ t_2 \to [x \mapsto t_2]\, t_{12}"
        },
        Abs => "E-Abs" { [r"t \to t'"] => r"\lambda x.\, t \to \lambda x.\, t'" },
    }
}

/// A regra aplicada, sem nome de estratégia: cada estratégia converte para a sua.
impl ByValueRule {
    pub fn of(step: LamStep) -> Self {
        match step {
            LamStep::App1 => Self::App1,
            LamStep::App2 => Self::App2,
            LamStep::AppAbs | LamStep::Abs => Self::AppAbs,
        }
    }
}

impl ByValueRtlRule {
    pub fn of(step: LamStep) -> Self {
        match step {
            LamStep::App1 => Self::App1,
            LamStep::App2 => Self::App2,
            LamStep::AppAbs | LamStep::Abs => Self::AppAbs,
        }
    }
}

impl ByNameRule {
    pub fn of(step: LamStep) -> Self {
        match step {
            LamStep::App1 | LamStep::App2 => Self::App1,
            LamStep::AppAbs | LamStep::Abs => Self::AppAbs,
        }
    }
}

impl NormalOrderRule {
    pub fn of(step: LamStep) -> Self {
        match step {
            LamStep::App1 => Self::App1,
            LamStep::App2 => Self::App2,
            LamStep::AppAbs => Self::AppAbs,
            LamStep::Abs => Self::Abs,
        }
    }
}

// =============================================================================
// Semântica natural
// =============================================================================

crate::rules! {
    pub enum LamEvalRule {
        Abs => "E-Abs" { [] => r"\lambda x.\, t \Downarrow \lambda x.\, t" },
        App => "E-App" {
            [
                r"t_1 \Downarrow \lambda x.\, t_{12}",
                r"t_2 \Downarrow v_2",
                r"[x \mapsto v_2]\, t_{12} \Downarrow v"
            ] => r"t_1\ t_2 \Downarrow v"
        },
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LambdaEvalError<T> {
    UnboundVariable { name: String },
    NotAFunction { found: T },
}

impl<T: fmt::Display> fmt::Display for LambdaEvalError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
            Self::NotAFunction { found } => write!(f, "cannot apply `{found}`: not a function"),
        }
    }
}

/// `left_first` é a ordem em que a aplicação avalia função e argumento. O corpo
/// instanciado não existe no texto: o culpado de um erro nele é a aplicação.
pub fn eval_lambda<T, A, R, E>(
    term: &T,
    node: &Lambda<T, A>,
    left_first: bool,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasLambda<A>,
    R: Rule + From<LamEvalRule>,
    E: From<LambdaEvalError<T>>,
{
    match node {
        Lambda::Var(name) => Err(Located::at(
            LambdaEvalError::UnboundVariable { name: name.clone() }.into(),
            vec![],
        )),

        Lambda::Abs { .. } => Ok(Derivation::axiom(
            Eval { term: term.clone(), value: term.clone() },
            LamEvalRule::Abs.into(),
        )),

        Lambda::App { func, arg } => {
            let (func_derivation, arg_derivation) = if left_first {
                let f = sub(func).map_err(|e| e.under(0))?;
                (f, sub(arg).map_err(|e| e.under(1))?)
            } else {
                let a = sub(arg).map_err(|e| e.under(1))?;
                (sub(func).map_err(|e| e.under(0))?, a)
            };

            let (param, body) = match func_derivation.conclusion.value.as_lambda() {
                Some(Lambda::Abs { param, body, .. }) => (param.clone(), body.clone()),
                _ => {
                    return Err(Located::at(
                        LambdaEvalError::NotAFunction {
                            found: func_derivation.conclusion.value.clone(),
                        }
                        .into(),
                        vec![0],
                    ))
                }
            };

            let instantiated = body.substitute(&param, &arg_derivation.conclusion.value);
            let body_derivation = match sub(&instantiated) {
                Ok(derivation) => derivation,
                Err(e) => return Err(Located::at(e.error, vec![])),
            };

            Ok(Derivation::node(
                Eval { term: term.clone(), value: body_derivation.conclusion.value.clone() },
                LamEvalRule::App.into(),
                vec![func_derivation, arg_derivation, body_derivation],
            ))
        }
    }
}

// =============================================================================
// Tipagem (λ simplesmente tipado, TAPL cap. 9)
// =============================================================================

/// O que o tipo da linguagem precisa ter para tipar funções: o construtor `→`.
pub trait ArrowType: Annotation + fmt::Display {
    fn arrow(from: Self, to: Self) -> Self;
    fn as_arrow(&self) -> Option<(&Self, &Self)>;

    /// O tipo de aplicar um termo deste tipo quando ele não é uma flecha: só o
    /// tipo de baixo (`⊥`, o de `raise`) tem um, ele mesmo (TAPL 15.4). O padrão é
    /// nenhum: aplicar o que não é função é erro.
    fn applied(&self) -> Option<Self> {
        None
    }
}

crate::rules! {
    pub enum LamTypingRule {
        /// x:T ∈ Γ  ⟹  Γ ⊢ x : T
        Var => "T-Var" { [r"x{:}T \in \Gamma"] => r"\Gamma \vdash x : T" },
        /// Γ, x:T1 ⊢ t : T2  ⟹  Γ ⊢ λx:T1. t : T1 → T2
        Abs => "T-Abs" {
            [r"\Gamma,\, x{:}T_1 \vdash t_2 : T_2"]
                => r"\Gamma \vdash \lambda x{:}T_1.\, t_2 : T_1 \to T_2"
        },
        /// Γ ⊢ t1 : T1 → T2,  Γ ⊢ t2 : T1  ⟹  Γ ⊢ t1 t2 : T2
        App => "T-App" {
            [r"\Gamma \vdash t_1 : T_{11} \to T_{12}", r"\Gamma \vdash t_2 : T_{11}"]
                => r"\Gamma \vdash t_1\ t_2 : T_{12}"
        },
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LambdaTypeError<Ty> {
    UnboundVariable { name: String },
    NotAFunction { found: Ty },
    ArgumentMismatch { expected: Ty, found: Ty },
}

impl<Ty: fmt::Display> fmt::Display for LambdaTypeError<Ty> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
            Self::NotAFunction { found } => {
                write!(f, "cannot apply a term of type `{found}`; expected a function type")
            }
            Self::ArgumentMismatch { expected, found } => {
                write!(f, "argument has type `{found}`, but the function expects `{expected}`")
            }
        }
    }
}

impl<Ty: fmt::Debug + fmt::Display> std::error::Error for LambdaTypeError<Ty> {}

/// `Γ ⊢ t : T` para um nó de `Lambda<_, Ty>`. `sub` tipa um subtermo num
/// contexto dado (o corpo de uma abstração é tipado em `Γ, x:T1`).
/// `left_first` é a ordem em que a aplicação examina função e argumento.
pub fn type_lambda<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Lambda<T, Ty>,
    left_first: bool,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasLambda<Ty>,
    Ty: ArrowType + super::types::Subtyping,
    R: Rule + From<LamTypingRule>,
    E: From<LambdaTypeError<Ty>>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Lambda::Var(name) => {
            let ty = ctx.lookup(name).cloned().ok_or_else(|| {
                Located::at(LambdaTypeError::UnboundVariable { name: name.clone() }.into(), vec![])
            })?;
            Ok(Derivation::axiom(judgement(ty), LamTypingRule::Var.into()))
        }

        Lambda::Abs { param, ann, body } => {
            let inner = ctx.extend(param.clone(), ann.clone());
            let body = sub(&inner, body).map_err(|e| e.under(0))?;
            let ty = Ty::arrow(ann.clone(), body.conclusion.ty.clone());
            Ok(Derivation::node(judgement(ty), LamTypingRule::Abs.into(), vec![body]))
        }

        Lambda::App { func, arg } => {
            let (func_derivation, arg_derivation) = if left_first {
                let f = sub(ctx, func).map_err(|e| e.under(0))?;
                (f, sub(ctx, arg).map_err(|e| e.under(1))?)
            } else {
                let a = sub(ctx, arg).map_err(|e| e.under(1))?;
                (sub(ctx, func).map_err(|e| e.under(0))?, a)
            };

            if let Some(result) = func_derivation.conclusion.ty.applied() {
                return Ok(Derivation::node(
                    judgement(result),
                    LamTypingRule::App.into(),
                    vec![func_derivation, arg_derivation],
                ));
            }
            let (from, to) = match func_derivation.conclusion.ty.as_arrow() {
                Some((from, to)) => (from.clone(), to.clone()),
                None => {
                    return Err(Located::at(
                        LambdaTypeError::NotAFunction { found: func_derivation.conclusion.ty.clone() }
                            .into(),
                        vec![0],
                    ))
                }
            };
            if !arg_derivation.conclusion.ty.is_subtype_of(&from) {
                return Err(Located::at(
                    LambdaTypeError::ArgumentMismatch {
                        expected: from,
                        found: arg_derivation.conclusion.ty.clone(),
                    }
                    .into(),
                    vec![1],
                ));
            }
            Ok(Derivation::node(
                judgement(to),
                LamTypingRule::App.into(),
                vec![func_derivation, arg_derivation],
            ))
        }
    }
}

// =============================================================================
// Compilação, impressão, AST
// =============================================================================

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LambdaCompileError {
    UnboundVariable { name: String },
}

impl fmt::Display for LambdaCompileError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
        }
    }
}

impl std::error::Error for LambdaCompileError {}

/// `names` é a pilha de nomes ligados (índices de De Bruijn na máquina). `sub`
/// compila um subtermo sob os mesmos `names`.
pub fn compile_lambda<T, A, E>(
    node: &Lambda<T, A>,
    left_first: bool,
    names: &mut Vec<String>,
    sub: &mut dyn FnMut(&T, &mut Vec<String>, &mut Vec<Instr>) -> Result<(), Located<E>>,
    out: &mut Vec<Instr>,
) -> Result<(), Located<E>>
where
    E: From<LambdaCompileError>,
{
    match node {
        Lambda::Var(name) => {
            let position = names.iter().rposition(|bound| bound == name).ok_or_else(|| {
                Located::at(LambdaCompileError::UnboundVariable { name: name.clone() }.into(), vec![])
            })?;
            out.push(Instr::Access(names.len() - 1 - position));
        }
        Lambda::Abs { param, body, .. } => {
            let mut inner = Vec::new();
            names.push(param.clone());
            let result = sub(body, names, &mut inner);
            names.pop();
            result.map_err(|e| e.under(0))?;
            out.push(Instr::Closure(code(inner)));
        }
        Lambda::App { func, arg } => {
            if left_first {
                sub(func, names, out).map_err(|e| e.under(0))?;
                sub(arg, names, out).map_err(|e| e.under(1))?;
            } else {
                // o binder extra tem um nome que nenhuma variável do programa tem
                let mut inner = Vec::new();
                names.push(String::new());
                let result = sub(func, names, &mut inner);
                names.pop();
                result.map_err(|e| e.under(0))?;
                inner.push(Instr::Access(0));
                inner.push(Instr::Apply);
                out.push(Instr::Closure(code(inner)));
                sub(arg, names, out).map_err(|e| e.under(1))?;
            }
            out.push(Instr::Apply);
        }
    }
    Ok(())
}

/// Um argumento só dispensa parênteses se for átomo (`FamilyTerm::is_atom`):
/// uma linguagem que contenha `Lambda` decide o que conta.
pub fn fmt_lambda<T: HasLambda<A>, A: Annotation>(
    node: &Lambda<T, A>,
    f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
    match node {
        Lambda::Var(x) => write!(f, "{x}"),
        Lambda::Abs { param, ann, body } => write!(f, "λ{param}{}. {body}", ann.plain()),
        Lambda::App { func, arg } => {
            // só uma abstração à esquerda precisa de parênteses (ela se
            // estende o mais à direita possível)
            if is_abs(&**func) || func.is_open() {
                write!(f, "({func})")?;
            } else {
                write!(f, "{func}")?;
            }
            write!(f, " ")?;
            if arg.is_atom() {
                write!(f, "{arg}")
            } else {
                write!(f, "({arg})")
            }
        }
    }
}

pub fn latex_lambda<T: HasLambda<A>, A: Annotation>(node: &Lambda<T, A>) -> String {
    use crate::backbone::ToLatex;
    match node {
        Lambda::Var(x) => ident(x),
        Lambda::Abs { param, ann, body } => {
            format!(r"\lambda {}{}.\, {}", ident(param), ann.latex(), body.to_latex())
        }
        Lambda::App { func, arg } => {
            let func_tex = if is_abs(&**func) || func.is_open() {
                format!("({})", func.to_latex())
            } else {
                func.to_latex()
            };
            let arg_tex = if arg.is_atom() {
                arg.to_latex()
            } else {
                format!("({})", arg.to_latex())
            };
            format!(r"{func_tex}\ {arg_tex}")
        }
    }
}

pub fn outline_lambda<T, A: Annotation>(node: &Lambda<T, A>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Lambda::Var(name) => Outline::leaf(name.clone()),
        Lambda::Abs { param, ann, body } => {
            Outline::new(format!("λ{param}{}", ann.plain()), vec![sub(body)])
        }
        Lambda::App { func, arg } => Outline::new("app", vec![sub(func), sub(arg)]),
    }
}

// =============================================================================
// Parser
// =============================================================================

pub trait LambdaTokens: Copy + Eq + 'static {
    const LAMBDA: Self;
    const DOT: Self;
    const IDENT: Self;
    const LPAREN: Self;
    const RPAREN: Self;
}

/// Os tokens que começam um operando da aplicação, num termo só com `Lambda`.
pub fn application_starts<K: LambdaTokens>() -> [K; 3] {
    [K::IDENT, K::LPAREN, K::LAMBDA]
}

pub trait LambdaNode: Grouped {
    fn var(name: String, span: Span) -> Self;
    /// `start` é o span do `λ`; a abstração vai dele ao fim do corpo.
    fn abs(param: String, body: Self, start: Span) -> Self;
    /// Uma aplicação começa onde a função começa.
    fn app(func: Self, arg: Self) -> Self;
}

type Grammar<'a, N, K> = &'a dyn Fn(&mut TokenStream<'_, K>) -> Result<N, ParseError<K>>;

/// `λx. t`, `x` ou `( t )`; `None` se o próximo token não começa nenhum deles.
pub fn parse_lambda_atom<N: LambdaNode, K: LambdaTokens>(
    stream: &mut TokenStream<'_, K>,
    term: Grammar<'_, N, K>,
) -> Option<Result<N, ParseError<K>>> {
    let kind = stream.peek_kind()?;
    if kind == K::LAMBDA {
        return Some((|| {
            let start = stream.advance()?.span;
            let param = stream.expect(K::IDENT)?.lexeme;
            stream.expect(K::DOT)?;
            Ok(N::abs(param, term(stream)?, start))
        })());
    }
    if kind == K::LPAREN {
        return Some((|| {
            let open = stream.expect(K::LPAREN)?.span.start;
            let inner = term(stream)?;
            let close = stream.expect(K::RPAREN)?.span.end;
            Ok(inner.grouped(open, close))
        })());
    }
    if kind == K::IDENT {
        return Some(stream.advance().map(|t| N::var(t.lexeme, t.span)));
    }
    None
}

/// `atom atom*`, associado à esquerda. `starts` são os tokens que começam um
/// operando da aplicação: dependem de *todos* os fragmentos da linguagem
/// (`(λx. x) true` só funciona se `true` estiver na lista).
pub fn parse_lambda_term<N: LambdaNode, K: LambdaTokens>(
    stream: &mut TokenStream<'_, K>,
    starts: &[K],
    atom: Grammar<'_, N, K>,
) -> Result<N, ParseError<K>> {
    left_chain(stream, starts, atom, &N::app)
}

#[cfg(test)]
mod tests {
    //! `LamBool` contém `Lambda` e `Bools`: as funções dos dois fragmentos são as
    //! mesmas de cada um sozinho (`BoolTerm`, `untyped`), sem cópia; os binders
    //! alcançam os filhos do `if` porque a linguagem os junta em `Syntax`.

    use super::*;
    use crate::backbone::semantics::{BigStep, EvalDerivation, Step, Transition};
    use crate::backbone::syntax::frontend::{lex, parse_complete, LexSpec, Words};
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::Scanner;
    use crate::backbone::ToLatex;
    use crate::features::bools::*;
    use crate::features::core::{EvalError, ValueRule};

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum LamBool {
        Lam(Lambda<LamBool>),
        Bool(Bools<LamBool>),
    }

    impl fmt::Display for LamBool {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Lam(n) => fmt_lambda(n, f),
                Self::Bool(n) => fmt_bools(n, f),
            }
        }
    }
    impl ToLatex for LamBool {
        fn to_latex(&self) -> String {
            match self {
                Self::Lam(n) => latex_lambda(n),
                Self::Bool(n) => latex_bools(n),
            }
        }
    }
    impl FamilyTerm for LamBool {
        fn is_value(&self) -> bool {
            matches!(self, Self::Lam(Lambda::Abs { .. }) | Self::Bool(Bools::True | Bools::False))
        }
        fn is_atom(&self) -> bool {
            // uma abstração como argumento precisa de parênteses: não é átomo
            matches!(self, Self::Lam(Lambda::Var(_)) | Self::Bool(Bools::True | Bools::False))
        }
    }
    impl HasLambda for LamBool {
        fn from_lambda(node: Lambda<Self>) -> Self {
            Self::Lam(node)
        }
        fn as_lambda(&self) -> Option<&Lambda<Self>> {
            match self {
                Self::Lam(n) => Some(n),
                _ => None,
            }
        }
    }
    impl HasBools for LamBool {
        fn from_bools(node: Bools<Self>) -> Self {
            Self::Bool(node)
        }
        fn as_bools(&self) -> Option<&Bools<Self>> {
            match self {
                Self::Bool(n) => Some(n),
                _ => None,
            }
        }
    }
    impl Syntax for LamBool {
        fn as_var(&self) -> Option<&str> {
            match self {
                Self::Lam(n) => as_var_lambda(n),
                _ => None,
            }
        }
        fn var(name: String) -> Self {
            Self::Lam(Lambda::Var(name))
        }
        fn children(&self) -> Vec<&Self> {
            match self {
                Self::Lam(n) => children_lambda(n),
                Self::Bool(n) => children_bools(n),
            }
        }
        fn binder(&self) -> Option<Binder<'_>> {
            match self {
                Self::Lam(n) => binder_lambda(n),
                Self::Bool(_) => None,
            }
        }
        fn rebuild(&self, binder: Option<String>, children: Vec<Self>) -> Self {
            match self {
                Self::Lam(n) => rebuild_lambda(n, binder, children),
                Self::Bool(n) => rebuild_bools(n, children),
            }
        }
        fn same_node(&self, other: &Self) -> bool {
            match (self, other) {
                (Self::Lam(a), Self::Lam(b)) => same_node_lambda(a, b),
                (Self::Bool(a), Self::Bool(b)) => same_node_bools(a, b),
                _ => false,
            }
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    enum Tok {
        Lambda,
        Dot,
        LParen,
        RParen,
        Ident,
        True,
        False,
        If,
        Then,
        Else,
    }
    impl LambdaTokens for Tok {
        const LAMBDA: Self = Tok::Lambda;
        const DOT: Self = Tok::Dot;
        const IDENT: Self = Tok::Ident;
        const LPAREN: Self = Tok::LParen;
        const RPAREN: Self = Tok::RParen;
    }
    impl BoolTokens for Tok {
        const TRUE: Self = Tok::True;
        const FALSE: Self = Tok::False;
        const IF: Self = Tok::If;
        const THEN: Self = Tok::Then;
        const ELSE: Self = Tok::Else;
    }
    impl Grouped for LamBool {
        fn grouped(self, _: usize, _: usize) -> Self {
            self
        }
    }
    impl LambdaNode for LamBool {
        fn var(name: String, _: Span) -> Self {
            Self::Lam(Lambda::Var(name))
        }
        fn abs(param: String, body: Self, _: Span) -> Self {
            Self::Lam(Lambda::Abs { param, ann: (), body: Box::new(body) })
        }
        fn app(func: Self, arg: Self) -> Self {
            Self::Lam(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
        }
    }
    impl BoolNode for LamBool {
        fn bools(node: Bools<Self>, _: Span) -> Self {
            Self::Bool(node)
        }
    }

    const SPEC: LexSpec<Tok> = LexSpec {
        keywords: &[
            ("true", Tok::True),
            ("false", Tok::False),
            ("if", Tok::If),
            ("then", Tok::Then),
            ("else", Tok::Else),
        ],
        symbols: &[("λ", Tok::Lambda), ("\\", Tok::Lambda), (".", Tok::Dot), ("(", Tok::LParen), (")", Tok::RParen)],
        words: Words::Identifier(Tok::Ident),
        ..LexSpec::EMPTY
    };

    type Stream<'a> = TokenStream<'a, Tok>;
    type PErr = ParseError<Tok>;

    const STARTS: [Tok; 6] = [Tok::Ident, Tok::LParen, Tok::Lambda, Tok::True, Tok::False, Tok::If];

    fn term(stream: &mut Stream<'_>) -> Result<LamBool, PErr> {
        parse_lambda_term(stream, &STARTS, &atom)
    }

    fn atom(stream: &mut Stream<'_>) -> Result<LamBool, PErr> {
        if let Some(parsed) = parse_bool_atom(stream, &term) {
            return parsed;
        }
        parse_lambda_atom(stream, &term).unwrap_or_else(|| Err(stream.unexpected()))
    }

    fn t(source: &str) -> LamBool {
        let lines = LineScanner::scan(source).unwrap();
        let tokens = lex(&SPEC, &lines).unwrap();
        parse_complete(&tokens, term).unwrap()
    }

    crate::compose_rules! { enum StepRule { Lam(ByValueRule), Bool(BoolStepRule) } }
    crate::compose_rules! {
        enum EvalRule { Lam(LamEvalRule), Value(ValueRule), Bool(BoolEvalRule) }
    }

    struct Small;
    impl Small {
        fn reduce(t: &LamBool) -> Option<(StepRule, LamBool, Path)> {
            let mut sub = |s: &LamBool| Self::reduce(s).map(|(_, t, p)| (t, p));
            match t {
                LamBool::Lam(n) => step_lambda(n, Strategy::Value { left_first: true }, &mut sub)
                    .map(|(k, t, p)| (ByValueRule::of(k).into(), t, p)),
                LamBool::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            }
        }
    }
    impl Step for Small {
        type State = LamBool;
        type Rule = StepRule;
        fn is_final(t: &LamBool) -> bool {
            t.is_value()
        }
        fn step(t: &LamBool) -> Option<Transition<StepRule, LamBool>> {
            let (rule, next, path) = Self::reduce(t)?;
            Some(Transition::new(rule, t.clone(), next).at(path))
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    enum Failure {
        Lambda(LambdaEvalError<LamBool>),
        Bool(EvalError<LamBool>),
    }
    impl From<LambdaEvalError<LamBool>> for Failure {
        fn from(e: LambdaEvalError<LamBool>) -> Self {
            Self::Lambda(e)
        }
    }
    impl From<EvalError<LamBool>> for Failure {
        fn from(e: EvalError<LamBool>) -> Self {
            Self::Bool(e)
        }
    }
    impl fmt::Display for Failure {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Lambda(e) => write!(f, "{e}"),
                Self::Bool(e) => write!(f, "{e}"),
            }
        }
    }
    impl std::error::Error for Failure {}

    struct Big;
    impl Big {
        fn eval(t: &LamBool) -> Result<EvalDerivation<Self>, Located<Failure>> {
            let mut sub = |s: &LamBool| Self::eval(s);
            match t {
                LamBool::Lam(n) => eval_lambda(t, n, true, &mut sub),
                LamBool::Bool(n) => eval_bools(t, n, &mut sub),
            }
        }
    }
    impl BigStep for Big {
        type Term = LamBool;
        type Value = LamBool;
        type Rule = EvalRule;
        type Error = Failure;
        fn evaluate(t: &LamBool) -> Result<EvalDerivation<Self>, Failure> {
            Self::eval(t).map_err(|l| l.error)
        }
    }

    #[test]
    fn errors_carry_the_path_to_the_offending_subterm() {
        // `(λx. x) (if λy. y then true else false)`: o erro está na condição do `if`,
        // que é o argumento (filho 1) da aplicação.
        let err = Big::eval(&t("(λx. x) (if λy. y then true else false)")).unwrap_err();
        assert_eq!(err.path, vec![1, 0]);
        assert!(matches!(err.error, Failure::Bool(EvalError::InvalidCondition { .. })));
    }

    fn value_of(source: &str) -> LamBool {
        Big::evaluate(&t(source)).unwrap().conclusion.value
    }

    #[test]
    fn an_abstraction_applied_to_a_boolean_steps_with_both_fragments_rules() {
        let mut term = t("(λx. if x then false else true) true");
        let mut rules = Vec::new();
        while let Some(step) = Small::step(&term) {
            rules.push(step.rule.name());
            term = step.to;
        }
        assert_eq!(rules, ["E-AppAbs", "E-IfTrue"]);
        assert_eq!(term, t("false"));
    }

    #[test]
    fn big_step_agrees_with_small_step() {
        assert_eq!(value_of("(λx. if x then false else true) true"), t("false"));
        assert_eq!(value_of("(λb. λx. if b then x else false) true false"), t("false"));
        assert_eq!(value_of("(λf. f (f true)) (λx. if x then false else true)"), t("true"));
    }

    #[test]
    fn an_if_with_a_function_condition_is_stuck() {
        let term = t("if (λx. x) then true else false");
        assert!(Small::step(&term).is_none());
        let error = Big::evaluate(&term).unwrap_err().to_string();
        assert_eq!(error, "if condition must be a Bool, found `λx. x`");
    }

    #[test]
    fn binders_reach_the_children_of_an_if() {
        let body = t("λx. if x then y else z");
        let free: Vec<_> = body.free_vars().into_iter().collect();
        assert_eq!(free, ["y", "z"]);
        // `y := x` captura o `x` ligado a menos que o binder seja renomeado
        let substituted = t("λx. if x then y else false").substitute("y", &t("x"));
        assert!(substituted.alpha_eq(&t("λw. if w then x else false")));
        assert!(!substituted.alpha_eq(&t("λx. if x then x else false")));
    }

    #[test]
    fn printing_and_latex_cover_both_fragments() {
        let term = t("λx. if x then (λy. y) true else false");
        assert_eq!(term.to_string(), "λx. if x then (λy. y) true else false");
        assert!(term.to_latex().contains(r"\lambda x"));
    }
}
