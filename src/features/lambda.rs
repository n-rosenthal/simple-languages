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
use crate::backbone::semantics::{Derivation, Eval, Path, Rule};
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::syntax::frontend::{left_chain, ParseError, TokenStream};
use crate::backbone::syntax::source::Span;

use super::term::{FamilyTerm, Grouped};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Lambda<T> {
    /// `x`
    Var(String),
    /// `λx. body`
    Abs { param: String, body: Box<T> },
    /// `f x`
    App { func: Box<T>, arg: Box<T> },
}

pub trait HasLambda: FamilyTerm + Syntax {
    fn from_lambda(node: Lambda<Self>) -> Self;
    fn as_lambda(&self) -> Option<&Lambda<Self>>;
}

fn is_abs<T: HasLambda>(term: &T) -> bool {
    matches!(term.as_lambda(), Some(Lambda::Abs { .. }))
}

fn is_var<T: HasLambda>(term: &T) -> bool {
    matches!(term.as_lambda(), Some(Lambda::Var(_)))
}

// =============================================================================
// Binders (para `impl Syntax`)
// =============================================================================

pub fn as_var_lambda<T>(node: &Lambda<T>) -> Option<&str> {
    match node {
        Lambda::Var(x) => Some(x),
        _ => None,
    }
}

pub fn children_lambda<T>(node: &Lambda<T>) -> Vec<&T> {
    match node {
        Lambda::Var(_) => vec![],
        Lambda::Abs { body, .. } => vec![body],
        Lambda::App { func, arg } => vec![func, arg],
    }
}

pub fn binder_lambda<T>(node: &Lambda<T>) -> Option<Binder<'_>> {
    match node {
        Lambda::Abs { param, .. } => Some(Binder { name: param, scope: &[0] }),
        _ => None,
    }
}

pub fn rebuild_lambda<T: HasLambda>(
    node: &Lambda<T>,
    binder: Option<String>,
    children: Vec<T>,
) -> T {
    let mut kids = children.into_iter();
    T::from_lambda(match node {
        Lambda::Var(x) => Lambda::Var(x.clone()),
        Lambda::Abs { param, .. } => Lambda::Abs {
            param: binder.unwrap_or_else(|| param.clone()),
            body: Box::new(kids.next().expect("a lambda has a body")),
        },
        Lambda::App { .. } => Lambda::App {
            func: Box::new(kids.next().expect("an application has a function")),
            arg: Box::new(kids.next().expect("an application has an argument")),
        },
    })
}

pub fn same_node_lambda<T>(a: &Lambda<T>, b: &Lambda<T>) -> bool {
    matches!(
        (a, b),
        (Lambda::Abs { .. }, Lambda::Abs { .. }) | (Lambda::App { .. }, Lambda::App { .. })
    )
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
pub fn step_lambda<T: HasLambda>(
    node: &Lambda<T>,
    strategy: Strategy,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(LamStep, T, Path)> {
    // o redex de um filho, com o índice dele na frente do caminho
    fn through<T>(index: usize, (inner, mut path): (T, Path)) -> (T, Path) {
        path.insert(0, index);
        (inner, path)
    }
    fn app<T: HasLambda>(func: T, arg: T) -> T {
        T::from_lambda(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
    }

    match node {
        Lambda::Var(_) => None,

        // só a ordem normal reduz sob λ
        Lambda::Abs { param, body } => {
            if strategy != Strategy::Normal {
                return None;
            }
            let (inner, path) = through(0, sub(body)?);
            let next = T::from_lambda(Lambda::Abs { param: param.clone(), body: Box::new(inner) });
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
                    Some(Lambda::Abs { param, body }) => {
                        Some((LamStep::AppAbs, body.substitute(param, arg), vec![]))
                    }
                    _ => None,
                }
            }

            Strategy::Name | Strategy::Normal => {
                if let Some(Lambda::Abs { param, body }) = func.as_lambda() {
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
pub fn eval_lambda<T, R, E>(
    term: &T,
    node: &Lambda<T>,
    left_first: bool,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasLambda,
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
                Some(Lambda::Abs { param, body }) => (param.clone(), body.clone()),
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
pub fn compile_lambda<T, E>(
    node: &Lambda<T>,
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
        Lambda::Abs { param, body } => {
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

pub fn fmt_lambda<T: HasLambda>(node: &Lambda<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Lambda::Var(x) => write!(f, "{x}"),
        Lambda::Abs { param, body } => write!(f, "λ{param}. {body}"),
        Lambda::App { func, arg } => {
            // só uma abstração à esquerda precisa de parênteses (ela se
            // estende o mais à direita possível)
            if is_abs(&**func) {
                write!(f, "({func})")?;
            } else {
                write!(f, "{func}")?;
            }
            write!(f, " ")?;
            if is_var(&**arg) {
                write!(f, "{arg}")
            } else {
                write!(f, "({arg})")
            }
        }
    }
}

pub fn latex_lambda<T: HasLambda>(node: &Lambda<T>) -> String {
    use crate::backbone::ToLatex;
    match node {
        Lambda::Var(x) => ident(x),
        Lambda::Abs { param, body } => format!(r"\lambda {}.\, {}", ident(param), body.to_latex()),
        Lambda::App { func, arg } => {
            let func_tex = if is_abs(&**func) {
                format!("({})", func.to_latex())
            } else {
                func.to_latex()
            };
            let arg_tex = if is_var(&**arg) {
                arg.to_latex()
            } else {
                format!("({})", arg.to_latex())
            };
            format!(r"{func_tex}\ {arg_tex}")
        }
    }
}

pub fn outline_lambda<T>(node: &Lambda<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Lambda::Var(name) => Outline::leaf(name.clone()),
        Lambda::Abs { param, body } => Outline::new(format!("λ{param}"), vec![sub(body)]),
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

/// Os tokens que começam um operando da aplicação.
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

/// `atom atom*`, associado à esquerda.
pub fn parse_lambda_term<N: LambdaNode, K: LambdaTokens>(
    stream: &mut TokenStream<'_, K>,
    atom: Grammar<'_, N, K>,
) -> Result<N, ParseError<K>> {
    left_chain(stream, &application_starts::<K>(), atom, &N::app)
}
