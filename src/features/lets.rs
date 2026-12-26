//! O fragmento `Lets`: `unit` e `let x = t1 in t2` (TAPL, cap. 11).
//!
//! `t ::= unit | let x = t in t`. O `let` é o único nó com binder: liga `x` no
//! corpo (filho 1), não na expressão ligada (filho 0). Como no `Lambda`, as
//! variáveis ficam por conta do serviço de binders do backbone ([`Syntax`]) e as
//! variáveis em si vêm do fragmento `Lambda`.

use std::fmt;

use crate::backbone::machine::{code, Instr};
use crate::backbone::render::latex::ident;
use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::semantics::{Derivation, Eval, Path, Rule, Typed};
use crate::backbone::syntax::binders::{Binder, Syntax};
use crate::backbone::syntax::context::Context;
use crate::backbone::syntax::frontend::{ParseError, TokenStream};
use crate::backbone::syntax::source::Span;

use super::core::TypingDer;
use super::term::FamilyTerm;
use super::types::UnitType;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Lets<T> {
    /// `unit`
    Unit,
    /// `let x = bound in body`
    Let { binder: String, bound: Box<T>, body: Box<T> },
}

pub trait HasLets: FamilyTerm + Syntax {
    fn from_lets(node: Lets<Self>) -> Self;
    fn as_lets(&self) -> Option<&Lets<Self>>;
}

// =============================================================================
// Regras
// =============================================================================

crate::rules! {
    pub enum LetStepRule {
        LetV => "E-LetV" {
            [] => r"\mathsf{let}\ x = v_1\ \mathsf{in}\ t_2 \to [x \mapsto v_1]\, t_2"
        },
        Let => "E-Let" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{let}\ x = t_1\ \mathsf{in}\ t_2 \to \mathsf{let}\ x = t_1'\ \mathsf{in}\ t_2"
        },
    }
}

crate::rules! {
    pub enum LetEvalRule {
        Unit => "E-Unit" { [] => r"\mathsf{unit} \Downarrow \mathsf{unit}" },
        Let => "E-Let" {
            [r"t_1 \Downarrow v_1", r"[x \mapsto v_1]\, t_2 \Downarrow v"]
                => r"\mathsf{let}\ x = t_1\ \mathsf{in}\ t_2 \Downarrow v"
        },
    }
}

crate::rules! {
    pub enum LetTypingRule {
        Unit => "T-Unit" { [] => r"\Gamma \vdash \mathsf{unit} : \mathsf{Unit}" },
        Let => "T-Let" {
            [r"\Gamma \vdash t_1 : T_1", r"\Gamma,\, x{:}T_1 \vdash t_2 : T_2"]
                => r"\Gamma \vdash \mathsf{let}\ x = t_1\ \mathsf{in}\ t_2 : T_2"
        },
    }
}

// =============================================================================
// Binders (para `impl Syntax` de uma linguagem que contenha o fragmento)
// =============================================================================

pub fn children_lets<T>(node: &Lets<T>) -> Vec<&T> {
    match node {
        Lets::Unit => vec![],
        Lets::Let { bound, body, .. } => vec![bound, body],
    }
}

/// O `let` liga o nome no corpo, não na expressão ligada.
pub fn binder_lets<T>(node: &Lets<T>) -> Option<Binder<'_>> {
    match node {
        Lets::Let { binder, .. } => Some(Binder { name: binder, scope: &[1] }),
        Lets::Unit => None,
    }
}

pub fn rebuild_lets<T: HasLets>(node: &Lets<T>, binder: Option<String>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    T::from_lets(match node {
        Lets::Unit => Lets::Unit,
        Lets::Let { binder: old, .. } => Lets::Let {
            binder: binder.unwrap_or_else(|| old.clone()),
            bound: Box::new(kids.next().expect("a let has a bound term")),
            body: Box::new(kids.next().expect("a let has a body")),
        },
    })
}

pub fn same_node_lets<T>(a: &Lets<T>, b: &Lets<T>) -> bool {
    std::mem::discriminant(a) == std::mem::discriminant(b)
}

// =============================================================================
// Semântica estrutural
// =============================================================================

/// Um passo de `node` (call-by-value): reduz a expressão ligada até virar
/// valor, e então substitui. `sub` reduz um subtermo e diz onde.
pub fn step_lets<T: HasLets>(
    node: &Lets<T>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(LetStepRule, T, Path)> {
    let Lets::Let { binder, bound, body } = node else { return None };
    if bound.is_value() {
        return Some((LetStepRule::LetV, body.substitute(binder, bound), vec![]));
    }
    let (inner, mut path) = sub(bound)?;
    path.insert(0, 0);
    let next = T::from_lets(Lets::Let {
        binder: binder.clone(),
        bound: Box::new(inner),
        body: body.clone(),
    });
    Some((LetStepRule::Let, next, path))
}

// =============================================================================
// Semântica natural
// =============================================================================

/// O corpo instanciado não existe no texto: o culpado de um erro nele é o `let`.
pub fn eval_lets<T, R, E>(
    term: &T,
    node: &Lets<T>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasLets,
    R: Rule + From<LetEvalRule>,
{
    match node {
        Lets::Unit => Ok(Derivation::axiom(
            Eval { term: term.clone(), value: term.clone() },
            LetEvalRule::Unit.into(),
        )),
        Lets::Let { binder, bound, body } => {
            let bound = sub(bound).map_err(|e| e.under(0))?;
            let instantiated = body.substitute(binder, &bound.conclusion.value);
            let body = match sub(&instantiated) {
                Ok(derivation) => derivation,
                Err(e) => return Err(Located::at(e.error, vec![])),
            };
            Ok(Derivation::node(
                Eval { term: term.clone(), value: body.conclusion.value.clone() },
                LetEvalRule::Let.into(),
                vec![bound, body],
            ))
        }
    }
}

// =============================================================================
// Tipagem
// =============================================================================

/// `sub` tipa um subtermo num contexto dado: o corpo é tipado em `Γ, x:T1`.
pub fn type_lets<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Lets<T>,
    sub: &mut dyn FnMut(&Context<Ty>, &T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasLets,
    Ty: UnitType,
    R: Rule + From<LetTypingRule>,
{
    let judgement = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Lets::Unit => Ok(Derivation::axiom(judgement(Ty::unit()), LetTypingRule::Unit.into())),
        Lets::Let { binder, bound, body } => {
            let bound = sub(ctx, bound).map_err(|e| e.under(0))?;
            let inner = ctx.extend(binder.clone(), bound.conclusion.ty.clone());
            let body = sub(&inner, body).map_err(|e| e.under(1))?;
            let ty = body.conclusion.ty.clone();
            Ok(Derivation::node(judgement(ty), LetTypingRule::Let.into(), vec![bound, body]))
        }
    }
}

// =============================================================================
// Compilação, impressão, AST
// =============================================================================

/// `let x = b in t` é `(λx. t) b` na máquina: fecha o corpo, avalia a expressão
/// ligada e aplica. `names` é a pilha de nomes ligados.
pub fn compile_lets<T, E>(
    node: &Lets<T>,
    names: &mut Vec<String>,
    sub: &mut dyn FnMut(&T, &mut Vec<String>, &mut Vec<Instr>) -> Result<(), Located<E>>,
    out: &mut Vec<Instr>,
) -> Result<(), Located<E>> {
    match node {
        Lets::Unit => out.push(Instr::Unit),
        Lets::Let { binder, bound, body } => {
            let mut inner = Vec::new();
            names.push(binder.clone());
            let result = sub(body, names, &mut inner);
            names.pop();
            result.map_err(|e| e.under(1))?;
            out.push(Instr::Closure(code(inner)));
            sub(bound, names, out).map_err(|e| e.under(0))?;
            out.push(Instr::Apply);
        }
    }
    Ok(())
}

pub fn fmt_lets<T: FamilyTerm>(node: &Lets<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Lets::Unit => write!(f, "unit"),
        Lets::Let { binder, bound, body } => write!(f, "let {binder} = {bound} in {body}"),
    }
}

pub fn latex_lets<T: FamilyTerm>(node: &Lets<T>) -> String {
    match node {
        Lets::Unit => r"\mathsf{unit}".to_string(),
        Lets::Let { binder, bound, body } => format!(
            r"\mathsf{{let}}\ {} = {}\ \mathsf{{in}}\ {}",
            ident(binder),
            bound.to_latex(),
            body.to_latex(),
        ),
    }
}

pub fn outline_lets<T>(node: &Lets<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Lets::Unit => Outline::leaf("unit"),
        Lets::Let { binder, bound, body } => {
            Outline::new(format!("let {binder}"), vec![sub(bound), sub(body)])
        }
    }
}

// =============================================================================
// Parser
// =============================================================================

pub trait LetsTokens: Copy + Eq {
    const UNIT: Self;
    const LET: Self;
    const IN: Self;
    const EQUALS: Self;
    const IDENT: Self;
}

pub trait LetsNode: Sized {
    fn lets(node: Lets<Self>, start: Span) -> Self;
}

type Grammar<'a, N, K> = &'a dyn Fn(&mut TokenStream<'_, K>) -> Result<N, ParseError<K>>;

/// `unit` ou `let x = t in t`; `None` se o próximo token não é do fragmento.
pub fn parse_lets_atom<N: LetsNode, K: LetsTokens>(
    stream: &mut TokenStream<'_, K>,
    term: Grammar<'_, N, K>,
) -> Option<Result<N, ParseError<K>>> {
    let kind = stream.peek_kind()?;
    if kind == K::UNIT {
        return Some(stream.advance().map(|t| N::lets(Lets::Unit, t.span)));
    }
    if kind != K::LET {
        return None;
    }
    Some((|| {
        let start = stream.advance()?.span;
        let binder = stream.expect(K::IDENT)?.lexeme;
        stream.expect(K::EQUALS)?;
        let bound = term(stream)?;
        stream.expect(K::IN)?;
        let body = term(stream)?;
        Ok(N::lets(Lets::Let { binder, bound: Box::new(bound), body: Box::new(body) }, start))
    })())
}

#[cfg(test)]
mod tests {
    //! `LetT` junta `Lets`, `Bools` e `Lambda<_, Ty>` (só para ter variáveis): as
    //! funções são as do fragmento, sem cópia.

    use super::*;
    use crate::backbone::render::outline::Located;
    use crate::backbone::semantics::Typed;
    use crate::backbone::syntax::frontend::{lex, parse_complete, LexSpec, Words};
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::Scanner;
    use crate::backbone::ToLatex;
    use crate::features::bools::*;
    use crate::features::core::{EvalError, TypeError, ValueRule};
    use crate::features::lambda::*;
    use crate::features::term::Grouped;
    use crate::features::types::BoolType;

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum LetT {
        Lam(Lambda<LetT, Ty>),
        Bool(Bools<LetT>),
        Let(Lets<LetT>),
    }

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum Ty {
        Bool,
        Unit,
        Arrow(Box<Ty>, Box<Ty>),
    }
    impl fmt::Display for Ty {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Ty::Bool => write!(f, "Bool"),
                Ty::Unit => write!(f, "Unit"),
                Ty::Arrow(a, b) => write!(f, "{a}->{b}"),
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
    impl crate::features::types::Subtyping for Ty {}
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

    impl fmt::Display for LetT {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Lam(n) => fmt_lambda(n, f),
                Self::Bool(n) => fmt_bools(n, f),
                Self::Let(n) => fmt_lets(n, f),
            }
        }
    }
    impl ToLatex for LetT {
        fn to_latex(&self) -> String {
            match self {
                Self::Lam(n) => latex_lambda(n),
                Self::Bool(n) => latex_bools(n),
                Self::Let(n) => latex_lets(n),
            }
        }
    }
    impl FamilyTerm for LetT {
        fn is_value(&self) -> bool {
            matches!(
                self,
                Self::Lam(Lambda::Abs { .. })
                    | Self::Bool(Bools::True | Bools::False)
                    | Self::Let(Lets::Unit)
            )
        }
        fn is_atom(&self) -> bool {
            matches!(
                self,
                Self::Lam(Lambda::Var(_))
                    | Self::Bool(Bools::True | Bools::False)
                    | Self::Let(Lets::Unit)
            )
        }
        fn is_open(&self) -> bool {
            matches!(self, Self::Lam(Lambda::Abs { .. }) | Self::Bool(Bools::If(..)) | Self::Let(Lets::Let { .. }))
        }
    }
    impl HasLambda<Ty> for LetT {
        fn from_lambda(node: Lambda<Self, Ty>) -> Self {
            Self::Lam(node)
        }
        fn as_lambda(&self) -> Option<&Lambda<Self, Ty>> {
            match self {
                Self::Lam(n) => Some(n),
                _ => None,
            }
        }
    }
    impl HasBools for LetT {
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
    impl HasLets for LetT {
        fn from_lets(node: Lets<Self>) -> Self {
            Self::Let(node)
        }
        fn as_lets(&self) -> Option<&Lets<Self>> {
            match self {
                Self::Let(n) => Some(n),
                _ => None,
            }
        }
    }
    impl Syntax for LetT {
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
                Self::Let(n) => children_lets(n),
            }
        }
        fn binder(&self) -> Option<Binder<'_>> {
            match self {
                Self::Lam(n) => binder_lambda(n),
                Self::Let(n) => binder_lets(n),
                Self::Bool(_) => None,
            }
        }
        fn rebuild(&self, binder: Option<String>, children: Vec<Self>) -> Self {
            match self {
                Self::Lam(n) => rebuild_lambda(n, binder, children),
                Self::Bool(n) => rebuild_bools(n, children),
                Self::Let(n) => rebuild_lets(n, binder, children),
            }
        }
        fn same_node(&self, other: &Self) -> bool {
            match (self, other) {
                (Self::Lam(a), Self::Lam(b)) => same_node_lambda(a, b),
                (Self::Bool(a), Self::Bool(b)) => same_node_bools(a, b),
                (Self::Let(a), Self::Let(b)) => same_node_lets(a, b),
                _ => false,
            }
        }
    }

    // --- semântica -------------------------------------------------------------

    crate::compose_rules! { enum StepRule { Let(LetStepRule), Lam(ByValueRule), Bool(BoolStepRule) } }
    crate::compose_rules! {
        enum EvalRule { Let(LetEvalRule), Lam(LamEvalRule), Value(ValueRule), Bool(BoolEvalRule) }
    }
    crate::compose_rules! {
        enum TypingRule { Let(LetTypingRule), Lam(LamTypingRule), Bool(BoolTypingRule) }
    }

    fn step(t: &LetT) -> Option<(StepRule, LetT, Path)> {
        let mut sub = |s: &LetT| step(s).map(|(_, next, path)| (next, path));
        match t {
            LetT::Let(n) => step_lets(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            LetT::Bool(n) => step_bools(n, &mut sub).map(|(r, t, p)| (r.into(), t, p)),
            LetT::Lam(n) => step_lambda(n, Strategy::Value { left_first: true }, &mut sub)
                .map(|(s, t, p)| (ByValueRule::of(s).into(), t, p)),
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    enum Failure {
        Lambda(LambdaEvalError<LetT>),
        Core(EvalError<LetT>),
    }
    impl From<LambdaEvalError<LetT>> for Failure {
        fn from(e: LambdaEvalError<LetT>) -> Self {
            Self::Lambda(e)
        }
    }
    impl From<EvalError<LetT>> for Failure {
        fn from(e: EvalError<LetT>) -> Self {
            Self::Core(e)
        }
    }

    type Eval_ = Derivation<Eval<LetT, LetT>, EvalRule>;

    fn eval(t: &LetT) -> Result<Eval_, Located<Failure>> {
        let mut sub = |s: &LetT| eval(s);
        match t {
            LetT::Let(n) => eval_lets(t, n, &mut sub),
            LetT::Bool(n) => eval_bools(t, n, &mut sub),
            LetT::Lam(n) => eval_lambda(t, n, true, &mut sub),
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    enum TFailure {
        Lambda(LambdaTypeError<Ty>),
        Core(TypeError<Ty>),
    }
    impl From<LambdaTypeError<Ty>> for TFailure {
        fn from(e: LambdaTypeError<Ty>) -> Self {
            Self::Lambda(e)
        }
    }
    impl From<TypeError<Ty>> for TFailure {
        fn from(e: TypeError<Ty>) -> Self {
            Self::Core(e)
        }
    }

    type Der = TypingDer<LetT, Ty, TypingRule>;

    fn typ(ctx: &Context<Ty>, t: &LetT) -> Result<Der, Located<TFailure>> {
        match t {
            LetT::Let(n) => type_lets(t, ctx, n, &mut |c, s| typ(c, s)),
            LetT::Bool(n) => {
                type_bools(t, ctx, n, crate::backbone::semantics::Order::LeftToRight, &mut |s| typ(ctx, s))
            }
            LetT::Lam(n) => type_lambda(t, ctx, n, true, &mut |c, s| typ(c, s)),
        }
    }

    fn type_of(source: &str) -> Result<Ty, Located<TFailure>> {
        typ(&Context::empty(), &t(source)).map(|d| d.conclusion.ty)
    }

    // --- parser ----------------------------------------------------------------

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
        Unit,
        Let,
        In,
        Equals,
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
    impl LetsTokens for Tok {
        const UNIT: Self = Tok::Unit;
        const LET: Self = Tok::Let;
        const IN: Self = Tok::In;
        const EQUALS: Self = Tok::Equals;
        const IDENT: Self = Tok::Ident;
    }
    impl Grouped for LetT {
        fn grouped(self, _: usize, _: usize) -> Self {
            self
        }
    }
    impl LambdaNode for LetT {
        fn var(name: String, _: Span) -> Self {
            Self::Lam(Lambda::Var(name))
        }
        /// Sem sintaxe de tipos no brinquedo: o parâmetro é sempre `Bool`.
        fn abs(param: String, body: Self, _: Span) -> Self {
            Self::Lam(Lambda::Abs { param, ann: Ty::Bool, body: Box::new(body) })
        }
        fn app(func: Self, arg: Self) -> Self {
            Self::Lam(Lambda::App { func: Box::new(func), arg: Box::new(arg) })
        }
    }
    impl BoolNode for LetT {
        fn bools(node: Bools<Self>, _: Span) -> Self {
            Self::Bool(node)
        }
    }
    impl LetsNode for LetT {
        fn lets(node: Lets<Self>, _: Span) -> Self {
            Self::Let(node)
        }
    }

    const SPEC: LexSpec<Tok> = LexSpec {
        keywords: &[
            ("true", Tok::True),
            ("false", Tok::False),
            ("if", Tok::If),
            ("then", Tok::Then),
            ("else", Tok::Else),
            ("unit", Tok::Unit),
            ("let", Tok::Let),
            ("in", Tok::In),
        ],
        symbols: &[
            ("λ", Tok::Lambda),
            ("\\", Tok::Lambda),
            (".", Tok::Dot),
            ("(", Tok::LParen),
            (")", Tok::RParen),
            ("=", Tok::Equals),
        ],
        words: Words::Identifier(Tok::Ident),
        ..LexSpec::EMPTY
    };

    type Stream<'a> = TokenStream<'a, Tok>;
    type PErr = ParseError<Tok>;

    const STARTS: [Tok; 8] = [
        Tok::Ident,
        Tok::LParen,
        Tok::Lambda,
        Tok::True,
        Tok::False,
        Tok::If,
        Tok::Unit,
        Tok::Let,
    ];

    fn term(stream: &mut Stream<'_>) -> Result<LetT, PErr> {
        parse_lambda_term(stream, &STARTS, &atom)
    }

    fn atom(stream: &mut Stream<'_>) -> Result<LetT, PErr> {
        if let Some(parsed) = parse_bool_atom(stream, &term) {
            return parsed;
        }
        if let Some(parsed) = parse_lets_atom(stream, &term) {
            return parsed;
        }
        parse_lambda_atom(stream, &term).unwrap_or_else(|| Err(stream.unexpected()))
    }

    fn t(source: &str) -> LetT {
        let lines = LineScanner::scan(source).unwrap();
        let tokens = lex(&SPEC, &lines).unwrap();
        parse_complete(&tokens, term).unwrap()
    }

    // --- testes ------------------------------------------------------------------

    #[test]
    fn let_prints_and_parses_back() {
        for source in ["unit", "let x = true in x", "let x = unit in let y = x in y"] {
            assert_eq!(t(source).to_string(), source);
        }
    }

    #[test]
    fn the_let_binds_in_the_body_only() {
        let free = |s: &str| t(s).free_vars().into_iter().collect::<Vec<_>>();
        assert_eq!(free("let x = y in x z"), ["y", "z"]);
        assert_eq!(free("let x = x in x"), ["x"]);
    }

    #[test]
    fn substitution_into_a_let_avoids_capture() {
        let result = t("let y = true in x").substitute("x", &t("y"));
        assert!(result.alpha_eq(&t("let z = true in y")));
        assert!(!result.alpha_eq(&t("let y = true in y")));
    }

    #[test]
    fn small_step_reduces_the_bound_term_then_substitutes() {
        let mut term = t("let x = if true then false else true in if x then unit else unit");
        let mut rules = Vec::new();
        while let Some((rule, next, _)) = step(&term) {
            rules.push(rule.name());
            term = next;
        }
        // a regra devolvida é a mais externa: a congruência E-Let embrulha o `if`
        assert_eq!(rules, ["E-Let", "E-LetV", "E-IfFalse"]);
        assert_eq!(term, t("unit"));
    }

    #[test]
    fn congruence_records_the_path_to_the_bound_term() {
        let (rule, _, path) = step(&t("let x = if true then false else true in x")).unwrap();
        assert_eq!(rule.name(), "E-Let");
        assert_eq!(path, vec![0]);
    }

    #[test]
    fn big_step_evaluates_the_bound_term_first() {
        let d = eval(&t("let x = if true then false else true in if x then unit else true")).unwrap();
        assert_eq!(d.conclusion.value, t("true"));
        assert_eq!(d.rule.name(), "E-Let");
        assert_eq!(d.premises.len(), 2);
    }

    #[test]
    fn an_error_in_the_instantiated_body_is_blamed_on_the_let() {
        // `if x ...` com x = unit: a condição não é Bool; o corpo instanciado não existe no texto
        let err = eval(&t("let x = unit in if x then true else false")).unwrap_err();
        assert_eq!(err.path, Vec::<usize>::new());
        assert!(matches!(err.error, Failure::Core(EvalError::InvalidCondition { .. })));
    }

    #[test]
    fn unit_has_type_unit_and_let_gives_the_type_of_its_body() {
        assert_eq!(type_of("unit"), Ok(Ty::Unit));
        assert_eq!(type_of("let x = unit in true"), Ok(Ty::Bool));
        assert_eq!(type_of("let x = true in if x then unit else unit"), Ok(Ty::Unit));
    }

    #[test]
    fn the_body_is_typed_in_the_extended_context_and_the_bound_term_is_not() {
        assert_eq!(type_of("let x = unit in x"), Ok(Ty::Unit));
        let err = type_of("let x = x in x").unwrap_err();
        assert_eq!(err.path, vec![0]);
        assert_eq!(
            err.error,
            TFailure::Lambda(LambdaTypeError::UnboundVariable { name: "x".into() })
        );
    }

    #[test]
    fn the_typing_derivation_carries_the_extended_context() {
        let d = typ(&Context::empty(), &t("let x = unit in x")).unwrap();
        let body: &Typed<LetT, Ty> = &d.premises[1].conclusion;
        assert_eq!(body.context.lookup("x"), Some(&Ty::Unit));
        assert!(d.conclusion.context.is_empty());
    }

    #[test]
    fn a_type_error_in_the_body_is_located_under_child_one() {
        let err = type_of("let x = unit in if x then true else false").unwrap_err();
        assert_eq!(err.path, vec![1, 0]);
        assert!(matches!(err.error, TFailure::Core(TypeError::InvalidCondition { .. })));
    }

    #[test]
    fn let_compiles_to_closure_bound_term_apply() {
        let mut out = Vec::new();
        let mut names = Vec::new();
        let LetT::Let(node) = t("let x = true in x") else { unreachable!() };
        compile_lets::<LetT, ()>(&node, &mut names, &mut |child, names, out| {
            match child {
                LetT::Lam(Lambda::Var(_)) => {
                    out.push(Instr::Access(names.len() - 1));
                    Ok(())
                }
                _ => {
                    out.push(Instr::Bool(true));
                    Ok(())
                }
            }
        }, &mut out)
        .unwrap();
        assert_eq!(
            out,
            vec![Instr::Closure(code(vec![Instr::Access(0)])), Instr::Bool(true), Instr::Apply]
        );
        assert!(names.is_empty());
    }

    #[test]
    fn the_fragment_rules_keep_the_book_names() {
        let names: Vec<_> = LetEvalRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(names, ["E-Unit", "E-Let"]);
        let names: Vec<_> = LetStepRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(names, ["E-LetV", "E-Let"]);
    }
}
