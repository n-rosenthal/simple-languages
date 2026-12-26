//! O fragmento dos booleanos (TAPL, caps. 3 e 8): `true`, `false` e `if`.
//!
//! `Bools<T>` é o nó, genérico sobre o termo final `T`; as funções abaixo são
//! as semânticas do fragmento. Cada uma recebe a recursão (`sub`) de quem a
//! chama, de modo que servem a qualquer linguagem que contenha `Bools`.

use std::fmt;

use crate::backbone::machine::{code, Instr};
use crate::backbone::render::latex::ToLatex;
use crate::backbone::render::outline::{Located, Outline};
use crate::backbone::syntax::context::Context;
use crate::backbone::semantics::{Derivation, Eval, Order, Path, Rule, Typed};
use crate::backbone::syntax::frontend::{ParseError, TokenStream};
use crate::backbone::syntax::source::Span;

use super::core::{EvalError, TypeError, TypingDer, ValueRule};
use super::term::FamilyTerm;
use super::types::BoolType;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Bools<T> {
    True,
    False,
    If(Box<T>, Box<T>, Box<T>),
}

/// O termo da linguagem contém `Bools`.
pub trait HasBools: FamilyTerm {
    fn from_bools(node: Bools<Self>) -> Self;
    fn as_bools(&self) -> Option<&Bools<Self>>;
}

// =============================================================================
// Regras
// =============================================================================

crate::rules! {
    pub enum BoolStepRule {
        IfTrue => "E-IfTrue" {
            [] => r"\mathsf{if}\ \mathsf{true}\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to t_2"
        },
        IfFalse => "E-IfFalse" {
            [] => r"\mathsf{if}\ \mathsf{false}\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to t_3"
        },
        If => "E-If" {
            [r"t_1 \to t_1'"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \to \mathsf{if}\ t_1'\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3"
        },
    }
}

crate::rules! {
    pub enum BoolEvalRule {
        IfTrue => "B-IfTrue" {
            [r"t_1 \Downarrow \mathsf{true}", r"t_2 \Downarrow v_2"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \Downarrow v_2"
        },
        IfFalse => "B-IfFalse" {
            [r"t_1 \Downarrow \mathsf{false}", r"t_3 \Downarrow v_3"]
                => r"\mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 \Downarrow v_3"
        },
    }
}

crate::rules! {
    pub enum BoolTypingRule {
        True => "T-True" { [] => r"\vdash \mathsf{true} : \mathsf{Bool}" },
        False => "T-False" { [] => r"\vdash \mathsf{false} : \mathsf{Bool}" },
        If => "T-If" {
            [r"\vdash t_1 : \mathsf{Bool}", r"\vdash t_2 : T", r"\vdash t_3 : T"]
                => r"\vdash \mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3 : T"
        },
    }
}

// =============================================================================
// Binders (para `impl Syntax` de uma linguagem que contenha o fragmento)
// =============================================================================

pub fn children_bools<T>(node: &Bools<T>) -> Vec<&T> {
    match node {
        Bools::True | Bools::False => vec![],
        Bools::If(c, t, e) => vec![c, t, e],
    }
}

pub fn rebuild_bools<T: HasBools>(node: &Bools<T>, children: Vec<T>) -> T {
    let mut kids = children.into_iter();
    T::from_bools(match node {
        Bools::True => Bools::True,
        Bools::False => Bools::False,
        Bools::If(..) => Bools::If(
            Box::new(kids.next().expect("an if has a condition")),
            Box::new(kids.next().expect("an if has a then branch")),
            Box::new(kids.next().expect("an if has an else branch")),
        ),
    })
}

pub fn same_node_bools<T>(a: &Bools<T>, b: &Bools<T>) -> bool {
    std::mem::discriminant(a) == std::mem::discriminant(b)
}

// =============================================================================
// Semântica estrutural
// =============================================================================

/// Um passo de `node`. `sub` reduz um subtermo e diz onde; devolve a regra, o
/// termo seguinte e o caminho do redex.
pub fn step_bools<T: HasBools>(
    node: &Bools<T>,
    sub: &mut dyn FnMut(&T) -> Option<(T, Path)>,
) -> Option<(BoolStepRule, T, Path)> {
    let Bools::If(condition, then_branch, else_branch) = node else { return None };
    match condition.as_bools() {
        Some(Bools::True) => Some((BoolStepRule::IfTrue, (**then_branch).clone(), vec![])),
        Some(Bools::False) => Some((BoolStepRule::IfFalse, (**else_branch).clone(), vec![])),
        _ => {
            let (inner, mut path) = sub(condition)?;
            path.insert(0, 0);
            let next = T::from_bools(Bools::If(Box::new(inner), then_branch.clone(), else_branch.clone()));
            Some((BoolStepRule::If, next, path))
        }
    }
}

// =============================================================================
// Semântica natural
// =============================================================================

pub fn eval_bools<T, R, E>(
    term: &T,
    node: &Bools<T>,
    sub: &mut dyn FnMut(&T) -> Result<Derivation<Eval<T, T>, R>, Located<E>>,
) -> Result<Derivation<Eval<T, T>, R>, Located<E>>
where
    T: HasBools,
    R: Rule + From<BoolEvalRule> + From<ValueRule>,
    E: From<EvalError<T>>,
{
    match node {
        Bools::True | Bools::False => Ok(Derivation::axiom(
            Eval { term: term.clone(), value: term.clone() },
            ValueRule::Value.into(),
        )),
        Bools::If(condition, then_branch, else_branch) => {
            let condition = sub(condition).map_err(|e| e.under(0))?;
            let (rule, branch, index) = match condition.conclusion.value.as_bools() {
                Some(Bools::True) => (BoolEvalRule::IfTrue, then_branch, 1),
                Some(Bools::False) => (BoolEvalRule::IfFalse, else_branch, 2),
                _ => {
                    let found = condition.conclusion.value.clone();
                    return Err(Located::at(EvalError::InvalidCondition { found }.into(), vec![0]));
                }
            };
            let branch = sub(branch).map_err(|e| e.under(index))?;
            let value = branch.conclusion.value.clone();
            Ok(Derivation::node(
                Eval { term: term.clone(), value },
                rule.into(),
                vec![condition, branch],
            ))
        }
    }
}

// =============================================================================
// Tipagem
// =============================================================================

/// `order` é a ordem em que os três filhos do `if` são examinados.
pub fn type_bools<T, Ty, R, E>(
    term: &T,
    ctx: &Context<Ty>,
    node: &Bools<T>,
    order: Order,
    sub: &mut dyn FnMut(&T) -> Result<TypingDer<T, Ty, R>, Located<E>>,
) -> Result<TypingDer<T, Ty, R>, Located<E>>
where
    T: HasBools,
    Ty: BoolType,
    R: Rule + From<BoolTypingRule>,
    E: From<TypeError<Ty>>,
{
    let closed = |ty| Typed::new(ctx.clone(), term.clone(), ty);
    match node {
        Bools::True => Ok(Derivation::axiom(closed(Ty::bool()), BoolTypingRule::True.into())),
        Bools::False => Ok(Derivation::axiom(closed(Ty::bool()), BoolTypingRule::False.into())),
        Bools::If(condition, then_branch, else_branch) => {
            let children = [&**condition, &**then_branch, &**else_branch];
            let mut slots: [Option<TypingDer<T, Ty, R>>; 3] = [None, None, None];

            for i in order.visit(3) {
                let derivation = sub(children[i]).map_err(|e| e.under(i))?;
                if i == 0 && !derivation.conclusion.ty.is_subtype_of(&Ty::bool()) {
                    return Err(Located::at(
TypeError::InvalidCondition { found: derivation.conclusion.ty }.into(),
                        vec![0],
                    ));
                }
                slots[i] = Some(derivation);
            }

            let [Some(condition), Some(then_branch), Some(else_branch)] = slots else {
                unreachable!("every child was visited")
            };

            let Some(ty) = Ty::join(&then_branch.conclusion.ty, &else_branch.conclusion.ty) else {
                return Err(Located::at(
TypeError::BranchTypeMismatch {
                        then_type: then_branch.conclusion.ty,
                        else_type: else_branch.conclusion.ty,
                    }.into(),
                    vec![2],
                ));
            };
            Ok(Derivation::node(
                closed(ty),
                BoolTypingRule::If.into(),
                vec![condition, then_branch, else_branch],
            ))
        }
    }
}

// =============================================================================
// Compilação, impressão, AST
// =============================================================================

pub fn compile_bools<T>(
    node: &Bools<T>,
    sub: &mut dyn FnMut(&T, &mut Vec<Instr>),
    out: &mut Vec<Instr>,
) {
    let result = try_compile_bools::<T, std::convert::Infallible>(
        node,
        &mut |term, out| {
            sub(term, out);
            Ok(())
        },
        out,
    );
    if let Err(never) = result {
        match never.error {}
    }
}

/// `compile_bools` para uma linguagem em que compilar um subtermo pode falhar
/// (uma variável livre, por exemplo): o erro do filho `i` sobe com `.under(i)`.
pub fn try_compile_bools<T, E>(
    node: &Bools<T>,
    sub: &mut dyn FnMut(&T, &mut Vec<Instr>) -> Result<(), Located<E>>,
    out: &mut Vec<Instr>,
) -> Result<(), Located<E>> {
    match node {
        Bools::True => out.push(Instr::Bool(true)),
        Bools::False => out.push(Instr::Bool(false)),
        Bools::If(condition, then_branch, else_branch) => {
            sub(condition, out).map_err(|e| e.under(0))?;
            let (mut then_code, mut else_code) = (Vec::new(), Vec::new());
            sub(then_branch, &mut then_code).map_err(|e| e.under(1))?;
            sub(else_branch, &mut else_code).map_err(|e| e.under(2))?;
            out.push(Instr::Branch(code(then_code), code(else_code)));
        }
    }
    Ok(())
}

pub fn fmt_bools<T: FamilyTerm>(node: &Bools<T>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match node {
        Bools::True => write!(f, "true"),
        Bools::False => write!(f, "false"),
        Bools::If(c, t, e) => write!(f, "if {c} then {t} else {e}"),
    }
}

pub fn latex_bools<T: FamilyTerm>(node: &Bools<T>) -> String {
    match node {
        Bools::True => r"\mathsf{true}".to_string(),
        Bools::False => r"\mathsf{false}".to_string(),
        Bools::If(c, t, e) => format!(
            r"\mathsf{{if}}\ {}\ \mathsf{{then}}\ {}\ \mathsf{{else}}\ {}",
            c.to_latex(),
            t.to_latex(),
            e.to_latex(),
        ),
    }
}

pub fn outline_bools<T>(node: &Bools<T>, sub: &dyn Fn(&T) -> Outline) -> Outline {
    match node {
        Bools::True => Outline::leaf("true"),
        Bools::False => Outline::leaf("false"),
        Bools::If(c, t, e) => Outline::new("if", vec![sub(c), sub(t), sub(e)]),
    }
}

// =============================================================================
// Parser
// =============================================================================

/// Os tokens que o fragmento reconhece.
pub trait BoolTokens: Copy + Eq {
    const TRUE: Self;
    const FALSE: Self;
    const IF: Self;
    const THEN: Self;
    const ELSE: Self;
}

/// O nó que o parser constrói: o termo, ou a árvore de spans. `start` é o span
/// do primeiro token da construção; um nó composto vai dele ao fim do último
/// filho.
pub trait BoolNode: Sized {
    fn bools(node: Bools<Self>, start: Span) -> Self;
}

type Grammar<'a, N, K> = &'a dyn Fn(&mut TokenStream<'_, K>) -> Result<N, ParseError<K>>;

/// `true`, `false` ou `if`; `None` se o próximo token não é do fragmento.
pub fn parse_bool_atom<N: BoolNode, K: BoolTokens>(
    stream: &mut TokenStream<'_, K>,
    term: Grammar<'_, N, K>,
) -> Option<Result<N, ParseError<K>>> {
    let kind = stream.peek_kind()?;
    if kind == K::TRUE || kind == K::FALSE {
        return Some(stream.advance().map(|t| N::bools(if kind == K::TRUE { Bools::True } else { Bools::False }, t.span)));
    }
    if kind != K::IF {
        return None;
    }
    Some((|| {
        let start = stream.advance()?.span;
        let condition = term(stream)?;
        stream.expect(K::THEN)?;
        let then_branch = term(stream)?;
        stream.expect(K::ELSE)?;
        let else_branch = term(stream)?;
        Ok(N::bools(Bools::If(Box::new(condition), Box::new(then_branch), Box::new(else_branch)), start))
    })())
}

#[cfg(test)]
mod tests {
    //! Uma linguagem de brinquedo, `BoolTerm`, que só contém `Bools`: tudo o
    //! que ela escreve é despacho para o fragmento.

    use super::*;
    use crate::backbone::semantics::{BigStep, EvalDerivation, Step, Transition, Typing};
    use crate::backbone::syntax::frontend::{delimited, lex, parse_complete, LexSpec, Words};
    use crate::backbone::syntax::source::LineScanner;
    use crate::backbone::Scanner;

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum BoolTerm {
        Bool(Bools<BoolTerm>),
    }

    impl fmt::Display for BoolTerm {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            let Self::Bool(n) = self;
            fmt_bools(n, f)
        }
    }
    impl ToLatex for BoolTerm {
        fn to_latex(&self) -> String {
            let Self::Bool(n) = self;
            latex_bools(n)
        }
    }
    impl FamilyTerm for BoolTerm {
        fn is_value(&self) -> bool {
            matches!(self, Self::Bool(Bools::True | Bools::False))
        }
        fn is_atom(&self) -> bool {
            self.is_value()
        }
    }
    impl HasBools for BoolTerm {
        fn from_bools(node: Bools<Self>) -> Self {
            Self::Bool(node)
        }
        fn as_bools(&self) -> Option<&Bools<Self>> {
            let Self::Bool(n) = self;
            Some(n)
        }
    }
    impl BoolNode for BoolTerm {
        fn bools(node: Bools<Self>, _: Span) -> Self {
            Self::Bool(node)
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    enum Tok {
        True,
        False,
        If,
        Then,
        Else,
        LParen,
        RParen,
    }
    impl BoolTokens for Tok {
        const TRUE: Self = Tok::True;
        const FALSE: Self = Tok::False;
        const IF: Self = Tok::If;
        const THEN: Self = Tok::Then;
        const ELSE: Self = Tok::Else;
    }

    const SPEC: LexSpec<Tok> = LexSpec {
        keywords: &[
            ("true", Tok::True),
            ("false", Tok::False),
            ("if", Tok::If),
            ("then", Tok::Then),
            ("else", Tok::Else),
        ],
        symbols: &[("(", Tok::LParen), (")", Tok::RParen)],
        words: Words::Reject("no variables"),
        ..LexSpec::EMPTY
    };

    type Stream<'a> = TokenStream<'a, Tok>;
    type PErr = ParseError<Tok>;

    fn term(stream: &mut Stream<'_>) -> Result<BoolTerm, PErr> {
        if let Some(parsed) = parse_bool_atom(stream, &term) {
            return parsed;
        }
        match stream.peek_kind() {
            Some(Tok::LParen) => delimited(stream, Tok::LParen, Tok::RParen, term),
            _ => Err(stream.unexpected()),
        }
    }

    fn parse(source: &str) -> Result<BoolTerm, String> {
        let lines = LineScanner::scan(source).map_err(|e| format!("{e:?}"))?;
        let tokens = lex(&SPEC, &lines).map_err(|e| format!("{e:?}"))?;
        parse_complete(&tokens, term).map_err(|e| format!("{e:?}"))
    }

    crate::compose_rules! { enum EvalRule { Value(ValueRule), Bool(BoolEvalRule) } }

    struct Small;
    impl Step for Small {
        type State = BoolTerm;
        type Rule = BoolStepRule;
        fn is_final(t: &BoolTerm) -> bool {
            t.is_value()
        }
        fn step(t: &BoolTerm) -> Option<Transition<BoolStepRule, BoolTerm>> {
            fn reduce(t: &BoolTerm) -> Option<(BoolStepRule, BoolTerm, Path)> {
                let BoolTerm::Bool(n) = t;
                step_bools(n, &mut |s| reduce(s).map(|(_, t, p)| (t, p)))
            }
            let (rule, next, path) = reduce(t)?;
            Some(Transition::new(rule, t.clone(), next).at(path))
        }
    }

    struct Big;
    impl BigStep for Big {
        type Term = BoolTerm;
        type Value = BoolTerm;
        type Rule = EvalRule;
        type Error = EvalError<BoolTerm>;
        fn evaluate(t: &BoolTerm) -> Result<EvalDerivation<Self>, Self::Error> {
            let BoolTerm::Bool(n) = t;
            eval_bools(t, n, &mut |s| Self::evaluate(s).map_err(|e| Located::at(e, Vec::new())))
                .map_err(|l| l.error)
        }
    }

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum Ty {
        Bool,
    }
    impl fmt::Display for Ty {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "Bool")
        }
    }
    impl crate::features::types::Subtyping for Ty {}
    impl BoolType for Ty {
        fn bool() -> Self {
            Ty::Bool
        }
    }

    struct Typ;
    impl Typ {
        fn locate(t: &BoolTerm) -> Result<TypingDer<BoolTerm, Ty, BoolTypingRule>, Located<TypeError<Ty>>> {
            let BoolTerm::Bool(n) = t;
            type_bools(t, &Context::empty(), n, Order::LeftToRight, &mut |s| Self::locate(s))
        }
    }
    impl Typing for Typ {
        type Term = BoolTerm;
        type Type = Ty;
        type Rule = BoolTypingRule;
        type Error = TypeError<Ty>;
        fn check(t: &BoolTerm) -> Result<TypingDer<BoolTerm, Ty, BoolTypingRule>, Self::Error> {
            Self::locate(t).map_err(|located| located.error)
        }
    }

    #[test]
    fn if_true_steps_with_e_if_true() {
        let t = parse("if true then false else true").unwrap();
        let step = Small::step(&t).expect("steps");
        assert_eq!(step.rule.name(), "E-IfTrue");
        assert_eq!(step.to, parse("false").unwrap());
    }

    #[test]
    fn congruence_records_the_redex_path() {
        let t = parse("if (if true then false else true) then true else false").unwrap();
        let step = Small::step(&t).expect("steps");
        assert_eq!(step.rule.name(), "E-If");
        assert_eq!(step.redex, Some(vec![0]));
    }

    #[test]
    fn big_step_gives_false_by_b_if_true_over_two_values() {
        let d = Big::evaluate(&parse("if true then false else true").unwrap()).unwrap();
        assert_eq!(d.conclusion.value, parse("false").unwrap());
        assert_eq!(d.rule.name(), "B-IfTrue");
        let premises: Vec<_> = d.premises.iter().map(|p| p.rule.name()).collect();
        assert_eq!(premises, ["B-Value", "B-Value"]);
    }

    #[test]
    fn the_type_is_bool_and_prints_like_the_language() {
        let t = parse("if true then false else true").unwrap();
        assert_eq!(Typ::type_of(&t).unwrap(), Ty::Bool);
        assert_eq!(t.to_string(), "if true then false else true");
    }

    #[test]
    fn an_if_without_else_is_a_parse_error() {
        assert!(parse("if true then false").is_err());
    }

    #[test]
    fn the_fragment_has_all_its_rules_in_the_book_order() {
        let names: Vec<_> = EvalRule::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(names, ["B-Value", "B-IfTrue", "B-IfFalse"]);
    }
}
