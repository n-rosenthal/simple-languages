//! As listas (TAPL 11.11) nas quatro linguagens de `system-f`: `List T`, `nil [T]`,
//! `cons [T] h t`, `isnil [T] t`, `head [T] t` e `tail [T] t`.

use crate::backbone::render::outline::TokenClass as C;
use crate::backbone::runtime::language::{law_violations, Language};
use crate::backbone::semantics::{run, BigStep, Typing};
use crate::backbone::ToLatex;
use crate::features::lists::{ListEvalError, ListTypeError};
use crate::languages::lambda::f_omega::FOmega;
use crate::languages::lambda::f_sub::FSub;
use crate::languages::lambda::f_sub_omega::FSubOmega;

use super::big_step::{EvalError, SystemFBigStep};
use super::language::SystemF;
use super::omega::KindError;
use super::small_step::SystemFSmallStep;
use super::terms::Term;
use super::testing::parse;
use super::typing::{FOmegaTyping, FSubOmegaTyping, FSubTyping, SystemFTyping, TypeError};
use super::types::Type;

fn system_f(source: &str) -> Result<Type, TypeError> {
    SystemFTyping::type_of(&parse(source))
}

fn f_sub(source: &str) -> Result<Type, TypeError> {
    FSubTyping::type_of(&parse(source))
}

const LISTS: &[&str] = &[
    "nil [Bool]",
    "cons [Bool] true nil [Bool]",
    "cons [Bool] true (cons [Bool] false nil [Bool])",
    "isnil [Bool] nil [Bool]",
    "head [Bool] (cons [Bool] true nil [Bool])",
    "tail [Bool] (cons [Bool] true nil [Bool])",
    "(ΛX. λx:X. cons [X] x nil [X]) [Bool] true",
    "λl:List (List Bool). head [List Bool] l",
    "λl:List (Bool->Bool). l",
    "cons [Bool->Bool] (λb:Bool. b) nil [Bool->Bool] [Bool]",
];

#[test]
fn list_operations_have_the_tapl_types() {
    assert_eq!(system_f("nil [Bool]").unwrap().to_string(), "List Bool");
    assert_eq!(system_f("cons [Bool] true nil [Bool]").unwrap().to_string(), "List Bool");
    assert_eq!(system_f("isnil [Bool] nil [Bool]").unwrap(), Type::Bool);
    assert_eq!(system_f("head [Bool] (cons [Bool] true nil [Bool])").unwrap(), Type::Bool);
    assert_eq!(system_f("tail [Bool] (cons [Bool] true nil [Bool])").unwrap().to_string(), "List Bool");
    assert_eq!(system_f("λl:List (List Bool). head [List Bool] l").unwrap().to_string(), "List (List Bool)->List Bool");
    // o tipo dos elementos é uma variável de tipo em escopo
    assert_eq!(
        system_f("ΛX. λx:X. cons [X] x nil [X]").unwrap().to_string(),
        "∀X. X->List X"
    );
}

#[test]
fn ill_typed_lists_are_rejected_with_the_right_error() {
    assert!(matches!(
        system_f("cons [Bool] (λb:Bool. b) nil [Bool]"),
        Err(TypeError::List(ListTypeError::ConsHead { .. }))
    ));
    assert!(matches!(
        system_f("cons [Bool] true true"),
        Err(TypeError::List(ListTypeError::ConsTail { .. }))
    ));
    assert!(matches!(
        system_f("head [Bool] true"),
        Err(TypeError::List(ListTypeError::ExpectedList { .. }))
    ));
    // `nil [Bool]` não é uma `List Top` em System F, que não tem subtipos
    assert!(system_f("head [Bool] (nil [Top])").is_err());
    assert!(matches!(system_f("nil [X]"), Err(TypeError::UnboundTypeVariable { .. })));
    assert!(matches!(system_f("λl:List. l"), Err(TypeError::UnboundTypeVariable { .. })));
}

#[test]
fn lists_evaluate_call_by_value() {
    let source = "head [Bool] (tail [Bool] (cons [Bool] true (cons [Bool] false nil [Bool])))";
    assert_eq!(SystemFBigStep::value_of(&parse(source)).unwrap(), parse("false"));
    let trace = run::<SystemFSmallStep>(parse(source));
    assert_eq!(trace.final_state, parse("false"));
    // os elementos se avaliam antes do `cons`, da esquerda para a direita
    let term = parse("cons [Bool] ((λb:Bool. b) true) (cons [Bool] ((λb:Bool. b) false) nil [Bool])");
    let value = run::<SystemFSmallStep>(term).final_state;
    assert_eq!(value, parse("cons [Bool] true (cons [Bool] false nil [Bool])"));
    assert!(value.is_value());
    // uma lista cujos elementos não são valores não é valor
    assert!(!parse("cons [Bool] (if true then true else false) nil [Bool]").is_value());
}

#[test]
fn head_and_tail_of_nil_are_stuck_or_an_error() {
    for (source, expected) in [
        ("head [Bool] nil [Bool]", ListEvalError::HeadOfNil),
        ("tail [Bool] nil [Bool]", ListEvalError::TailOfNil),
    ] {
        let term = parse(source);
        assert!(run::<SystemFSmallStep>(term.clone()).is_stuck(), "{source}");
        assert_eq!(SystemFBigStep::evaluate(&term).unwrap_err(), EvalError::List(expected));
    }
}

#[test]
fn a_type_application_instantiates_the_annotations() {
    let term = parse("(ΛX. λx:X. cons [X] x nil [X]) [Bool] true");
    assert_eq!(SystemFTyping::type_of(&term).unwrap().to_string(), "List Bool");
    assert_eq!(SystemFBigStep::value_of(&term).unwrap(), parse("cons [Bool] true nil [Bool]"));
    // o passo pequeno troca o `X` do `nil [X]` por `Bool`
    let step = run::<SystemFSmallStep>(term).final_state;
    assert_eq!(step.to_string(), "cons [Bool] true nil [Bool]");
}

#[test]
fn lists_are_covariant_only_where_there_is_subtyping() {
    let source = "(λl:List Top. l) (cons [Bool] true nil [Bool])";
    assert!(system_f(source).is_err());
    assert_eq!(f_sub(source).unwrap().to_string(), "List Top");
    assert!(f_sub("(λl:List Bool. l) (cons [Top] true nil [Top])").is_err());
    // sob um limite em Δ: `List X <: List Bool` quando `X <: Bool`
    assert!(f_sub("ΛX<:Bool. λl:List X. (λm:List Bool. m) l").is_ok());
    assert!(f_sub("ΛX<:Bool. λl:List Bool. (λm:List X. m) l").is_err());
    // a cabeça sai com o tipo dos elementos
    assert_eq!(f_sub("ΛX<:Bool. λl:List X. head [X] l").unwrap().to_string(), "∀X<:Bool. List X->X");
    // e `if` junta dois ramos de listas pela subtipagem
    assert_eq!(
        f_sub("if true then nil [Bool] else nil [Top]").unwrap().to_string(),
        "List Top"
    );
}

#[test]
fn list_types_have_kind_star_in_the_higher_kinded_languages() {
    let ty = |source: &str| FOmegaTyping::type_of(&parse(source));
    assert_eq!(ty("ΛF::*->*. λl:List (F Bool). l").unwrap().to_string(), "∀F::*->*. List (F Bool)->List (F Bool)");
    assert!(matches!(
        ty("λl:List (λX::*. X). l"),
        Err(TypeError::IllKinded { error: KindError::Mismatch { .. } })
    ));
    assert!(matches!(
        ty("nil [λX::*. X]"),
        Err(TypeError::IllKinded { error: KindError::Mismatch { .. } })
    ));
    // `List (F Bool)` é `List Bool` por β, e o argumento se compara módulo β
    assert!(ty("(λl:List ((λX::*. X) Bool). l) (cons [Bool] true nil [Bool])").is_ok());
    // F<:ω junta as duas coisas
    let sub = |source: &str| FSubOmegaTyping::type_of(&parse(source));
    assert!(sub("(λl:List (Bool->Bool). l) (cons [Top->Bool] (λb:Top. true) nil [Top->Bool])").is_ok());
    assert!(sub("ΛF<:(λX::*. X->X). λl:List (F Bool). (λm:List (Bool->Bool). m) l").is_ok());
    assert!(sub("λl:List (λX::*. X). l").is_err());
}

#[test]
fn list_names_are_variables_unless_followed_by_a_bracket() {
    assert_eq!(parse("λhead:Bool. head"), Term::lambda("head", Type::Bool, Term::variable("head")));
    assert_eq!(parse("λcons:Bool. cons").to_string(), "λcons:Bool. cons");
    // `List` sozinho é só um nome de tipo: uma variável de tipo, aqui sem escopo
    assert!(matches!(system_f("λl:List. l"), Err(TypeError::UnboundTypeVariable { .. })));
    assert_eq!(parse("λl:List Bool. l"), Term::lambda("l", Type::list(Type::Bool), Term::variable("l")));
}

#[test]
fn list_types_print_with_the_right_parentheses() {
    let list = |t| Type::list(t);
    assert_eq!(list(Type::Bool).to_string(), "List Bool");
    assert_eq!(list(list(Type::Bool)).to_string(), "List (List Bool)");
    assert_eq!(list(Type::arrow(Type::Bool, Type::Bool)).to_string(), "List (Bool->Bool)");
    assert_eq!(Type::arrow(list(Type::Bool), Type::Bool).to_string(), "List Bool->Bool");
    assert_eq!(Type::app(Type::named("F"), list(Type::Bool)).to_string(), "F (List Bool)");
    assert_eq!(list(Type::Bool).to_latex(), r"\mathsf{List}\ \mathsf{Bool}");
    for source in ["λl:List (List Bool). l", "λl:List (Bool->Bool)->Bool. l", "λl:F (List Bool). l"] {
        let t = parse(source);
        assert_eq!(parse(&t.to_string()), t, "{source}");
    }
}

#[test]
fn printing_round_trips_and_the_laws_hold_in_every_language() {
    for source in LISTS {
        let term = parse(source);
        assert_eq!(parse(&term.to_string()), term, "{source}");
        assert!(law_violations::<SystemF>(&term).is_empty(), "{source}");
        assert!(law_violations::<FSub>(&term).is_empty(), "{source}");
        assert!(law_violations::<FOmega>(&term).is_empty(), "{source}");
        assert!(law_violations::<FSubOmega>(&term).is_empty(), "{source}");
    }
}

#[test]
fn a_list_operation_is_an_atom_of_its_operands() {
    // `nil [T]` é um átomo; os operandos de `cons` são átomos e o resto é aplicação ou `[T]`
    assert_eq!(
        parse("f nil [Bool] true"),
        Term::app(Term::app(Term::variable("f"), Term::nil(Type::Bool)), Term::boolean(true))
    );
    assert_eq!(
        parse("cons [Bool] true nil [Bool] [X]"),
        Term::ty_app(Term::cons(Type::Bool, Term::boolean(true), Term::nil(Type::Bool)), Type::named("X"))
    );
    assert_eq!(
        parse("cons [Bool] (f [Bool]) nil [Bool]").to_string(),
        "cons [Bool] (f [Bool]) nil [Bool]"
    );
    assert!(SystemF::parse("cons [Bool] true").is_err());
    assert!(SystemF::parse("head [Bool]").is_err());
}

#[test]
fn highlights_a_list_operation_as_a_keyword() {
    let source = "cons [Bool] true nil [Bool]";
    let highlights = SystemF::highlights(source).expect("highlights");
    let text = |h: &crate::backbone::render::outline::Highlight| {
        source.chars().skip(h.span.start).take(h.span.end - h.span.start).collect::<String>()
    };
    let class_of = |lexeme: &str, nth: usize| highlights.iter().filter(|h| text(h) == lexeme).nth(nth).map(|h| h.class);
    assert_eq!(class_of("cons", 0), Some(C::Keyword));
    assert_eq!(class_of("nil", 0), Some(C::Keyword));
    assert_eq!(class_of("Bool", 0), Some(C::Type));
    assert_eq!(class_of("true", 0), Some(C::Literal));
    // e os spans acompanham o `outline`: `cons` cobre os dois operandos
    let tree = SystemF::spans(source).expect("spans");
    assert_eq!(tree.children.len(), 2);
    assert_eq!(tree.span.end, source.chars().count());
}
