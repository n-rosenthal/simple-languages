//! Compilação de `system-f` (e, com ele, de `f-sub`, `f-omega` e `f-sub-omega`) para a
//! linguagem de máquina compartilhada.
//!
//! Os tipos são apagados, e o que sobra do polimorfismo é a *forma* dos termos:
//!
//! ```text
//!   ΛX. t          ⟿   closure { t }                 (uma função do `unit`)
//!   t [T]          ⟿   t; unit; apply
//!   {*S, t} as T   ⟿   t
//!   let {X, x} = t1 in t2   ⟿   closure { t2 }; t1; apply
//!   nil, cons, isnil, head, tail   ⟿   a codificação de Scott (ver [`crate::features::lists`])
//! ```
//!
//! `ΛX. t` continua sendo um valor que não executa o corpo até a instanciação, como na
//! semântica. Termos abertos são rejeitados na compilação.

use std::fmt;

use crate::backbone::machine::{Compile, Instr, Program, Value as MachineValue};
use crate::backbone::render::outline::Located;
use crate::features::bools::{try_compile_bools, Bools};
use crate::features::exist::{compile_exist, Exist};
use crate::features::lambda::{compile_lambda, Lambda, LambdaCompileError};
use crate::features::lists::{compile_lists, Lists};
use crate::features::poly::{compile_poly, Poly};

use super::terms::Term;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CompileError {
    UnboundVariable { name: String },
}

impl fmt::Display for CompileError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => write!(f, "unbound variable `{name}`"),
        }
    }
}

impl std::error::Error for CompileError {}

impl From<LambdaCompileError> for CompileError {
    fn from(error: LambdaCompileError) -> Self {
        let LambdaCompileError::UnboundVariable { name } = error;
        Self::UnboundVariable { name }
    }
}

pub struct SystemFCompiler;

fn go(term: &Term, names: &mut Vec<String>, out: &mut Vec<Instr>) -> Result<(), Located<CompileError>> {
    let mut sub = |child: &Term, names: &mut Vec<String>, out: &mut Vec<Instr>| go(child, names, out);
    match term {
        Term::Bool(node) => try_compile_bools(
            node,
            &mut |child: &Term, out: &mut Vec<Instr>| go(child, names, out),
            out,
        ),
        Term::Lam(node) => compile_lambda(node, true, names, &mut sub, out),
        Term::Poly(node) => compile_poly(node, names, &mut sub, out),
        Term::Exist(node) => compile_exist(node, names, &mut sub, out),
        Term::Lst(node) => compile_lists(node, names, &mut sub, out),
    }
}

impl Compile for SystemFCompiler {
    /// `(λx:Bool. x) [Bool]` trava na semântica e, sem tipos, anda na máquina.
    const WELL_TYPED_ONLY: bool = true;

    type Source = Term;
    type Value = Term;
    type Error = CompileError;

    fn compile(term: &Term) -> Result<Program, CompileError> {
        let mut out = Vec::new();
        go(term, &mut Vec::new(), &mut out).map_err(|located| located.error)?;
        Ok(Program::new(out))
    }

    fn error_path(term: &Term) -> Option<Vec<usize>> {
        go(term, &mut Vec::new(), &mut Vec::new()).err().map(|located| located.path)
    }

    /// Booleanos correspondem a booleanos; uma closure, a uma abstração (de termo ou de tipo) ou
    /// a uma lista (codificada como função); um pacote vale o seu conteúdo.
    fn corresponds(machine: &MachineValue, source: &Term) -> bool {
        match (machine, source) {
            (MachineValue::Bool(b), Term::Bool(Bools::True)) => *b,
            (MachineValue::Bool(b), Term::Bool(Bools::False)) => !*b,
            (
                MachineValue::Closure(_),
                Term::Lam(Lambda::Abs { .. })
                | Term::Poly(Poly::TyAbs { .. })
                | Term::Lst(Lists::Nil { .. } | Lists::Cons { .. }),
            ) => true,
            (_, Term::Exist(Exist::Pack { body, .. })) => Self::corresponds(machine, body),
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backbone::machine::{code, Machine, Vm};
    use crate::backbone::runtime::language::{law_violations};
    use crate::backbone::semantics::BigStep;
    use crate::languages::lambda::f_omega::FOmega;
    use crate::languages::lambda::f_sub::FSub;
    use crate::languages::lambda::f_sub_omega::FSubOmega;
    use crate::languages::lambda::system_f::big_step::SystemFBigStep;
    use crate::languages::lambda::system_f::language::SystemF;
    use crate::languages::lambda::system_f::testing::{parse, WELL_TYPED};

    fn compile(source: &str) -> Result<Program, CompileError> {
        SystemFCompiler::compile(&parse(source))
    }

    fn run(source: &str) -> Option<MachineValue> {
        Vm::execute(&compile(source).unwrap()).value
    }

    #[test]
    fn a_type_abstraction_is_a_function_of_the_unit() {
        // ΛX. λx:X. x  ⟿  closure { closure { access 0 } }
        assert_eq!(
            compile("ΛX. λx:X. x").unwrap(),
            Program::new(vec![Instr::Closure(code(vec![Instr::Closure(code(vec![Instr::Access(0)]))]))])
        );
        // t [T]  ⟿  t; unit; apply      (e o binder da Λ conta nos índices: x é o 0, o Λ é o 1)
        assert_eq!(
            compile("(ΛX. λx:X. x) [Bool]").unwrap().code.to_vec(),
            vec![
                Instr::Closure(code(vec![Instr::Closure(code(vec![Instr::Access(0)]))])),
                Instr::Unit,
                Instr::Apply
            ]
        );
        assert_eq!(compile("λy:Bool. ΛX. y").unwrap().to_string(), "closure\n  closure\n    access 1\n");
    }

    #[test]
    fn a_type_abstraction_does_not_run_its_body_until_instantiated() {
        // o corpo trava (`true false`), mas `ΛX. …` é um valor
        assert!(matches!(run("ΛX. true false"), Some(MachineValue::Closure(_))));
        assert_eq!(run("(ΛX. true false) [Bool]"), None);
    }

    #[test]
    fn polymorphic_programs_compute_the_same_values() {
        assert_eq!(run("(ΛX. λx:X. x) [Bool] true"), Some(MachineValue::Bool(true)));
        assert_eq!(
            run("(ΛA. ΛB. λx:A. λy:B. x) [Bool] [Bool->Bool] false (λb:Bool. b)"),
            Some(MachineValue::Bool(false))
        );
        // a conjunção de Church, com os booleanos de Church como argumentos
        assert_eq!(
            run("(λa:∀X. X->X->X. λb:∀X. X->X->X. ΛX. λt:X. λf:X. a [X] (b [X] t f) f) (ΛX. λt:X. λf:X. t) (ΛX. λt:X. λf:X. f) [Bool] true false"),
            Some(MachineValue::Bool(false))
        );
    }

    #[test]
    fn a_package_is_its_content_and_unpack_binds_the_value() {
        assert_eq!(run("{*Bool, true} as ∃X. X"), Some(MachineValue::Bool(true)));
        assert_eq!(
            compile("let {X, x} = ({*Bool, true} as ∃X. X) in x").unwrap().code.to_vec(),
            vec![Instr::Closure(code(vec![Instr::Access(0)])), Instr::Bool(true), Instr::Apply]
        );
        assert_eq!(
            run("let {X, f} = ({*Bool, λb:Bool. if b then false else true} as ∃X. X->Bool) in f true"),
            Some(MachineValue::Bool(false))
        );
        assert_eq!(
            run("let {X, p} = ({*Bool, true} as ∃X. X) in let {Y, q} = ({*Bool, false} as ∃Y. Y) in p"),
            Some(MachineValue::Bool(true))
        );
    }

    #[test]
    fn lists_run_on_the_machine() {
        let bool_of = |source: &str| run(source);
        let t = Some(MachineValue::Bool(true));
        let f = Some(MachineValue::Bool(false));
        assert_eq!(bool_of("isnil [Bool] nil [Bool]"), t);
        assert_eq!(bool_of("isnil [Bool] (cons [Bool] true nil [Bool])"), f);
        assert_eq!(bool_of("head [Bool] (cons [Bool] true nil [Bool])"), t);
        assert_eq!(bool_of("head [Bool] (tail [Bool] (cons [Bool] true (cons [Bool] false nil [Bool])))"), f);
        assert_eq!(bool_of("isnil [Bool] (tail [Bool] (cons [Bool] true nil [Bool]))"), t);
        // `head` e `tail` de `nil` travam, como na semântica
        assert_eq!(bool_of("head [Bool] nil [Bool]"), None);
        assert_eq!(bool_of("tail [Bool] nil [Bool]"), None);
        // os elementos se avaliam da esquerda para a direita antes do `cons`
        assert_eq!(bool_of("head [Bool] (cons [Bool] ((λb:Bool. b) false) nil [Bool])"), f);
        // listas de listas e de funções
        assert_eq!(
            bool_of("head [Bool] (head [List Bool] (cons [List Bool] (cons [Bool] true nil [Bool]) nil [List Bool]))"),
            t
        );
        assert_eq!(bool_of("(head [Bool->Bool] (cons [Bool->Bool] (λb:Bool. b) nil [Bool->Bool])) true"), t);
        // uma lista é um valor, e a máquina a devolve como closure
        assert!(matches!(run("cons [Bool] true nil [Bool]"), Some(MachineValue::Closure(_))));
    }

    #[test]
    fn open_terms_are_rejected_with_their_position() {
        assert_eq!(compile("λx:Bool. y"), Err(CompileError::UnboundVariable { name: "y".into() }));
        assert_eq!(SystemFCompiler::error_path(&parse("ΛX. λx:X. y")), Some(vec![0, 0]));
        assert_eq!(SystemFCompiler::error_path(&parse("let {X, x} = true in y")), Some(vec![1]));
        assert_eq!(SystemFCompiler::error_path(&parse("cons [Bool] true y")), Some(vec![1]));
    }

    #[test]
    fn compilation_agrees_with_big_step_on_the_well_typed_samples() {
        for source in WELL_TYPED {
            let term = parse(source);
            let expected = SystemFBigStep::value_of(&term).unwrap();
            let machine = Vm::execute(&SystemFCompiler::compile(&term).unwrap()).value.expect(source);
            assert!(SystemFCompiler::corresponds(&machine, &expected), "{source}");
        }
        for language in [
            law_violations::<SystemF>(&parse("(ΛX. λx:X. x) [Bool] true")),
            law_violations::<FSub>(&parse("(ΛX<:Bool. λx:X. x) [Bool] true")),
            law_violations::<FOmega>(&parse("(ΛF::*->*. λx:F Bool. x) [λX::*. X] true")),
            law_violations::<FSubOmega>(&parse("(ΛF<:(λX::*. X->X). λf:F Bool. f true) [λX::*. X->X] (λb:Bool. b)")),
        ] {
            assert!(language.is_empty(), "{language:?}");
        }
    }

    #[test]
    fn erasure_is_only_correct_for_well_typed_terms() {
        // mal tipado: trava na semântica e anda na máquina (aplica a λ ao `unit`)
        let ill_typed = parse("(λx:Bool. x) [Bool]");
        assert!(SystemFBigStep::value_of(&ill_typed).is_err());
        assert!(Vm::execute(&SystemFCompiler::compile(&ill_typed).unwrap()).value.is_some());
        // por isso a lei só se aplica aos bem tipados
        assert!(SystemFCompiler::WELL_TYPED_ONLY);
        assert!(law_violations::<SystemF>(&ill_typed).is_empty());
    }
}
