//! As linguagens disponíveis para o CLI, o REPL e a página web, organizadas
//! por família e eixos de variação.

use crate::backbone::runtime::driver::Runner;
use crate::backbone::runtime::interpreter::Interpreter;
use crate::backbone::runtime::language::AxisValue;

use crate::languages::arith::{
    Arith, ArithExtensions, ArithExtensionsMixed, ArithExtensionsRtl, TypedArith, UntypedArith,
};
use crate::languages::lambda::untyped::{
    LambdaName as LambdaCallByName, LambdaNormal as LambdaNormalOrder,
    LambdaRtl as LambdaCallByValueRtl, LambdaValue as LambdaCallByValue,
};
use crate::languages::lambda::nameless::{NamelessTermsName, NamelessTermsNormal, NamelessTermsValue};
use crate::languages::lambda::stlc_ext::ext_language::{StlcExtRunner, StlcExtSession};
use crate::languages::lambda::stlc::{Stlc, StlcRtl};
use crate::languages::lambda::system_f::SystemF;

type MakeRunner = fn() -> Box<dyn Runner>;
type MakeSession = fn() -> Box<dyn Interpreter>;

fn runner<L: crate::backbone::runtime::language::Language + 'static>() -> Box<dyn Runner> {
    Box::new(crate::backbone::runtime::driver::Dispatch::<L>::new())
}

fn session_of<L: crate::backbone::runtime::language::Language + 'static>() -> Box<dyn Interpreter> {
    Box::new(crate::backbone::runtime::interpreter::Session::<L>::new())
}

pub struct LanguageEntry {
    pub name: &'static str,
    pub family: &'static str,
    pub family_title: &'static str,
    pub description: &'static str,
    pub axes: &'static [AxisValue],
    make_runner: MakeRunner,
    make_session: MakeSession,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FamilyGroup {
    pub id: &'static str,
    pub title: &'static str,
    pub variants: Vec<&'static str>,
}

const fn entry<L: crate::backbone::runtime::language::Language + 'static>() -> LanguageEntry {
    LanguageEntry {
        name: L::NAME,
        family: L::FAMILY,
        family_title: L::FAMILY_TITLE,
        description: L::DESCRIPTION,
        axes: L::AXES,
        make_runner: runner::<L>,
        make_session: session_of::<L>,
    }
}

fn stlc_ext_runner() -> Box<dyn Runner> {
    Box::new(StlcExtRunner)
}

fn stlc_ext_session() -> Box<dyn Interpreter> {
    Box::new(StlcExtSession::default())
}

const ENTRIES: &[LanguageEntry] = &[
    // Família: arith
    entry::<Arith>(),
    entry::<UntypedArith>(),
    entry::<TypedArith>(),
    entry::<ArithExtensions>(),
    entry::<ArithExtensionsRtl>(),
    entry::<ArithExtensionsMixed>(),
    // Família: lambda (named)
    entry::<LambdaCallByValue>(),
    entry::<LambdaCallByValueRtl>(),
    entry::<LambdaCallByName>(),
    entry::<LambdaNormalOrder>(),
    // Família: stlc
    entry::<Stlc>(),
    entry::<StlcRtl>(),
    entry::<SystemF>(),
    LanguageEntry {
        name: "stlc-ext",
        family: "lambda",
        family_title: "Simply Typed Lambda Calculus",
        description: "simply typed lambda calculus with unit, let, pairs, records, variants, refs, exceptions and subtyping",
        axes: crate::languages::lambda::stlc_ext::ext_language::StlcExt::axes(),
        make_runner: stlc_ext_runner,
        make_session: stlc_ext_session,
    },
    // Família: lambda (De Bruijn)
    entry::<NamelessTermsValue>(),
    entry::<NamelessTermsName>(),
    entry::<NamelessTermsNormal>(),
];

pub fn names() -> Vec<&'static str> {
    ENTRIES.iter().map(|e| e.name).collect()
}

pub fn families() -> Vec<FamilyGroup> {
    let mut groups: Vec<FamilyGroup> = Vec::new();
    for item in ENTRIES {
        if let Some(group) = groups.iter_mut().find(|g| g.id == item.family) {
            group.variants.push(item.name);
        } else {
            groups.push(FamilyGroup {
                id: item.family,
                title: item.family_title,
                variants: vec![item.name],
            });
        }
    }
    groups
}

pub fn siblings(name: &str) -> Vec<&'static str> {
    let Some(current) = ENTRIES.iter().find(|e| e.name.eq_ignore_ascii_case(name)) else {
        return Vec::new();
    };
    ENTRIES
        .iter()
        .filter(|e| e.family == current.family)
        .map(|e| e.name)
        .collect()
}

pub fn all() -> Vec<Box<dyn Runner>> {
    ENTRIES.iter().map(|e| (e.make_runner)()).collect()
}

pub fn find(name: &str) -> Option<Box<dyn Runner>> {
    ENTRIES
        .iter()
        .find(|e| e.name.eq_ignore_ascii_case(name))
        .map(|e| (e.make_runner)())
}

pub fn report(name: &str, source: &str) -> Option<String> {
    find(name).map(|runner| runner.report(source))
}

pub fn session(name: &str) -> Option<Box<dyn Interpreter>> {
    ENTRIES
        .iter()
        .find(|e| e.name.eq_ignore_ascii_case(name))
        .map(|e| (e.make_session)())
}
