//! As linguagens disponíveis para o CLI, o REPL e a página web, organizadas
//! por família e eixos de variação.

use crate::common::driver::{Dispatch, Runner};
use crate::common::interpreter::{Interpreter, Session};
use crate::common::language::{AxisValue, Language};

use crate::arith::{
    Arith, ArithExtensions, ArithExtensionsMixed, ArithExtensionsRtl, TypedArith, UntypedArith,
};
use crate::lambda::{
    LambdaName as LambdaCallByName, LambdaNormal as LambdaNormalOrder,
    LambdaRtl as LambdaCallByValueRtl, LambdaValue as LambdaCallByValue,
};
use crate::nameless_terms::{NamelessTermsValue, NamelessTermsName, NamelessTermsNormal};
use crate::stlc::{Stlc, StlcRtl};

type MakeRunner = fn() -> Box<dyn Runner>;
type MakeSession = fn() -> Box<dyn Interpreter>;

fn runner<L: Language + 'static>() -> Box<dyn Runner> {
    Box::new(Dispatch::<L>::new())
}

fn session_of<L: Language + 'static>() -> Box<dyn Interpreter> {
    Box::new(Session::<L>::new())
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

const fn entry<L: Language + 'static>() -> LanguageEntry {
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
    // Família: lambda (De Bruijn)
    entry::<NamelessTermsValue>(),
    entry::<NamelessTermsName>(),
    entry::<NamelessTermsNormal>(),
];

/// Os nomes das linguagens, na ordem de registo.
pub fn names() -> Vec<&'static str> {
    ENTRIES.iter().map(|e| e.name).collect()
}

/// As famílias registadas, agrupando as respetivas variantes pela ordem de registo.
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

/// As variantes pertencentes à mesma família da linguagem `name`.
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn families_group_variants_without_duplicates() {
        let fams = families();
        let ids: Vec<_> = fams.iter().map(|f| f.id).collect();
        assert_eq!(ids, vec!["arith", "lambda", "stlc"]);
        assert!(siblings("lambda").contains(&"lambda-normal"));
        assert_eq!(siblings("stlc"), vec!["stlc", "stlc-rtl"]);
    }

    #[test]
    fn runners_and_sessions_match_names() {
        for name in names() {
            assert!(find(name).is_some(), "missing runner for {name}");
            assert!(session(name).is_some(), "missing session for {name}");
        }
    }
}
