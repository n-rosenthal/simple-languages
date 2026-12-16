from pathlib import Path
import re


def read(path: str) -> str:
    return Path(path).read_text(encoding="utf-8")


def write(path: str, content: str) -> None:
    Path(path).write_text(content, encoding="utf-8")
    print(f"updated {path}")


def insert_import(src: str, item: str) -> str:
    if item in src:
        return src
    lines = src.splitlines(keepends=True)
    idx = 0
    while idx < len(lines) and (
        lines[idx].startswith("//!")
        or lines[idx].startswith("#![")
        or lines[idx].strip() == ""
    ):
        idx += 1
    lines.insert(idx, f"use {item};\n")
    return "".join(lines)


def replace_fn_block(src: str, signature_prefix: str, replacement: str) -> str:
    start = src.find(signature_prefix)
    assert start != -1, f"assinatura não encontrada: {signature_prefix}"
    brace_start = src.find("{", start)
    assert brace_start != -1, f"bloco não encontrado para: {signature_prefix}"
    depth = 0
    end = brace_start
    while end < len(src):
        ch = src[end]
        if ch == "{":
            depth += 1
        elif ch == "}":
            depth -= 1
            if depth == 0:
                end += 1
                break
        end += 1
    assert depth == 0, f"chaves desbalanceadas em: {signature_prefix}"
    return src[:start] + replacement + src[end:]


# 1. src/common/language.rs
path = "src/common/language.rs"
src = read(path)
if "pub struct AxisValue" not in src:
    axis_def = """/// Coordenada de uma variante num eixo de variação da família
/// (ex.: `domain = "natural"`, `strategy = "call-by-value"`, `order = "rtl"`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AxisValue {
    pub axis: &'static str,
    pub value: &'static str,
}

impl AxisValue {
    pub const fn new(axis: &'static str, value: &'static str) -> Self {
        Self { axis, value }
    }
}

pub trait Language {"""
    assert "pub trait Language {" in src, f"pub trait Language não encontrado em {path}"
    src = src.replace("pub trait Language {", axis_def, 1)

if "const FAMILY: &'static str" not in src:
    target = "    const NAME: &'static str;"
    replacement = """    const NAME: &'static str;

    /// Identificador da família a que a linguagem pertence (ex.: `"arith"`, `"lambda"`, `"stlc"`).
    const FAMILY: &'static str = Self::NAME;

    /// Título legível da família para o CLI e a interface web.
    const FAMILY_TITLE: &'static str = Self::NAME;

    /// Coordenadas desta variante nos eixos ortogonais da família.
    const AXES: &'static [AxisValue] = &[];"""
    assert target in src, f"{target!r} não encontrado em {path}"
    src = src.replace(target, replacement, 1)
write(path, src)


# 2. src/common/driver.rs
path = "src/common/driver.rs"
src = insert_import(read(path), "crate::common::language::AxisValue")
if "fn family(&self) -> &'static str" not in src:
    target = "    fn name(&self) -> &'static str;"
    replacement = """    fn name(&self) -> &'static str;
    fn family(&self) -> &'static str {
        self.name()
    }
    fn family_title(&self) -> &'static str {
        self.family()
    }
    fn axes(&self) -> &'static [AxisValue] {
        &[]
    }"""
    assert target in src, f"{target!r} não encontrado em {path}"
    src = src.replace(target, replacement, 1)

    impl_target = """    fn name(&self) -> &'static str {
        L::NAME
    }"""
    impl_replacement = """    fn name(&self) -> &'static str {
        L::NAME
    }

    fn family(&self) -> &'static str {
        L::FAMILY
    }

    fn family_title(&self) -> &'static str {
        L::FAMILY_TITLE
    }

    fn axes(&self) -> &'static [AxisValue] {
        L::AXES
    }"""
    assert impl_target in src, f"impl name() não encontrado em {path}"
    src = src.replace(impl_target, impl_replacement, 1)
write(path, src)


# 3. src/common/interpreter.rs
path = "src/common/interpreter.rs"
src = insert_import(read(path), "crate::common::language::AxisValue")
if "fn family(&self) -> &'static str" not in src:
    target = "    fn language(&self) -> &'static str;"
    replacement = """    fn language(&self) -> &'static str;
    fn family(&self) -> &'static str {
        self.language()
    }
    fn family_title(&self) -> &'static str {
        self.family()
    }
    fn axes(&self) -> &'static [AxisValue] {
        &[]
    }"""
    assert target in src, f"{target!r} não encontrado em {path}"
    src = src.replace(target, replacement, 1)

    impl_target = """    fn language(&self) -> &'static str {
        L::NAME
    }"""
    impl_replacement = """    fn language(&self) -> &'static str {
        L::NAME
    }

    fn family(&self) -> &'static str {
        L::FAMILY
    }

    fn family_title(&self) -> &'static str {
        L::FAMILY_TITLE
    }

    fn axes(&self) -> &'static [AxisValue] {
        L::AXES
    }"""
    assert impl_target in src, f"impl language() não encontrado em {path}"
    src = src.replace(impl_target, impl_replacement, 1)

if "fn show_family(&self)" not in src:
    m_tuple = re.search(r'(\n\s*)\("rules",\s*_\)\s*=>', src)
    m_str = re.search(r'(\n\s*)"rules"\s*=>', src)
    if m_tuple:
        indent = m_tuple.group(1)
        src = src[: m_tuple.start()] + f'{indent}("family", _) => self.show_family(),' + src[m_tuple.start() :]
    elif m_str:
        indent = m_str.group(1)
        src = src[: m_str.start()] + f'{indent}"family" => self.show_family(),' + src[m_str.start() :]
    else:
        raise AssertionError(f"braço 'rules' não encontrado em Session::meta ({path})")

    meta_pos = src.find("fn meta(")
    assert meta_pos != -1, f"fn meta não encontrado em {path}"
    brace = src.find("{", meta_pos)
    depth, end = 0, brace
    while end < len(src):
        if src[end] == "{":
            depth += 1
        elif src[end] == "}":
            depth -= 1
            if depth == 0:
                end += 1
                break
        end += 1
    assert depth == 0, f"chaves desbalanceadas em fn meta ({path})"
    show_family_fn = """

    fn show_family(&self) -> Reply {
        let mut out = format!("{} — {} ({})\\n", L::NAME, L::FAMILY_TITLE, L::FAMILY);
        if !L::AXES.is_empty() {
            let coords: Vec<String> = L::AXES
                .iter()
                .map(|a| format!("{}={}", a.axis, a.value))
                .collect();
            out.push_str(&format!("axes: {}\\n", coords.join(", ")));
        }
        Reply::info(out)
    }"""
    src = src[:end] + show_family_fn + src[end:]
write(path, src)


# 4. src/common/report.rs
path = "src/common/report.rs"
src = read(path)
if "fn family_json" not in src:
    target = "pub fn report_json<L: Language>"
    helper = """fn family_json<L: Language>() -> Json {
    let axes = L::AXES.iter().map(|a| {
        Json::object([
            ("axis", Json::string(a.axis)),
            ("value", Json::string(a.value)),
        ])
    });
    Json::object([
        ("id", Json::string(L::FAMILY)),
        ("title", Json::string(L::FAMILY_TITLE)),
        ("axes", Json::array(axes)),
    ])
}

pub fn report_json<L: Language>"""
    assert target in src, f"{target!r} não encontrado em {path}"
    src = src.replace(target, helper, 1)

    lang_field = '("language", Json::string(L::NAME)),'
    lang_with_family = """("language", Json::string(L::NAME)),
        ("family", family_json::<L>()),"""
    assert lang_field in src, f"{lang_field!r} não encontrado em {path}"
    src = src.replace(lang_field, lang_with_family, 1)
write(path, src)


# 5. org/arith.org (sincronizado depois via `make tangle`)
path = "org/arith.org"
src = read(path)
if 'const FAMILY: &\'static str = "arith";' not in src:
    arith_rules = [
        (
            '    const NAME: &\'static str = "arith";',
            '''    const NAME: &'static str = "arith";
    const FAMILY: &'static str = "arith";
    const FAMILY_TITLE: &'static str = "Arithmetic and Booleans";
    const AXES: &'static [crate::common::language::AxisValue] = &[
        crate::common::language::AxisValue::new("domain", "integer-64"),
        crate::common::language::AxisValue::new("typing", "typed"),
        crate::common::language::AxisValue::new("extensions", "core"),
        crate::common::language::AxisValue::new("order", "left-to-right"),
    ];''',
        ),

        (
            '    const NAME: &\'static str = "untyped-arith";',
            '''    const NAME: &'static str = "untyped-arith";
    const AXES: &'static [crate::common::language::AxisValue] = &[
        crate::common::language::AxisValue::new("domain", "natural"),
        crate::common::language::AxisValue::new("typing", "untyped"),
        crate::common::language::AxisValue::new("extensions", "none"),
        crate::common::language::AxisValue::new("order", "left-to-right"),
    ];''',
        ),
        (
            '    const NAME: &\'static str = "typed-arith";',
            '''    const NAME: &'static str = "typed-arith";
    const AXES: &'static [crate::common::language::AxisValue] = &[
        crate::common::language::AxisValue::new("domain", "natural"),
        crate::common::language::AxisValue::new("typing", "typed"),
        crate::common::language::AxisValue::new("extensions", "none"),
        crate::common::language::AxisValue::new("order", "left-to-right"),
    ];''',
        ),
        (
            '    const NAME: &\'static str = "arith-extensions";',
            '''    const NAME: &'static str = "arith-extensions";
    const AXES: &'static [crate::common::language::AxisValue] = &[
        crate::common::language::AxisValue::new("domain", "natural"),
        crate::common::language::AxisValue::new("typing", "typed"),
        crate::common::language::AxisValue::new("extensions", "full"),
        crate::common::language::AxisValue::new("order", "left-to-right"),
    ];''',
        ),
        (
            '    const NAME: &\'static str = "arith-extensions-rtl";',
            '''    const NAME: &'static str = "arith-extensions-rtl";
    const AXES: &'static [crate::common::language::AxisValue] = &[
        crate::common::language::AxisValue::new("domain", "natural"),
        crate::common::language::AxisValue::new("typing", "typed"),
        crate::common::language::AxisValue::new("extensions", "full"),
        crate::common::language::AxisValue::new("order", "right-to-left"),
    ];''',
        ),
        (
            '    const NAME: &\'static str = "arith-extensions-mixed";',
            '''    const NAME: &'static str = "arith-extensions-mixed";
    const AXES: &'static [crate::common::language::AxisValue] = &[
        crate::common::language::AxisValue::new("domain", "natural"),
        crate::common::language::AxisValue::new("typing", "typed"),
        crate::common::language::AxisValue::new("extensions", "full"),
        crate::common::language::AxisValue::new("order", "mixed"),
    ];''',
        ),
        (
            "    const NAME: &'static str = V::NAME;",
            """    const NAME: &'static str = V::NAME;
    const FAMILY: &'static str = "arith";
    const FAMILY_TITLE: &'static str = "Arithmetic and Booleans";
    const AXES: &'static [crate::common::language::AxisValue] = V::AXES;""",
        ),
    ]
    src, n_var = re.subn(
        r"(pub trait Variant\b[^{]*\{)",
        r"\1\n    const AXES: &'static [crate::common::language::AxisValue];",
        src,
        count=1,
    )
    assert n_var == 1, f"pub trait Variant não encontrado em {path}"
    for old, new in arith_rules:
        assert old in src, f"{old!r} não encontrado em {path}"
        src = src.replace(old, new, 1)
write(path, src)


# 6. Famílias lambda, nameless_terms e stlc
def patch_axis_family(
    path: str,
    trait_name: str,
    param_ident: str,
    family_id: str,
    family_title: str,
    repr_value: str,
    axis_name: str,
) -> None:
    src = read(path)
    if f'const FAMILY: &\'static str = "{family_id}";' in src:
        return

    src, n_tr = re.subn(
        rf"(pub trait {trait_name}\b[^{{]*\{{)",
        rf"\1\n    const AXES: &'static [crate::common::language::AxisValue];",
        src,
        count=1,
    )
    assert n_tr == 1, f"pub trait {trait_name} não encontrado em {path}"

    def add_axes(m: re.Match) -> str:
        name = m.group(1)
        if name.endswith("-rtl"):
            val = "call-by-value-rtl" if axis_name == "strategy" else "right-to-left"
        elif name.endswith("-name"):
            val = "call-by-name"
        elif name.endswith("-normal"):
            val = "normal-order"
        elif name.endswith("-mixed"):
            val = "mixed"
        else:
            val = "call-by-value" if axis_name == "strategy" else "left-to-right"
        return (
            f'    const NAME: &\'static str = "{name}";\n'
            f"    const AXES: &'static [crate::common::language::AxisValue] = &[\n"
            f'        crate::common::language::AxisValue::new("representation", "{repr_value}"),\n'
            f'        crate::common::language::AxisValue::new("{axis_name}", "{val}"),\n'
            f"    ];"
        )

    src, count = re.subn(r'    const NAME: &\'static str = "([^"]+)";', add_axes, src)
    assert count > 0, f"nenhuma constante NAME encontrada em {path}"

    lang_name = f"    const NAME: &'static str = {param_ident}::NAME;"
    lang_repl = f"""    const NAME: &'static str = {param_ident}::NAME;
    const FAMILY: &'static str = "{family_id}";
    const FAMILY_TITLE: &'static str = "{family_title}";
    const AXES: &'static [crate::common::language::AxisValue] = {param_ident}::AXES;"""
    assert lang_name in src, f"{lang_name!r} não encontrado em {path}"
    src = src.replace(lang_name, lang_repl, 1)
    write(path, src)


patch_axis_family(
    "src/lambda/language.rs",
    "Strategy",
    "S",
    "lambda",
    "Untyped Lambda Calculus",
    "named",
    "strategy",
)
patch_axis_family(
    "src/nameless_terms/language.rs",
    "Strategy",
    "S",
    "lambda",
    "Untyped Lambda Calculus",
    "debruijn",
    "strategy",
)
patch_axis_family(
    "src/stlc/language.rs",
    "Flavor",
    "O",
    "stlc",
    "Simply Typed Lambda Calculus",
    "named",
    "order",
)


# 7. src/registry.rs
nameless_exports = ["NamelessTermsValue", "NamelessTermsName", "NamelessTermsNormal"]
nameless_use = ", ".join(nameless_exports)
nameless_entries = "\n".join(f"    entry::<{alias}>()," for alias in nameless_exports)

registry_rs = f"""//! As linguagens disponíveis para o CLI, o REPL e a página web, organizadas
//! por família e eixos de variação.

use crate::common::driver::{{Dispatch, Runner}};
use crate::common::interpreter::{{Interpreter, Session}};
use crate::common::language::{{AxisValue, Language}};

use crate::arith::{{
    Arith, ArithExtensions, ArithExtensionsMixed, ArithExtensionsRtl, TypedArith, UntypedArith,
}};
use crate::lambda::{{
    LambdaName as LambdaCallByName, LambdaNormal as LambdaNormalOrder,
    LambdaRtl as LambdaCallByValueRtl, LambdaValue as LambdaCallByValue,
}};
use crate::nameless_terms::{{{nameless_use}}};
use crate::stlc::{{Stlc, StlcRtl}};

type MakeRunner = fn() -> Box<dyn Runner>;
type MakeSession = fn() -> Box<dyn Interpreter>;

fn runner<L: Language + 'static>() -> Box<dyn Runner> {{
    Box::new(Dispatch::<L>::new())
}}

fn session_of<L: Language + 'static>() -> Box<dyn Interpreter> {{
    Box::new(Session::<L>::new())
}}

pub struct LanguageEntry {{
    pub name: &'static str,
    pub family: &'static str,
    pub family_title: &'static str,
    pub description: &'static str,
    pub axes: &'static [AxisValue],
    make_runner: MakeRunner,
    make_session: MakeSession,
}}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FamilyGroup {{
    pub id: &'static str,
    pub title: &'static str,
    pub variants: Vec<&'static str>,
}}

const fn entry<L: Language + 'static>() -> LanguageEntry {{
    LanguageEntry {{
        name: L::NAME,
        family: L::FAMILY,
        family_title: L::FAMILY_TITLE,
        description: L::DESCRIPTION,
        axes: L::AXES,
        make_runner: runner::<L>,
        make_session: session_of::<L>,
    }}
}}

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
{nameless_entries}
];

/// Os nomes das linguagens, na ordem de registo.
pub fn names() -> Vec<&'static str> {{
    ENTRIES.iter().map(|e| e.name).collect()
}}

/// As famílias registadas, agrupando as respetivas variantes pela ordem de registo.
pub fn families() -> Vec<FamilyGroup> {{
    let mut groups: Vec<FamilyGroup> = Vec::new();
    for item in ENTRIES {{
        if let Some(group) = groups.iter_mut().find(|g| g.id == item.family) {{
            group.variants.push(item.name);
        }} else {{
            groups.push(FamilyGroup {{
                id: item.family,
                title: item.family_title,
                variants: vec![item.name],
            }});
        }}
    }}
    groups
}}

/// As variantes pertencentes à mesma família da linguagem `name`.
pub fn siblings(name: &str) -> Vec<&'static str> {{
    let Some(current) = ENTRIES.iter().find(|e| e.name.eq_ignore_ascii_case(name)) else {{
        return Vec::new();
    }};
    ENTRIES
        .iter()
        .filter(|e| e.family == current.family)
        .map(|e| e.name)
        .collect()
}}

pub fn all() -> Vec<Box<dyn Runner>> {{
    ENTRIES.iter().map(|e| (e.make_runner)()).collect()
}}

pub fn find(name: &str) -> Option<Box<dyn Runner>> {{
    ENTRIES
        .iter()
        .find(|e| e.name.eq_ignore_ascii_case(name))
        .map(|e| (e.make_runner)())
}}

pub fn report(name: &str, source: &str) -> Option<String> {{
    find(name).map(|runner| runner.report(source))
}}

pub fn session(name: &str) -> Option<Box<dyn Interpreter>> {{
    ENTRIES
        .iter()
        .find(|e| e.name.eq_ignore_ascii_case(name))
        .map(|e| (e.make_session)())
}}

#[cfg(test)]
mod tests {{
    use super::*;

    #[test]
    fn families_group_variants_without_duplicates() {{
        let fams = families();
        let ids: Vec<_> = fams.iter().map(|f| f.id).collect();
        assert_eq!(ids, vec!["arith", "lambda", "stlc"]);
        assert!(siblings("lambda").contains(&"lambda-normal"));
        assert_eq!(siblings("stlc"), vec!["stlc", "stlc-rtl"]);
    }}

    #[test]
    fn runners_and_sessions_match_names() {{
        for name in names() {{
            assert!(find(name).is_some(), "missing runner for {{name}}");
            assert!(session(name).is_some(), "missing session for {{name}}");
        }}
    }}
}}
"""
write("src/registry.rs", registry_rs)


# 8. src/bin/tapl.rs
path = "src/bin/tapl.rs"
src = read(path)
new_usage = """fn usage() -> String {
    let commands: Vec<_> = Command::ALL.iter().map(|c| c.name()).collect();
    let families: Vec<String> = registry::families()
        .into_iter()
        .map(|f| format!("    {:<8} {}", format!("{}:", f.id), f.variants.join(", ")))
        .collect();

    format!(
        "usage: tapl <language> [<command> [term]]\\n\\
         \\x20 families:\\n{}\\n\\
         \\x20 commands:  {}\\n\\
         \\x20 without a command, starts a REPL (`:<command>` switches, `:q` quits)\\n",
        families.join("\\n"),
        commands.join(", "),
    )
}"""
src = replace_fn_block(src, "fn usage() -> String", new_usage)
write(path, src)
