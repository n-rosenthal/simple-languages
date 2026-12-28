use crate::backbone::runtime::language::{AxisValue, Example, Syntax};
use crate::languages::lambda::stlc_ext::semantics::{
    check_and_eval_in, ExtStore, Outcome,
};
use crate::languages::lambda::stlc_ext::syntax::parse_ext_source;
use crate::languages::lambda::stlc_ext::term::Ty;
use crate::languages::lambda::stlc_ext::EXAMPLES;

const EXT_AXES: &[AxisValue] = &[
    AxisValue::new("representation", "named"),
    AxisValue::new("extensions", "full"),
];

pub struct StlcExt;

impl StlcExt {
    /// Tipo e resultado, com um armazenamento novo.
    pub fn run_source(source: &str, fuel: usize) -> Result<(Ty, Outcome), String> {
        let term = parse_ext_source(source)?;
        check_and_eval_in(source, &term, &mut ExtStore::new(), fuel)
    }

    /// O texto de uma execução: tipo, resultado e, se houve alocação, o armazenamento.
    pub fn run_text(source: &str, fuel: usize) -> Result<String, String> {
        let term = parse_ext_source(source)?;
        let mut store = ExtStore::new();
        let (ty, outcome) = check_and_eval_in(source, &term, &mut store, fuel)?;
        let mut text = format!("type: {ty}\nresult: {outcome}");
        if !store.is_empty() {
            let cells: Vec<String> =
                store.cells().iter().enumerate().map(|(i, v)| format!("@{i} = {v}")).collect();
            text.push_str(&format!("\nstore: {}", cells.join(", ")));
        }
        Ok(text)
    }

    pub fn catalog_examples() -> &'static [Example] {
        EXAMPLES
    }

    pub fn syntax_spec() -> &'static [Syntax] {
        &[
            Syntax {
                title: "termos estendidos",
                meta: "t",
                productions: &[
                    r"\mathsf{unit}\ |\ x\ |\ \mathsf{true}\ |\ \mathsf{false}",
                    r"\lambda x{:}T.\ t\ |\ t_1\ t_2\ |\ \mathsf{if}\ t_1\ \mathsf{then}\ t_2\ \mathsf{else}\ t_3",
                    r"\mathsf{let}\ x = t_1\ \mathsf{in}\ t_2",
                    r"(t_1, t_2)\ |\ t.1\ |\ t.2",
                    r"\{\ell_i = t_i\}\ |\ t.\ell",
                    r"\langle \ell = t \rangle\ \mathsf{as}\ T\ |\ \mathsf{case}\ t\ \mathsf{of}\ \dots",
                    r"\mathsf{ref}\ t\ |\ !t\ |\ t_1\ :=\ t_2",
                    r"\mathsf{raise}\ t\ |\ \mathsf{try}\ t_1\ \mathsf{catch}\ t_2",
                ],
            },
            Syntax {
                title: "tipos estendidos",
                meta: "T",
                productions: &[
                    r"\mathsf{Unit}",
                    r"\mathsf{Bool}",
                    r"\mathsf{Top}",
                    r"\mathsf{Bot}",
                    r"T_1 \to T_2",
                    r"T_1 \times T_2",
                    r"\mathsf{Ref}\ T",
                ],
            },
        ]
    }

    pub const fn axes() -> &'static [AxisValue] {
        EXT_AXES
    }
}
