//! Regras de inferência.
//!
//! Uma regra é um /nome/ (`E-IfTrue`, `T-Abs`, ...) que aparece em
//! derivações, em mensagens e em LaTeX. O conjunto de regras de cada
//! julgamento (avaliação, tipagem, ...) é uma enum por linguagem.
//!
//! Este módulo define o trait [`Rule`] e a macro [`rules!`], que gera a
//! enum, `Display` e `ToLatex` a partir de uma única tabela, de modo que
//! cada nome de regra seja escrito uma só vez.

use std::fmt;

use crate::backbone::render::latex::{inference, web_inference, web_label};
use crate::backbone::ToLatex;

/// O esquema de uma regra: premissas e conclusão em LaTeX (modo matemático),
/// como nas figuras do livro. É dado, não código, para a interface poder
/// mostrar as regras de cada linguagem.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Schema {
    pub premises: &'static [&'static str],
    pub conclusion: &'static str,
}

impl Schema {
    /// Para `pdflatex` (`mathpartir`).
    pub fn to_latex(&self, name: &str) -> String {
        let premises: Vec<String> = self.premises.iter().map(|p| p.to_string()).collect();
        inference(&premises, self.conclusion, &format!(r"\textsc{{{name}}}"))
    }

    /// Para o navegador (KaTeX).
    pub fn to_katex(&self, name: &str) -> String {
        let premises: Vec<String> = self.premises.iter().map(|p| p.to_string()).collect();
        web_inference(&premises, self.conclusion, &web_label(name))
    }
}

/// Uma regra de inferência identificada por nome.
///
/// `Copy` porque, em TAPL, regras são apenas nomes; se alguma linguagem
/// precisar de regras com dados associados, relaxe para `Clone`.
pub trait Rule: Copy + Eq + fmt::Debug + fmt::Display + ToLatex + 'static {
    /// Nome da regra na notação do livro, por exemplo `"E-IfTrue"`.
    fn name(&self) -> &'static str;

    /// Premissas e conclusão, quando a regra declara um esquema.
    fn schema(&self) -> Option<Schema>;

    /// Todas as regras do conjunto, na ordem de declaração.
    fn all() -> &'static [Self]
    where
        Self: Sized;

    /// O nome da regra para o KaTeX (que não tem `\textsc`).
    fn to_katex(&self) -> String {
        web_label(self.name())
    }
}

/// Gera uma enum de regras com `Rule`, `Display` e `ToLatex`.
///
/// ```ignore
/// rules! {
///     /// Regras de tipagem.
///     pub enum TypingRule {
///         /// x:T ∈ Γ  ⟹  Γ ⊢ x : T
///         Var => "T-Var" {
///             [r"x{:}T \in \Gamma"] => r"\Gamma \vdash x : T"
///         },
///         True => "T-True" { [] => r"\Gamma \vdash \mathsf{true} : \mathsf{Bool}" },
///         Plain => "T-Plain",   // sem esquema
///     }
/// }
/// ```
///
/// O bloco `{ [premissas] => conclusão }` é opcional. A enum derivada é
/// `Debug, Clone, Copy, PartialEq, Eq, Hash`, com `ALL`; `Display` imprime o
/// nome e `ToLatex` produz `\textsc{nome}`.
#[macro_export]
macro_rules! rules {
    (@schema) => { None };
    (@schema [ $($premise:literal),* ] $conclusion:literal) => {
        Some($crate::backbone::semantics::Schema {
            premises: &[ $($premise),* ],
            conclusion: $conclusion,
        })
    };
    (
        $(#[$meta:meta])*
        $vis:vis enum $name:ident {
            $(
                $(#[$vmeta:meta])*
                $variant:ident => $label:literal
                $( { [ $($premise:literal),* $(,)? ] => $conclusion:literal $(,)? } )?
            ),+ $(,)?
        }
    ) => {
        $(#[$meta])*
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        $vis enum $name {
            $(
                $(#[$vmeta])*
                $variant,
            )+
        }

        impl $name {
            /// Todas as regras, na ordem de declaração.
            pub const ALL: &'static [$name] = &[ $(Self::$variant),+ ];
        }

        impl $crate::backbone::semantics::Rule for $name {
            fn name(&self) -> &'static str {
                match self {
                    $( Self::$variant => $label, )+
                }
            }

            fn schema(&self) -> Option<$crate::backbone::semantics::Schema> {
                match self {
                    $(
                        Self::$variant => $crate::rules!(@schema $( [ $($premise),* ] $conclusion )?),
                    )+
                }
            }

            fn all() -> &'static [Self] {
                Self::ALL
            }
        }

        impl ::std::fmt::Display for $name {
            fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
                f.write_str($crate::backbone::semantics::Rule::name(self))
            }
        }

        impl $crate::backbone::ToLatex for $name {
            fn to_latex(&self) -> ::std::string::String {
                format!(r"\textsc{{{}}}", $crate::backbone::semantics::Rule::name(self))
            }
        }
    };
}

/// Compõe várias enums de regras (cada uma feita por [`rules!`]) numa só, uma
/// variante por parte. É como uma linguagem herda as regras dos fragmentos:
///
/// ```ignore
/// compose_rules! {
///     pub enum StepRule { Bool(BoolStepRule), Nat(NatStepRule) }
/// }
/// ```
///
/// Gera `Rule`, `Display`, `ToLatex`, `From<parte>` para cada parte e `ALL`,
/// as regras de cada parte concatenadas na ordem em que as partes aparecem.
#[macro_export]
macro_rules! compose_rules {
    (
        $(#[$meta:meta])*
        $vis:vis enum $name:ident {
            $first:ident($first_ty:ty) $(, $variant:ident($ty:ty))* $(,)?
        }
    ) => {
        $(#[$meta])*
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        $vis enum $name {
            $first($first_ty),
            $( $variant($ty), )*
        }

        impl $name {
            const TABLE: [$name; <$first_ty>::ALL.len() $(+ <$ty>::ALL.len())*] = {
                let mut out = [$name::$first(<$first_ty>::ALL[0]); <$first_ty>::ALL.len() $(+ <$ty>::ALL.len())*];
                let mut i = 0;
                let mut j = 0;
                while j < <$first_ty>::ALL.len() {
                    out[i] = $name::$first(<$first_ty>::ALL[j]);
                    i += 1;
                    j += 1;
                }
                $(
                    let mut j = 0;
                    while j < <$ty>::ALL.len() {
                        out[i] = $name::$variant(<$ty>::ALL[j]);
                        i += 1;
                        j += 1;
                    }
                )*
                out
            };

            /// Todas as regras, na ordem das partes.
            pub const ALL: &'static [$name] = &Self::TABLE;
        }

        impl $crate::backbone::semantics::Rule for $name {
            fn name(&self) -> &'static str {
                match self {
                    Self::$first(r) => $crate::backbone::semantics::Rule::name(r),
                    $( Self::$variant(r) => $crate::backbone::semantics::Rule::name(r), )*
                }
            }

            fn schema(&self) -> Option<$crate::backbone::semantics::Schema> {
                match self {
                    Self::$first(r) => $crate::backbone::semantics::Rule::schema(r),
                    $( Self::$variant(r) => $crate::backbone::semantics::Rule::schema(r), )*
                }
            }

            fn all() -> &'static [Self] {
                Self::ALL
            }
        }

        impl ::std::fmt::Display for $name {
            fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
                f.write_str($crate::backbone::semantics::Rule::name(self))
            }
        }

        impl $crate::backbone::ToLatex for $name {
            fn to_latex(&self) -> ::std::string::String {
                format!(r"\textsc{{{}}}", $crate::backbone::semantics::Rule::name(self))
            }
        }

        impl ::std::convert::From<$first_ty> for $name {
            fn from(rule: $first_ty) -> Self { Self::$first(rule) }
        }
        $(
            impl ::std::convert::From<$ty> for $name {
                fn from(rule: $ty) -> Self { Self::$variant(rule) }
            }
        )*
    };
}

#[cfg(test)]
mod tests {
    use super::*;

    crate::rules! {
        /// Conjunto de regras de brinquedo para testar a macro.
        enum DemoRule {
            /// primeira regra
            IfTrue => "E-IfTrue",
            Abs => "T-Abs",
        }
    }

    #[test]
    fn name_is_the_label() {
        assert_eq!(DemoRule::IfTrue.name(), "E-IfTrue");
        assert_eq!(DemoRule::Abs.name(), "T-Abs");
    }

    #[test]
    fn display_prints_the_name() {
        assert_eq!(DemoRule::IfTrue.to_string(), "E-IfTrue");
    }

    #[test]
    fn latex_uses_small_caps() {
        assert_eq!(DemoRule::Abs.to_latex(), r"\textsc{T-Abs}");
    }

    #[test]
    fn rules_are_copy_and_comparable() {
        let a = DemoRule::IfTrue;
        let b = a; // Copy
        assert_eq!(a, b);
        assert_ne!(DemoRule::IfTrue, DemoRule::Abs);
    }

    #[test]
    fn works_as_a_generic_rule() {
        fn label<R: Rule>(r: R) -> String {
            format!("[{}]", r)
        }
        assert_eq!(label(DemoRule::Abs), "[T-Abs]");
    }

    crate::rules! { enum PartA { A1 => "A1", A2 => "A2" } }
    crate::rules! { enum PartB { B1 => "B1", B2 => "B2" } }
    crate::compose_rules! { enum Both { A(PartA), B(PartB) } }

    #[test]
    fn composed_rules_concatenate_in_part_order() {
        let names: Vec<_> = Both::ALL.iter().map(|r| r.name()).collect();
        assert_eq!(names, ["A1", "A2", "B1", "B2"]);
        assert_eq!(Both::from(PartB::B1).name(), "B1");
        assert_eq!(Both::from(PartA::A2).to_string(), "A2");
        assert_eq!(Both::from(PartA::A1).to_latex(), r"\textsc{A1}");
    }
}
