//! Conversão bidirecional entre termos nomeados (`crate::languages::lambda::untyped::Term`)
//! e termos sem nomes com índices de De Bruijn (`crate::languages::lambda::nameless::Term`),
//! seguindo TAPL §6.1 (`removenames` e `restorenames`).

use std::fmt;

use crate::backbone::syntax::context::Context;
use crate::features::lambda::Lambda;
use crate::languages::lambda::untyped::terms::Term as NamedTerm;
use crate::languages::lambda::nameless::terms::Term as NamelessTerm;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConversionError {
    UnboundVariable { name: String },
}

impl fmt::Display for ConversionError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnboundVariable { name } => {
                write!(f, "variável livre `{name}` ausente no contexto de nomes")
            }
        }
    }
}

impl std::error::Error for ConversionError {}

/// Converte um termo nomeado em termo com índices de De Bruijn (`removenames`, TAPL §6.1).
pub fn to_nameless(
    term: &NamedTerm,
    ctx: &Context<()>,
) -> Result<NamelessTerm, ConversionError> {
    match term.node() {
        Lambda::Var(name) => ctx
            .lookup_index(name)
            .map(NamelessTerm::Var)
            .ok_or_else(|| ConversionError::UnboundVariable { name: name.clone() }),
        Lambda::Abs { param, body, .. } => {
            let extended = ctx.extend(param.clone(), ());
            let body_db = to_nameless(body, &extended)?;
            Ok(NamelessTerm::Abs(Box::new(body_db)))
        }
        Lambda::App { func, arg } => {
            let func_db = to_nameless(func, ctx)?;
            let arg_db = to_nameless(arg, ctx)?;
            Ok(NamelessTerm::App(Box::new(func_db), Box::new(arg_db)))
        }
    }
}

/// Restaura nomes frescos sem captura a partir de índices de De Bruijn (`restorenames`, TAPL §6.1).
pub fn to_named(term: &NamelessTerm, ctx: &mut Context<()>) -> NamedTerm {
    match term {
        NamelessTerm::Var(idx) => {
            let name = ctx
                .get(*idx)
                .map(|(n, _)| n.to_string())
                .unwrap_or_else(|| format!("_free{idx}"));
            NamedTerm::variable(name)
        }
        NamelessTerm::Abs(body) => {
            let fresh = ctx.fresh_name("x");
            let mut inner_ctx = ctx.extend(fresh.clone(), ());
            let body_named = to_named(body, &mut inner_ctx);
            NamedTerm::lambda(fresh, body_named)
        }
        NamelessTerm::App(func, arg) => {
            let func_named = to_named(func, ctx);
            let arg_named = to_named(arg, ctx);
            NamedTerm::app(func_named, arg_named)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn roundtrip_closed_combinator_preserves_alpha_equivalence() {
        // S = λx. λy. λz. x z (y z)
        let v = |n: &str| NamedTerm::variable(n);
        let s = NamedTerm::lambda(
            "x",
            NamedTerm::lambda(
                "y",
                NamedTerm::lambda(
                    "z",
                    NamedTerm::app(
                        NamedTerm::app(v("x"), v("z")),
                        NamedTerm::app(v("y"), v("z")),
                    ),
                ),
            ),
        );

        let ctx = Context::empty();
        let db = to_nameless(&s, &ctx).expect("termo fechado deve converter");
        let mut restore_ctx = Context::empty();
        let restored = to_named(&db, &mut restore_ctx);
        assert!(s.alpha_eq(&restored));
    }

    #[test]
    fn unbound_variable_returns_error() {
        let free = NamedTerm::variable("y");
        let err = to_nameless(&free, &Context::empty()).unwrap_err();
        assert_eq!(err, ConversionError::UnboundVariable { name: "y".into() });
    }
}
