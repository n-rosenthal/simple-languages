//! Tokens de `stlc` (cálculo λ simplesmente tipado, com `Bool`): os compartilhados
//! de [`typed_syntax`](crate::languages::lambda::typed_syntax). O léxico de `stlc`
//! só produz `λ`, `.`, `:`, `->`, parênteses, identificadores e as palavras-chave
//! de `if` e `true`/`false`.

pub use crate::languages::lambda::typed_syntax::{LamToken as StlcToken, LamTokenType as StlcTokenType};
