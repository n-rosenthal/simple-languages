//! O backbone compartilhado por todas as linguagens.

pub mod syntax;
pub mod semantics;
pub mod machine;
pub mod render;
pub mod runtime;

pub use syntax::context::Context;
pub use render::diagnostic::{Diagnostic, Position};
pub use render::document::Block;
pub use render::latex::ToLatex;
pub use syntax::source::{Lexer, Parser, Scanner, SourceLine, Span};
pub use semantics::store::{Dangling, Location, Store, StoreTyping};
