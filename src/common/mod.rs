//! O backbone compartilhado por todas as linguagens.

pub mod frontend;
pub mod semantics;
pub mod machine;

pub mod source;
pub mod diagnostic;
pub mod latex;
pub mod context;
pub mod store;
pub mod language;
pub mod driver;
pub mod interpreter;
pub mod document;
pub mod outline;
pub mod report;
pub mod syntax;

pub use context::Context;
pub use diagnostic::{Diagnostic, Position};
pub use document::Block;
pub use latex::ToLatex;
pub use source::{Lexer, Parser, Scanner, SourceLine, Span};
pub use store::{Dangling, Location, Store, StoreTyping};