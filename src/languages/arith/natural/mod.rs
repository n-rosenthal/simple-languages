//! Booleanos e números naturais (TAPL, caps. 3 e 8), e as suas extensões.
//!
//! É a linguagem do livro: `true`, `false`, `if`, `0`, `succ`, `pred` e
//! `iszero`, com os tipos `Bool` e `Nat`. Termos como `succ true` ou
//! `if 0 then ...` são mal tipados *e* travados, o caso de estudo de
//! progresso e preservação.
//!
//! Uma **família**: o mesmo termo, parser e semânticas servem a
//! `untyped-arith`, `typed-arith` e `arith-extensions` (com `not` e
//! `+ - * < == && ||`), e às variações de ordem de avaliação; ver
//! [`variant`]. Cada linguagem estende a outra aceitando mais construções.

pub mod token;
pub mod lexer;
pub mod terms;
pub mod types;
pub mod parser;
pub mod spans;
pub mod variant;
pub mod typing;
pub mod small_step;
pub mod big_step;
pub mod compile;
pub mod language;
mod latex_impls;

/// O scanner é o compartilhado.
pub use crate::backbone::syntax::source::{LineScanner as TypedArithScanner, ScanError};

pub use big_step::{EvalError, EvalRule, TypedArithBigStep};
pub use compile::{CompileError, TypedArithCompiler};
pub use language::{Family, SyntaxError, TypedArith};
pub use lexer::{ExtendedLexer, TypedArithLexer};
pub use parser::TypedArithParser;
pub use small_step::{StepRule, TypedArithSmallStep};
pub use terms::{BinaryOp, Construct, Term, MAX_NAT};
pub use typing::{TypeError, TypedArithTyping, TypingRule};
pub use types::Type;
pub use variant::{Extended, Mixed, Plain, Typed, Variant};

use crate::backbone::semantics::{LeftToRight, RightToLeft};

/// `untyped-arith` (TAPL cap. 3).
pub type UntypedArith = Family<Plain>;

/// `arith-extensions`: operandos da esquerda para a direita.
pub type ArithExtensions = Family<Extended<LeftToRight, LeftToRight>>;

/// `arith-extensions-rtl`: operandos da direita para a esquerda.
pub type ArithExtensionsRtl = Family<Extended<RightToLeft, RightToLeft>>;

/// `arith-extensions-mixed`: uma ordem por operador.
pub type ArithExtensionsMixed = Family<Extended<Mixed, Mixed>>;
