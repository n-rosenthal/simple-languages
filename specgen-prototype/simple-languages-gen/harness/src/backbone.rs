//! Stub backbone: just enough of the shared infrastructure for generated fragments to compile.
//! The real one lives in simple-languages; signatures here follow the org note.
use std::fmt::Debug;

pub type Path = Vec<usize>;

pub trait FamilyTerm: Sized + Clone + PartialEq + Debug {}
pub trait Rule: Debug + Clone + Copy {}

#[macro_export]
macro_rules! rules {
    (pub enum $E:ident { $( $V:ident => $label:literal { [$($p:expr),* $(,)?] => $c:expr $(,)? } ),* $(,)? }) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        pub enum $E { $($V),* }
        impl $E {
            pub fn label(&self) -> &'static str { match self { $(Self::$V => $label),* } }
            pub fn premises(&self) -> &'static [&'static str] { match self { $(Self::$V => &[$($p),*]),* } }
            pub fn conclusion(&self) -> &'static str { match self { $(Self::$V => $c),* } }
        }
        impl $crate::backbone::Rule for $E {}
    };
}

#[derive(Debug, Clone)]
pub struct Derivation<J, R> {
    pub conclusion: J,
    pub rule: R,
    pub premises: Vec<Derivation<J, R>>,
}
impl<J, R> Derivation<J, R> {
    pub fn axiom(conclusion: J, rule: R) -> Self {
        Derivation { conclusion, rule, premises: vec![] }
    }
    pub fn node(conclusion: J, rule: R, premises: Vec<Derivation<J, R>>) -> Self {
        Derivation { conclusion, rule, premises }
    }
}

#[derive(Debug, Clone)]
pub struct Eval<T, V> {
    pub term: T,
    pub value: V,
}
#[derive(Debug, Clone)]
pub struct Typed<T, Ty> {
    pub term: T,
    pub ty: Ty,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ValueRule {
    Value,
}
impl Rule for ValueRule {}

#[derive(Debug)]
pub enum EvalError<T> {
    InvalidCondition { found: T },
}
#[derive(Debug)]
pub enum TypeError<Ty> {
    Mismatch { expected: &'static str, found: Ty },
    Incompatible { left: Ty, right: Ty },
}

#[derive(Debug)]
pub struct ParseError(pub String);
pub type ParseResult<T> = Result<T, ParseError>;

pub trait Parser {
    type Term;
    type Ty;
    fn pos(&self) -> usize;
    fn eat(&mut self, kw: &str) -> ParseResult<bool>;
    fn expect(&mut self, kw: &str) -> ParseResult<()>;
    fn term(&mut self, level: u32) -> ParseResult<Self::Term>;
    fn ty(&mut self, level: u32) -> ParseResult<Self::Ty>;
    /// Closes a node that started at token `start`, recording its span.
    fn finish<N>(&mut self, start: usize, node: N) -> ParseResult<N>;
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ExampleKind {
    Step,
    Eval,
    Typing,
    ParseError,
    Stuck,
    EvalError,
    TypingError,
}
pub struct Example {
    pub src: &'static str,
    pub kind: ExampleKind,
    pub expect: &'static str,
}
