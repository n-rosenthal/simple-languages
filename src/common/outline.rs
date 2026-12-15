//! O contorno de um termo: a árvore sintática vista de fora (rótulo e
//! filhos), para a interface mostrar o AST e destacar o redex.
//!
//! Os caminhos ([`Path`](crate::common::semantics::Path)) das transições
//! indexam os filhos na **ordem do texto-fonte** (esquerda para a direita),
//! qualquer que seja a ordem de avaliação.

/// Um nó do AST: o que se imprime nele e os seus filhos.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Outline {
    pub label: String,
    pub children: Vec<Outline>,
}

impl Outline {
    pub fn new(label: impl Into<String>, children: Vec<Outline>) -> Self {
        Self { label: label.into(), children }
    }

    pub fn leaf(label: impl Into<String>) -> Self {
        Self::new(label, Vec::new())
    }

    /// O subtermo em `path`, se o caminho existe.
    pub fn at(&self, path: &[usize]) -> Option<&Outline> {
        match path.split_first() {
            None => Some(self),
            Some((i, rest)) => self.children.get(*i)?.at(rest),
        }
    }
}

// =============================================================================
// Spans
// =============================================================================

use crate::common::frontend::{parse_complete, ParseError, Token, TokenStream};
use crate::common::source::{Lexer, Scanner};
use crate::common::Span;

/// Onde cada subtermo está no texto-fonte: uma árvore com a **mesma forma**
/// do [`Outline`] do termo (os caminhos valem nas duas). Os termos em si não
/// guardam posições; assim a igualdade e os construtores não mudam.
///
/// O span de um subtermo entre parênteses inclui os parênteses (veja
/// [`SpanTree::grouped`]): é o trecho que o pai realmente contém.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SpanTree {
    pub span: Span,
    pub children: Vec<SpanTree>,
}

impl SpanTree {
    pub fn new(span: Span, children: Vec<SpanTree>) -> Self {
        Self { span, children }
    }

    pub fn leaf(span: Span) -> Self {
        Self::new(span, Vec::new())
    }

    /// Um nó que cobre de `start` até o fim do último filho.
    pub fn covering(start: usize, children: Vec<SpanTree>) -> Self {
        let end = children.last().map_or(start, |c| c.span.end);
        Self::new(Span::new(start, end), children)
    }

    /// O grupo `( inner )`: o nó de `inner`, com o span ampliado até os
    /// parênteses.
    pub fn grouped(mut self, open: usize, close: usize) -> Self {
        self.span = Span::new(open, close);
        self
    }

    /// O span do subtermo em `path`.
    pub fn at(&self, path: &[usize]) -> Option<Span> {
        match path.split_first() {
            None => Some(self.span),
            Some((i, rest)) => self.children.get(*i)?.at(rest),
        }
    }

    /// A árvore tem a forma do `outline`? (Confere o parser com spans contra
    /// o termo: se divergirem, a página não mostra spans em vez de errar.)
    pub fn matches(&self, outline: &Outline) -> bool {
        self.children.len() == outline.children.len()
            && self.children.iter().zip(&outline.children).all(|(s, o)| s.matches(o))
    }
}

/// Texto → árvore de spans: scanner e lexer da linguagem, mais o parser com
/// spans `parse` (escrito com os mesmos combinadores do parser de termos).
pub fn spans_of<Sc, Lx, K>(
    source: &str,
    parse: impl FnOnce(&mut TokenStream<'_, K>) -> Result<SpanTree, ParseError<K>>,
) -> Option<SpanTree>
where
    Sc: Scanner,
    Lx: Lexer<Token = Token<K>>,
    K: Copy + Eq,
{
    let lines = Sc::scan(source).ok()?;
    let tokens = Lx::analyze(&lines).ok()?;
    parse_complete(&tokens, parse).ok()
}

// =============================================================================
// Located
// =============================================================================

/// Um erro com o caminho do subtermo culpado (índices de filho, como em
/// [`Outline`]). Serve às implementações de `Typing::error_path`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Located<E> {
    pub error: E,
    pub path: Vec<usize>,
}

impl<E> Located<E> {
    /// O erro está neste nó (o caminho do culpado é `path`, relativo a ele).
    pub fn at(error: E, path: Vec<usize>) -> Self {
        Self { error, path }
    }

    /// O erro veio do filho `index`: acrescenta o índice à frente do caminho.
    pub fn under(mut self, index: usize) -> Self {
        self.path.insert(0, index);
        self
    }
}

/// `under!(expr, i)`: o valor de `expr` (um `Result<_, Located<_>>`) ou, se
/// falhou, retorna o erro com o índice `i` acrescentado ao caminho. Equivale a
/// `expr.map_err(|e| e.under(i))?`, mas sem copiar o `Result` inteiro (em
/// recursões profundas, como a do big-step, isso pesa na pilha).
macro_rules! under {
    ($result:expr, $index:expr) => {
        match $result {
            Ok(value) => value,
            Err(error) => return Err(error.under($index)),
        }
    };
}

pub(crate) use under;
