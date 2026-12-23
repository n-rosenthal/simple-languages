//! As árvores de spans como nó dos parsers dos fragmentos: o mesmo parser que
//! constrói o termo constrói, com estas instâncias, as posições dos subtermos
//! (a forma da árvore é a do `outline` do termo; um numeral `n` vira a cadeia
//! `succ^n 0`, todos os nós com o span do numeral).

use crate::backbone::render::outline::SpanTree;
use crate::backbone::syntax::source::Span;

use super::bools::{BoolNode, Bools};
use super::nats::{NatNode, Nats};
use super::operators::{BinaryOp, OpNode};
use super::term::Grouped;

impl Grouped for SpanTree {
    fn grouped(self, open: usize, close: usize) -> Self {
        SpanTree::grouped(self, open, close)
    }
}

impl BoolNode for SpanTree {
    fn bools(node: Bools<Self>, start: Span) -> Self {
        match node {
            Bools::True | Bools::False => SpanTree::leaf(start),
            Bools::If(c, t, e) => SpanTree::covering(start.start, vec![*c, *t, *e]),
        }
    }
}

impl NatNode for SpanTree {
    fn nats(node: Nats<Self>, start: Span) -> Self {
        match node {
            Nats::Zero => SpanTree::leaf(start),
            Nats::Succ(t) | Nats::Pred(t) | Nats::IsZero(t) => {
                SpanTree::covering(start.start, vec![*t])
            }
        }
    }
}

impl OpNode for SpanTree {
    fn not(inner: Self, start: Span) -> Self {
        SpanTree::covering(start.start, vec![inner])
    }

    fn binary(_: BinaryOp, lhs: Self, rhs: Self) -> Self {
        SpanTree::covering(lhs.span.start, vec![lhs, rhs])
    }
}

impl super::lambda::LambdaNode for SpanTree {
    fn var(_: String, span: Span) -> Self {
        SpanTree::leaf(span)
    }

    fn abs(_: String, body: Self, start: Span) -> Self {
        SpanTree::covering(start.start, vec![body])
    }

    fn app(func: Self, arg: Self) -> Self {
        SpanTree::covering(func.span.start, vec![func, arg])
    }
}
