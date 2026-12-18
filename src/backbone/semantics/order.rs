//! Relações de ordem: em que ordem os subtermos de uma construção são
//! visitados.
//!
//! Várias semânticas do TAPL dizem "avalie `t1`, depois `t2`", e é uma escolha:
//! `a + b` pode avaliar `a` antes de `b` (da esquerda para a direita), o
//! contrário, ou numa ordem decidida construção por construção. A ordem vale
//! para quatro coisas, que **precisam concordar** numa linguagem:
//!
//! - as regras de congruência da semântica estrutural (`E-Op1`, `E-Op2`);
//! - a ordem das premissas avaliadas na semântica natural;
//! - a ordem em que a tipagem examina os subtermos (qual erro de tipo
//!   aparece primeiro);
//! - a ordem em que o compilador empilha os operandos na máquina.
//!
//! Uma [`Order`] é uma permutação das posições `0..arity`. Uma
//! [`OrderPolicy`] diz qual `Order` usar para cada construção da linguagem
//! (um tipo, `Construct`, definido por ela).

use std::fmt::Debug;

/// A ordem em que os `n` filhos de uma construção são visitados.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Order {
    /// `0, 1, ..., n-1`
    LeftToRight,
    /// `n-1, ..., 1, 0`
    RightToLeft,
    /// Uma permutação explícita de `0..n`: `&[2, 0, 1]` visita o terceiro
    /// filho, depois o primeiro, depois o segundo.
    Custom(&'static [usize]),
}

impl Order {
    /// As posições dos filhos, na ordem de visita.
    ///
    /// Uma `Custom` que não é permutação de `0..arity` é um erro de quem a
    /// escreveu: em `debug` falha com `panic`; em `release` é substituída
    /// pela ordem da esquerda para a direita.
    pub fn visit(self, arity: usize) -> Vec<usize> {
        match self {
            Order::LeftToRight => (0..arity).collect(),
            Order::RightToLeft => (0..arity).rev().collect(),
            Order::Custom(permutation) => {
                debug_assert!(self.is_valid_for(arity), "{permutation:?} is not a permutation of 0..{arity}");
                if self.is_valid_for(arity) {
                    permutation.to_vec()
                } else {
                    (0..arity).collect()
                }
            }
        }
    }

    /// `Custom` é uma permutação de `0..arity`? (As demais sempre são.)
    pub fn is_valid_for(self, arity: usize) -> bool {
        match self {
            Order::Custom(permutation) => {
                let mut seen = vec![false; arity];
                permutation.len() == arity
                    && permutation.iter().all(|&i| {
                        i < arity && !std::mem::replace(&mut seen[i], true)
                    })
            }
            _ => true,
        }
    }

    /// Para uma construção de dois filhos: o da esquerda vem primeiro?
    pub fn left_first(self) -> bool {
        self.visit(2)[0] == 0
    }

    /// O filho visitado primeiro.
    pub fn first(self, arity: usize) -> Option<usize> {
        self.visit(arity).first().copied()
    }
}

/// Qual [`Order`] usar para cada construção `C` da linguagem.
///
/// É um tipo (não um valor) para que a ordem seja uma escolha de *tipo* da
/// linguagem, como a estratégia de avaliação: `Family<V>` com `V::Eval =
/// RightToLeft` é outra linguagem, com outro nome.
pub trait OrderPolicy<C>: 'static {
    fn order(construct: &C) -> Order;
}

/// Todas as construções da esquerda para a direita (a ordem do livro).
pub struct LeftToRight;

/// Todas as construções da direita para a esquerda.
pub struct RightToLeft;

impl<C> OrderPolicy<C> for LeftToRight {
    fn order(_: &C) -> Order {
        Order::LeftToRight
    }
}

impl<C> OrderPolicy<C> for RightToLeft {
    fn order(_: &C) -> Order {
        Order::RightToLeft
    }
}

/// Uma ordem fixa, igual para todas as construções, escolhida por um `const`
/// (útil em testes; para uma ordem por construção, escreva um `OrderPolicy`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Fixed<const RIGHT_TO_LEFT: bool>;

impl<C: Debug, const RIGHT_TO_LEFT: bool> OrderPolicy<C> for Fixed<RIGHT_TO_LEFT> {
    fn order(_: &C) -> Order {
        if RIGHT_TO_LEFT {
            Order::RightToLeft
        } else {
            Order::LeftToRight
        }
    }
}
