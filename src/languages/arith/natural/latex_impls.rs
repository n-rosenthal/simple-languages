use crate::backbone::ToLatex;

use super::terms::Term;
use super::types::Type;

impl ToLatex for Type {
    fn to_latex(&self) -> String {
        match self {
            Type::Bool => r"\mathsf{Bool}".to_string(),
            Type::Nat => r"\mathsf{Nat}".to_string(),
        }
    }
}

fn is_atom(term: &Term) -> bool {
    matches!(term, Term::True | Term::False) || term.is_numeric_value()
}

fn is_simple(term: &Term) -> bool {
    is_atom(term) || matches!(term, Term::Succ(_) | Term::Pred(_) | Term::IsZero(_) | Term::Not(_))
}

fn operand(term: &Term, simple: fn(&Term) -> bool) -> String {
    if simple(term) {
        term.to_latex()
    } else {
        format!("({})", term.to_latex())
    }
}

impl ToLatex for Term {
    fn to_latex(&self) -> String {
        if let Some(n) = self.numeral_value() {
            return n.to_string();
        }

        match self {
            Term::True => r"\mathsf{true}".to_string(),
            Term::False => r"\mathsf{false}".to_string(),
            Term::Zero => "0".to_string(),
            Term::If { condition, then_branch, else_branch } => format!(
                r"\mathsf{{if}}\ {}\ \mathsf{{then}}\ {}\ \mathsf{{else}}\ {}",
                condition.to_latex(),
                then_branch.to_latex(),
                else_branch.to_latex(),
            ),
            Term::Succ(t) => format!(r"\mathsf{{succ}}\ {}", operand(t, is_atom)),
            Term::Pred(t) => format!(r"\mathsf{{pred}}\ {}", operand(t, is_atom)),
            Term::IsZero(t) => format!(r"\mathsf{{iszero}}\ {}", operand(t, is_atom)),
            Term::Not(t) => format!(r"\mathsf{{not}}\ {}", operand(t, is_atom)),
            Term::Binary { op, lhs, rhs } => format!(
                r"{} \mathbin{{{}}} {}",
                operand(lhs, is_simple),
                op.to_latex(),
                operand(rhs, is_simple)
            ),
        }
    }
}
