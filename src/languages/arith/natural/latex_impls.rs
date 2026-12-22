use crate::backbone::ToLatex;

use super::types::Type;

impl ToLatex for Type {
    fn to_latex(&self) -> String {
        match self {
            Type::Bool => r"\mathsf{Bool}".to_string(),
            Type::Nat => r"\mathsf{Nat}".to_string(),
        }
    }
}
