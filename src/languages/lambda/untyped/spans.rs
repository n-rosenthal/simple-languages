use crate::backbone::render::outline::SpanTree;

use super::parser::term;
use super::token::LambdaTokenType as T;

pub fn highlights(source: &str) -> Option<Vec<crate::backbone::render::outline::Highlight>> {
    use super::lexer::LambdaLexer;
    use super::LambdaScanner;
    use crate::backbone::render::outline::TokenClass as C;
    crate::backbone::render::outline::highlights_of::<LambdaScanner, LambdaLexer, T>(source, |tokens, i| {
        match tokens[i].kind {
            T::Lambda => C::Binder,
            T::Dot | T::LParen | T::RParen => C::Punct,
            T::Identifier if i > 0 && tokens[i - 1].kind == T::Lambda => C::Param,
            T::Identifier => C::Variable,
        }
    })
}

pub fn spans(source: &str) -> Option<SpanTree> {
    use super::lexer::LambdaLexer;
    use super::LambdaScanner;
    crate::backbone::render::outline::spans_of::<LambdaScanner, LambdaLexer, T>(source, term::<SpanTree>)
}
