use simple_languages::backbone::machine::{Compile, Vm};
use simple_languages::backbone::machine::Machine;
use simple_languages::backbone::semantics::{run, BigStep, LeftToRight};
use simple_languages::backbone::{Lexer, Parser, Scanner};
use simple_languages::languages::lambda::untyped::{
    CallByName, CallByValue, LambdaBigStep, LambdaCompiler, LambdaLexer, LambdaParser,
    LambdaScanner, NormalOrder,
};

/// A ordem padrão (esquerda → direita); `lambda-rtl` usa `RightToLeft`.
type LambdaValueBigStep = LambdaBigStep<LeftToRight>;
type LambdaValueCompiler = LambdaCompiler<LeftToRight>;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    // call-by-value diverge; call-by-name e ordem normal terminam
    let source = "(λx. λy. y) ((λx. x x) (λz. z))";

    let lines = LambdaScanner::scan(source)?;
    let tokens = LambdaLexer::analyze(&lines)?;
    let term = LambdaParser::parse(&tokens)?;
    println!("term: {term}\n");

    println!("call-by-value:\n{}", run::<CallByValue>(term.clone()).to_text());
    println!("call-by-name:\n{}", run::<CallByName>(term.clone()).to_text());
    println!("normal order:\n{}", run::<NormalOrder>(term.clone()).to_text());

    let big = LambdaValueBigStep::evaluate(&term)?;
    println!("big-step:\n{}", big.to_text());

    let program = LambdaValueCompiler::compile(&term)?;
    println!("machine code:\n{program}");
    let execution = Vm::execute(&program);
    println!("machine: {} ({} steps)", execution.trace.outcome, execution.trace.len());

    Ok(())
}
