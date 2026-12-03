mod ast_builder;
mod codegen;

use std::{env, fs};

use inkwell::{context::Context, OptimizationLevel};

use crate::ast_builder::Parser;
use crate::codegen::Compiler;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let source = match env::args().nth(1) {
        Some(path) => fs::read_to_string(&path)?,
        None => {
            eprintln!("usage: kaleidoscope <source-file>");
            std::process::exit(1);
        },
    };

    let mut parser = Parser::new(source.chars().peekable());
    parser.parse()?;

    let context = Context::create();
    let module = context.create_module("kaleidoscope");
    let builder = context.create_builder();

    let mut compiler = Compiler::new(&context, &builder, &module);

    // Compile every item first: the MCJIT engine compiles the module in one
    // shot when created, so it must only be built once all code is in it.
    let mut anon_exprs = vec![];
    for ast in &parser.parsed_file {
        let Some(function) = compiler.compile_function(ast)? else {
            continue;
        };
        // Top-level expressions were compiled as uniquely named anonymous
        // functions, ready to be run through the JIT.
        let name = function.get_name().to_str()?;
        if name.starts_with("__anon_expr") {
            anon_exprs.push(name.to_owned());
        }
    }

    let execution_engine = module.create_jit_execution_engine(OptimizationLevel::None)?;

    for name in anon_exprs {
        let jit_fn = unsafe {
            execution_engine.get_function::<unsafe extern "C" fn() -> f64>(&name)?
        };
        let result = unsafe { jit_fn.call() };
        println!("= {result}");
    }

    Ok(())
}
