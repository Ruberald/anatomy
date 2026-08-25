mod ast;
mod lexer;
mod parser;
mod token;

mod compiler;
mod instruction;
mod vm;

mod repl;

use std::env;
use std::fs;

use crate::compiler::Compiler;
use crate::lexer::Lexer;
use crate::parser::{Parser, check_parser_errors};
use crate::vm::VM;

fn run_file(path: &str) {
    let source =
        fs::read_to_string(path).unwrap_or_else(|e| panic!("could not read '{}': {}", path, e));

    let lexer = Lexer::new(source);
    let mut parser = Parser::new(lexer);

    let program = parser.parse_program();

    if let Err(errors) = check_parser_errors(&parser) {
        eprintln!("{}", errors);
        std::process::exit(1);
    }

    let mut compiler = Compiler::new();

    let (bytecode, constants, last_expr) = compiler.compile_statements(&program);

    let mut vm = VM::new(bytecode, constants);

    vm.run();

    if let Some(last_expr) = last_expr {
        println!("{}", vm.frames[0].registers[last_expr as usize]);
    }
}

fn main() {
    env_logger::init();

    let args: Vec<String> = env::args().collect();

    match args.len() {
        // No arguments: start REPL.
        1 => {
            let mut repl = repl::REPL::new();
            repl.run();
        }

        // One argument: execute file.
        2 => {
            run_file(&args[1]);
        }

        _ => {
            eprintln!("Usage: anatomy [file]");
            std::process::exit(1);
        }
    }
}
