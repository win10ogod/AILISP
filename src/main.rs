// ─── AILISP ─────────────────────────────────────────────────────────────────
// A statically-typed, homoiconic Lisp implemented in Rust.
//
// Usage:
//   ailisp run <file.al>     Run a source file
//   ailisp repl              Start the interactive REPL
//   ailisp check <file.al>   Type-check a file without running it
//   ailisp expand <file.al>  Show macro-expanded output
//   ailisp help              Show usage information

mod ast;
mod gc;
mod interpreter;
mod lexer;
mod macros;
mod parser;
mod repl;
mod types;

use interpreter::Interpreter;
use lexer::Lexer;
use macros::MacroExpander;
use parser::Parser;
use types::TypeChecker;

fn main() {
    let args: Vec<String> = std::env::args().collect();

    if args.len() < 2 {
        print_usage();
        std::process::exit(1);
    }

    match args[1].as_str() {
        "run" => {
            if args.len() < 3 {
                eprintln!("Error: missing source file");
                eprintln!("Usage: ailisp run <file.al>");
                std::process::exit(1);
            }
            run_file(&args[2]);
        }
        "repl" => {
            repl::run_repl();
        }
        "check" => {
            if args.len() < 3 {
                eprintln!("Error: missing source file");
                eprintln!("Usage: ailisp check <file.al>");
                std::process::exit(1);
            }
            check_file(&args[2]);
        }
        "expand" => {
            if args.len() < 3 {
                eprintln!("Error: missing source file");
                eprintln!("Usage: ailisp expand <file.al>");
                std::process::exit(1);
            }
            expand_file(&args[2]);
        }
        "help" | "--help" | "-h" => {
            print_usage();
        }
        "version" | "--version" | "-v" => {
            println!("AILISP v0.1.0");
        }
        other => {
            // If the argument looks like a file, try to run it
            if other.ends_with(".al") || other.ends_with(".ailisp") {
                run_file(other);
            } else {
                eprintln!("Unknown command: {}", other);
                print_usage();
                std::process::exit(1);
            }
        }
    }
}

fn print_usage() {
    println!("AILISP v0.1.0 - A statically-typed, homoiconic Lisp");
    println!();
    println!("Usage:");
    println!("  ailisp run <file.al>     Run a source file");
    println!("  ailisp repl              Start the interactive REPL");
    println!("  ailisp check <file.al>   Type-check without running");
    println!("  ailisp expand <file.al>  Show macro-expanded output");
    println!("  ailisp help              Show this help");
    println!("  ailisp version           Show version");
}

fn read_source(path: &str) -> String {
    match std::fs::read_to_string(path) {
        Ok(src) => src,
        Err(e) => {
            eprintln!("Error reading `{}`: {}", path, e);
            std::process::exit(1);
        }
    }
}

fn pipeline_parse_expand(src: &str) -> Vec<ast::Expr> {
    // 1. Lex
    let mut lexer = Lexer::new(src);
    let tokens = match lexer.tokenize() {
        Ok(t) => t,
        Err(e) => {
            eprintln!("Lex error: {}", e);
            std::process::exit(1);
        }
    };

    // 2. Parse
    let mut parser = Parser::new(tokens);
    let exprs = match parser.parse_program() {
        Ok(e) => e,
        Err(e) => {
            eprintln!("Parse error: {}", e);
            std::process::exit(1);
        }
    };

    // 3. Macro expand
    let mut expander = MacroExpander::new();
    match expander.expand_program(exprs) {
        Ok(e) => e,
        Err(e) => {
            eprintln!("Macro expansion error: {}", e);
            std::process::exit(1);
        }
    }
}

fn run_file(path: &str) {
    let src = read_source(path);
    let expanded = pipeline_parse_expand(&src);

    // 4. Type check
    let mut tc = TypeChecker::new();
    match tc.check_program(&expanded) {
        Ok(()) => {}
        Err(errors) => {
            for e in &errors {
                eprintln!("Type error: {}", e);
            }
            std::process::exit(1);
        }
    }

    // 5. Interpret
    let mut interp = Interpreter::new();
    match interp.run_program(&expanded) {
        Ok(result) => {
            let exit_code = match interp.heap.get(result) {
                gc::Value::Int(n) => *n as i32,
                _ => 0,
            };
            std::process::exit(exit_code);
        }
        Err(e) => {
            eprintln!("Runtime error: {}", e);
            std::process::exit(1);
        }
    }
}

fn check_file(path: &str) {
    let src = read_source(path);
    let expanded = pipeline_parse_expand(&src);

    let mut tc = TypeChecker::new();
    match tc.check_program(&expanded) {
        Ok(()) => {
            println!("Type check passed.");
        }
        Err(errors) => {
            for e in &errors {
                eprintln!("Type error: {}", e);
            }
            std::process::exit(1);
        }
    }
}

fn expand_file(path: &str) {
    let src = read_source(path);
    let expanded = pipeline_parse_expand(&src);

    for expr in &expanded {
        println!("{}", expr);
    }
}
