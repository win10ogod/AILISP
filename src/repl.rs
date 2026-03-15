// ─── AILISP REPL ────────────────────────────────────────────────────────────
// Interactive Read-Eval-Print Loop.
// Each input form is parsed → macro-expanded → type-checked → evaluated.

use crate::interpreter::Interpreter;
use crate::lexer::Lexer;
use crate::macros::MacroExpander;
use crate::parser::Parser;
use crate::types::TypeChecker;
use std::io::{self, BufRead, Write};

pub fn run_repl() {
    println!("AILISP v0.1.0 REPL");
    println!("Type an expression and press Enter. Type :quit to exit.\n");

    let mut interp = Interpreter::new();
    let mut expander = MacroExpander::new();
    let mut type_checker = TypeChecker::new();
    let env = interp.global_env;

    let stdin = io::stdin();
    let mut stdout = io::stdout();

    loop {
        print!("ailisp> ");
        stdout.flush().unwrap();

        let mut input = String::new();
        let bytes = stdin.lock().read_line(&mut input).unwrap_or(0);
        if bytes == 0 {
            println!();
            break;
        }

        let trimmed = input.trim();
        if trimmed.is_empty() {
            continue;
        }
        if trimmed == ":quit" || trimmed == ":q" || trimmed == ":exit" {
            println!("Goodbye!");
            break;
        }
        if trimmed == ":help" || trimmed == ":h" {
            print_help();
            continue;
        }
        if trimmed == ":gc" {
            let roots = vec![env];
            interp.heap.collect(&roots);
            println!("GC complete. Live objects: {}", interp.heap.live_count());
            continue;
        }
        if trimmed == ":env" {
            print_env(&interp, env);
            continue;
        }

        // Handle multi-line input: count brackets
        let mut full_input = input.clone();
        while !brackets_balanced(&full_input) {
            print!("  ...> ");
            stdout.flush().unwrap();
            let mut more = String::new();
            let bytes = stdin.lock().read_line(&mut more).unwrap_or(0);
            if bytes == 0 {
                break;
            }
            full_input.push_str(&more);
        }

        // Parse
        let mut lexer = Lexer::new(&full_input);
        let tokens = match lexer.tokenize() {
            Ok(t) => t,
            Err(e) => {
                eprintln!("Lex error: {}", e);
                continue;
            }
        };

        let mut parser = Parser::new(tokens);
        let exprs = match parser.parse_program() {
            Ok(e) => e,
            Err(e) => {
                eprintln!("Parse error: {}", e);
                continue;
            }
        };

        // Macro expand
        let expanded = match expander.expand_program(exprs) {
            Ok(e) => e,
            Err(e) => {
                eprintln!("Macro error: {}", e);
                continue;
            }
        };

        // Type check
        match type_checker.check_program(&expanded) {
            Ok(()) => {}
            Err(errors) => {
                for e in &errors {
                    eprintln!("Type error: {}", e);
                }
                // Clear errors for next input
                type_checker.errors.clear();
                continue;
            }
        }

        // Evaluate
        for expr in &expanded {
            match interp.eval(expr, env) {
                Ok(val) => {
                    let s = interp.value_to_string(val);
                    if s != "unit" {
                        println!("=> {}", s);
                    }
                }
                Err(e) => {
                    eprintln!("Runtime error: {}", e);
                }
            }
        }
    }
}

fn brackets_balanced(s: &str) -> bool {
    let mut depth = 0i32;
    let mut in_string = false;
    let mut escape = false;
    for c in s.chars() {
        if escape {
            escape = false;
            continue;
        }
        if c == '\\' && in_string {
            escape = true;
            continue;
        }
        if c == '"' {
            in_string = !in_string;
            continue;
        }
        if in_string {
            continue;
        }
        match c {
            '[' | '(' => depth += 1,
            ']' | ')' => depth -= 1,
            _ => {}
        }
    }
    depth <= 0
}

fn print_help() {
    println!("AILISP REPL Commands:");
    println!("  :quit, :q, :exit  Exit the REPL");
    println!("  :help, :h         Show this help");
    println!("  :gc               Trigger garbage collection");
    println!("  :env              Show current environment bindings");
    println!();
    println!("Enter any AILISP expression to evaluate it.");
    println!("Multi-line input is supported (unbalanced brackets continue).");
}

fn print_env(interp: &Interpreter, env: crate::gc::GcRef) {
    match interp.heap.get(env) {
        crate::gc::Value::Env { bindings, .. } => {
            let mut names: Vec<&String> = bindings.keys().collect();
            names.sort();
            for name in names {
                let val = bindings[name];
                let s = interp.value_to_string(val);
                // Truncate long values
                let display = if s.len() > 60 {
                    format!("{}...", &s[..57])
                } else {
                    s
                };
                println!("  {} = {}", name, display);
            }
        }
        _ => println!("  (not an environment)"),
    }
}
