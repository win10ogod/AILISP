// ─── AILISP Type System & Type Checker ──────────────────────────────────────
// Static type checking pass that runs after macro expansion and before
// interpretation.  The checker walks the AST, infers / checks types, and
// reports errors.

use crate::ast::{Expr, Pattern, TypeExpr};
use std::collections::HashMap;

// ── Internal type representation ────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq)]
pub enum Type {
    Int,
    Float,
    Bool,
    Str,
    Unit,
    Any,
    Func(Vec<Type>, Box<Type>),
    Chan(Box<Type>),
    Vec(Box<Type>),
    Map(Box<Type>, Box<Type>),
    List,       // quoted list – dynamically typed at macro level
    Option(Box<Type>),
}

impl std::fmt::Display for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Type::Int => write!(f, "Int"),
            Type::Float => write!(f, "Float"),
            Type::Bool => write!(f, "Bool"),
            Type::Str => write!(f, "Str"),
            Type::Unit => write!(f, "Unit"),
            Type::Any => write!(f, "Any"),
            Type::Func(params, ret) => {
                write!(f, "[")?;
                for (i, p) in params.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{}", p)?;
                }
                write!(f, " -> {}]", ret)
            }
            Type::Chan(inner) => write!(f, "[Chan {}]", inner),
            Type::Vec(inner) => write!(f, "[Vec {}]", inner),
            Type::Map(k, v) => write!(f, "(Map {} {})", k, v),
            Type::List => write!(f, "List"),
            Type::Option(inner) => write!(f, "[Option {}]", inner),
        }
    }
}

// ── Convert TypeExpr → Type ─────────────────────────────────────────────────

pub fn resolve_type(te: &TypeExpr) -> Result<Type, String> {
    match te {
        TypeExpr::Named(n) => match n.as_str() {
            "Int" => Ok(Type::Int),
            "Float" => Ok(Type::Float),
            "Bool" => Ok(Type::Bool),
            "Str" => Ok(Type::Str),
            "Unit" => Ok(Type::Unit),
            "Any" => Ok(Type::Any),
            "List" => Ok(Type::List),
            other => Err(format!("unknown type `{}`", other)),
        },
        TypeExpr::Func(params, ret) => {
            let ps: Result<Vec<Type>, String> = params.iter().map(resolve_type).collect();
            let r = resolve_type(ret)?;
            Ok(Type::Func(ps?, Box::new(r)))
        }
        TypeExpr::Chan(inner) => Ok(Type::Chan(Box::new(resolve_type(inner)?))),
        TypeExpr::Vec(inner) => Ok(Type::Vec(Box::new(resolve_type(inner)?))),
        TypeExpr::Map(k, v) => Ok(Type::Map(
            Box::new(resolve_type(k)?),
            Box::new(resolve_type(v)?),
        )),
        TypeExpr::Option(inner) => Ok(Type::Option(Box::new(resolve_type(inner)?))),
    }
}

// ── Type environment ────────────────────────────────────────────────────────

#[derive(Debug, Clone)]
pub struct TypeEnv {
    scopes: Vec<HashMap<String, Type>>,
}

impl TypeEnv {
    pub fn new() -> Self {
        let mut base = HashMap::new();

        // ── Arithmetic ──
        for op in &["+", "-", "*", "/", "%"] {
            base.insert(op.to_string(), Type::Func(vec![Type::Int, Type::Int], Box::new(Type::Int)));
        }
        // Float arithmetic
        for op in &["+.", "-.", "*.", "/."] {
            base.insert(op.to_string(), Type::Func(vec![Type::Float, Type::Float], Box::new(Type::Float)));
        }

        // ── Comparison ──
        for op in &["<", ">", "<=", ">="] {
            base.insert(op.to_string(), Type::Func(vec![Type::Int, Type::Int], Box::new(Type::Bool)));
        }
        base.insert("=".to_string(), Type::Func(vec![Type::Any, Type::Any], Box::new(Type::Bool)));
        base.insert("!=".to_string(), Type::Func(vec![Type::Any, Type::Any], Box::new(Type::Bool)));
        // Float comparison
        for op in &["<.", ">.", "<=.", ">=."] {
            base.insert(op.to_string(), Type::Func(vec![Type::Float, Type::Float], Box::new(Type::Bool)));
        }

        // ── Logical ──
        for op in &["and", "or"] {
            base.insert(op.to_string(), Type::Func(vec![Type::Bool, Type::Bool], Box::new(Type::Bool)));
        }
        base.insert("not".to_string(), Type::Func(vec![Type::Bool], Box::new(Type::Bool)));

        // ── I/O ──
        base.insert("print".to_string(), Type::Func(vec![Type::Any], Box::new(Type::Unit)));
        base.insert("println".to_string(), Type::Func(vec![Type::Any], Box::new(Type::Unit)));
        base.insert("eprint".to_string(), Type::Func(vec![Type::Any], Box::new(Type::Unit)));
        base.insert("eprintln".to_string(), Type::Func(vec![Type::Any], Box::new(Type::Unit)));
        base.insert("read-line".to_string(), Type::Func(vec![], Box::new(Type::Str)));
        base.insert("format".to_string(), Type::Func(vec![Type::Any, Type::Any], Box::new(Type::Str)));

        // ── String ──
        base.insert("to-string".to_string(), Type::Func(vec![Type::Any], Box::new(Type::Str)));
        base.insert("string-append".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Str)));
        base.insert("string-length".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Int)));
        base.insert("substring".to_string(), Type::Func(vec![Type::Str, Type::Int, Type::Int], Box::new(Type::Str)));
        base.insert("string-contains".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Bool)));
        base.insert("string-index-of".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Int)));
        base.insert("string-replace".to_string(), Type::Func(vec![Type::Str, Type::Str, Type::Str], Box::new(Type::Str)));
        base.insert("string-split".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("string-join".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Str], Box::new(Type::Str)));
        base.insert("string-trim".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Str)));
        base.insert("string-upper".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Str)));
        base.insert("string-lower".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Str)));
        base.insert("string-starts-with".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Bool)));
        base.insert("string-ends-with".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Bool)));
        base.insert("string-reverse".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Str)));
        base.insert("string-repeat".to_string(), Type::Func(vec![Type::Str, Type::Int], Box::new(Type::Str)));
        base.insert("char-at".to_string(), Type::Func(vec![Type::Str, Type::Int], Box::new(Type::Str)));
        base.insert("string->int".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Int)));
        base.insert("string->float".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Float)));

        // ── Math ──
        base.insert("abs".to_string(), Type::Func(vec![Type::Int], Box::new(Type::Int)));
        base.insert("min".to_string(), Type::Func(vec![Type::Int, Type::Int], Box::new(Type::Int)));
        base.insert("max".to_string(), Type::Func(vec![Type::Int, Type::Int], Box::new(Type::Int)));
        base.insert("float->int".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Int)));
        base.insert("int->float".to_string(), Type::Func(vec![Type::Int], Box::new(Type::Float)));
        base.insert("sqrt".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("pow".to_string(), Type::Func(vec![Type::Float, Type::Float], Box::new(Type::Float)));
        base.insert("sin".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("cos".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("tan".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("log".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("exp".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("floor".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("ceil".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("round".to_string(), Type::Func(vec![Type::Float], Box::new(Type::Float)));
        base.insert("random".to_string(), Type::Func(vec![], Box::new(Type::Float)));
        base.insert("random-int".to_string(), Type::Func(vec![Type::Int, Type::Int], Box::new(Type::Int)));
        base.insert("pi".to_string(), Type::Func(vec![], Box::new(Type::Float)));

        // ── Vec ──
        base.insert("vec".to_string(), Type::Func(vec![], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("vec-of".to_string(), Type::Func(vec![Type::Any], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("vec-push".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Any], Box::new(Type::Unit)));
        base.insert("vec-get".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Int], Box::new(Type::Any)));
        base.insert("vec-set".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Int, Type::Any], Box::new(Type::Unit)));
        base.insert("vec-len".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any))], Box::new(Type::Int)));
        base.insert("vec-pop".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any))], Box::new(Type::Any)));
        base.insert("vec-slice".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Int, Type::Int], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("vec-reverse".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any))], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("vec-sort".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any))], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("vec-contains".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Any], Box::new(Type::Bool)));
        base.insert("vec-index-of".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Any], Box::new(Type::Int)));
        base.insert("vec-concat".to_string(), Type::Func(vec![Type::Vec(Box::new(Type::Any)), Type::Vec(Box::new(Type::Any))], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("range".to_string(), Type::Func(vec![Type::Int, Type::Int], Box::new(Type::Vec(Box::new(Type::Any)))));

        // ── Higher-order ──
        base.insert("map-fn".to_string(), Type::Func(vec![Type::Func(vec![Type::Any], Box::new(Type::Any)), Type::Vec(Box::new(Type::Any))], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("filter".to_string(), Type::Func(vec![Type::Func(vec![Type::Any], Box::new(Type::Bool)), Type::Vec(Box::new(Type::Any))], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("fold".to_string(), Type::Func(vec![Type::Func(vec![Type::Any, Type::Any], Box::new(Type::Any)), Type::Any, Type::Vec(Box::new(Type::Any))], Box::new(Type::Any)));
        base.insert("for-each-fn".to_string(), Type::Func(vec![Type::Func(vec![Type::Any], Box::new(Type::Any)), Type::Vec(Box::new(Type::Any))], Box::new(Type::Unit)));
        base.insert("apply".to_string(), Type::Func(vec![Type::Any, Type::Vec(Box::new(Type::Any))], Box::new(Type::Any)));

        // ── Map ──
        base.insert("map".to_string(), Type::Func(vec![], Box::new(Type::Map(Box::new(Type::Str), Box::new(Type::Any)))));
        base.insert("map-set".to_string(), Type::Func(vec![Type::Map(Box::new(Type::Str), Box::new(Type::Any)), Type::Str, Type::Any], Box::new(Type::Unit)));
        base.insert("map-get".to_string(), Type::Func(vec![Type::Map(Box::new(Type::Str), Box::new(Type::Any)), Type::Str], Box::new(Type::Any)));
        base.insert("map-len".to_string(), Type::Func(vec![Type::Map(Box::new(Type::Str), Box::new(Type::Any))], Box::new(Type::Int)));
        base.insert("map-has".to_string(), Type::Func(vec![Type::Map(Box::new(Type::Str), Box::new(Type::Any)), Type::Str], Box::new(Type::Bool)));
        base.insert("map-remove".to_string(), Type::Func(vec![Type::Map(Box::new(Type::Str), Box::new(Type::Any)), Type::Str], Box::new(Type::Unit)));
        base.insert("map-keys".to_string(), Type::Func(vec![Type::Map(Box::new(Type::Str), Box::new(Type::Any))], Box::new(Type::Vec(Box::new(Type::Any)))));
        base.insert("map-values".to_string(), Type::Func(vec![Type::Map(Box::new(Type::Str), Box::new(Type::Any))], Box::new(Type::Vec(Box::new(Type::Any)))));

        // ── Type checking predicates ──
        for pred in &["int?", "float?", "str?", "bool?", "unit?", "fn?", "vec?", "map?", "chan?", "list?", "nil?"] {
            base.insert(pred.to_string(), Type::Func(vec![Type::Any], Box::new(Type::Bool)));
        }

        // ── Conversion ──
        base.insert("type-of".to_string(), Type::Func(vec![Type::Any], Box::new(Type::Str)));

        // ── File I/O ──
        base.insert("file-read".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Str)));
        base.insert("file-write".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Unit)));
        base.insert("file-append".to_string(), Type::Func(vec![Type::Str, Type::Str], Box::new(Type::Unit)));
        base.insert("file-exists".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Bool)));

        // ── System ──
        base.insert("exit".to_string(), Type::Func(vec![Type::Int], Box::new(Type::Unit)));
        base.insert("time-ms".to_string(), Type::Func(vec![], Box::new(Type::Int)));
        base.insert("sleep-ms".to_string(), Type::Func(vec![Type::Int], Box::new(Type::Unit)));
        base.insert("env-get".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Str)));
        base.insert("error".to_string(), Type::Func(vec![Type::Str], Box::new(Type::Unit)));

        // ── Macro helpers ──
        for helper in &["list-len", "list-head", "list-tail", "list-cons", "list-append", "symbol?", "symbol="] {
            base.insert(helper.to_string(), Type::Func(vec![Type::Any], Box::new(Type::Any)));
        }

        TypeEnv {
            scopes: vec![base],
        }
    }

    pub fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }

    pub fn pop_scope(&mut self) {
        self.scopes.pop();
    }

    pub fn define(&mut self, name: &str, ty: Type) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name.to_string(), ty);
        }
    }

    pub fn lookup(&self, name: &str) -> Option<&Type> {
        for scope in self.scopes.iter().rev() {
            if let Some(t) = scope.get(name) {
                return Some(t);
            }
        }
        None
    }

    /// Update an existing binding in any scope (for set!)
    pub fn update(&mut self, name: &str, ty: Type) -> bool {
        for scope in self.scopes.iter_mut().rev() {
            if scope.contains_key(name) {
                scope.insert(name.to_string(), ty);
                return true;
            }
        }
        false
    }
}

// ── Type checker ────────────────────────────────────────────────────────────

pub struct TypeChecker {
    pub env: TypeEnv,
    pub errors: Vec<String>,
}

impl TypeChecker {
    pub fn new() -> Self {
        TypeChecker {
            env: TypeEnv::new(),
            errors: Vec::new(),
        }
    }

    pub fn check_program(&mut self, exprs: &[Expr]) -> Result<(), Vec<String>> {
        for expr in exprs {
            let _ = self.check_expr(expr);
        }
        if self.errors.is_empty() {
            Ok(())
        } else {
            Err(self.errors.clone())
        }
    }

    fn err(&mut self, msg: String) {
        self.errors.push(msg);
    }

    fn compatible(&self, expected: &Type, actual: &Type) -> bool {
        if expected == actual {
            return true;
        }
        if *expected == Type::Any || *actual == Type::Any {
            return true;
        }
        if *expected == Type::List || *actual == Type::List {
            return true;
        }
        // Structural compatibility for functions
        if let (Type::Func(ep, er), Type::Func(ap, ar)) = (expected, actual) {
            if ep.len() != ap.len() {
                return false;
            }
            for (e, a) in ep.iter().zip(ap.iter()) {
                if !self.compatible(e, a) {
                    return false;
                }
            }
            return self.compatible(er, ar);
        }
        if let (Type::Chan(e), Type::Chan(a)) = (expected, actual) {
            return self.compatible(e, a);
        }
        if let (Type::Vec(e), Type::Vec(a)) = (expected, actual) {
            return self.compatible(e, a);
        }
        if let (Type::Map(ek, ev), Type::Map(ak, av)) = (expected, actual) {
            return self.compatible(ek, ak) && self.compatible(ev, av);
        }
        if let (Type::Option(e), Type::Option(a)) = (expected, actual) {
            return self.compatible(e, a);
        }
        false
    }

    pub fn check_expr(&mut self, expr: &Expr) -> Type {
        match expr {
            Expr::IntLit(_, _) => Type::Int,
            Expr::FloatLit(_, _) => Type::Float,
            Expr::BoolLit(_, _) => Type::Bool,
            Expr::StrLit(_, _) => Type::Str,
            Expr::UnitLit(_) => Type::Unit,

            Expr::Symbol(name, span) => {
                if let Some(t) = self.env.lookup(name) {
                    t.clone()
                } else {
                    self.err(format!(
                        "{}: undefined variable `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(),
                        name
                    ));
                    Type::Any
                }
            }

            Expr::Def { name, ty, value, span } => {
                let declared = match resolve_type(ty) {
                    Ok(t) => t,
                    Err(e) => {
                        self.err(format!("{}: {}", span.map(|s| s.to_string()).unwrap_or_default(), e));
                        Type::Any
                    }
                };
                self.env.define(name, declared.clone());
                let actual = self.check_expr(value);
                if !self.compatible(&declared, &actual) {
                    self.err(format!(
                        "{}: `def {}` declared as `{}` but value has type `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(), name, declared, actual
                    ));
                }
                Type::Unit
            }

            Expr::Let { bindings, body, .. } => {
                self.env.push_scope();
                for (name, ty_expr, val) in bindings {
                    let declared = match resolve_type(ty_expr) {
                        Ok(t) => t,
                        Err(e) => { self.err(e); Type::Any }
                    };
                    let actual = self.check_expr(val);
                    if !self.compatible(&declared, &actual) {
                        self.err(format!("let binding `{}`: expected `{}`, got `{}`", name, declared, actual));
                    }
                    self.env.define(name, declared);
                }
                let mut last = Type::Unit;
                for e in body {
                    last = self.check_expr(e);
                }
                self.env.pop_scope();
                last
            }

            Expr::Fn { params, ret_type, body, span } => {
                let mut param_types = Vec::new();
                self.env.push_scope();
                for (name, ty_expr) in params {
                    let t = match resolve_type(ty_expr) {
                        Ok(t) => t,
                        Err(e) => {
                            self.err(format!("{}: {}", span.map(|s| s.to_string()).unwrap_or_default(), e));
                            Type::Any
                        }
                    };
                    self.env.define(name, t.clone());
                    param_types.push(t);
                }
                let ret = match resolve_type(ret_type) {
                    Ok(t) => t,
                    Err(e) => {
                        self.err(format!("{}: {}", span.map(|s| s.to_string()).unwrap_or_default(), e));
                        Type::Any
                    }
                };
                let mut last = Type::Unit;
                for e in body {
                    last = self.check_expr(e);
                }
                if !self.compatible(&ret, &last) {
                    self.err(format!(
                        "{}: fn body returns `{}` but declared return type is `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(), last, ret
                    ));
                }
                self.env.pop_scope();
                Type::Func(param_types, Box::new(ret))
            }

            Expr::If { cond, then_branch, else_branch, span } => {
                let ct = self.check_expr(cond);
                if !self.compatible(&Type::Bool, &ct) {
                    self.err(format!(
                        "{}: if condition must be Bool, got `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(), ct
                    ));
                }
                let tt = self.check_expr(then_branch);
                let et = self.check_expr(else_branch);
                if !self.compatible(&tt, &et) {
                    // Soft warning: branches differ but we return the then type
                }
                tt
            }

            Expr::Do { exprs, .. } => {
                let mut last = Type::Unit;
                for e in exprs {
                    last = self.check_expr(e);
                }
                last
            }

            Expr::While { cond, body, span } => {
                let ct = self.check_expr(cond);
                if !self.compatible(&Type::Bool, &ct) {
                    self.err(format!(
                        "{}: while condition must be Bool, got `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(), ct
                    ));
                }
                for e in body {
                    self.check_expr(e);
                }
                Type::Unit
            }

            Expr::ForEach { var, var_type, iterable, body, span } => {
                let vt = match resolve_type(var_type) {
                    Ok(t) => t,
                    Err(e) => {
                        self.err(format!("{}: {}", span.map(|s| s.to_string()).unwrap_or_default(), e));
                        Type::Any
                    }
                };
                let _it = self.check_expr(iterable);
                self.env.push_scope();
                self.env.define(var, vt);
                for e in body {
                    self.check_expr(e);
                }
                self.env.pop_scope();
                Type::Unit
            }

            Expr::Match { expr, arms, span: _ } => {
                let _et = self.check_expr(expr);
                let mut result_type = Type::Any;
                for (i, (pat, body)) in arms.iter().enumerate() {
                    self.env.push_scope();
                    if let Pattern::Var(name, _) = pat {
                        self.env.define(name, Type::Any);
                    }
                    let mut last = Type::Unit;
                    for e in body {
                        last = self.check_expr(e);
                    }
                    if i == 0 {
                        result_type = last;
                    }
                    self.env.pop_scope();
                }
                result_type
            }

            Expr::Set { name, value, span } => {
                let vt = self.check_expr(value);
                if self.env.lookup(name).is_none() {
                    self.err(format!(
                        "{}: set! on undefined variable `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(), name
                    ));
                }
                let _ = vt;
                Type::Unit
            }

            Expr::Try { body, catch_var, handler, .. } => {
                let mut body_type = Type::Unit;
                for e in body {
                    body_type = self.check_expr(e);
                }
                self.env.push_scope();
                self.env.define(catch_var, Type::Str);
                let mut _handler_type = Type::Unit;
                for e in handler {
                    _handler_type = self.check_expr(e);
                }
                self.env.pop_scope();
                body_type
            }

            Expr::Throw { value, .. } => {
                self.check_expr(value);
                Type::Any
            }

            Expr::Assert { cond, message, span } => {
                let ct = self.check_expr(cond);
                if !self.compatible(&Type::Bool, &ct) {
                    self.err(format!(
                        "{}: assert condition must be Bool, got `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(), ct
                    ));
                }
                self.check_expr(message);
                Type::Unit
            }

            Expr::Call { func, args, span } => {
                let ft = self.check_expr(func);
                match ft {
                    Type::Func(param_types, ret) => {
                        if param_types.len() != args.len() {
                            self.err(format!(
                                "{}: function expects {} args, got {}",
                                span.map(|s| s.to_string()).unwrap_or_default(),
                                param_types.len(), args.len()
                            ));
                        } else {
                            for (i, (pt, arg)) in param_types.iter().zip(args.iter()).enumerate() {
                                let at = self.check_expr(arg);
                                if !self.compatible(pt, &at) {
                                    self.err(format!(
                                        "{}: arg {} expected `{}`, got `{}`",
                                        span.map(|s| s.to_string()).unwrap_or_default(),
                                        i + 1, pt, at
                                    ));
                                }
                            }
                        }
                        *ret
                    }
                    Type::Any => {
                        for arg in args {
                            self.check_expr(arg);
                        }
                        Type::Any
                    }
                    other => {
                        self.err(format!(
                            "{}: cannot call non-function type `{}`",
                            span.map(|s| s.to_string()).unwrap_or_default(), other
                        ));
                        Type::Any
                    }
                }
            }

            Expr::Spawn { body, .. } => {
                self.check_expr(body);
                Type::Unit
            }

            Expr::Chan { .. } => Type::Chan(Box::new(Type::Any)),

            Expr::Send { channel, value, span } => {
                let ct = self.check_expr(channel);
                let _vt = self.check_expr(value);
                match ct {
                    Type::Chan(_) | Type::Any => {}
                    other => {
                        self.err(format!(
                            "{}: send expects a channel, got `{}`",
                            span.map(|s| s.to_string()).unwrap_or_default(), other
                        ));
                    }
                }
                Type::Unit
            }

            Expr::Recv { channel, span } => {
                let ct = self.check_expr(channel);
                match ct {
                    Type::Chan(inner) => *inner,
                    Type::Any => Type::Any,
                    other => {
                        self.err(format!(
                            "{}: recv expects a channel, got `{}`",
                            span.map(|s| s.to_string()).unwrap_or_default(), other
                        ));
                        Type::Any
                    }
                }
            }

            Expr::Quote(_, _) => Type::List,
            Expr::Quasiquote(_, _) => Type::List,
            Expr::Unquote(inner, _) => self.check_expr(inner),
            Expr::UnquoteSplicing(inner, _) => self.check_expr(inner),

            Expr::DefMacro { name, .. } => {
                self.env.define(name, Type::Func(vec![Type::Any], Box::new(Type::Any)));
                Type::Unit
            }

            Expr::List(_, _) => Type::List,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::Lexer;
    use crate::parser::Parser;

    fn check(src: &str) -> Result<(), Vec<String>> {
        let mut lex = Lexer::new(src);
        let toks = lex.tokenize().unwrap();
        let mut parser = Parser::new(toks);
        let exprs = parser.parse_program().unwrap();
        let mut tc = TypeChecker::new();
        tc.check_program(&exprs)
    }

    #[test]
    fn test_good_def() {
        assert!(check("[def x : Int 42]").is_ok());
    }

    #[test]
    fn test_bad_def() {
        assert!(check("[def x : Int true]").is_err());
    }

    #[test]
    fn test_fn_type() {
        assert!(check(r#"
            [def add : [Int Int -> Int]
              [fn [[a : Int] [b : Int]] : Int
                [+ a b]]]
        "#).is_ok());
    }

    #[test]
    fn test_while() {
        assert!(check("[def main : [-> Int] [fn [] : Int [let [[x : Int 0]] [while [< x 10] [set! x [+ x 1]]] x]]]").is_ok());
    }
}
