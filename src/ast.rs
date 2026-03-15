// ─── AILISP AST ─────────────────────────────────────────────────────────────
// The abstract syntax tree produced by the parser.  Every node carries an
// optional `Span` for error reporting.

use crate::lexer::Span;
use std::fmt;

// ── Type AST ────────────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq)]
pub enum TypeExpr {
    Named(String),                        // Int, Float, Bool, Str, Unit, Any
    Func(Vec<TypeExpr>, Box<TypeExpr>),   // [T1 T2 -> R]
    Chan(Box<TypeExpr>),                  // [Chan T]
    Vec(Box<TypeExpr>),                   // [Vec T]
    Map(Box<TypeExpr>, Box<TypeExpr>),    // (Map K V)
    Option(Box<TypeExpr>),                // [Option T]
}

impl fmt::Display for TypeExpr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TypeExpr::Named(n) => write!(f, "{}", n),
            TypeExpr::Func(params, ret) => {
                write!(f, "[")?;
                for (i, p) in params.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{}", p)?;
                }
                write!(f, " -> {}]", ret)
            }
            TypeExpr::Chan(inner) => write!(f, "[Chan {}]", inner),
            TypeExpr::Vec(inner) => write!(f, "[Vec {}]", inner),
            TypeExpr::Map(k, v) => write!(f, "(Map {} {})", k, v),
            TypeExpr::Option(inner) => write!(f, "[Option {}]", inner),
        }
    }
}

// ── Match pattern ──────────────────────────────────────────────────────────

#[derive(Debug, Clone)]
pub enum Pattern {
    /// Match a literal value
    IntPat(i64, Option<Span>),
    FloatPat(f64, Option<Span>),
    BoolPat(bool, Option<Span>),
    StrPat(String, Option<Span>),
    /// Wildcard `_`
    Wildcard(Option<Span>),
    /// Bind to a variable name
    Var(String, Option<Span>),
}

impl fmt::Display for Pattern {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Pattern::IntPat(n, _) => write!(f, "{}", n),
            Pattern::FloatPat(n, _) => write!(f, "{}", n),
            Pattern::BoolPat(b, _) => write!(f, "{}", b),
            Pattern::StrPat(s, _) => write!(f, "\"{}\"", s),
            Pattern::Wildcard(_) => write!(f, "_"),
            Pattern::Var(s, _) => write!(f, "{}", s),
        }
    }
}

// ── Expression AST ──────────────────────────────────────────────────────────

#[derive(Debug, Clone)]
pub enum Expr {
    // Literals
    IntLit(i64, Option<Span>),
    FloatLit(f64, Option<Span>),
    BoolLit(bool, Option<Span>),
    StrLit(String, Option<Span>),

    // Symbol reference
    Symbol(String, Option<Span>),

    // [def name : Type value]
    Def {
        name: String,
        ty: TypeExpr,
        value: Box<Expr>,
        span: Option<Span>,
    },

    // [let [[name : Type value] ...] body ...]
    Let {
        bindings: Vec<(String, TypeExpr, Box<Expr>)>,
        body: Vec<Expr>,
        span: Option<Span>,
    },

    // [fn [[param : Type] ...] : RetType body ...]
    Fn {
        params: Vec<(String, TypeExpr)>,
        ret_type: TypeExpr,
        body: Vec<Expr>,
        span: Option<Span>,
    },

    // [if cond then else]
    If {
        cond: Box<Expr>,
        then_branch: Box<Expr>,
        else_branch: Box<Expr>,
        span: Option<Span>,
    },

    // [do expr ...]
    Do {
        exprs: Vec<Expr>,
        span: Option<Span>,
    },

    // [func arg ...]
    Call {
        func: Box<Expr>,
        args: Vec<Expr>,
        span: Option<Span>,
    },

    // [while cond body ...]
    While {
        cond: Box<Expr>,
        body: Vec<Expr>,
        span: Option<Span>,
    },

    // [for-each var : Type iterable body ...]
    ForEach {
        var: String,
        var_type: TypeExpr,
        iterable: Box<Expr>,
        body: Vec<Expr>,
        span: Option<Span>,
    },

    // [match expr [pattern body ...] ...]
    Match {
        expr: Box<Expr>,
        arms: Vec<(Pattern, Vec<Expr>)>,
        span: Option<Span>,
    },

    // [set! name value]
    Set {
        name: String,
        value: Box<Expr>,
        span: Option<Span>,
    },

    // [try body [catch var handler ...]]
    Try {
        body: Vec<Expr>,
        catch_var: String,
        handler: Vec<Expr>,
        span: Option<Span>,
    },

    // [throw expr]
    Throw {
        value: Box<Expr>,
        span: Option<Span>,
    },

    // [spawn expr]
    Spawn {
        body: Box<Expr>,
        span: Option<Span>,
    },

    // [chan]  – creates a bounded channel
    Chan {
        span: Option<Span>,
    },

    // [send ch val]
    Send {
        channel: Box<Expr>,
        value: Box<Expr>,
        span: Option<Span>,
    },

    // [recv ch]
    Recv {
        channel: Box<Expr>,
        span: Option<Span>,
    },

    // Quoting
    Quote(Box<Expr>, Option<Span>),
    Quasiquote(Box<Expr>, Option<Span>),
    Unquote(Box<Expr>, Option<Span>),
    UnquoteSplicing(Box<Expr>, Option<Span>),

    // [defmacro name [params ...] body]
    DefMacro {
        name: String,
        params: Vec<String>,
        body: Box<Expr>,
        span: Option<Span>,
    },

    // A list literal (used inside quoted contexts)
    List(Vec<Expr>, Option<Span>),

    // Unit literal
    UnitLit(Option<Span>),

    // [assert cond msg]
    Assert {
        cond: Box<Expr>,
        message: Box<Expr>,
        span: Option<Span>,
    },
}

impl Expr {
    pub fn span(&self) -> Option<Span> {
        match self {
            Expr::IntLit(_, s) => *s,
            Expr::FloatLit(_, s) => *s,
            Expr::BoolLit(_, s) => *s,
            Expr::StrLit(_, s) => *s,
            Expr::Symbol(_, s) => *s,
            Expr::Def { span, .. } => *span,
            Expr::Let { span, .. } => *span,
            Expr::Fn { span, .. } => *span,
            Expr::If { span, .. } => *span,
            Expr::Do { span, .. } => *span,
            Expr::Call { span, .. } => *span,
            Expr::While { span, .. } => *span,
            Expr::ForEach { span, .. } => *span,
            Expr::Match { span, .. } => *span,
            Expr::Set { span, .. } => *span,
            Expr::Try { span, .. } => *span,
            Expr::Throw { span, .. } => *span,
            Expr::Spawn { span, .. } => *span,
            Expr::Chan { span } => *span,
            Expr::Send { span, .. } => *span,
            Expr::Recv { span, .. } => *span,
            Expr::Quote(_, s) => *s,
            Expr::Quasiquote(_, s) => *s,
            Expr::Unquote(_, s) => *s,
            Expr::UnquoteSplicing(_, s) => *s,
            Expr::DefMacro { span, .. } => *span,
            Expr::List(_, s) => *s,
            Expr::UnitLit(s) => *s,
            Expr::Assert { span, .. } => *span,
        }
    }
}

impl fmt::Display for Expr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Expr::IntLit(n, _) => write!(f, "{}", n),
            Expr::FloatLit(n, _) => write!(f, "{}", n),
            Expr::BoolLit(b, _) => write!(f, "{}", b),
            Expr::StrLit(s, _) => write!(f, "\"{}\"", s),
            Expr::Symbol(s, _) => write!(f, "{}", s),
            Expr::UnitLit(_) => write!(f, "unit"),
            Expr::Def { name, ty, value, .. } => {
                write!(f, "[def {} : {} {}]", name, ty, value)
            }
            Expr::Let { bindings, body, .. } => {
                write!(f, "[let [")?;
                for (i, (n, t, v)) in bindings.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "[{} : {} {}]", n, t, v)?;
                }
                write!(f, "]")?;
                for e in body {
                    write!(f, " {}", e)?;
                }
                write!(f, "]")
            }
            Expr::Fn { params, ret_type, body, .. } => {
                write!(f, "[fn [")?;
                for (i, (n, t)) in params.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "[{} : {}]", n, t)?;
                }
                write!(f, "] : {}", ret_type)?;
                for e in body {
                    write!(f, " {}", e)?;
                }
                write!(f, "]")
            }
            Expr::If { cond, then_branch, else_branch, .. } => {
                write!(f, "[if {} {} {}]", cond, then_branch, else_branch)
            }
            Expr::Do { exprs, .. } => {
                write!(f, "[do")?;
                for e in exprs {
                    write!(f, " {}", e)?;
                }
                write!(f, "]")
            }
            Expr::Call { func, args, .. } => {
                write!(f, "[{}", func)?;
                for a in args {
                    write!(f, " {}", a)?;
                }
                write!(f, "]")
            }
            Expr::While { cond, body, .. } => {
                write!(f, "[while {}", cond)?;
                for e in body {
                    write!(f, " {}", e)?;
                }
                write!(f, "]")
            }
            Expr::ForEach { var, var_type, iterable, body, .. } => {
                write!(f, "[for-each {} : {} {}", var, var_type, iterable)?;
                for e in body {
                    write!(f, " {}", e)?;
                }
                write!(f, "]")
            }
            Expr::Match { expr, arms, .. } => {
                write!(f, "[match {}", expr)?;
                for (pat, body) in arms {
                    write!(f, " [{}", pat)?;
                    for e in body {
                        write!(f, " {}", e)?;
                    }
                    write!(f, "]")?;
                }
                write!(f, "]")
            }
            Expr::Set { name, value, .. } => {
                write!(f, "[set! {} {}]", name, value)
            }
            Expr::Try { body, catch_var, handler, .. } => {
                write!(f, "[try")?;
                for e in body {
                    write!(f, " {}", e)?;
                }
                write!(f, " [catch {}", catch_var)?;
                for e in handler {
                    write!(f, " {}", e)?;
                }
                write!(f, "]]")
            }
            Expr::Throw { value, .. } => write!(f, "[throw {}]", value),
            Expr::Spawn { body, .. } => write!(f, "[spawn {}]", body),
            Expr::Chan { .. } => write!(f, "[chan]"),
            Expr::Send { channel, value, .. } => write!(f, "[send {} {}]", channel, value),
            Expr::Recv { channel, .. } => write!(f, "[recv {}]", channel),
            Expr::Quote(e, _) => write!(f, "'{}", e),
            Expr::Quasiquote(e, _) => write!(f, "`{}", e),
            Expr::Unquote(e, _) => write!(f, ",{}", e),
            Expr::UnquoteSplicing(e, _) => write!(f, ",@{}", e),
            Expr::DefMacro { name, params, body, .. } => {
                write!(f, "[defmacro {} [{}] {}]", name, params.join(" "), body)
            }
            Expr::List(elems, _) => {
                write!(f, "[")?;
                for (i, e) in elems.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{}", e)?;
                }
                write!(f, "]")
            }
            Expr::Assert { cond, message, .. } => {
                write!(f, "[assert {} {}]", cond, message)
            }
        }
    }
}
