// ─── AILISP Interpreter ─────────────────────────────────────────────────────
// Tree-walking interpreter that evaluates the AST produced by the parser
// (after macro expansion and type checking).

use crate::ast::{Expr, Pattern};
use crate::gc::{ChannelHandle, GcHeap, GcRef, SerializedValue, Value};
use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::mpsc;

// ── Interpreter ─────────────────────────────────────────────────────────────

pub struct Interpreter {
    pub heap: GcHeap,
    pub global_env: GcRef,
}

/// Custom error type to support throw/catch control flow.
#[derive(Debug)]
pub enum EvalError {
    Runtime(String),
    Throw(String),
}

impl std::fmt::Display for EvalError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            EvalError::Runtime(s) => write!(f, "{}", s),
            EvalError::Throw(s) => write!(f, "uncaught throw: {}", s),
        }
    }
}

impl From<String> for EvalError {
    fn from(s: String) -> Self {
        EvalError::Runtime(s)
    }
}

type EvalResult = Result<GcRef, EvalError>;

impl Interpreter {
    pub fn new() -> Self {
        let mut heap = GcHeap::new();
        let global = heap.alloc(Value::Env {
            bindings: HashMap::new(),
            parent: None,
        });
        let mut interp = Interpreter {
            heap,
            global_env: global,
        };
        interp.register_builtins();
        interp
    }

    // ── environment helpers ─────────────────────────────────────────────────

    fn env_define(&mut self, env: GcRef, name: &str, val: GcRef) {
        if let Value::Env { bindings, .. } = self.heap.get_mut(env) {
            bindings.insert(name.to_string(), val);
        }
    }

    fn env_lookup(&self, env: GcRef, name: &str) -> Option<GcRef> {
        match self.heap.get(env) {
            Value::Env { bindings, parent } => {
                if let Some(v) = bindings.get(name) {
                    Some(*v)
                } else if let Some(p) = parent {
                    self.env_lookup(*p, name)
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    /// Mutate an existing binding in the nearest scope that contains it.
    fn env_set(&mut self, env: GcRef, name: &str, val: GcRef) -> bool {
        // We need to walk the chain. Since we can't hold mutable refs while
        // traversing, we first find which env owns the name, then mutate.
        let target = self.find_env_with(env, name);
        if let Some(target_env) = target {
            if let Value::Env { bindings, .. } = self.heap.get_mut(target_env) {
                bindings.insert(name.to_string(), val);
                return true;
            }
        }
        false
    }

    fn find_env_with(&self, env: GcRef, name: &str) -> Option<GcRef> {
        match self.heap.get(env) {
            Value::Env { bindings, parent } => {
                if bindings.contains_key(name) {
                    Some(env)
                } else if let Some(p) = parent {
                    self.find_env_with(*p, name)
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    fn extend_env(&mut self, parent: GcRef) -> GcRef {
        self.heap.alloc(Value::Env {
            bindings: HashMap::new(),
            parent: Some(parent),
        })
    }

    // ── evaluation ──────────────────────────────────────────────────────────

    pub fn eval(&mut self, expr: &Expr, env: GcRef) -> Result<GcRef, String> {
        self.eval_inner(expr, env).map_err(|e| e.to_string())
    }

    fn eval_inner(&mut self, expr: &Expr, env: GcRef) -> EvalResult {
        match expr {
            Expr::IntLit(n, _) => Ok(self.heap.alloc(Value::Int(*n))),
            Expr::FloatLit(n, _) => Ok(self.heap.alloc(Value::Float(*n))),
            Expr::BoolLit(b, _) => Ok(self.heap.alloc(Value::Bool(*b))),
            Expr::StrLit(s, _) => Ok(self.heap.alloc(Value::Str(s.clone()))),
            Expr::UnitLit(_) => Ok(self.heap.alloc(Value::Unit)),

            Expr::Symbol(name, span) => {
                self.env_lookup(env, name).ok_or_else(|| {
                    EvalError::Runtime(format!(
                        "{}: undefined variable `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(),
                        name
                    ))
                })
            }

            Expr::Def { name, value, .. } => {
                let val = self.eval_inner(value, env)?;
                self.env_define(env, name, val);
                Ok(self.heap.alloc(Value::Unit))
            }

            Expr::Let { bindings, body, .. } => {
                let local = self.extend_env(env);
                for (name, _ty, val_expr) in bindings {
                    let val = self.eval_inner(val_expr, local)?;
                    self.env_define(local, name, val);
                }
                let mut result = self.heap.alloc(Value::Unit);
                for e in body {
                    result = self.eval_inner(e, local)?;
                }
                Ok(result)
            }

            Expr::Fn { params, body, .. } => {
                let param_names: Vec<String> = params.iter().map(|(n, _)| n.clone()).collect();
                let closure = self.heap.alloc(Value::Closure {
                    params: param_names,
                    body: body.clone(),
                    env,
                });
                Ok(closure)
            }

            Expr::If { cond, then_branch, else_branch, .. } => {
                let cv = self.eval_inner(cond, env)?;
                let b = match self.heap.get(cv) {
                    Value::Bool(b) => *b,
                    _ => return Err(EvalError::Runtime("if condition must be Bool".to_string())),
                };
                if b {
                    self.eval_inner(then_branch, env)
                } else {
                    self.eval_inner(else_branch, env)
                }
            }

            Expr::Do { exprs, .. } => {
                let mut result = self.heap.alloc(Value::Unit);
                for e in exprs {
                    result = self.eval_inner(e, env)?;
                }
                Ok(result)
            }

            Expr::While { cond, body, .. } => {
                loop {
                    let cv = self.eval_inner(cond, env)?;
                    let b = match self.heap.get(cv) {
                        Value::Bool(b) => *b,
                        _ => return Err(EvalError::Runtime("while condition must be Bool".to_string())),
                    };
                    if !b {
                        break;
                    }
                    for e in body {
                        self.eval_inner(e, env)?;
                    }
                }
                Ok(self.heap.alloc(Value::Unit))
            }

            Expr::ForEach { var, iterable, body, .. } => {
                let iter_val = self.eval_inner(iterable, env)?;
                let items: Vec<GcRef> = match self.heap.get(iter_val).clone() {
                    Value::Vec(rc) => rc.borrow().clone(),
                    Value::List(items) => items.clone(),
                    _ => return Err(EvalError::Runtime("for-each: expected iterable (Vec or List)".to_string())),
                };
                let loop_env = self.extend_env(env);
                let unit = self.heap.alloc(Value::Unit);
                self.env_define(loop_env, var, unit);
                for item in items {
                    self.env_set(loop_env, var, item);
                    for e in body {
                        self.eval_inner(e, loop_env)?;
                    }
                }
                Ok(self.heap.alloc(Value::Unit))
            }

            Expr::Match { expr, arms, span } => {
                let val = self.eval_inner(expr, env)?;
                for (pattern, body) in arms {
                    if let Some(match_env) = self.try_match(pattern, val, env) {
                        let mut result = self.heap.alloc(Value::Unit);
                        for e in body {
                            result = self.eval_inner(e, match_env)?;
                        }
                        return Ok(result);
                    }
                }
                Err(EvalError::Runtime(format!(
                    "{}: no matching pattern",
                    span.map(|s| s.to_string()).unwrap_or_default()
                )))
            }

            Expr::Set { name, value, span } => {
                let val = self.eval_inner(value, env)?;
                if !self.env_set(env, name, val) {
                    return Err(EvalError::Runtime(format!(
                        "{}: set! on undefined variable `{}`",
                        span.map(|s| s.to_string()).unwrap_or_default(),
                        name
                    )));
                }
                Ok(self.heap.alloc(Value::Unit))
            }

            Expr::Try { body, catch_var, handler, .. } => {
                let mut result = self.heap.alloc(Value::Unit);
                let body_result: EvalResult = (|| {
                    let mut r = self.heap.alloc(Value::Unit);
                    for e in body {
                        r = self.eval_inner(e, env)?;
                    }
                    Ok(r)
                })();
                match body_result {
                    Ok(v) => Ok(v),
                    Err(EvalError::Throw(msg)) => {
                        let handler_env = self.extend_env(env);
                        let msg_val = self.heap.alloc(Value::Str(msg));
                        self.env_define(handler_env, catch_var, msg_val);
                        for e in handler {
                            result = self.eval_inner(e, handler_env)?;
                        }
                        Ok(result)
                    }
                    Err(EvalError::Runtime(msg)) => {
                        let handler_env = self.extend_env(env);
                        let msg_val = self.heap.alloc(Value::Str(msg));
                        self.env_define(handler_env, catch_var, msg_val);
                        for e in handler {
                            result = self.eval_inner(e, handler_env)?;
                        }
                        Ok(result)
                    }
                }
            }

            Expr::Throw { value, .. } => {
                let val = self.eval_inner(value, env)?;
                let msg = self.value_to_string(val);
                Err(EvalError::Throw(msg))
            }

            Expr::Assert { cond, message, span } => {
                let cv = self.eval_inner(cond, env)?;
                let b = match self.heap.get(cv) {
                    Value::Bool(b) => *b,
                    _ => return Err(EvalError::Runtime("assert condition must be Bool".to_string())),
                };
                if !b {
                    let msg_val = self.eval_inner(message, env)?;
                    let msg = self.value_to_string(msg_val);
                    return Err(EvalError::Runtime(format!(
                        "{}: assertion failed: {}",
                        span.map(|s| s.to_string()).unwrap_or_default(),
                        msg
                    )));
                }
                Ok(self.heap.alloc(Value::Unit))
            }

            Expr::Call { func, args, span } => {
                // Short-circuit evaluation for `and` and `or`
                if let Expr::Symbol(ref name, _) = func.as_ref() {
                    if name == "and" && args.len() == 2 {
                        let a = self.eval_inner(&args[0], env)?;
                        let av = match self.heap.get(a) { Value::Bool(b) => *b, _ => true };
                        if !av {
                            return Ok(self.heap.alloc(Value::Bool(false)));
                        }
                        let b = self.eval_inner(&args[1], env)?;
                        let bv = match self.heap.get(b) { Value::Bool(b) => *b, _ => true };
                        return Ok(self.heap.alloc(Value::Bool(bv)));
                    }
                    if name == "or" && args.len() == 2 {
                        let a = self.eval_inner(&args[0], env)?;
                        let av = match self.heap.get(a) { Value::Bool(b) => *b, _ => false };
                        if av {
                            return Ok(self.heap.alloc(Value::Bool(true)));
                        }
                        let b = self.eval_inner(&args[1], env)?;
                        let bv = match self.heap.get(b) { Value::Bool(b) => *b, _ => false };
                        return Ok(self.heap.alloc(Value::Bool(bv)));
                    }
                }
                let fv = self.eval_inner(func, env)?;
                let mut arg_vals = Vec::new();
                for a in args {
                    arg_vals.push(self.eval_inner(a, env)?);
                }
                self.call_value(fv, &arg_vals, span.as_ref())
            }

            Expr::Spawn { body, .. } => {
                let closure_ref = self.eval_inner(body, env)?;
                let closure_val = self.heap.get(closure_ref).clone();
                match closure_val {
                    Value::Closure { params, body, env: cenv } => {
                        if !params.is_empty() {
                            return Err(EvalError::Runtime("spawn: closure must take zero arguments".to_string()));
                        }
                        let env_snapshot = self.snapshot_env(cenv);
                        let body_clone = body.clone();
                        std::thread::spawn(move || {
                            let mut child = Interpreter::new();
                            let child_env = child.restore_env(&env_snapshot);
                            for e in &body_clone {
                                if let Err(err) = child.eval(e, child_env) {
                                    eprintln!("spawn error: {}", err);
                                }
                            }
                        });
                        Ok(self.heap.alloc(Value::Unit))
                    }
                    _ => Err(EvalError::Runtime("spawn: expected a closure".to_string())),
                }
            }

            Expr::Chan { .. } => {
                let (tx, rx) = mpsc::channel();
                let handle = ChannelHandle {
                    sender: tx,
                    receiver: std::sync::Arc::new(std::sync::Mutex::new(rx)),
                };
                Ok(self.heap.alloc(Value::Channel(handle)))
            }

            Expr::Send { channel, value, .. } => {
                let ch = self.eval_inner(channel, env)?;
                let val = self.eval_inner(value, env)?;
                let serialized = self.serialize_value(val);
                match self.heap.get(ch) {
                    Value::Channel(handle) => {
                        let sender = handle.sender.clone();
                        sender.send(serialized).map_err(|e| EvalError::Runtime(format!("send error: {}", e)))?;
                        Ok(self.heap.alloc(Value::Unit))
                    }
                    _ => Err(EvalError::Runtime("send: expected a channel".to_string())),
                }
            }

            Expr::Recv { channel, .. } => {
                let ch = self.eval_inner(channel, env)?;
                match self.heap.get(ch).clone() {
                    Value::Channel(handle) => {
                        let rx = handle.receiver.lock().unwrap();
                        match rx.recv() {
                            Ok(sv) => Ok(self.deserialize_value(&sv)),
                            Err(_) => Err(EvalError::Runtime("recv: channel closed".to_string())),
                        }
                    }
                    _ => Err(EvalError::Runtime("recv: expected a channel".to_string())),
                }
            }

            Expr::Quote(inner, _) => self.quote_to_value(inner).map_err(EvalError::Runtime),

            Expr::Quasiquote(inner, _) => self.eval_quasiquote(inner, env),

            Expr::Unquote(inner, _) => self.eval_inner(inner, env),
            Expr::UnquoteSplicing(_, _) => {
                Err(EvalError::Runtime("unquote-splicing outside of quasiquote".to_string()))
            }

            Expr::DefMacro { .. } => Ok(self.heap.alloc(Value::Unit)),

            Expr::List(elems, _) => {
                let mut vals = Vec::new();
                for e in elems {
                    vals.push(self.eval_inner(e, env)?);
                }
                Ok(self.heap.alloc(Value::List(vals)))
            }
        }
    }

    // ── pattern matching ────────────────────────────────────────────────────

    fn try_match(&mut self, pattern: &Pattern, val: GcRef, env: GcRef) -> Option<GcRef> {
        match pattern {
            Pattern::Wildcard(_) => {
                Some(self.extend_env(env))
            }
            Pattern::Var(name, _) => {
                let match_env = self.extend_env(env);
                self.env_define(match_env, name, val);
                Some(match_env)
            }
            Pattern::IntPat(n, _) => {
                if let Value::Int(v) = self.heap.get(val) {
                    if *v == *n {
                        return Some(self.extend_env(env));
                    }
                }
                None
            }
            Pattern::FloatPat(n, _) => {
                if let Value::Float(v) = self.heap.get(val) {
                    if (*v - *n).abs() < f64::EPSILON {
                        return Some(self.extend_env(env));
                    }
                }
                None
            }
            Pattern::BoolPat(b, _) => {
                if let Value::Bool(v) = self.heap.get(val) {
                    if *v == *b {
                        return Some(self.extend_env(env));
                    }
                }
                None
            }
            Pattern::StrPat(s, _) => {
                if let Value::Str(v) = self.heap.get(val) {
                    if v == s {
                        return Some(self.extend_env(env));
                    }
                }
                None
            }
        }
    }

    fn call_value(
        &mut self,
        fv: GcRef,
        args: &[GcRef],
        span: Option<&crate::lexer::Span>,
    ) -> EvalResult {
        let func_val = self.heap.get(fv).clone();
        match func_val {
            Value::Closure { params, body, env: cenv } => {
                if params.len() != args.len() {
                    return Err(EvalError::Runtime(format!(
                        "{}: function expects {} args, got {}",
                        span.map(|s| s.to_string()).unwrap_or_default(),
                        params.len(),
                        args.len()
                    )));
                }
                let call_env = self.extend_env(cenv);
                for (name, val) in params.iter().zip(args.iter()) {
                    self.env_define(call_env, name, *val);
                }
                let mut result = self.heap.alloc(Value::Unit);
                for e in &body {
                    result = self.eval_inner(e, call_env)?;
                }
                Ok(result)
            }
            Value::Builtin(_name, func) => {
                func(self, args).map_err(EvalError::Runtime)
            }
            _ => Err(EvalError::Runtime(format!(
                "{}: cannot call non-function value of type `{}`",
                span.map(|s| s.to_string()).unwrap_or_default(),
                self.heap.get(fv).type_name()
            ))),
        }
    }

    // ── quoting helpers ─────────────────────────────────────────────────────

    fn quote_to_value(&mut self, expr: &Expr) -> Result<GcRef, String> {
        match expr {
            Expr::IntLit(n, _) => Ok(self.heap.alloc(Value::Int(*n))),
            Expr::FloatLit(n, _) => Ok(self.heap.alloc(Value::Float(*n))),
            Expr::BoolLit(b, _) => Ok(self.heap.alloc(Value::Bool(*b))),
            Expr::StrLit(s, _) => Ok(self.heap.alloc(Value::Str(s.clone()))),
            Expr::Symbol(s, _) => Ok(self.heap.alloc(Value::Symbol(s.clone()))),
            Expr::List(elems, _) => {
                let mut vals = Vec::new();
                for e in elems {
                    vals.push(self.quote_to_value(e)?);
                }
                Ok(self.heap.alloc(Value::List(vals)))
            }
            Expr::Call { func, args: call_args, .. } => {
                let mut vals = Vec::new();
                vals.push(self.quote_to_value(func)?);
                for e in call_args {
                    vals.push(self.quote_to_value(e)?);
                }
                Ok(self.heap.alloc(Value::List(vals)))
            }
            _ => Ok(self.heap.alloc(Value::Symbol(format!("{}", expr)))),
        }
    }

    fn eval_quasiquote(&mut self, expr: &Expr, env: GcRef) -> EvalResult {
        match expr {
            Expr::Unquote(inner, _) => self.eval_inner(inner, env),
            Expr::List(elems, _) => {
                let mut result = Vec::new();
                for e in elems {
                    match e {
                        Expr::UnquoteSplicing(inner, _) => {
                            let val = self.eval_inner(inner, env)?;
                            match self.heap.get(val) {
                                Value::List(items) => {
                                    result.extend(items.clone());
                                }
                                _ => result.push(val),
                            }
                        }
                        _ => {
                            result.push(self.eval_quasiquote(e, env)?);
                        }
                    }
                }
                Ok(self.heap.alloc(Value::List(result)))
            }
            _ => self.quote_to_value(expr).map_err(EvalError::Runtime),
        }
    }

    // ── environment snapshot for threads ─────────────────────────────────────

    fn snapshot_env(&self, env: GcRef) -> Vec<(String, SnapshotValue)> {
        let mut result = Vec::new();
        let mut visited = std::collections::HashSet::new();
        self.snapshot_env_inner(env, &mut result, &mut visited, 0);
        result
    }

    fn snapshot_env_inner(
        &self,
        env: GcRef,
        out: &mut Vec<(String, SnapshotValue)>,
        visited: &mut std::collections::HashSet<usize>,
        depth: usize,
    ) {
        if depth > 64 || !visited.insert(env.0) {
            return;
        }
        match self.heap.get(env) {
            Value::Env { bindings, parent } => {
                let parent_copy = *parent;
                let bindings_copy: Vec<(String, GcRef)> =
                    bindings.iter().map(|(k, v)| (k.clone(), *v)).collect();
                if let Some(p) = parent_copy {
                    self.snapshot_env_inner(p, out, visited, depth + 1);
                }
                for (k, v) in bindings_copy {
                    out.push((k, self.value_to_snapshot(v, visited, depth + 1)));
                }
            }
            _ => {}
        }
    }

    fn value_to_snapshot(
        &self,
        r: GcRef,
        visited: &mut std::collections::HashSet<usize>,
        depth: usize,
    ) -> SnapshotValue {
        if depth > 64 {
            return SnapshotValue::Unit;
        }
        match self.heap.get(r) {
            Value::Int(n) => SnapshotValue::Int(*n),
            Value::Float(n) => SnapshotValue::Float(*n),
            Value::Bool(b) => SnapshotValue::Bool(*b),
            Value::Str(s) => SnapshotValue::Str(s.clone()),
            Value::Unit => SnapshotValue::Unit,
            Value::Channel(h) => SnapshotValue::Channel(h.clone()),
            Value::Closure { params, body, env } => {
                let params_c = params.clone();
                let body_c = body.clone();
                let env_c = *env;
                let mut captured = Vec::new();
                self.snapshot_env_inner(env_c, &mut captured, visited, depth + 1);
                SnapshotValue::Closure {
                    params: params_c,
                    body: body_c,
                    captured,
                }
            }
            Value::Builtin(name, func) => SnapshotValue::Builtin(name.clone(), *func),
            _ => SnapshotValue::Unit,
        }
    }

    fn restore_env(&mut self, snapshot: &[(String, SnapshotValue)]) -> GcRef {
        let env = self.global_env;
        for (name, sv) in snapshot {
            let val = self.restore_snapshot_value(sv);
            self.env_define(env, name, val);
        }
        env
    }

    fn restore_snapshot_value(&mut self, sv: &SnapshotValue) -> GcRef {
        match sv {
            SnapshotValue::Int(n) => self.heap.alloc(Value::Int(*n)),
            SnapshotValue::Float(n) => self.heap.alloc(Value::Float(*n)),
            SnapshotValue::Bool(b) => self.heap.alloc(Value::Bool(*b)),
            SnapshotValue::Str(s) => self.heap.alloc(Value::Str(s.clone())),
            SnapshotValue::Unit => self.heap.alloc(Value::Unit),
            SnapshotValue::Channel(h) => self.heap.alloc(Value::Channel(h.clone())),
            SnapshotValue::Closure { params, body, captured } => {
                let closure_env = self.restore_env(captured);
                self.heap.alloc(Value::Closure {
                    params: params.clone(),
                    body: body.clone(),
                    env: closure_env,
                })
            }
            SnapshotValue::Builtin(name, func) => {
                self.heap.alloc(Value::Builtin(name.clone(), *func))
            }
        }
    }

    fn serialize_value(&self, r: GcRef) -> SerializedValue {
        match self.heap.get(r) {
            Value::Int(n) => SerializedValue::Int(*n),
            Value::Float(n) => SerializedValue::Float(*n),
            Value::Bool(b) => SerializedValue::Bool(*b),
            Value::Str(s) => SerializedValue::Str(s.clone()),
            _ => SerializedValue::Unit,
        }
    }

    fn deserialize_value(&mut self, sv: &SerializedValue) -> GcRef {
        match sv {
            SerializedValue::Int(n) => self.heap.alloc(Value::Int(*n)),
            SerializedValue::Float(n) => self.heap.alloc(Value::Float(*n)),
            SerializedValue::Bool(b) => self.heap.alloc(Value::Bool(*b)),
            SerializedValue::Str(s) => self.heap.alloc(Value::Str(s.clone())),
            SerializedValue::Unit => self.heap.alloc(Value::Unit),
        }
    }

    // ── value display ───────────────────────────────────────────────────────

    pub fn value_to_string(&self, r: GcRef) -> String {
        match self.heap.get(r) {
            Value::Int(n) => n.to_string(),
            Value::Float(n) => format!("{}", n),
            Value::Bool(b) => b.to_string(),
            Value::Str(s) => s.clone(),
            Value::Unit => "unit".to_string(),
            Value::Symbol(s) => s.clone(),
            Value::List(elems) => {
                let parts: Vec<String> = elems.iter().map(|e| self.value_to_string(*e)).collect();
                format!("[{}]", parts.join(" "))
            }
            Value::Closure { .. } => "<fn>".to_string(),
            Value::Builtin(name, _) => format!("<builtin:{}>", name),
            Value::Env { .. } => "<env>".to_string(),
            Value::Channel(_) => "<channel>".to_string(),
            Value::Vec(rc) => {
                let items: Vec<String> = rc.borrow().iter().map(|e| self.value_to_string(*e)).collect();
                format!("[{}]", items.join(" "))
            }
            Value::Map(rc) => {
                let items: Vec<String> = rc
                    .borrow()
                    .iter()
                    .map(|(k, v)| format!("{}: {}", k, self.value_to_string(*v)))
                    .collect();
                format!("{{{}}}", items.join(", "))
            }
        }
    }

    // ── run a program ───────────────────────────────────────────────────────

    pub fn run_program(&mut self, exprs: &[Expr]) -> Result<GcRef, String> {
        let env = self.global_env;
        for e in exprs {
            self.eval(e, env)?;
            // Safe GC point
            if self.heap.should_collect() {
                let roots = vec![self.global_env];
                self.heap.collect(&roots);
            }
        }
        // Look for `main` and call it
        if let Some(main_ref) = self.env_lookup(env, "main") {
            self.call_value(main_ref, &[], None).map_err(|e| e.to_string())
        } else {
            Ok(self.heap.alloc(Value::Unit))
        }
    }

    // ── builtin registration ────────────────────────────────────────────────

    fn register_builtins(&mut self) {
        let env = self.global_env;

        // Arithmetic
        self.register_builtin(env, "+", builtin_add);
        self.register_builtin(env, "-", builtin_sub);
        self.register_builtin(env, "*", builtin_mul);
        self.register_builtin(env, "/", builtin_div);
        self.register_builtin(env, "%", builtin_mod);

        // Float arithmetic
        self.register_builtin(env, "+.", builtin_fadd);
        self.register_builtin(env, "-.", builtin_fsub);
        self.register_builtin(env, "*.", builtin_fmul);
        self.register_builtin(env, "/.", builtin_fdiv);

        // Comparison
        self.register_builtin(env, "<", builtin_lt);
        self.register_builtin(env, ">", builtin_gt);
        self.register_builtin(env, "<=", builtin_le);
        self.register_builtin(env, ">=", builtin_ge);
        self.register_builtin(env, "=", builtin_eq);
        self.register_builtin(env, "!=", builtin_neq);
        self.register_builtin(env, "<.", builtin_flt);
        self.register_builtin(env, ">.", builtin_fgt);
        self.register_builtin(env, "<=.", builtin_fle);
        self.register_builtin(env, ">=.", builtin_fge);

        // Logical
        self.register_builtin(env, "and", builtin_and);
        self.register_builtin(env, "or", builtin_or);
        self.register_builtin(env, "not", builtin_not);

        // I/O
        self.register_builtin(env, "print", builtin_print);
        self.register_builtin(env, "println", builtin_println);
        self.register_builtin(env, "eprint", builtin_eprint);
        self.register_builtin(env, "eprintln", builtin_eprintln);
        self.register_builtin(env, "read-line", builtin_read_line);
        self.register_builtin(env, "format", builtin_format);

        // String
        self.register_builtin(env, "to-string", builtin_to_string);
        self.register_builtin(env, "string-append", builtin_string_append);
        self.register_builtin(env, "string-length", builtin_string_length);
        self.register_builtin(env, "substring", builtin_substring);
        self.register_builtin(env, "string-contains", builtin_string_contains);
        self.register_builtin(env, "string-index-of", builtin_string_index_of);
        self.register_builtin(env, "string-replace", builtin_string_replace);
        self.register_builtin(env, "string-split", builtin_string_split);
        self.register_builtin(env, "string-join", builtin_string_join);
        self.register_builtin(env, "string-trim", builtin_string_trim);
        self.register_builtin(env, "string-upper", builtin_string_upper);
        self.register_builtin(env, "string-lower", builtin_string_lower);
        self.register_builtin(env, "string-starts-with", builtin_string_starts_with);
        self.register_builtin(env, "string-ends-with", builtin_string_ends_with);
        self.register_builtin(env, "string-reverse", builtin_string_reverse);
        self.register_builtin(env, "string-repeat", builtin_string_repeat);
        self.register_builtin(env, "char-at", builtin_char_at);
        self.register_builtin(env, "string->int", builtin_string_to_int);
        self.register_builtin(env, "string->float", builtin_string_to_float);

        // Math
        self.register_builtin(env, "abs", builtin_abs);
        self.register_builtin(env, "min", builtin_min);
        self.register_builtin(env, "max", builtin_max);
        self.register_builtin(env, "float->int", builtin_float_to_int);
        self.register_builtin(env, "int->float", builtin_int_to_float);
        self.register_builtin(env, "sqrt", builtin_sqrt);
        self.register_builtin(env, "pow", builtin_pow);
        self.register_builtin(env, "sin", builtin_sin);
        self.register_builtin(env, "cos", builtin_cos);
        self.register_builtin(env, "tan", builtin_tan);
        self.register_builtin(env, "log", builtin_log);
        self.register_builtin(env, "exp", builtin_exp);
        self.register_builtin(env, "floor", builtin_floor);
        self.register_builtin(env, "ceil", builtin_ceil);
        self.register_builtin(env, "round", builtin_round);
        self.register_builtin(env, "random", builtin_random);
        self.register_builtin(env, "random-int", builtin_random_int);
        self.register_builtin(env, "pi", builtin_pi);

        // Vec
        self.register_builtin(env, "vec", builtin_vec);
        self.register_builtin(env, "vec-of", builtin_vec_of);
        self.register_builtin(env, "vec-push", builtin_vec_push);
        self.register_builtin(env, "vec-get", builtin_vec_get);
        self.register_builtin(env, "vec-set", builtin_vec_set);
        self.register_builtin(env, "vec-len", builtin_vec_len);
        self.register_builtin(env, "vec-pop", builtin_vec_pop);
        self.register_builtin(env, "vec-slice", builtin_vec_slice);
        self.register_builtin(env, "vec-reverse", builtin_vec_reverse);
        self.register_builtin(env, "vec-sort", builtin_vec_sort);
        self.register_builtin(env, "vec-contains", builtin_vec_contains);
        self.register_builtin(env, "vec-index-of", builtin_vec_index_of);
        self.register_builtin(env, "vec-concat", builtin_vec_concat);
        self.register_builtin(env, "range", builtin_range);

        // Higher-order
        self.register_builtin(env, "map-fn", builtin_map_fn);
        self.register_builtin(env, "filter", builtin_filter);
        self.register_builtin(env, "fold", builtin_fold);
        self.register_builtin(env, "for-each-fn", builtin_for_each_fn);
        self.register_builtin(env, "apply", builtin_apply);

        // Map
        self.register_builtin(env, "map", builtin_map);
        self.register_builtin(env, "map-set", builtin_map_set);
        self.register_builtin(env, "map-get", builtin_map_get);
        self.register_builtin(env, "map-len", builtin_map_len);
        self.register_builtin(env, "map-has", builtin_map_has);
        self.register_builtin(env, "map-remove", builtin_map_remove);
        self.register_builtin(env, "map-keys", builtin_map_keys);
        self.register_builtin(env, "map-values", builtin_map_values);

        // Type predicates
        self.register_builtin(env, "int?", builtin_is_int);
        self.register_builtin(env, "float?", builtin_is_float);
        self.register_builtin(env, "str?", builtin_is_str);
        self.register_builtin(env, "bool?", builtin_is_bool);
        self.register_builtin(env, "unit?", builtin_is_unit);
        self.register_builtin(env, "fn?", builtin_is_fn);
        self.register_builtin(env, "vec?", builtin_is_vec);
        self.register_builtin(env, "map?", builtin_is_map);
        self.register_builtin(env, "chan?", builtin_is_chan);
        self.register_builtin(env, "nil?", builtin_is_unit);
        self.register_builtin(env, "type-of", builtin_type_of);

        // File I/O
        self.register_builtin(env, "file-read", builtin_file_read);
        self.register_builtin(env, "file-write", builtin_file_write);
        self.register_builtin(env, "file-append", builtin_file_append);
        self.register_builtin(env, "file-exists", builtin_file_exists);

        // System
        self.register_builtin(env, "exit", builtin_exit);
        self.register_builtin(env, "time-ms", builtin_time_ms);
        self.register_builtin(env, "sleep-ms", builtin_sleep_ms);
        self.register_builtin(env, "env-get", builtin_env_get);
        self.register_builtin(env, "error", builtin_error);

        // Macro helpers
        self.register_builtin(env, "list?", builtin_is_list);
        self.register_builtin(env, "list-len", builtin_list_len);
        self.register_builtin(env, "list-head", builtin_list_head);
        self.register_builtin(env, "list-tail", builtin_list_tail);
        self.register_builtin(env, "list-cons", builtin_list_cons);
        self.register_builtin(env, "list-append", builtin_list_append);
        self.register_builtin(env, "symbol?", builtin_is_symbol);
        self.register_builtin(env, "symbol=", builtin_symbol_eq);
    }

    fn register_builtin(
        &mut self,
        env: GcRef,
        name: &str,
        func: fn(&mut Interpreter, &[GcRef]) -> Result<GcRef, String>,
    ) {
        let val = self.heap.alloc(Value::Builtin(name.to_string(), func));
        self.env_define(env, name, val);
    }
}

// ── Snapshot value for thread transfer ──────────────────────────────────────

#[derive(Clone)]
enum SnapshotValue {
    Int(i64),
    Float(f64),
    Bool(bool),
    Str(String),
    Unit,
    Channel(ChannelHandle),
    Closure {
        params: Vec<String>,
        body: Vec<crate::ast::Expr>,
        captured: Vec<(String, SnapshotValue)>,
    },
    Builtin(String, fn(&mut Interpreter, &[GcRef]) -> Result<GcRef, String>),
}

// ── Builtin helper functions ────────────────────────────────────────────────

fn get_int(interp: &Interpreter, r: GcRef) -> Result<i64, String> {
    match interp.heap.get(r) {
        Value::Int(n) => Ok(*n),
        other => Err(format!("expected Int, got {}", other.type_name())),
    }
}

fn get_float(interp: &Interpreter, r: GcRef) -> Result<f64, String> {
    match interp.heap.get(r) {
        Value::Float(n) => Ok(*n),
        other => Err(format!("expected Float, got {}", other.type_name())),
    }
}

fn get_bool(interp: &Interpreter, r: GcRef) -> Result<bool, String> {
    match interp.heap.get(r) {
        Value::Bool(b) => Ok(*b),
        other => Err(format!("expected Bool, got {}", other.type_name())),
    }
}

fn get_str(interp: &Interpreter, r: GcRef) -> Result<String, String> {
    match interp.heap.get(r) {
        Value::Str(s) => Ok(s.clone()),
        other => Err(format!("expected Str, got {}", other.type_name())),
    }
}

// ── Arithmetic builtins ─────────────────────────────────────────────────────

fn builtin_add(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Int(a + b)))
}

fn builtin_sub(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Int(a - b)))
}

fn builtin_mul(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Int(a * b)))
}

fn builtin_div(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    if b == 0 { return Err("division by zero".to_string()); }
    Ok(interp.heap.alloc(Value::Int(a / b)))
}

fn builtin_mod(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    if b == 0 { return Err("modulo by zero".to_string()); }
    Ok(interp.heap.alloc(Value::Int(a % b)))
}

fn builtin_fadd(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Float(a + b)))
}

fn builtin_fsub(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Float(a - b)))
}

fn builtin_fmul(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Float(a * b)))
}

fn builtin_fdiv(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    if b == 0.0 { return Err("float division by zero".to_string()); }
    Ok(interp.heap.alloc(Value::Float(a / b)))
}

// ── Comparison builtins ─────────────────────────────────────────────────────

fn builtin_lt(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a < b)))
}

fn builtin_gt(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a > b)))
}

fn builtin_le(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a <= b)))
}

fn builtin_ge(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a >= b)))
}

fn builtin_eq(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let result = values_equal(interp, args[0], args[1]);
    Ok(interp.heap.alloc(Value::Bool(result)))
}

fn builtin_neq(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let result = values_equal(interp, args[0], args[1]);
    Ok(interp.heap.alloc(Value::Bool(!result)))
}

fn values_equal(interp: &Interpreter, a: GcRef, b: GcRef) -> bool {
    match (interp.heap.get(a), interp.heap.get(b)) {
        (Value::Int(x), Value::Int(y)) => x == y,
        (Value::Float(x), Value::Float(y)) => x == y,
        (Value::Bool(x), Value::Bool(y)) => x == y,
        (Value::Str(x), Value::Str(y)) => x == y,
        (Value::Unit, Value::Unit) => true,
        (Value::Symbol(x), Value::Symbol(y)) => x == y,
        _ => false,
    }
}

fn builtin_flt(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a < b)))
}

fn builtin_fgt(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a > b)))
}

fn builtin_fle(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a <= b)))
}

fn builtin_fge(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_float(interp, args[0])?;
    let b = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a >= b)))
}

// ── Logical builtins ────────────────────────────────────────────────────────

fn builtin_and(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_bool(interp, args[0])?;
    let b = get_bool(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a && b)))
}

fn builtin_or(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_bool(interp, args[0])?;
    let b = get_bool(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(a || b)))
}

fn builtin_not(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_bool(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Bool(!a)))
}

// ── I/O builtins ────────────────────────────────────────────────────────────

fn builtin_print(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = interp.value_to_string(args[0]);
    print!("{}", s);
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_println(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = interp.value_to_string(args[0]);
    println!("{}", s);
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_eprint(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = interp.value_to_string(args[0]);
    eprint!("{}", s);
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_eprintln(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = interp.value_to_string(args[0]);
    eprintln!("{}", s);
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_read_line(interp: &mut Interpreter, _args: &[GcRef]) -> Result<GcRef, String> {
    use std::io::Write;
    std::io::stdout().flush().ok();
    let mut input = String::new();
    std::io::stdin()
        .read_line(&mut input)
        .map_err(|e| format!("read-line error: {}", e))?;
    let trimmed = input.trim_end_matches('\n').trim_end_matches('\r').to_string();
    Ok(interp.heap.alloc(Value::Str(trimmed)))
}

fn builtin_format(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let template = get_str(interp, args[0])?;
    let val = interp.value_to_string(args[1]);
    let result = template.replace("{}", &val);
    Ok(interp.heap.alloc(Value::Str(result)))
}

// ── String builtins ─────────────────────────────────────────────────────────

fn builtin_to_string(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = interp.value_to_string(args[0]);
    Ok(interp.heap.alloc(Value::Str(s)))
}

fn builtin_string_append(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_str(interp, args[0])?;
    let b = get_str(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Str(format!("{}{}", a, b))))
}

fn builtin_string_length(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Int(s.len() as i64)))
}

fn builtin_substring(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let start = get_int(interp, args[1])? as usize;
    let end = get_int(interp, args[2])? as usize;
    let chars: Vec<char> = s.chars().collect();
    if start > chars.len() || end > chars.len() || start > end {
        return Err(format!("substring: index out of bounds ({}, {} for len {})", start, end, chars.len()));
    }
    let result: String = chars[start..end].iter().collect();
    Ok(interp.heap.alloc(Value::Str(result)))
}

fn builtin_string_contains(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let sub = get_str(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(s.contains(&sub))))
}

fn builtin_string_index_of(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let sub = get_str(interp, args[1])?;
    let idx = s.find(&sub).map(|i| i as i64).unwrap_or(-1);
    Ok(interp.heap.alloc(Value::Int(idx)))
}

fn builtin_string_replace(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let from = get_str(interp, args[1])?;
    let to = get_str(interp, args[2])?;
    Ok(interp.heap.alloc(Value::Str(s.replace(&from, &to))))
}

fn builtin_string_split(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let sep = get_str(interp, args[1])?;
    let parts: Vec<GcRef> = s.split(&sep)
        .map(|p| interp.heap.alloc(Value::Str(p.to_string())))
        .collect();
    Ok(interp.heap.alloc(Value::Vec(RefCell::new(parts))))
}

fn builtin_string_join(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    let sep = get_str(interp, args[1])?;
    match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => {
            let items = rc.borrow();
            let parts: Vec<String> = items.iter().map(|r| interp.value_to_string(*r)).collect();
            Ok(interp.heap.alloc(Value::Str(parts.join(&sep))))
        }
        _ => Err("string-join: expected Vec".to_string()),
    }
}

fn builtin_string_trim(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Str(s.trim().to_string())))
}

fn builtin_string_upper(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Str(s.to_uppercase())))
}

fn builtin_string_lower(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Str(s.to_lowercase())))
}

fn builtin_string_starts_with(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let prefix = get_str(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(s.starts_with(&prefix))))
}

fn builtin_string_ends_with(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let suffix = get_str(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Bool(s.ends_with(&suffix))))
}

fn builtin_string_reverse(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Str(s.chars().rev().collect())))
}

fn builtin_string_repeat(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let n = get_int(interp, args[1])? as usize;
    Ok(interp.heap.alloc(Value::Str(s.repeat(n))))
}

fn builtin_char_at(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let idx = get_int(interp, args[1])? as usize;
    let chars: Vec<char> = s.chars().collect();
    if idx >= chars.len() {
        return Err(format!("char-at: index {} out of bounds (len {})", idx, chars.len()));
    }
    Ok(interp.heap.alloc(Value::Str(chars[idx].to_string())))
}

fn builtin_string_to_int(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let n: i64 = s.trim().parse().map_err(|e| format!("string->int: {}", e))?;
    Ok(interp.heap.alloc(Value::Int(n)))
}

fn builtin_string_to_float(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let s = get_str(interp, args[0])?;
    let n: f64 = s.trim().parse().map_err(|e| format!("string->float: {}", e))?;
    Ok(interp.heap.alloc(Value::Float(n)))
}

// ── Math builtins ───────────────────────────────────────────────────────────

fn builtin_abs(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_int(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Int(n.abs())))
}

fn builtin_min(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Int(a.min(b))))
}

fn builtin_max(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = get_int(interp, args[0])?;
    let b = get_int(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Int(a.max(b))))
}

fn builtin_float_to_int(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Int(n as i64)))
}

fn builtin_int_to_float(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_int(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n as f64)))
}

fn builtin_sqrt(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.sqrt())))
}

fn builtin_pow(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let base = get_float(interp, args[0])?;
    let exp = get_float(interp, args[1])?;
    Ok(interp.heap.alloc(Value::Float(base.powf(exp))))
}

fn builtin_sin(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.sin())))
}

fn builtin_cos(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.cos())))
}

fn builtin_tan(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.tan())))
}

fn builtin_log(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.ln())))
}

fn builtin_exp(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.exp())))
}

fn builtin_floor(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.floor())))
}

fn builtin_ceil(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.ceil())))
}

fn builtin_round(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let n = get_float(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Float(n.round())))
}

fn builtin_random(interp: &mut Interpreter, _args: &[GcRef]) -> Result<GcRef, String> {
    // Simple pseudo-random using time
    let t = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .subsec_nanos();
    let r = (t as f64) / (u32::MAX as f64);
    Ok(interp.heap.alloc(Value::Float(r)))
}

fn builtin_random_int(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let lo = get_int(interp, args[0])?;
    let hi = get_int(interp, args[1])?;
    if lo >= hi { return Err("random-int: lo must be < hi".to_string()); }
    let t = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .subsec_nanos() as i64;
    let range = hi - lo;
    let r = lo + (t.abs() % range);
    Ok(interp.heap.alloc(Value::Int(r)))
}

fn builtin_pi(interp: &mut Interpreter, _args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Float(std::f64::consts::PI)))
}

// ── Vec builtins ────────────────────────────────────────────────────────────

fn builtin_vec(interp: &mut Interpreter, _args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Vec(RefCell::new(Vec::new()))))
}

fn builtin_vec_of(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    // vec-of takes variadic args (but we receive them as a single vec)
    // Actually, since our call convention passes all args, we just wrap them
    let items: Vec<GcRef> = args.to_vec();
    Ok(interp.heap.alloc(Value::Vec(RefCell::new(items))))
}

fn builtin_vec_push(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    let val = args[1];
    match interp.heap.get(vec_ref) {
        Value::Vec(rc) => {
            rc.borrow_mut().push(val);
            Ok(interp.heap.alloc(Value::Unit))
        }
        _ => Err("vec-push: expected Vec".to_string()),
    }
}

fn builtin_vec_get(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    let idx = get_int(interp, args[1])? as usize;
    match interp.heap.get(vec_ref) {
        Value::Vec(rc) => {
            let items = rc.borrow();
            items.get(idx).copied()
                .ok_or_else(|| format!("vec-get: index {} out of bounds (len {})", idx, items.len()))
        }
        _ => Err("vec-get: expected Vec".to_string()),
    }
}

fn builtin_vec_set(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    let idx = get_int(interp, args[1])? as usize;
    let val = args[2];
    match interp.heap.get(vec_ref) {
        Value::Vec(rc) => {
            let mut items = rc.borrow_mut();
            if idx >= items.len() {
                return Err(format!("vec-set: index {} out of bounds (len {})", idx, items.len()));
            }
            items[idx] = val;
            drop(items);
            Ok(interp.heap.alloc(Value::Unit))
        }
        _ => Err("vec-set: expected Vec".to_string()),
    }
}

fn builtin_vec_len(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    match interp.heap.get(vec_ref) {
        Value::Vec(rc) => {
            let len = rc.borrow().len() as i64;
            Ok(interp.heap.alloc(Value::Int(len)))
        }
        _ => Err("vec-len: expected Vec".to_string()),
    }
}

fn builtin_vec_pop(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    match interp.heap.get(vec_ref) {
        Value::Vec(rc) => {
            rc.borrow_mut().pop()
                .ok_or_else(|| "vec-pop: empty vec".to_string())
        }
        _ => Err("vec-pop: expected Vec".to_string()),
    }
}

fn builtin_vec_slice(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    let start = get_int(interp, args[1])? as usize;
    let end = get_int(interp, args[2])? as usize;
    match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => {
            let items = rc.borrow();
            if start > items.len() || end > items.len() || start > end {
                return Err(format!("vec-slice: index out of bounds ({}, {} for len {})", start, end, items.len()));
            }
            let slice = items[start..end].to_vec();
            Ok(interp.heap.alloc(Value::Vec(RefCell::new(slice))))
        }
        _ => Err("vec-slice: expected Vec".to_string()),
    }
}

fn builtin_vec_reverse(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => {
            let mut items = rc.borrow().clone();
            items.reverse();
            Ok(interp.heap.alloc(Value::Vec(RefCell::new(items))))
        }
        _ => Err("vec-reverse: expected Vec".to_string()),
    }
}

fn builtin_vec_sort(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => {
            let items = rc.borrow().clone();
            // Sort by converting to sortable keys
            let mut pairs: Vec<(i64, GcRef)> = items.iter().map(|r| {
                let key = match interp.heap.get(*r) {
                    Value::Int(n) => *n,
                    Value::Str(s) => {
                        // Sort strings by first char code
                        s.chars().next().map(|c| c as i64).unwrap_or(0)
                    }
                    _ => 0,
                };
                (key, *r)
            }).collect();
            pairs.sort_by_key(|(k, _)| *k);
            let sorted: Vec<GcRef> = pairs.into_iter().map(|(_, r)| r).collect();
            Ok(interp.heap.alloc(Value::Vec(RefCell::new(sorted))))
        }
        _ => Err("vec-sort: expected Vec".to_string()),
    }
}

fn builtin_vec_contains(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    let target = args[1];
    match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => {
            let items = rc.borrow();
            let found = items.iter().any(|r| values_equal(interp, *r, target));
            Ok(interp.heap.alloc(Value::Bool(found)))
        }
        _ => Err("vec-contains: expected Vec".to_string()),
    }
}

fn builtin_vec_index_of(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let vec_ref = args[0];
    let target = args[1];
    match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => {
            let items = rc.borrow();
            let idx = items.iter().position(|r| values_equal(interp, *r, target))
                .map(|i| i as i64)
                .unwrap_or(-1);
            Ok(interp.heap.alloc(Value::Int(idx)))
        }
        _ => Err("vec-index-of: expected Vec".to_string()),
    }
}

fn builtin_vec_concat(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = args[0];
    let b = args[1];
    let items_a = match interp.heap.get(a).clone() {
        Value::Vec(rc) => rc.borrow().clone(),
        _ => return Err("vec-concat: first arg must be Vec".to_string()),
    };
    let items_b = match interp.heap.get(b).clone() {
        Value::Vec(rc) => rc.borrow().clone(),
        _ => return Err("vec-concat: second arg must be Vec".to_string()),
    };
    let mut result = items_a;
    result.extend(items_b);
    Ok(interp.heap.alloc(Value::Vec(RefCell::new(result))))
}

fn builtin_range(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let start = get_int(interp, args[0])?;
    let end = get_int(interp, args[1])?;
    let items: Vec<GcRef> = (start..end)
        .map(|i| interp.heap.alloc(Value::Int(i)))
        .collect();
    Ok(interp.heap.alloc(Value::Vec(RefCell::new(items))))
}

// ── Higher-order builtins ───────────────────────────────────────────────────

fn builtin_map_fn(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let func = args[0];
    let vec_ref = args[1];
    let items = match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => rc.borrow().clone(),
        Value::List(items) => items,
        _ => return Err("map-fn: expected Vec or List".to_string()),
    };
    let mut result = Vec::new();
    for item in items {
        let r = interp.call_value(func, &[item], None).map_err(|e| e.to_string())?;
        result.push(r);
    }
    Ok(interp.heap.alloc(Value::Vec(RefCell::new(result))))
}

fn builtin_filter(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let func = args[0];
    let vec_ref = args[1];
    let items = match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => rc.borrow().clone(),
        Value::List(items) => items,
        _ => return Err("filter: expected Vec or List".to_string()),
    };
    let mut result = Vec::new();
    for item in items {
        let r = interp.call_value(func, &[item], None).map_err(|e| e.to_string())?;
        if let Value::Bool(true) = interp.heap.get(r) {
            result.push(item);
        }
    }
    Ok(interp.heap.alloc(Value::Vec(RefCell::new(result))))
}

fn builtin_fold(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let func = args[0];
    let mut acc = args[1];
    let vec_ref = args[2];
    let items = match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => rc.borrow().clone(),
        Value::List(items) => items,
        _ => return Err("fold: expected Vec or List".to_string()),
    };
    for item in items {
        acc = interp.call_value(func, &[acc, item], None).map_err(|e| e.to_string())?;
    }
    Ok(acc)
}

fn builtin_for_each_fn(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let func = args[0];
    let vec_ref = args[1];
    let items = match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => rc.borrow().clone(),
        Value::List(items) => items,
        _ => return Err("for-each-fn: expected Vec or List".to_string()),
    };
    for item in items {
        interp.call_value(func, &[item], None).map_err(|e| e.to_string())?;
    }
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_apply(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let func = args[0];
    let vec_ref = args[1];
    let items = match interp.heap.get(vec_ref).clone() {
        Value::Vec(rc) => rc.borrow().clone(),
        Value::List(items) => items,
        _ => return Err("apply: expected Vec or List as second arg".to_string()),
    };
    interp.call_value(func, &items, None).map_err(|e| e.to_string())
}

// ── Map builtins ────────────────────────────────────────────────────────────

fn builtin_map(interp: &mut Interpreter, _args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Map(RefCell::new(HashMap::new()))))
}

fn builtin_map_set(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let map_ref = args[0];
    let key = get_str(interp, args[1])?;
    let val = args[2];
    match interp.heap.get(map_ref) {
        Value::Map(rc) => {
            rc.borrow_mut().insert(key, val);
            Ok(interp.heap.alloc(Value::Unit))
        }
        _ => Err("map-set: expected Map".to_string()),
    }
}

fn builtin_map_get(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let map_ref = args[0];
    let key = get_str(interp, args[1])?;
    match interp.heap.get(map_ref) {
        Value::Map(rc) => {
            let items = rc.borrow();
            items.get(&key).copied()
                .ok_or_else(|| format!("map-get: key `{}` not found", key))
        }
        _ => Err("map-get: expected Map".to_string()),
    }
}

fn builtin_map_len(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let map_ref = args[0];
    match interp.heap.get(map_ref) {
        Value::Map(rc) => {
            let len = rc.borrow().len() as i64;
            Ok(interp.heap.alloc(Value::Int(len)))
        }
        _ => Err("map-len: expected Map".to_string()),
    }
}

fn builtin_map_has(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let map_ref = args[0];
    let key = get_str(interp, args[1])?;
    match interp.heap.get(map_ref) {
        Value::Map(rc) => {
            let has = rc.borrow().contains_key(&key);
            Ok(interp.heap.alloc(Value::Bool(has)))
        }
        _ => Err("map-has: expected Map".to_string()),
    }
}

fn builtin_map_remove(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let map_ref = args[0];
    let key = get_str(interp, args[1])?;
    match interp.heap.get(map_ref) {
        Value::Map(rc) => {
            rc.borrow_mut().remove(&key);
            Ok(interp.heap.alloc(Value::Unit))
        }
        _ => Err("map-remove: expected Map".to_string()),
    }
}

fn builtin_map_keys(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let map_ref = args[0];
    match interp.heap.get(map_ref).clone() {
        Value::Map(rc) => {
            let keys: Vec<GcRef> = rc.borrow().keys()
                .map(|k| interp.heap.alloc(Value::Str(k.clone())))
                .collect();
            Ok(interp.heap.alloc(Value::Vec(RefCell::new(keys))))
        }
        _ => Err("map-keys: expected Map".to_string()),
    }
}

fn builtin_map_values(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let map_ref = args[0];
    match interp.heap.get(map_ref).clone() {
        Value::Map(rc) => {
            let vals: Vec<GcRef> = rc.borrow().values().copied().collect();
            Ok(interp.heap.alloc(Value::Vec(RefCell::new(vals))))
        }
        _ => Err("map-values: expected Map".to_string()),
    }
}

// ── Type predicate builtins ─────────────────────────────────────────────────

fn builtin_is_int(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Int(_)))))
}

fn builtin_is_float(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Float(_)))))
}

fn builtin_is_str(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Str(_)))))
}

fn builtin_is_bool(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Bool(_)))))
}

fn builtin_is_unit(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Unit))))
}

fn builtin_is_fn(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Closure { .. } | Value::Builtin(_, _)))))
}

fn builtin_is_vec(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Vec(_)))))
}

fn builtin_is_map(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Map(_)))))
}

fn builtin_is_chan(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    Ok(interp.heap.alloc(Value::Bool(matches!(interp.heap.get(args[0]), Value::Channel(_)))))
}

fn builtin_type_of(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let name = interp.heap.get(args[0]).type_name().to_string();
    Ok(interp.heap.alloc(Value::Str(name)))
}

// ── File I/O builtins ───────────────────────────────────────────────────────

fn builtin_file_read(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let path = get_str(interp, args[0])?;
    let content = std::fs::read_to_string(&path)
        .map_err(|e| format!("file-read: {}", e))?;
    Ok(interp.heap.alloc(Value::Str(content)))
}

fn builtin_file_write(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let path = get_str(interp, args[0])?;
    let content = get_str(interp, args[1])?;
    std::fs::write(&path, &content)
        .map_err(|e| format!("file-write: {}", e))?;
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_file_append(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    use std::io::Write;
    let path = get_str(interp, args[0])?;
    let content = get_str(interp, args[1])?;
    let mut file = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(&path)
        .map_err(|e| format!("file-append: {}", e))?;
    file.write_all(content.as_bytes())
        .map_err(|e| format!("file-append: {}", e))?;
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_file_exists(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let path = get_str(interp, args[0])?;
    Ok(interp.heap.alloc(Value::Bool(std::path::Path::new(&path).exists())))
}

// ── System builtins ─────────────────────────────────────────────────────────

fn builtin_exit(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let code = get_int(interp, args[0])? as i32;
    std::process::exit(code);
}

fn builtin_time_ms(interp: &mut Interpreter, _args: &[GcRef]) -> Result<GcRef, String> {
    let ms = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_millis() as i64;
    Ok(interp.heap.alloc(Value::Int(ms)))
}

fn builtin_sleep_ms(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let ms = get_int(interp, args[0])? as u64;
    std::thread::sleep(std::time::Duration::from_millis(ms));
    Ok(interp.heap.alloc(Value::Unit))
}

fn builtin_env_get(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let name = get_str(interp, args[0])?;
    let val = std::env::var(&name).unwrap_or_default();
    Ok(interp.heap.alloc(Value::Str(val)))
}

fn builtin_error(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let msg = get_str(interp, args[0])?;
    Err(msg)
}

// ── Macro helper builtins ───────────────────────────────────────────────────

fn builtin_is_list(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let result = matches!(interp.heap.get(args[0]), Value::List(_));
    Ok(interp.heap.alloc(Value::Bool(result)))
}

fn builtin_list_len(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    match interp.heap.get(args[0]) {
        Value::List(items) => Ok(interp.heap.alloc(Value::Int(items.len() as i64))),
        _ => Err("list-len: expected List".to_string()),
    }
}

fn builtin_list_head(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    match interp.heap.get(args[0]) {
        Value::List(items) => {
            if items.is_empty() {
                Err("list-head: empty list".to_string())
            } else {
                Ok(items[0])
            }
        }
        _ => Err("list-head: expected List".to_string()),
    }
}

fn builtin_list_tail(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    match interp.heap.get(args[0]).clone() {
        Value::List(items) => {
            if items.is_empty() {
                Err("list-tail: empty list".to_string())
            } else {
                let tail = items[1..].to_vec();
                Ok(interp.heap.alloc(Value::List(tail)))
            }
        }
        _ => Err("list-tail: expected List".to_string()),
    }
}

fn builtin_list_cons(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let head = args[0];
    match interp.heap.get(args[1]).clone() {
        Value::List(items) => {
            let mut new_list = vec![head];
            new_list.extend(items);
            Ok(interp.heap.alloc(Value::List(new_list)))
        }
        _ => Err("list-cons: second argument must be List".to_string()),
    }
}

fn builtin_list_append(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let a = match interp.heap.get(args[0]).clone() {
        Value::List(items) => items,
        _ => return Err("list-append: first argument must be List".to_string()),
    };
    let b = match interp.heap.get(args[1]).clone() {
        Value::List(items) => items,
        _ => return Err("list-append: second argument must be List".to_string()),
    };
    let mut result = a;
    result.extend(b);
    Ok(interp.heap.alloc(Value::List(result)))
}

fn builtin_is_symbol(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    let result = matches!(interp.heap.get(args[0]), Value::Symbol(_));
    Ok(interp.heap.alloc(Value::Bool(result)))
}

fn builtin_symbol_eq(interp: &mut Interpreter, args: &[GcRef]) -> Result<GcRef, String> {
    match (interp.heap.get(args[0]), interp.heap.get(args[1])) {
        (Value::Symbol(a), Value::Symbol(b)) => Ok(interp.heap.alloc(Value::Bool(a == b))),
        _ => Ok(interp.heap.alloc(Value::Bool(false))),
    }
}
