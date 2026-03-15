// ─── AILISP Parser ──────────────────────────────────────────────────────────
// Recursive-descent parser that turns a token stream into `Vec<Expr>`.
// Bracket-based S-expressions: `[op args ...]`.

use crate::ast::{Expr, Pattern, TypeExpr};
use crate::lexer::{Span, Token};

pub struct Parser {
    tokens: Vec<(Token, Span)>,
    pos: usize,
}

impl Parser {
    pub fn new(tokens: Vec<(Token, Span)>) -> Self {
        Parser { tokens, pos: 0 }
    }

    // Parse the entire token stream into a list of top-level expressions.
    pub fn parse_program(&mut self) -> Result<Vec<Expr>, String> {
        let mut exprs = Vec::new();
        while !self.at_eof() {
            exprs.push(self.parse_expr()?);
        }
        Ok(exprs)
    }

    // ── helpers ─────────────────────────────────────────────────────────────

    fn peek(&self) -> &Token {
        &self.tokens[self.pos].0
    }

    fn span(&self) -> Span {
        self.tokens[self.pos].1
    }

    fn at_eof(&self) -> bool {
        matches!(self.peek(), Token::Eof)
    }

    fn advance(&mut self) -> (Token, Span) {
        let t = self.tokens[self.pos].clone();
        if self.pos + 1 < self.tokens.len() {
            self.pos += 1;
        }
        t
    }

    fn expect(&mut self, expected: &Token) -> Result<Span, String> {
        if self.peek() == expected {
            let sp = self.span();
            self.advance();
            Ok(sp)
        } else {
            Err(format!(
                "{}: expected `{}`, got `{}`",
                self.span(),
                expected,
                self.peek()
            ))
        }
    }

    fn expect_symbol(&mut self) -> Result<(String, Span), String> {
        match self.peek().clone() {
            Token::Symbol(s) => {
                let sp = self.span();
                self.advance();
                Ok((s, sp))
            }
            other => Err(format!("{}: expected symbol, got `{}`", self.span(), other)),
        }
    }

    // ── expression parsing ──────────────────────────────────────────────────

    fn parse_expr(&mut self) -> Result<Expr, String> {
        match self.peek().clone() {
            Token::LBracket => self.parse_bracket_form(),
            Token::Int(n) => {
                let sp = self.span();
                self.advance();
                Ok(Expr::IntLit(n, Some(sp)))
            }
            Token::Float(n) => {
                let sp = self.span();
                self.advance();
                Ok(Expr::FloatLit(n, Some(sp)))
            }
            Token::Bool(b) => {
                let sp = self.span();
                self.advance();
                Ok(Expr::BoolLit(b, Some(sp)))
            }
            Token::Str(s) => {
                let sp = self.span();
                self.advance();
                Ok(Expr::StrLit(s, Some(sp)))
            }
            Token::Symbol(s) if s == "unit" => {
                let sp = self.span();
                self.advance();
                Ok(Expr::UnitLit(Some(sp)))
            }
            Token::Symbol(s) => {
                let sp = self.span();
                self.advance();
                Ok(Expr::Symbol(s, Some(sp)))
            }
            Token::Quote => {
                let sp = self.span();
                self.advance();
                let inner = self.parse_expr()?;
                Ok(Expr::Quote(Box::new(inner), Some(sp)))
            }
            Token::Backtick => {
                let sp = self.span();
                self.advance();
                let inner = self.parse_expr()?;
                Ok(Expr::Quasiquote(Box::new(inner), Some(sp)))
            }
            Token::Comma => {
                let sp = self.span();
                self.advance();
                let inner = self.parse_expr()?;
                Ok(Expr::Unquote(Box::new(inner), Some(sp)))
            }
            Token::CommaAt => {
                let sp = self.span();
                self.advance();
                let inner = self.parse_expr()?;
                Ok(Expr::UnquoteSplicing(Box::new(inner), Some(sp)))
            }
            other => Err(format!("{}: unexpected token `{}`", self.span(), other)),
        }
    }

    // Parse `[...]` – the main form.
    fn parse_bracket_form(&mut self) -> Result<Expr, String> {
        let sp = self.span();
        self.expect(&Token::LBracket)?;

        // empty bracket
        if *self.peek() == Token::RBracket {
            self.advance();
            return Ok(Expr::List(vec![], Some(sp)));
        }

        // check for special forms
        if let Token::Symbol(ref head) = self.peek().clone() {
            match head.as_str() {
                "def" => return self.parse_def(sp),
                "let" => return self.parse_let(sp),
                "fn" => return self.parse_fn(sp),
                "if" => return self.parse_if(sp),
                "do" => return self.parse_do(sp),
                "while" => return self.parse_while(sp),
                "for-each" => return self.parse_for_each(sp),
                "match" => return self.parse_match(sp),
                "set!" => return self.parse_set(sp),
                "try" => return self.parse_try(sp),
                "throw" => return self.parse_throw(sp),
                "assert" => return self.parse_assert(sp),
                "spawn" => return self.parse_spawn(sp),
                "chan" => return self.parse_chan(sp),
                "send" => return self.parse_send(sp),
                "recv" => return self.parse_recv(sp),
                "quote" => return self.parse_quote_form(sp),
                "quasiquote" => return self.parse_quasiquote_form(sp),
                "unquote" => return self.parse_unquote_form(sp),
                "unquote-splicing" => return self.parse_unquote_splicing_form(sp),
                "defmacro" => return self.parse_defmacro(sp),
                _ => {}
            }
        }

        // generic call: [func args ...]
        let func = self.parse_expr()?;
        let mut args = Vec::new();
        while *self.peek() != Token::RBracket {
            args.push(self.parse_expr()?);
        }
        self.expect(&Token::RBracket)?;
        Ok(Expr::Call {
            func: Box::new(func),
            args,
            span: Some(sp),
        })
    }

    // [def name : Type value]
    fn parse_def(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "def"
        let (name, _) = self.expect_symbol()?;
        self.expect_colon()?;
        let ty = self.parse_type()?;
        let value = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Def {
            name,
            ty,
            value: Box::new(value),
            span: Some(sp),
        })
    }

    // [let [[name : Type val] ...] body ...]
    fn parse_let(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "let"
        self.expect(&Token::LBracket)?;
        let mut bindings = Vec::new();
        while *self.peek() == Token::LBracket {
            self.advance(); // [
            let (name, _) = self.expect_symbol()?;
            self.expect_colon()?;
            let ty = self.parse_type()?;
            let val = self.parse_expr()?;
            self.expect(&Token::RBracket)?;
            bindings.push((name, ty, Box::new(val)));
        }
        self.expect(&Token::RBracket)?; // close bindings list
        let mut body = Vec::new();
        while *self.peek() != Token::RBracket {
            body.push(self.parse_expr()?);
        }
        self.expect(&Token::RBracket)?;
        Ok(Expr::Let {
            bindings,
            body,
            span: Some(sp),
        })
    }

    // [fn [[param : Type] ...] : RetType body ...]
    fn parse_fn(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "fn"
        self.expect(&Token::LBracket)?;
        let mut params = Vec::new();
        while *self.peek() == Token::LBracket {
            self.advance(); // [
            let (name, _) = self.expect_symbol()?;
            self.expect_colon()?;
            let ty = self.parse_type()?;
            self.expect(&Token::RBracket)?;
            params.push((name, ty));
        }
        self.expect(&Token::RBracket)?; // close params list
        self.expect_colon()?;
        let ret_type = self.parse_type()?;
        let mut body = Vec::new();
        while *self.peek() != Token::RBracket {
            body.push(self.parse_expr()?);
        }
        self.expect(&Token::RBracket)?;
        Ok(Expr::Fn {
            params,
            ret_type,
            body,
            span: Some(sp),
        })
    }

    // [if cond then else]
    fn parse_if(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "if"
        let cond = self.parse_expr()?;
        let then_br = self.parse_expr()?;
        let else_br = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::If {
            cond: Box::new(cond),
            then_branch: Box::new(then_br),
            else_branch: Box::new(else_br),
            span: Some(sp),
        })
    }

    // [do exprs ...]
    fn parse_do(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "do"
        let mut exprs = Vec::new();
        while *self.peek() != Token::RBracket {
            exprs.push(self.parse_expr()?);
        }
        self.expect(&Token::RBracket)?;
        Ok(Expr::Do {
            exprs,
            span: Some(sp),
        })
    }

    // [while cond body ...]
    fn parse_while(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "while"
        let cond = self.parse_expr()?;
        let mut body = Vec::new();
        while *self.peek() != Token::RBracket {
            body.push(self.parse_expr()?);
        }
        self.expect(&Token::RBracket)?;
        Ok(Expr::While {
            cond: Box::new(cond),
            body,
            span: Some(sp),
        })
    }

    // [for-each var : Type iterable body ...]
    fn parse_for_each(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "for-each"
        let (var, _) = self.expect_symbol()?;
        self.expect_colon()?;
        let var_type = self.parse_type()?;
        let iterable = self.parse_expr()?;
        let mut body = Vec::new();
        while *self.peek() != Token::RBracket {
            body.push(self.parse_expr()?);
        }
        self.expect(&Token::RBracket)?;
        Ok(Expr::ForEach {
            var,
            var_type,
            iterable: Box::new(iterable),
            body,
            span: Some(sp),
        })
    }

    // [match expr [pattern body ...] ...]
    fn parse_match(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "match"
        let expr = self.parse_expr()?;
        let mut arms = Vec::new();
        while *self.peek() == Token::LBracket {
            self.expect(&Token::LBracket)?;
            let pattern = self.parse_pattern()?;
            let mut body = Vec::new();
            while *self.peek() != Token::RBracket {
                body.push(self.parse_expr()?);
            }
            self.expect(&Token::RBracket)?;
            arms.push((pattern, body));
        }
        self.expect(&Token::RBracket)?;
        Ok(Expr::Match {
            expr: Box::new(expr),
            arms,
            span: Some(sp),
        })
    }

    fn parse_pattern(&mut self) -> Result<Pattern, String> {
        let sp = self.span();
        match self.peek().clone() {
            Token::Int(n) => {
                self.advance();
                Ok(Pattern::IntPat(n, Some(sp)))
            }
            Token::Float(n) => {
                self.advance();
                Ok(Pattern::FloatPat(n, Some(sp)))
            }
            Token::Bool(b) => {
                self.advance();
                Ok(Pattern::BoolPat(b, Some(sp)))
            }
            Token::Str(s) => {
                self.advance();
                Ok(Pattern::StrPat(s, Some(sp)))
            }
            Token::Symbol(s) if s == "_" => {
                self.advance();
                Ok(Pattern::Wildcard(Some(sp)))
            }
            Token::Symbol(s) => {
                self.advance();
                Ok(Pattern::Var(s, Some(sp)))
            }
            other => Err(format!("{}: expected pattern, got `{}`", sp, other)),
        }
    }

    // [set! name value]
    fn parse_set(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "set!"
        let (name, _) = self.expect_symbol()?;
        let value = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Set {
            name,
            value: Box::new(value),
            span: Some(sp),
        })
    }

    // [try body ... [catch var handler ...]]
    fn parse_try(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "try"
        let mut body = Vec::new();
        // Parse body expressions until we hit a [catch ...] form
        while *self.peek() != Token::RBracket {
            // Peek ahead to see if this is a [catch ...] form
            if *self.peek() == Token::LBracket {
                // Check if next token after [ is "catch"
                if self.pos + 1 < self.tokens.len() {
                    if let Token::Symbol(ref s) = self.tokens[self.pos + 1].0 {
                        if s == "catch" {
                            break;
                        }
                    }
                }
            }
            body.push(self.parse_expr()?);
        }
        // Parse [catch var handler ...]
        self.expect(&Token::LBracket)?;
        // skip "catch"
        match self.peek() {
            Token::Symbol(s) if s == "catch" => { self.advance(); }
            _ => return Err(format!("{}: expected 'catch' in try form", sp)),
        }
        let (catch_var, _) = self.expect_symbol()?;
        let mut handler = Vec::new();
        while *self.peek() != Token::RBracket {
            handler.push(self.parse_expr()?);
        }
        self.expect(&Token::RBracket)?; // close catch
        self.expect(&Token::RBracket)?; // close try
        Ok(Expr::Try {
            body,
            catch_var,
            handler,
            span: Some(sp),
        })
    }

    // [throw expr]
    fn parse_throw(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "throw"
        let value = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Throw {
            value: Box::new(value),
            span: Some(sp),
        })
    }

    // [assert cond msg]
    fn parse_assert(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "assert"
        let cond = self.parse_expr()?;
        let msg = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Assert {
            cond: Box::new(cond),
            message: Box::new(msg),
            span: Some(sp),
        })
    }

    // [spawn expr]
    fn parse_spawn(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "spawn"
        let body = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Spawn {
            body: Box::new(body),
            span: Some(sp),
        })
    }

    // [chan]
    fn parse_chan(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "chan"
        self.expect(&Token::RBracket)?;
        Ok(Expr::Chan { span: Some(sp) })
    }

    // [send ch val]
    fn parse_send(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "send"
        let ch = self.parse_expr()?;
        let val = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Send {
            channel: Box::new(ch),
            value: Box::new(val),
            span: Some(sp),
        })
    }

    // [recv ch]
    fn parse_recv(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "recv"
        let ch = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Recv {
            channel: Box::new(ch),
            span: Some(sp),
        })
    }

    // [quote expr]
    fn parse_quote_form(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "quote"
        let inner = self.parse_datum()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Quote(Box::new(inner), Some(sp)))
    }

    // [quasiquote expr]
    fn parse_quasiquote_form(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance();
        let inner = self.parse_datum()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Quasiquote(Box::new(inner), Some(sp)))
    }

    // [unquote expr]
    fn parse_unquote_form(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance();
        let inner = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::Unquote(Box::new(inner), Some(sp)))
    }

    // [unquote-splicing expr]
    fn parse_unquote_splicing_form(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance();
        let inner = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::UnquoteSplicing(Box::new(inner), Some(sp)))
    }

    // [defmacro name [params ...] body]
    fn parse_defmacro(&mut self, sp: Span) -> Result<Expr, String> {
        self.advance(); // skip "defmacro"
        let (name, _) = self.expect_symbol()?;
        self.expect(&Token::LBracket)?;
        let mut params = Vec::new();
        while *self.peek() != Token::RBracket {
            let (p, _) = self.expect_symbol()?;
            params.push(p);
        }
        self.expect(&Token::RBracket)?;
        let body = self.parse_expr()?;
        self.expect(&Token::RBracket)?;
        Ok(Expr::DefMacro {
            name,
            params,
            body: Box::new(body),
            span: Some(sp),
        })
    }

    // ── datum parsing (for quoted contexts) ─────────────────────────────────

    fn parse_datum(&mut self) -> Result<Expr, String> {
        match self.peek().clone() {
            Token::LBracket => {
                let sp = self.span();
                self.advance();
                let mut elems = Vec::new();
                while *self.peek() != Token::RBracket {
                    elems.push(self.parse_datum()?);
                }
                self.expect(&Token::RBracket)?;
                Ok(Expr::List(elems, Some(sp)))
            }
            Token::Comma => {
                let sp = self.span();
                self.advance();
                let inner = self.parse_datum()?;
                Ok(Expr::Unquote(Box::new(inner), Some(sp)))
            }
            Token::CommaAt => {
                let sp = self.span();
                self.advance();
                let inner = self.parse_datum()?;
                Ok(Expr::UnquoteSplicing(Box::new(inner), Some(sp)))
            }
            _ => self.parse_expr(),
        }
    }

    // ── type parsing ────────────────────────────────────────────────────────

    fn expect_colon(&mut self) -> Result<(), String> {
        match self.peek() {
            Token::Symbol(s) if s == ":" => {
                self.advance();
                Ok(())
            }
            other => Err(format!("{}: expected `:`, got `{}`", self.span(), other)),
        }
    }

    pub fn parse_type(&mut self) -> Result<TypeExpr, String> {
        match self.peek().clone() {
            Token::Symbol(s) => {
                self.advance();
                Ok(TypeExpr::Named(s))
            }
            Token::LBracket => {
                self.advance();
                // Could be [T1 ... -> R], [Chan T], [Vec T], or [Option T]
                if let Token::Symbol(ref s) = self.peek().clone() {
                    if s == "Chan" {
                        self.advance();
                        let inner = self.parse_type()?;
                        self.expect(&Token::RBracket)?;
                        return Ok(TypeExpr::Chan(Box::new(inner)));
                    }
                    if s == "Vec" {
                        self.advance();
                        let inner = self.parse_type()?;
                        self.expect(&Token::RBracket)?;
                        return Ok(TypeExpr::Vec(Box::new(inner)));
                    }
                    if s == "Option" {
                        self.advance();
                        let inner = self.parse_type()?;
                        self.expect(&Token::RBracket)?;
                        return Ok(TypeExpr::Option(Box::new(inner)));
                    }
                }
                // function type: [T1 T2 ... -> R]
                let mut parts = Vec::new();
                loop {
                    if let Token::Symbol(ref s) = self.peek().clone() {
                        if s == "->" {
                            self.advance();
                            break;
                        }
                    }
                    if *self.peek() == Token::RBracket {
                        // edge case: [ -> R ] with no params
                        break;
                    }
                    parts.push(self.parse_type()?);
                }
                // now check if we broke because of ->
                let ret = self.parse_type()?;
                self.expect(&Token::RBracket)?;
                Ok(TypeExpr::Func(parts, Box::new(ret)))
            }
            Token::LParen => {
                // (Map K V)
                self.advance();
                let (name, _) = self.expect_symbol()?;
                if name == "Map" {
                    let k = self.parse_type()?;
                    let v = self.parse_type()?;
                    self.expect(&Token::RParen)?;
                    Ok(TypeExpr::Map(Box::new(k), Box::new(v)))
                } else {
                    Err(format!("{}: unknown parenthesised type `{}`", self.span(), name))
                }
            }
            other => Err(format!("{}: expected type, got `{}`", self.span(), other)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::Lexer;

    fn parse(src: &str) -> Vec<Expr> {
        let mut lex = Lexer::new(src);
        let toks = lex.tokenize().unwrap();
        let mut parser = Parser::new(toks);
        parser.parse_program().unwrap()
    }

    #[test]
    fn test_def() {
        let exprs = parse("[def x : Int 42]");
        assert_eq!(exprs.len(), 1);
        match &exprs[0] {
            Expr::Def { name, .. } => assert_eq!(name, "x"),
            _ => panic!("expected Def"),
        }
    }

    #[test]
    fn test_fn_call() {
        let exprs = parse("[+ 1 2]");
        assert_eq!(exprs.len(), 1);
        match &exprs[0] {
            Expr::Call { func, args, .. } => {
                assert!(matches!(func.as_ref(), Expr::Symbol(s, _) if s == "+"));
                assert_eq!(args.len(), 2);
            }
            _ => panic!("expected Call"),
        }
    }

    #[test]
    fn test_fn_def() {
        let exprs = parse("[fn [[a : Int] [b : Int]] : Int [+ a b]]");
        assert_eq!(exprs.len(), 1);
        match &exprs[0] {
            Expr::Fn { params, .. } => assert_eq!(params.len(), 2),
            _ => panic!("expected Fn"),
        }
    }

    #[test]
    fn test_while() {
        let exprs = parse("[while true [print 1]]");
        assert_eq!(exprs.len(), 1);
        assert!(matches!(&exprs[0], Expr::While { .. }));
    }

    #[test]
    fn test_match() {
        let exprs = parse("[match x [1 \"one\"] [2 \"two\"] [_ \"other\"]]");
        assert_eq!(exprs.len(), 1);
        match &exprs[0] {
            Expr::Match { arms, .. } => assert_eq!(arms.len(), 3),
            _ => panic!("expected Match"),
        }
    }

    #[test]
    fn test_set() {
        let exprs = parse("[set! x 42]");
        assert_eq!(exprs.len(), 1);
        assert!(matches!(&exprs[0], Expr::Set { name, .. } if name == "x"));
    }

    #[test]
    fn test_try_throw() {
        let exprs = parse("[try [throw \"err\"] [catch e [print e]]]");
        assert_eq!(exprs.len(), 1);
        assert!(matches!(&exprs[0], Expr::Try { .. }));
    }
}
