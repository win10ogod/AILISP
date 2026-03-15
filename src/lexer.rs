// ─── AILISP Lexer ───────────────────────────────────────────────────────────
// Tokenises source text into a flat stream of `Token` values.
// Brackets are `[` and `]`; strings are `"…"` with `\"` and `\\` escapes.
// Numbers may be integer or float (contains `.`).  Everything else that is not
// whitespace or a bracket is scanned as a *symbol*.

use std::fmt;

// ── Token kinds ─────────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq)]
pub enum Token {
    LBracket,                 // [
    RBracket,                 // ]
    LParen,                   // (  – used only inside type annotations
    RParen,                   // )  – used only inside type annotations
    Quote,                    // '
    Backtick,                 // `  (quasiquote sugar)
    Comma,                    // ,  (unquote sugar)
    CommaAt,                  // ,@ (unquote-splicing sugar)
    Int(i64),
    Float(f64),
    Str(String),
    Symbol(String),
    Bool(bool),
    Eof,
}

impl fmt::Display for Token {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Token::LBracket => write!(f, "["),
            Token::RBracket => write!(f, "]"),
            Token::LParen => write!(f, "("),
            Token::RParen => write!(f, ")"),
            Token::Quote => write!(f, "'"),
            Token::Backtick => write!(f, "`"),
            Token::Comma => write!(f, ","),
            Token::CommaAt => write!(f, ",@"),
            Token::Int(n) => write!(f, "{}", n),
            Token::Float(n) => write!(f, "{}", n),
            Token::Str(s) => write!(f, "\"{}\"", s),
            Token::Symbol(s) => write!(f, "{}", s),
            Token::Bool(b) => write!(f, "{}", if *b { "true" } else { "false" }),
            Token::Eof => write!(f, "<EOF>"),
        }
    }
}

// ── Span ────────────────────────────────────────────────────────────────────

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Span {
    pub line: usize,
    pub col: usize,
}

impl fmt::Display for Span {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}:{}", self.line, self.col)
    }
}

// ── Lexer ───────────────────────────────────────────────────────────────────

pub struct Lexer {
    chars: Vec<char>,
    pos: usize,
    line: usize,
    col: usize,
}

impl Lexer {
    pub fn new(src: &str) -> Self {
        Lexer {
            chars: src.chars().collect(),
            pos: 0,
            line: 1,
            col: 1,
        }
    }

    // Tokenise the entire source into a vec of (Token, Span).
    pub fn tokenize(&mut self) -> Result<Vec<(Token, Span)>, String> {
        let mut tokens = Vec::new();
        loop {
            self.skip_whitespace_and_comments();
            if self.pos >= self.chars.len() {
                tokens.push((Token::Eof, self.span()));
                break;
            }
            let tok = self.next_token()?;
            tokens.push(tok);
        }
        Ok(tokens)
    }

    fn span(&self) -> Span {
        Span {
            line: self.line,
            col: self.col,
        }
    }

    fn peek(&self) -> Option<char> {
        self.chars.get(self.pos).copied()
    }

    fn advance(&mut self) -> char {
        let c = self.chars[self.pos];
        self.pos += 1;
        if c == '\n' {
            self.line += 1;
            self.col = 1;
        } else {
            self.col += 1;
        }
        c
    }

    fn skip_whitespace_and_comments(&mut self) {
        while self.pos < self.chars.len() {
            let c = self.chars[self.pos];
            if c.is_whitespace() {
                self.advance();
            } else if c == ';' {
                // line comment
                while self.pos < self.chars.len() && self.chars[self.pos] != '\n' {
                    self.advance();
                }
            } else {
                break;
            }
        }
    }

    fn next_token(&mut self) -> Result<(Token, Span), String> {
        let sp = self.span();
        let c = self.peek().unwrap();

        match c {
            '[' => {
                self.advance();
                Ok((Token::LBracket, sp))
            }
            ']' => {
                self.advance();
                Ok((Token::RBracket, sp))
            }
            '(' => {
                self.advance();
                Ok((Token::LParen, sp))
            }
            ')' => {
                self.advance();
                Ok((Token::RParen, sp))
            }
            '\'' => {
                self.advance();
                Ok((Token::Quote, sp))
            }
            '`' => {
                self.advance();
                Ok((Token::Backtick, sp))
            }
            ',' => {
                self.advance();
                if self.peek() == Some('@') {
                    self.advance();
                    Ok((Token::CommaAt, sp))
                } else {
                    Ok((Token::Comma, sp))
                }
            }
            '"' => self.scan_string(sp),
            _ => {
                if c == '-' && self.pos + 1 < self.chars.len() && self.chars[self.pos + 1].is_ascii_digit() {
                    self.scan_number(sp)
                } else if c.is_ascii_digit() {
                    self.scan_number(sp)
                } else {
                    self.scan_symbol(sp)
                }
            }
        }
    }

    fn scan_string(&mut self, sp: Span) -> Result<(Token, Span), String> {
        self.advance(); // skip opening "
        let mut s = String::new();
        loop {
            match self.peek() {
                None => return Err(format!("{}: unterminated string literal", sp)),
                Some('"') => {
                    self.advance();
                    break;
                }
                Some('\\') => {
                    self.advance();
                    match self.peek() {
                        Some('n') => {
                            self.advance();
                            s.push('\n');
                        }
                        Some('t') => {
                            self.advance();
                            s.push('\t');
                        }
                        Some('\\') => {
                            self.advance();
                            s.push('\\');
                        }
                        Some('"') => {
                            self.advance();
                            s.push('"');
                        }
                        Some('x') => {
                            self.advance();
                            let mut hex = String::new();
                            for _ in 0..2 {
                                match self.peek() {
                                    Some(c) if c.is_ascii_hexdigit() => {
                                        hex.push(c);
                                        self.advance();
                                    }
                                    _ => break,
                                }
                            }
                            if let Ok(code) = u8::from_str_radix(&hex, 16) {
                                s.push(code as char);
                            } else {
                                s.push_str("\\x");
                                s.push_str(&hex);
                            }
                        }
                        Some('0') => {
                            self.advance();
                            s.push('\0');
                        }
                        Some('r') => {
                            self.advance();
                            s.push('\r');
                        }
                        Some(c) => {
                            self.advance();
                            s.push('\\');
                            s.push(c);
                        }
                        None => return Err(format!("{}: unterminated escape in string", sp)),
                    }
                }
                Some(c) => {
                    self.advance();
                    s.push(c);
                }
            }
        }
        Ok((Token::Str(s), sp))
    }

    fn scan_number(&mut self, sp: Span) -> Result<(Token, Span), String> {
        let mut buf = String::new();
        if self.peek() == Some('-') {
            buf.push(self.advance());
        }
        let mut has_dot = false;
        while let Some(c) = self.peek() {
            if c.is_ascii_digit() {
                buf.push(self.advance());
            } else if c == '.' && !has_dot {
                has_dot = true;
                buf.push(self.advance());
            } else {
                break;
            }
        }
        if has_dot {
            buf.parse::<f64>()
                .map(|n| (Token::Float(n), sp))
                .map_err(|e| format!("{}: bad float literal: {}", sp, e))
        } else {
            buf.parse::<i64>()
                .map(|n| (Token::Int(n), sp))
                .map_err(|e| format!("{}: bad int literal: {}", sp, e))
        }
    }

    fn scan_symbol(&mut self, sp: Span) -> Result<(Token, Span), String> {
        let mut buf = String::new();
        while let Some(c) = self.peek() {
            if c.is_whitespace() || c == '[' || c == ']' || c == '(' || c == ')' || c == '"' || c == ';' || c == ',' || c == '\'' || c == '`' {
                break;
            }
            buf.push(self.advance());
        }
        if buf.is_empty() {
            return Err(format!("{}: unexpected character '{}'", sp, self.peek().unwrap_or('?')));
        }
        match buf.as_str() {
            "true" => Ok((Token::Bool(true), sp)),
            "false" => Ok((Token::Bool(false), sp)),
            _ => Ok((Token::Symbol(buf), sp)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_simple_tokens() {
        let mut lex = Lexer::new("[def x 42]");
        let toks = lex.tokenize().unwrap();
        assert_eq!(toks[0].0, Token::LBracket);
        assert_eq!(toks[1].0, Token::Symbol("def".into()));
        assert_eq!(toks[2].0, Token::Symbol("x".into()));
        assert_eq!(toks[3].0, Token::Int(42));
        assert_eq!(toks[4].0, Token::RBracket);
    }

    #[test]
    fn test_string_escape() {
        let mut lex = Lexer::new(r#""hello\nworld""#);
        let toks = lex.tokenize().unwrap();
        assert_eq!(toks[0].0, Token::Str("hello\nworld".into()));
    }

    #[test]
    fn test_float() {
        let mut lex = Lexer::new("3.14");
        let toks = lex.tokenize().unwrap();
        assert_eq!(toks[0].0, Token::Float(3.14));
    }

    #[test]
    fn test_negative_number() {
        let mut lex = Lexer::new("-99");
        let toks = lex.tokenize().unwrap();
        assert_eq!(toks[0].0, Token::Int(-99));
    }
}
