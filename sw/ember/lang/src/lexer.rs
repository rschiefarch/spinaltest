//! Cuts source text into tokens.
use crate::{Error, Result};
use alloc::format;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Token<'s> {
    Int(i32),
    Float(f32),
    /// The text between the quotes, escapes not yet replaced.
    Str(&'s str),
    Name(&'s str),
    // Keywords
    Let, Fn, If, Else, While, For, In, Return, Break, Continue, True, False, Nil, And, Or, Not,
    // Brackets
    ParenOpen, ParenClose, SquareOpen, SquareClose, CurlyOpen, CurlyClose,
    // Punctuation
    Comma, Semicolon, Colon, DotDot, Assign,
    // Operators
    Plus, Minus, Star, Slash, Percent, Amp, Pipe, Caret, Tilde, Shl, Shr, Ushr,
    Equal, NotEqual, Less, LessEqual, Greater, GreaterEqual,
    End,
}

#[derive(Debug, Clone, Copy)]
pub struct Located<'s> {
    pub token: Token<'s>,
    pub line: u16,
    /// Whether it is the first on its line. There, an operator does not continue the line before.
    pub first: bool,
}

#[derive(Clone)]
pub struct Lexer<'s> {
    source: &'s str,
    position: usize,
    line: u16,
    first: bool,
}

impl<'s> Lexer<'s> {
    pub fn new(source: &'s str) -> Self {
        Lexer { source, position: 0, line: 1, first: true }
    }

    fn peek(&self, ahead: usize) -> u8 {
        self.source.as_bytes().get(self.position + ahead).copied().unwrap_or(0)
    }

    fn take_while(&mut self, accept: impl Fn(u8) -> bool) -> &'s str {
        let start = self.position;
        while self.position < self.source.len() && accept(self.peek(0)) {
            self.position += 1;
        }
        &self.source[start..self.position]
    }

    fn skip_blanks(&mut self) {
        loop {
            match self.peek(0) {
                b' ' | b'\t' | b'\r' => self.position += 1,
                b'\n' => {
                    self.position += 1;
                    self.line = self.line.saturating_add(1);
                    self.first = true;
                }
                b'#' => {
                    self.take_while(|c| c != b'\n');
                }
                _ => return,
            }
        }
    }

    pub fn next(&mut self) -> Result<Located<'s>> {
        self.skip_blanks();
        let (line, first) = (self.line, self.first);
        self.first = false;
        let token = self.token().map_err(|message| Error { line, message })?;
        Ok(Located { token, line, first })
    }

    fn token(&mut self) -> core::result::Result<Token<'s>, alloc::string::String> {
        use Token::*;
        let c = self.peek(0);
        if self.position >= self.source.len() {
            return Ok(End);
        }
        if c.is_ascii_digit() {
            return self.number();
        }
        if c.is_ascii_alphabetic() || c == b'_' {
            let word = self.take_while(|c| c.is_ascii_alphanumeric() || c == b'_');
            return Ok(match word {
                "let" => Let, "fn" => Fn, "if" => If, "else" => Else, "while" => While, "for" => For, "in" => In,
                "return" => Return, "break" => Break, "continue" => Continue, "true" => True, "false" => False,
                "nil" => Nil, "and" => And, "or" => Or, "not" => Not,
                name => Name(name),
            });
        }
        if c == b'"' {
            return self.string();
        }
        let (token, length) = match (c, self.peek(1), self.peek(2)) {
            (b'>', b'>', b'>') => (Ushr, 3),
            (b'>', b'>', _) => (Shr, 2),
            (b'<', b'<', _) => (Shl, 2),
            (b'=', b'=', _) => (Equal, 2),
            (b'!', b'=', _) => (NotEqual, 2),
            (b'<', b'=', _) => (LessEqual, 2),
            (b'>', b'=', _) => (GreaterEqual, 2),
            (b'.', b'.', _) => (DotDot, 2),
            (b'<', ..) => (Less, 1),
            (b'>', ..) => (Greater, 1),
            (b'=', ..) => (Assign, 1),
            (b'(', ..) => (ParenOpen, 1),
            (b')', ..) => (ParenClose, 1),
            (b'[', ..) => (SquareOpen, 1),
            (b']', ..) => (SquareClose, 1),
            (b'{', ..) => (CurlyOpen, 1),
            (b'}', ..) => (CurlyClose, 1),
            (b',', ..) => (Comma, 1),
            (b';', ..) => (Semicolon, 1),
            (b':', ..) => (Colon, 1),
            (b'+', ..) => (Plus, 1),
            (b'-', ..) => (Minus, 1),
            (b'*', ..) => (Star, 1),
            (b'/', ..) => (Slash, 1),
            (b'%', ..) => (Percent, 1),
            (b'&', ..) => (Amp, 1),
            (b'|', ..) => (Pipe, 1),
            (b'^', ..) => (Caret, 1),
            (b'~', ..) => (Tilde, 1),
            _ => {
                let c = self.source[self.position..].chars().next().unwrap_or(' ');
                self.position += c.len_utf8();
                return Err(format!("unexpected character '{c}'"));
            }
        };
        self.position += length;
        Ok(token)
    }

    fn string(&mut self) -> core::result::Result<Token<'s>, alloc::string::String> {
        self.position += 1;
        let start = self.position;
        loop {
            match self.peek(0) {
                b'"' => break,
                b'\\' if self.peek(1) != 0 && self.peek(1) != b'\n' => self.position += 1 + utf8_length(self.peek(1)),
                0 | b'\n' => return Err("this text has no closing quote".into()),
                c => self.position += utf8_length(c),
            }
        }
        self.position += 1;
        Ok(Token::Str(&self.source[start..self.position - 1]))
    }

    /// `12`, `0xff`, `1.5` or `2.5e-3`. Integers have 32 bits: `0xffffffff` is -1.
    fn number(&mut self) -> core::result::Result<Token<'s>, alloc::string::String> {
        if self.peek(0) == b'0' && self.peek(1) == b'x' {
            self.position += 2;
            let digits = self.take_while(|c| c.is_ascii_alphanumeric());
            return match u32::from_str_radix(digits, 16) {
                Ok(value) => Ok(Token::Int(value as i32)),
                Err(_) => Err(format!("'0x{digits}' is not a 32-bit number")),
            };
        }
        let whole = self.take_while(|c| c.is_ascii_digit());
        let mut fraction = "";
        let mut exponent = 0i32;
        let mut is_float = false;
        if self.peek(0) == b'.' && self.peek(1).is_ascii_digit() {
            is_float = true;
            self.position += 1;
            fraction = self.take_while(|c| c.is_ascii_digit());
        }
        let signed = matches!(self.peek(1), b'+' | b'-');
        if self.peek(0) == b'e' && self.peek(1 + signed as usize).is_ascii_digit() {
            is_float = true;
            let negative = self.peek(1) == b'-';
            self.position += 1 + signed as usize;
            let digits = self.take_while(|c| c.is_ascii_digit());
            exponent = digits.parse::<i32>().unwrap_or(1000).min(1000);
            if negative {
                exponent = -exponent;
            }
        }
        if is_float {
            return Ok(Token::Float(crate::math::from_decimal(whole, fraction, exponent)));
        }
        match whole.parse::<i32>() {
            Ok(value) => Ok(Token::Int(value)),
            Err(_) => Err(format!("{whole} does not fit in 32 bits")),
        }
    }
}

fn utf8_length(first: u8) -> usize {
    match first {
        0xf0.. => 4,
        0xe0.. => 3,
        0xc0.. => 2,
        _ => 1,
    }
}

/// How many brackets are still open at the end. More than zero: the shell asks for another line.
pub fn open_brackets(source: &str) -> i32 {
    let mut lexer = Lexer::new(source);
    let mut depth = 0;
    loop {
        match lexer.next().map(|t| t.token) {
            Ok(Token::ParenOpen | Token::SquareOpen | Token::CurlyOpen) => depth += 1,
            Ok(Token::ParenClose | Token::SquareClose | Token::CurlyClose) => depth -= 1,
            Ok(Token::End) => return depth,
            Ok(_) => {}
            Err(_) => return 0, // let the compiler report it
        }
    }
}
