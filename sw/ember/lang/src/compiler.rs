//! Turns source text into bytecode, in one pass and without building a tree first.
use crate::lexer::{Lexer, Located, Token};
use crate::natives::Native;
use crate::value::Value;
use crate::{Error, Result};
use alloc::format;
use alloc::rc::Rc;
use alloc::string::String;
use alloc::vec::Vec;

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Binary {
    Add, Sub, Mul, Div, Rem, And, Or, Xor, Shl, Shr, Ushr, Equal, NotEqual, Less, LessEqual, Greater, GreaterEqual,
}

/// One step for the virtual machine, which has a stack of values. Eight bytes.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Op {
    Nil,
    True,
    False,
    Int(i32),
    Constant(u16),
    Native(Native),
    /// Variables of a function are numbered from the start of its part of the stack.
    LoadLocal(u16),
    StoreLocal(u16),
    LoadGlobal(u16),
    StoreGlobal(u16),
    DefineGlobal(u16),
    LoadCaptured(u16),
    /// The function that is running, so that it can call itself.
    LoadSelf,
    Pop(u16),
    /// Copies the two values on top.
    DuplicateTwo,
    Binary(Binary),
    Not,
    Negate,
    Invert,
    Jump(u32),
    /// Backwards. Here a program can be interrupted.
    Loop(u32),
    /// Takes the value on top.
    JumpIfFalse(u32),
    /// `and`, `or`: jump and keep the value, or drop it and go on.
    JumpIfFalseKeep(u32),
    JumpIfTrueKeep(u32),
    Call(u8),
    Return,
    List(u16),
    Map(u16),
    Index,
    StoreIndex,
    Closure(u16),
    /// Prepares the value on top for `ForEach`: a map becomes a list of its keys.
    Iterate,
    /// The counter is in this variable and its limit in the next. Pushes the counter and steps it, or jumps.
    ForRange(u16, u32),
    /// The list is in this variable and the position in the next. Pushes the next item, or jumps.
    ForEach(u16, u32),
    /// Prints the value of an expression that was typed.
    Show,
}

const _: () = assert!(core::mem::size_of::<Op>() == 8);

/// Where a new function finds a value it takes along: among the variables of the function around it, or
/// among what that one took along itself, or it is that function.
#[derive(Clone, Copy, PartialEq)]
pub enum Capture {
    Local(u16),
    Captured(u16),
    Itself,
}

/// A compiled function.
pub struct Proto {
    pub name: Rc<String>,
    pub arity: u8,
    pub code: Vec<Op>,
    /// The line that each step comes from.
    pub lines: Vec<u16>,
    pub constants: Vec<Value>,
    pub functions: Vec<Rc<Proto>>,
    pub captures: Vec<Capture>,
}

pub struct Global {
    pub name: Rc<String>,
    pub value: Option<Value>,
}

struct Local<'s> {
    name: &'s str, // empty: not visible to the program
    depth: u16,
}

struct LoopState {
    start: u32,
    /// How many variables there are where `continue` and `break` go on.
    locals: usize,
    breaks: Vec<usize>,
}

/// A function that is being compiled.
struct Function<'s> {
    name: &'s str,
    arity: u8,
    code: Vec<Op>,
    lines: Vec<u16>,
    constants: Vec<Value>,
    functions: Vec<Rc<Proto>>,
    captures: Vec<Capture>,
    captured_names: Vec<&'s str>,
    locals: Vec<Local<'s>>,
    depth: u16,
    loops: Vec<LoopState>,
}

/// Whether an expression names a place where a value can be stored.
#[derive(PartialEq)]
enum Kind {
    Place,
    Value,
}

enum Variable {
    Local(u16),
    Captured(u16),
    Itself,
}

pub struct Compiler<'s, 'g> {
    lexer: Lexer<'s>,
    token: Located<'s>,
    /// Where the token before that was.
    line_before: u16,
    globals: &'g mut Vec<Global>,
    functions: Vec<Function<'s>>,
    /// Inside round or square brackets, an expression goes on in the next line.
    brackets: u16,
    /// The machine's stack is small, and this compiler calls itself for everything that is nested.
    nesting: u16,
}

const MAX_NESTING: u16 = 40;

pub fn compile(source: &str, globals: &mut Vec<Global>) -> Result<Rc<Proto>> {
    let mut lexer = Lexer::new(source);
    let token = lexer.next()?;
    let mut compiler = Compiler { lexer, token, line_before: 1, globals, functions: Vec::new(), brackets: 0, nesting: 0 };
    compiler.functions.push(Function::new("main"));
    while compiler.token.token != Token::End {
        compiler.statement()?;
    }
    compiler.emit(Op::Nil);
    compiler.emit(Op::Return);
    Ok(Rc::new(compiler.finish_function().0))
}

impl<'s> Function<'s> {
    fn new(name: &'s str) -> Self {
        Function {
            name,
            arity: 0,
            code: Vec::new(),
            lines: Vec::new(),
            constants: Vec::new(),
            functions: Vec::new(),
            captures: Vec::new(),
            captured_names: Vec::new(),
            locals: Vec::new(),
            depth: 0,
            loops: Vec::new(),
        }
    }

    fn capture(&mut self, name: &'s str, from: Capture) -> u16 {
        if let Some(i) = self.captured_names.iter().position(|n| *n == name) {
            return i as u16;
        }
        self.captured_names.push(name);
        self.captures.push(from);
        self.captures.len() as u16 - 1
    }
}

/// How tightly an operator binds. All of them group from left to right.
fn binary_operator(token: Token) -> Option<(u8, Binary)> {
    Some(match token {
        Token::Equal => (3, Binary::Equal),
        Token::NotEqual => (3, Binary::NotEqual),
        Token::Less => (4, Binary::Less),
        Token::LessEqual => (4, Binary::LessEqual),
        Token::Greater => (4, Binary::Greater),
        Token::GreaterEqual => (4, Binary::GreaterEqual),
        Token::Pipe => (5, Binary::Or),
        Token::Caret => (6, Binary::Xor),
        Token::Amp => (7, Binary::And),
        Token::Shl => (8, Binary::Shl),
        Token::Shr => (8, Binary::Shr),
        Token::Ushr => (8, Binary::Ushr),
        Token::Plus => (9, Binary::Add),
        Token::Minus => (9, Binary::Sub),
        Token::Star => (10, Binary::Mul),
        Token::Slash => (10, Binary::Div),
        Token::Percent => (10, Binary::Rem),
        _ => return None,
    })
}
const OR: u8 = 1;
const AND: u8 = 2;

impl<'s> Compiler<'s, '_> {
    // --- tokens

    fn error<T>(&self, message: impl Into<String>) -> Result<T> {
        Err(Error { line: self.token.line, message: message.into() })
    }

    fn advance(&mut self) -> Result<Token<'s>> {
        let next = self.lexer.next()?;
        self.line_before = self.token.line;
        Ok(core::mem::replace(&mut self.token, next).token)
    }

    fn accept(&mut self, token: Token) -> Result<bool> {
        let found = self.token.token == token;
        if found {
            self.advance()?;
        }
        Ok(found)
    }

    fn expect(&mut self, token: Token, what: &str) -> Result<()> {
        if self.accept(token)? { Ok(()) } else { self.error(format!("expected {what}")) }
    }

    fn name(&mut self) -> Result<&'s str> {
        match self.token.token {
            Token::Name(name) => {
                self.advance()?;
                Ok(name)
            }
            _ => self.error("expected a name"),
        }
    }

    // --- code

    fn function(&mut self) -> &mut Function<'s> {
        self.functions.last_mut().expect("there is always one")
    }

    fn emit(&mut self, op: Op) -> usize {
        let line = self.token.line;
        self.emit_at(line, op)
    }

    fn emit_at(&mut self, line: u16, op: Op) -> usize {
        let function = self.function();
        function.code.push(op);
        function.lines.push(line);
        function.code.len() - 1
    }

    fn here(&mut self) -> u32 {
        self.function().code.len() as u32
    }

    /// Makes the jump at this position lead to here.
    fn land(&mut self, position: usize) {
        let here = self.here();
        match &mut self.function().code[position] {
            Op::Jump(to) | Op::JumpIfFalse(to) | Op::JumpIfFalseKeep(to) | Op::JumpIfTrueKeep(to)
            | Op::ForRange(_, to) | Op::ForEach(_, to) => *to = here,
            _ => unreachable!(),
        }
    }

    fn constant(&mut self, value: Value) -> Result<u16> {
        let constants = &mut self.function().constants;
        // The same value again needs no second place.
        let found = constants.iter().position(|c| match (c, &value) {
            (Value::Str(a), Value::Str(b)) => a == b,
            (Value::Float(a), Value::Float(b)) => a.to_bits() == b.to_bits(),
            _ => false,
        });
        match found {
            Some(i) => Ok(i as u16),
            None if constants.len() > u16::MAX as usize => self.error("too many constants in one function"),
            None => {
                constants.push(value);
                Ok(constants.len() as u16 - 1)
            }
        }
    }

    fn finish_function(&mut self) -> (Proto, Vec<Capture>) {
        let mut f = self.functions.pop().expect("there is always one");
        f.code.shrink_to_fit();
        f.lines.shrink_to_fit();
        let proto = Proto {
            name: Rc::new(f.name.into()),
            arity: f.arity,
            code: f.code,
            lines: f.lines,
            constants: f.constants,
            functions: f.functions,
            captures: f.captures.clone(),
        };
        (proto, f.captures)
    }

    // --- variables

    fn add_local(&mut self, name: &'s str) -> Result<()> {
        let function = self.function();
        if function.locals.len() >= 200 {
            return self.error("too many variables in one function");
        }
        let depth = function.depth;
        function.locals.push(Local { name, depth });
        Ok(())
    }

    /// Finds a variable of this function, or of one around it. `None`: it can only be a global one.
    fn find(&mut self, function: usize, name: &'s str) -> Option<Variable> {
        let f = &self.functions[function];
        if let Some(i) = f.locals.iter().rposition(|l| l.name == name) {
            return Some(Variable::Local(i as u16));
        }
        if let Some(i) = f.captured_names.iter().position(|n| *n == name) {
            return Some(Variable::Captured(i as u16));
        }
        if function == 0 {
            return None; // the outermost one is not a function that a program can name
        }
        if f.name == name {
            return Some(Variable::Itself);
        }
        let from = match self.find(function - 1, name)? {
            Variable::Local(i) => Capture::Local(i),
            Variable::Captured(i) => Capture::Captured(i),
            Variable::Itself => Capture::Itself,
        };
        Some(Variable::Captured(self.functions[function].capture(name, from)))
    }

    fn global(&mut self, name: &str) -> Result<u16> {
        if let Some(i) = self.globals.iter().position(|g| g.name.as_str() == name) {
            return Ok(i as u16);
        }
        if self.globals.len() >= 1000 {
            return self.error("too many global variables");
        }
        self.globals.push(Global { name: Rc::new(name.into()), value: None });
        Ok(self.globals.len() as u16 - 1)
    }

    fn load(&mut self, name: &'s str) -> Result<()> {
        let op = match self.find(self.functions.len() - 1, name) {
            Some(Variable::Local(i)) => Op::LoadLocal(i),
            Some(Variable::Captured(i)) => Op::LoadCaptured(i),
            Some(Variable::Itself) => Op::LoadSelf,
            None => {
                // A program may give its own meaning to the name of a built-in function.
                let known = self.globals.iter().any(|g| g.name.as_str() == name);
                match Native::find(name) {
                    Some(native) if !known => Op::Native(native),
                    _ => Op::LoadGlobal(self.global(name)?),
                }
            }
        };
        self.emit(op);
        Ok(())
    }

    /// The value on top of the stack becomes a new variable.
    fn declare(&mut self, name: &'s str) -> Result<()> {
        if self.functions.len() == 1 && self.function().depth == 0 {
            let global = self.global(name)?;
            self.emit(Op::DefineGlobal(global));
            Ok(())
        } else {
            self.add_local(name)
        }
    }

    // --- statements

    fn nested<T>(&mut self, inner: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        if self.nesting == MAX_NESTING {
            return self.error("nested too deeply");
        }
        self.nesting += 1;
        let result = inner(self)?;
        self.nesting -= 1;
        Ok(result)
    }

    /// `{ statements }`. What is declared inside is gone afterwards.
    fn block(&mut self) -> Result<()> {
        self.expect(Token::CurlyOpen, "'{'")?;
        let brackets = core::mem::replace(&mut self.brackets, 0);
        self.function().depth += 1;
        while self.token.token != Token::CurlyClose {
            if self.token.token == Token::End {
                return self.error("expected '}'");
            }
            self.nested(Self::statement)?;
        }
        self.brackets = brackets;
        self.advance()?;
        let function = self.function();
        function.depth -= 1;
        let depth = function.depth;
        let before = function.locals.len();
        while function.locals.last().is_some_and(|l| l.depth > depth) {
            function.locals.pop();
        }
        let gone = before - function.locals.len();
        if gone > 0 {
            self.emit(Op::Pop(gone as u16));
        }
        Ok(())
    }

    fn statement(&mut self) -> Result<()> {
        match self.token.token {
            Token::Semicolon => {
                self.advance()?;
                Ok(())
            }
            Token::CurlyOpen => self.block(),
            Token::Let => {
                self.advance()?;
                let name = self.name()?;
                self.expect(Token::Assign, "'='")?;
                self.expression()?;
                self.declare(name)
            }
            Token::Fn => {
                self.advance()?;
                let name = self.name()?;
                self.function_body(name)?;
                self.declare(name)
            }
            Token::If => self.if_statement(),
            Token::While => {
                self.advance()?;
                let start = self.here();
                self.expression()?;
                let exit = self.emit(Op::JumpIfFalse(0));
                self.loop_body(start)?;
                self.land(exit);
                self.finish_loop();
                Ok(())
            }
            Token::For => self.for_statement(),
            Token::Return => {
                self.advance()?;
                if self.functions.len() == 1 {
                    return self.error("'return' outside a function");
                }
                if matches!(self.token.token, Token::CurlyClose | Token::Semicolon) || self.token.first {
                    self.emit(Op::Nil);
                } else {
                    self.expression()?;
                }
                self.emit(Op::Return);
                Ok(())
            }
            Token::Break | Token::Continue => {
                let function = self.function();
                let locals = function.locals.len();
                let Some(state) = function.loops.last() else {
                    return self.error("this is not inside a loop");
                };
                let (start, gone) = (state.start, locals - state.locals);
                let is_break = self.advance()? == Token::Break;
                if gone > 0 {
                    self.emit(Op::Pop(gone as u16));
                }
                if is_break {
                    let jump = self.emit(Op::Jump(0));
                    self.function().loops.last_mut().expect("checked above").breaks.push(jump);
                } else {
                    self.emit(Op::Loop(start));
                }
                Ok(())
            }
            _ => self.expression_statement(),
        }
    }

    fn if_statement(&mut self) -> Result<()> {
        self.advance()?;
        self.expression()?;
        let otherwise = self.emit(Op::JumpIfFalse(0));
        self.block()?;
        if self.accept(Token::Else)? {
            let end = self.emit(Op::Jump(0));
            self.land(otherwise);
            if self.token.token == Token::If {
                self.nested(Self::if_statement)?;
            } else {
                self.block()?;
            }
            self.land(end);
        } else {
            self.land(otherwise);
        }
        Ok(())
    }

    fn loop_body(&mut self, start: u32) -> Result<()> {
        let function = self.function();
        let locals = function.locals.len();
        function.loops.push(LoopState { start, locals, breaks: Vec::new() });
        self.block()?;
        self.emit_at(self.line_before, Op::Loop(start));
        Ok(())
    }

    fn finish_loop(&mut self) {
        let state = self.function().loops.pop().expect("begun by loop_body");
        for jump in state.breaks {
            self.land(jump);
        }
    }

    /// `for x in 0..10 { }` or `for x in list { }`
    fn for_statement(&mut self) -> Result<()> {
        self.advance()?;
        let name = self.name()?;
        self.expect(Token::In, "'in'")?;
        // Two variables that the program cannot see: the counter and its limit, or the list and the position in it.
        self.function().depth += 1;
        let hidden = self.function().locals.len() as u16;
        self.expression()?;
        let is_range = self.accept(Token::DotDot)?;
        if is_range {
            self.expression()?;
        } else {
            self.emit(Op::Iterate);
            self.emit(Op::Int(0));
        }
        self.add_local("")?;
        self.add_local("")?;

        let start = self.here();
        let next = self.emit(if is_range { Op::ForRange(hidden, 0) } else { Op::ForEach(hidden, 0) });
        let function = self.function();
        function.loops.push(LoopState { start, locals: hidden as usize + 2, breaks: Vec::new() });
        self.add_local(name)?;
        self.block()?;
        self.emit(Op::Pop(1));
        self.function().locals.pop();
        self.emit_at(self.line_before, Op::Loop(start));
        self.land(next);
        self.finish_loop();
        self.emit(Op::Pop(2));
        let function = self.function();
        function.locals.truncate(hidden as usize);
        function.depth -= 1;
        Ok(())
    }

    fn expression_statement(&mut self) -> Result<()> {
        let line = self.token.line;
        let kind = self.expression()?;
        let operator = match self.token.token {
            Token::Assign => None,
            // `x += 1`: the lexer gives the operator and '=' separately.
            token => match binary_operator(token) {
                Some((level, operator)) if level >= 5 => Some(operator),
                _ => {
                    let shown = self.functions.len() == 1 && self.function().depth == 0;
                    self.emit_at(line, if shown { Op::Show } else { Op::Pop(1) });
                    return Ok(());
                }
            },
        };
        if kind != Kind::Place {
            return self.error("this cannot be assigned to");
        }
        if operator.is_some() {
            self.advance()?;
        }
        self.expect(Token::Assign, "'='")?;

        // What has been compiled reads the place. Change that into a write.
        let function = self.function();
        let read = function.code.pop().expect("a place takes at least one step");
        function.lines.pop();
        let write = match read {
            Op::LoadLocal(i) => Op::StoreLocal(i),
            Op::LoadGlobal(i) => Op::StoreGlobal(i),
            Op::Index => Op::StoreIndex,
            Op::LoadCaptured(_) | Op::LoadSelf => {
                return self.error("a function cannot change a variable of the function around it");
            }
            Op::Native(_) => return self.error("a built-in function cannot be changed, but 'let' can use its name"),
            _ => return self.error("this cannot be assigned to"),
        };
        if let Some(operator) = operator {
            if read == Op::Index {
                self.emit(Op::DuplicateTwo);
            }
            self.emit_at(line, read);
            self.expression()?;
            self.emit_at(line, Op::Binary(operator));
        } else {
            self.expression()?;
        }
        self.emit_at(line, write);
        Ok(())
    }

    // --- expressions. Each leaves one value on the stack.

    fn expression(&mut self) -> Result<Kind> {
        self.nested(|c| c.operators(OR))
    }

    /// An operator at the start of a line does not continue the line before.
    fn continues(&self) -> bool {
        !self.token.first || self.brackets > 0
    }

    /// An expression with only operators that bind at least this tightly.
    fn operators(&mut self, level: u8) -> Result<Kind> {
        let mut kind = self.unary()?;
        while self.continues() {
            let line = self.token.line;
            let short_cut = match self.token.token {
                Token::And => Some((AND, Op::JumpIfFalseKeep(0))),
                Token::Or => Some((OR, Op::JumpIfTrueKeep(0))),
                _ => None,
            };
            if let Some((its_level, jump)) = short_cut {
                if its_level < level {
                    break;
                }
                self.advance()?;
                let end = self.emit(jump);
                self.nested(|c| c.operators(its_level + 1))?;
                self.land(end);
            } else {
                let Some((its_level, operator)) = binary_operator(self.token.token) else { break };
                if its_level < level || self.followed_by_assign()? {
                    break;
                }
                self.advance()?;
                self.nested(|c| c.operators(its_level + 1))?;
                self.emit_at(line, Op::Binary(operator));
            }
            kind = Kind::Value;
        }
        Ok(kind)
    }

    /// Whether this operator belongs to an assignment like `x += 1`.
    fn followed_by_assign(&mut self) -> Result<bool> {
        Ok(self.lexer.clone().next()?.token == Token::Assign)
    }

    fn unary(&mut self) -> Result<Kind> {
        let line = self.token.line;
        let op = match self.token.token {
            Token::Minus => Op::Negate,
            Token::Not => Op::Not,
            Token::Tilde => Op::Invert,
            _ => return self.postfix(),
        };
        self.advance()?;
        if op == Op::Not {
            self.nested(|c| c.operators(AND + 1))?; // `not a == b` means not (a == b)
        } else {
            self.nested(Self::unary)?;
        }
        self.emit_at(line, op);
        Ok(Kind::Value)
    }

    fn postfix(&mut self) -> Result<Kind> {
        let mut kind = self.primary()?;
        while self.continues() {
            let line = self.token.line;
            match self.token.token {
                Token::ParenOpen => {
                    self.advance()?;
                    let count = self.items(Token::ParenClose, "')'")?;
                    if count > 100 {
                        return self.error("too many arguments");
                    }
                    self.emit_at(line, Op::Call(count as u8));
                    kind = Kind::Value;
                }
                Token::SquareOpen => {
                    self.advance()?;
                    self.brackets += 1;
                    self.expression()?;
                    self.brackets -= 1;
                    self.expect(Token::SquareClose, "']'")?;
                    self.emit_at(line, Op::Index);
                    kind = Kind::Place;
                }
                _ => break,
            }
        }
        Ok(kind)
    }

    /// Expressions with commas between them, up to a closing bracket.
    fn items(&mut self, close: Token, what: &str) -> Result<u16> {
        self.brackets += 1;
        let mut count = 0u16;
        while self.token.token != close {
            self.expression()?;
            count += 1;
            if count > 500 {
                return self.error("too many items");
            }
            if !self.accept(Token::Comma)? {
                break;
            }
        }
        self.brackets -= 1;
        self.expect(close, what)?;
        Ok(count)
    }

    fn primary(&mut self) -> Result<Kind> {
        match self.token.token {
            Token::Name(name) => {
                self.load(name)?;
                self.advance()?;
                return Ok(Kind::Place);
            }
            Token::Int(value) => {
                self.emit(Op::Int(value));
            }
            Token::Float(value) => {
                let constant = self.constant(Value::Float(value))?;
                self.emit(Op::Constant(constant));
            }
            Token::Str(raw) => {
                let text = self.unescape(raw)?;
                let constant = self.constant(Value::str(text))?;
                self.emit(Op::Constant(constant));
            }
            Token::True => {
                self.emit(Op::True);
            }
            Token::False => {
                self.emit(Op::False);
            }
            Token::Nil => {
                self.emit(Op::Nil);
            }
            Token::ParenOpen => {
                self.advance()?;
                self.brackets += 1;
                self.expression()?;
                self.brackets -= 1;
                self.expect(Token::ParenClose, "')'")?;
                return Ok(Kind::Value);
            }
            Token::SquareOpen => {
                self.advance()?;
                let count = self.items(Token::SquareClose, "']'")?;
                self.emit(Op::List(count));
                return Ok(Kind::Value);
            }
            Token::CurlyOpen => {
                self.advance()?;
                self.brackets += 1;
                let mut count = 0;
                while self.token.token != Token::CurlyClose {
                    self.expression()?;
                    self.expect(Token::Colon, "':'")?;
                    self.expression()?;
                    count += 1;
                    if count > 250 {
                        return self.error("too many items");
                    }
                    if !self.accept(Token::Comma)? {
                        break;
                    }
                }
                self.brackets -= 1;
                self.expect(Token::CurlyClose, "'}'")?;
                self.emit(Op::Map(count));
                return Ok(Kind::Value);
            }
            Token::Fn => {
                self.advance()?;
                self.function_body("")?;
                return Ok(Kind::Value);
            }
            Token::End => return self.error("something is missing at the end"),
            _ => return self.error("expected a value"),
        }
        self.advance()?;
        Ok(Kind::Value)
    }

    /// `(a, b) { statements }`
    fn function_body(&mut self, name: &'s str) -> Result<()> {
        let line = self.token.line;
        self.expect(Token::ParenOpen, "'('")?;
        self.functions.push(Function::new(name));
        while self.token.token != Token::ParenClose {
            let parameter = self.name()?;
            self.add_local(parameter)?;
            self.function().arity += 1;
            if self.function().arity > 100 {
                return self.error("too many parameters");
            }
            if !self.accept(Token::Comma)? {
                break;
            }
        }
        self.expect(Token::ParenClose, "')'")?;
        self.block()?;
        self.emit(Op::Nil);
        self.emit(Op::Return);
        let proto = self.finish_function().0;
        let functions = &mut self.function().functions;
        functions.push(Rc::new(proto));
        let index = functions.len() as u16 - 1;
        self.emit_at(line, Op::Closure(index));
        Ok(())
    }

    fn unescape(&self, raw: &str) -> Result<String> {
        let mut text = String::with_capacity(raw.len());
        let mut chars = raw.chars();
        while let Some(c) = chars.next() {
            text.push(if c != '\\' {
                c
            } else {
                match chars.next() {
                    Some('n') => '\n',
                    Some('t') => '\t',
                    Some(c @ ('"' | '\\')) => c,
                    _ => return self.error("unknown escape: there are \\n, \\t, \\\" and \\\\"),
                }
            });
        }
        Ok(text)
    }
}
