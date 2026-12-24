//! Runs bytecode.
use crate::compiler::{self, Binary, Capture, Global, Op, Proto};
use crate::natives::{compare, display, need_memory, no_memory};
use crate::value::{Closure, Key, List, Map, Value};
use crate::{Error, Platform, Result};
use alloc::boxed::Box;
use alloc::collections::BTreeMap;
use alloc::format;
use alloc::rc::Rc;
use alloc::string::String;
use alloc::vec::Vec;
use core::cell::RefCell;
use core::cmp::Ordering;

/// What went wrong in a step. The machine adds where.
#[derive(Debug)]
pub struct Fault(pub String);

/// A function that called another and waits for it.
struct Frame {
    closure: Rc<Closure>,
    next: usize,
    base: usize,
}

/// How a program stands after a slice of its work.
pub enum State {
    Running,
    /// It wants to go on after so many milliseconds.
    Sleeping(u32),
    Ended(Result<()>),
}

pub struct Vm<P: Platform> {
    pub platform: P,
    /// The function that is running, where it goes on, and where its variables begin.
    running: Option<Frame>,
    /// Set by the built-in function of that name.
    pub(crate) sleep: Option<u32>,
    globals: Vec<Global>,
    stack: Vec<Value>,
    frames: Vec<Frame>,
    random: u32,
}

/// So many values on the stack, and so many calls inside each other.
const STACK: usize = 1024;
const CALLS: usize = 128;

fn fault<T>(message: impl Into<String>) -> core::result::Result<T, Fault> {
    Err(Fault(message.into()))
}

impl<P: Platform> Vm<P> {
    pub fn new(platform: P) -> Self {
        Vm {
            platform,
            running: None,
            sleep: None,
            globals: Vec::new(),
            stack: Vec::with_capacity(STACK),
            frames: Vec::new(),
            random: 2463534242,
        }
    }

    pub(crate) fn next_random(&mut self) -> u32 {
        // Marsaglia's xorshift
        self.random ^= self.random << 13;
        self.random ^= self.random >> 17;
        self.random ^= self.random << 5;
        self.random
    }

    /// Compiles what was typed. Then `advance` runs it.
    pub fn start(&mut self, source: &str) -> Result<()> {
        // Bytecode takes up to about ten times as much memory as the text it comes from.
        if !crate::can_allocate(source.len() * 10 + 1024) {
            return Err(Error { line: 1, message: no_memory().0 });
        }
        let main = compiler::compile(source, &mut self.globals)?;
        let closure = Rc::new(Closure { proto: main, captured: Box::new([]) });
        self.running = Some(Frame { closure, next: 0, base: 0 });
        Ok(())
    }

    /// Does up to so many steps, so that the machine can do something else in between.
    pub fn advance(&mut self, steps: u32) -> State {
        let Some(Frame { mut closure, mut next, mut base }) = self.running.take() else {
            return State::Ended(Ok(()));
        };
        for _ in 0..steps {
            let at = next;
            // Every function ends with `Return`, so this never leaves its code.
            let op = closure.proto.code[at];
            next += 1;
            match self.step(op, &mut closure, &mut next, &mut base) {
                Ok(true) => {}
                Ok(false) => return self.end(Ok(())),
                Err(Fault(message)) => {
                    let proto = &closure.proto;
                    let message = match proto.name.as_str() {
                        "main" if self.frames.is_empty() => message,
                        "" => format!("in a function: {message}"),
                        name => format!("in {name}(): {message}"),
                    };
                    let line = proto.lines[at];
                    return self.end(Err(Error { line, message }));
                }
            }
            if self.sleep.is_some() {
                break;
            }
        }
        self.running = Some(Frame { closure, next, base });
        match self.sleep.take() {
            Some(millis) => State::Sleeping(millis),
            None => State::Running,
        }
    }

    fn end(&mut self, result: Result<()>) -> State {
        self.stack.clear();
        self.frames.clear();
        State::Ended(result)
    }

    fn push(&mut self, value: Value) -> core::result::Result<(), Fault> {
        if self.stack.len() >= STACK {
            return fault("the stack is full");
        }
        self.stack.push(value);
        Ok(())
    }

    fn pop(&mut self) -> Value {
        self.stack.pop().unwrap_or(Value::Nil)
    }

    fn top_is_true(&self) -> bool {
        self.stack.last().is_some_and(Value::is_true)
    }

    /// Does one step. `false`: the program has ended.
    #[inline(always)]
    fn step(
        &mut self,
        op: Op,
        closure: &mut Rc<Closure>,
        next: &mut usize,
        base: &mut usize,
    ) -> core::result::Result<bool, Fault> {
        match op {
            Op::Nil => self.push(Value::Nil)?,
            Op::True => self.push(Value::Bool(true))?,
            Op::False => self.push(Value::Bool(false))?,
            Op::Int(i) => self.push(Value::Int(i))?,
            Op::Constant(i) => self.push(closure.proto.constants[i as usize].clone())?,
            Op::Native(native) => self.push(Value::Native(native))?,
            Op::LoadLocal(i) => {
                let value = self.stack[*base + i as usize].clone();
                self.push(value)?;
            }
            Op::StoreLocal(i) => {
                let value = self.pop();
                self.stack[*base + i as usize] = value;
            }
            Op::LoadGlobal(i) => match &self.globals[i as usize].value {
                Some(value) => {
                    let value = value.clone();
                    self.push(value)?;
                }
                None => return self.undefined(i),
            },
            Op::StoreGlobal(i) => {
                if self.globals[i as usize].value.is_none() {
                    return self.undefined(i);
                }
                self.globals[i as usize].value = Some(self.pop());
            }
            Op::DefineGlobal(i) => self.globals[i as usize].value = Some(self.pop()),
            Op::LoadCaptured(i) => self.push(closure.captured[i as usize].clone())?,
            Op::LoadSelf => self.push(Value::Function(closure.clone()))?,
            Op::Pop(count) => self.stack.truncate(self.stack.len() - count as usize),
            Op::DuplicateTwo => {
                for _ in 0..2 {
                    let value = self.stack[self.stack.len() - 2].clone();
                    self.push(value)?;
                }
            }
            Op::Binary(operator) => {
                let b = self.pop();
                let a = self.pop();
                let result = binary(operator, &a, &b)?;
                self.push(result)?;
            }
            Op::Not => {
                let value = Value::Bool(!self.pop().is_true());
                self.push(value)?;
            }
            Op::Negate => {
                let value = match self.pop() {
                    Value::Int(i) => Value::Int(i.wrapping_neg()),
                    Value::Float(f) => Value::Float(-f),
                    other => return fault(format!("'-' cannot use a {}", other.type_name())),
                };
                self.push(value)?;
            }
            Op::Invert => {
                let value = match self.pop() {
                    Value::Int(i) => Value::Int(!i),
                    other => return fault(format!("'~' cannot use a {}", other.type_name())),
                };
                self.push(value)?;
            }
            Op::Jump(to) => *next = to as usize,
            Op::Loop(to) => {
                if self.platform.interrupted() {
                    return fault("interrupted");
                }
                *next = to as usize;
            }
            Op::JumpIfFalse(to) => {
                if !self.pop().is_true() {
                    *next = to as usize;
                }
            }
            Op::JumpIfFalseKeep(to) => {
                if self.top_is_true() {
                    self.pop();
                } else {
                    *next = to as usize;
                }
            }
            Op::JumpIfTrueKeep(to) => {
                if self.top_is_true() {
                    *next = to as usize;
                } else {
                    self.pop();
                }
            }
            Op::Call(count) => return self.call(count as usize, closure, next, base),
            Op::Return => {
                let result = self.pop();
                let Some(frame) = self.frames.pop() else { return Ok(false) };
                self.stack.truncate(*base - 1); // with the function that was called
                self.stack.push(result);
                *closure = frame.closure;
                *next = frame.next;
                *base = frame.base;
            }
            Op::List(count) => {
                need_memory(count as usize * size_of::<Value>())?;
                let items = self.stack.split_off(self.stack.len() - count as usize);
                self.push(Value::list(items))?;
            }
            Op::Map(count) => {
                need_memory(count as usize * 40)?;
                let mut map = BTreeMap::new();
                let mut items = self.stack.drain(self.stack.len() - 2 * count as usize..);
                while let (Some(key), Some(value)) = (items.next(), items.next()) {
                    map.insert(as_key(&key)?, value);
                }
                drop(items);
                self.push(Value::Map(Rc::new(Map(RefCell::new(map)))))?;
            }
            Op::Index => {
                let index = self.pop();
                let container = self.pop();
                let value = index_value(&container, &index)?;
                self.push(value)?;
            }
            Op::StoreIndex => {
                let value = self.pop();
                let index = self.pop();
                match self.pop() {
                    Value::List(list) => {
                        let mut items = list.0.borrow_mut();
                        let i = position(&index, items.len())?;
                        let old = core::mem::replace(&mut items[i], value);
                        drop(items); // before the old value, which may be the last reference to who knows what
                        drop(old);
                    }
                    Value::Map(map) => {
                        let key = as_key(&index)?;
                        need_memory(200)?; // more than one node of the tree
                        let old = map.0.borrow_mut().insert(key, value);
                        drop(old);
                    }
                    other => return fault(format!("a {} has no places to store into", other.type_name())),
                }
            }
            Op::Closure(i) => {
                need_memory(64)?;
                let proto: Rc<Proto> = closure.proto.functions[i as usize].clone();
                let captured = proto
                    .captures
                    .iter()
                    .map(|c| match c {
                        Capture::Local(i) => self.stack[*base + *i as usize].clone(),
                        Capture::Captured(i) => closure.captured[*i as usize].clone(),
                        Capture::Itself => Value::Function(closure.clone()),
                    })
                    .collect();
                self.push(Value::Function(Rc::new(Closure { proto, captured })))?;
            }
            Op::Iterate => {
                let value = match self.pop() {
                    list @ Value::List(_) => list,
                    Value::Map(map) => {
                        let map = map.0.borrow();
                        need_memory(map.len() * size_of::<Value>())?;
                        Value::list(map.keys().map(Key::to_value).collect())
                    }
                    Value::Str(s) => {
                        need_memory(s.len() * (size_of::<Value>() + 32))?;
                        Value::list(s.chars().map(Value::str).collect())
                    }
                    other => return fault(format!("'for' cannot go through a {}", other.type_name())),
                };
                self.push(value)?;
            }
            Op::ForRange(slot, exit) => {
                let slot = *base + slot as usize;
                let (Value::Int(i), Value::Int(end)) = (&self.stack[slot], &self.stack[slot + 1]) else {
                    return fault("'..' needs two ints");
                };
                let (i, end) = (*i, *end);
                if i < end {
                    self.stack[slot] = Value::Int(i + 1);
                    self.push(Value::Int(i))?;
                } else {
                    *next = exit as usize;
                }
            }
            Op::ForEach(slot, exit) => {
                let slot = *base + slot as usize;
                let (Value::List(list), Value::Int(i)) = (&self.stack[slot], &self.stack[slot + 1]) else {
                    return fault("'for' lost its place");
                };
                let i = *i;
                let item = list.0.borrow().get(i as usize).cloned();
                match item {
                    Some(item) => {
                        self.stack[slot + 1] = Value::Int(i + 1);
                        self.push(item)?;
                    }
                    None => *next = exit as usize,
                }
            }
            Op::Show => {
                let value = self.pop();
                if !matches!(value, Value::Nil) {
                    self.write_value(&value)?;
                    self.platform.write("\n");
                }
            }
        }
        Ok(true)
    }

    fn undefined<T>(&self, global: u16) -> core::result::Result<T, Fault> {
        fault(format!("there is no '{}'", self.globals[global as usize].name))
    }

    fn call(
        &mut self,
        count: usize,
        closure: &mut Rc<Closure>,
        next: &mut usize,
        base: &mut usize,
    ) -> core::result::Result<bool, Fault> {
        let first = self.stack.len() - count;
        match &self.stack[first - 1] {
            Value::Function(callee) => {
                let callee = callee.clone();
                if callee.proto.arity as usize != count {
                    let (arity, plural) = (callee.proto.arity, if callee.proto.arity == 1 { "" } else { "s" });
                    return fault(format!("{}() takes {arity} argument{plural}, not {count}", callee.proto.name));
                }
                if self.frames.len() >= CALLS {
                    return fault("too many calls inside each other");
                }
                if self.frames.len() == self.frames.capacity() {
                    need_memory(self.frames.len() * 2 * size_of::<Frame>())?;
                }
                if self.platform.interrupted() {
                    return fault("interrupted");
                }
                let caller = core::mem::replace(closure, callee);
                self.frames.push(Frame { closure: caller, next: *next, base: *base });
                *next = 0;
                *base = first;
            }
            Value::Native(native) => {
                let native = *native;
                // The arguments stay where they are. No built-in function uses the stack.
                let mut stack = core::mem::take(&mut self.stack);
                let result = self.call_native(native, &stack[first..]);
                stack.truncate(first - 1);
                self.stack = stack;
                self.push(result?)?;
            }
            other => return fault(format!("a {} cannot be called", other.type_name())),
        }
        Ok(true)
    }
}

fn as_key(value: &Value) -> core::result::Result<Key, Fault> {
    match value.as_key() {
        Some(key) => Ok(key),
        None => fault(format!("a {} cannot be the key of a map", value.type_name())),
    }
}

/// Negative ones count from the end.
fn position(index: &Value, length: usize) -> core::result::Result<usize, Fault> {
    let Value::Int(i) = index else {
        return fault(format!("the place in a list must be an int, not a {}", index.type_name()));
    };
    let from_start = if *i < 0 { *i as i64 + length as i64 } else { *i as i64 };
    if from_start < 0 || from_start >= length as i64 {
        return fault(format!("there is no place {i} among {length}"));
    }
    Ok(from_start as usize)
}

fn index_value(container: &Value, index: &Value) -> core::result::Result<Value, Fault> {
    match container {
        Value::List(list) => {
            let List(items) = &**list;
            let items = items.borrow();
            Ok(items[position(index, items.len())?].clone())
        }
        Value::Map(map) => match map.0.borrow().get(&as_key(index)?) {
            Some(value) => Ok(value.clone()),
            None => fault(format!("the map has no {}", display(&Value::list([index.clone()].into()))?)),
        },
        Value::Str(s) => {
            let i = position(index, s.chars().count())?;
            Ok(Value::str(s.chars().nth(i).unwrap_or(' ')))
        }
        other => fault(format!("a {} has no parts", other.type_name())),
    }
}

fn binary(operator: Binary, a: &Value, b: &Value) -> core::result::Result<Value, Fault> {
    match (a, b) {
        (Value::Int(a), Value::Int(b)) => return integers(operator, *a, *b),
        (Value::Float(a), Value::Float(b)) => {
            if let Some(result) = floats(operator, *a, *b) {
                return Ok(result);
            }
        }
        (Value::Int(a), Value::Float(b)) => {
            if let Some(result) = floats(operator, *a as f32, *b) {
                return Ok(result);
            }
        }
        (Value::Float(a), Value::Int(b)) => {
            if let Some(result) = floats(operator, *a, *b as f32) {
                return Ok(result);
            }
        }
        _ => {}
    }
    match (operator, a, b) {
        (Binary::Equal, ..) => return Ok(Value::Bool(a.equals(b))),
        (Binary::NotEqual, ..) => return Ok(Value::Bool(!a.equals(b))),
        (Binary::Add, Value::Str(a), Value::Str(b)) => {
            need_memory(a.len() + b.len())?;
            let mut joined = String::with_capacity(a.len() + b.len());
            joined.push_str(a);
            joined.push_str(b);
            return Ok(Value::str(joined));
        }
        (Binary::Add, Value::List(a), Value::List(b)) => {
            let (a, b) = (a.0.borrow(), b.0.borrow());
            need_memory((a.len() + b.len()) * size_of::<Value>())?;
            return Ok(Value::list(a.iter().chain(b.iter()).cloned().collect()));
        }
        (Binary::Less | Binary::LessEqual | Binary::Greater | Binary::GreaterEqual, Value::Str(_), Value::Str(_)) => {
            if let Some(order) = compare(a, b) {
                return Ok(Value::Bool(match operator {
                    Binary::Less => order == Ordering::Less,
                    Binary::LessEqual => order != Ordering::Greater,
                    Binary::Greater => order == Ordering::Greater,
                    _ => order != Ordering::Less,
                }));
            }
        }
        _ => {}
    }
    fault(format!("{} cannot use a {} and a {}", symbol(operator), a.type_name(), b.type_name()))
}

fn symbol(operator: Binary) -> &'static str {
    match operator {
        Binary::Add => "'+'",
        Binary::Sub => "'-'",
        Binary::Mul => "'*'",
        Binary::Div => "'/'",
        Binary::Rem => "'%'",
        Binary::And => "'&'",
        Binary::Or => "'|'",
        Binary::Xor => "'^'",
        Binary::Shl => "'<<'",
        Binary::Shr => "'>>'",
        Binary::Ushr => "'>>>'",
        Binary::Equal => "'=='",
        Binary::NotEqual => "'!='",
        Binary::Less => "'<'",
        Binary::LessEqual => "'<='",
        Binary::Greater => "'>'",
        Binary::GreaterEqual => "'>='",
    }
}

/// 32 bits, and what does not fit is lost, as in the hardware.
#[inline]
fn integers(operator: Binary, a: i32, b: i32) -> core::result::Result<Value, Fault> {
    if b == 0 && matches!(operator, Binary::Div | Binary::Rem) {
        return fault("division by zero");
    }
    Ok(match operator {
        Binary::Add => Value::Int(a.wrapping_add(b)),
        Binary::Sub => Value::Int(a.wrapping_sub(b)),
        Binary::Mul => Value::Int(a.wrapping_mul(b)),
        Binary::Div => Value::Int(a.wrapping_div(b)),
        Binary::Rem => Value::Int(a.wrapping_rem(b)),
        Binary::And => Value::Int(a & b),
        Binary::Or => Value::Int(a | b),
        Binary::Xor => Value::Int(a ^ b),
        Binary::Shl => Value::Int(a.wrapping_shl(b as u32)),
        Binary::Shr => Value::Int(a.wrapping_shr(b as u32)),
        Binary::Ushr => Value::Int((a as u32).wrapping_shr(b as u32) as i32),
        Binary::Equal => Value::Bool(a == b),
        Binary::NotEqual => Value::Bool(a != b),
        Binary::Less => Value::Bool(a < b),
        Binary::LessEqual => Value::Bool(a <= b),
        Binary::Greater => Value::Bool(a > b),
        Binary::GreaterEqual => Value::Bool(a >= b),
    })
}

#[inline]
fn floats(operator: Binary, a: f32, b: f32) -> Option<Value> {
    Some(match operator {
        Binary::Add => Value::Float(a + b),
        Binary::Sub => Value::Float(a - b),
        Binary::Mul => Value::Float(a * b),
        Binary::Div => Value::Float(a / b),
        Binary::Equal => Value::Bool(a == b),
        Binary::NotEqual => Value::Bool(a != b),
        Binary::Less => Value::Bool(a < b),
        Binary::LessEqual => Value::Bool(a <= b),
        Binary::Greater => Value::Bool(a > b),
        Binary::GreaterEqual => Value::Bool(a >= b),
        _ => return None,
    })
}
