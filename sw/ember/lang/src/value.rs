//! The values that a program works with.
use crate::compiler::Proto;
use crate::natives::Native;
use alloc::boxed::Box;
use alloc::collections::BTreeMap;
use alloc::rc::Rc;
use alloc::string::String;
use alloc::vec::Vec;
use core::cell::RefCell;
use core::fmt::{self, Write};

/// Eight bytes on the chip. A copy of a list, map or function is a second reference to the same one.
#[derive(Clone)]
pub enum Value {
    Nil,
    Bool(bool),
    Int(i32),
    Float(f32),
    Str(Rc<String>),
    List(Rc<List>),
    Map(Rc<Map>),
    Function(Rc<Closure>),
    Native(Native),
}

#[cfg(target_pointer_width = "32")]
const _: () = assert!(core::mem::size_of::<Value>() == 8);

pub struct List(pub RefCell<Vec<Value>>);
pub struct Map(pub RefCell<BTreeMap<Key, Value>>);

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Key {
    Bool(bool),
    Int(i32),
    Str(Rc<String>),
}

/// A function with the values it took along from where it was made.
pub struct Closure {
    pub proto: Rc<Proto>,
    pub captured: Box<[Value]>,
}

/// Deeper than this, values are not printed or compared. The machine's stack is small, and a list can contain itself.
const MAX_DEPTH: u32 = 8;

impl Value {
    pub fn str(text: impl Into<String>) -> Value {
        Value::Str(Rc::new(text.into()))
    }

    pub fn list(items: Vec<Value>) -> Value {
        Value::List(Rc::new(List(RefCell::new(items))))
    }

    pub fn is_true(&self) -> bool {
        !matches!(self, Value::Nil | Value::Bool(false))
    }

    pub fn type_name(&self) -> &'static str {
        match self {
            Value::Nil => "nil",
            Value::Bool(_) => "bool",
            Value::Int(_) => "int",
            Value::Float(_) => "float",
            Value::Str(_) => "str",
            Value::List(_) => "list",
            Value::Map(_) => "map",
            Value::Function(_) | Value::Native(_) => "fn",
        }
    }

    pub fn as_key(&self) -> Option<Key> {
        match self {
            Value::Bool(b) => Some(Key::Bool(*b)),
            Value::Int(i) => Some(Key::Int(*i)),
            Value::Str(s) => Some(Key::Str(s.clone())),
            _ => None,
        }
    }

    pub fn equals(&self, other: &Value) -> bool {
        self.equals_to_depth(other, 0)
    }

    fn equals_to_depth(&self, other: &Value, depth: u32) -> bool {
        match (self, other) {
            (Value::Nil, Value::Nil) => true,
            (Value::Bool(a), Value::Bool(b)) => a == b,
            (Value::Int(a), Value::Int(b)) => a == b,
            (Value::Float(a), Value::Float(b)) => a == b,
            (Value::Int(a), Value::Float(b)) | (Value::Float(b), Value::Int(a)) => *a as f32 == *b,
            (Value::Str(a), Value::Str(b)) => a == b,
            (Value::List(a), Value::List(b)) => {
                Rc::ptr_eq(a, b) || depth < MAX_DEPTH && {
                    let (a, b) = (a.0.borrow(), b.0.borrow());
                    a.len() == b.len() && a.iter().zip(b.iter()).all(|(a, b)| a.equals_to_depth(b, depth + 1))
                }
            }
            (Value::Map(a), Value::Map(b)) => {
                Rc::ptr_eq(a, b) || depth < MAX_DEPTH && {
                    let (a, b) = (a.0.borrow(), b.0.borrow());
                    a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|((ka, a), (kb, b))| ka == kb && a.equals_to_depth(b, depth + 1))
                }
            }
            (Value::Function(a), Value::Function(b)) => Rc::ptr_eq(a, b),
            (Value::Native(a), Value::Native(b)) => a == b,
            _ => false,
        }
    }

    /// Text in quotes when it is inside a list or map, as it is when printed by itself.
    fn write(&self, out: &mut dyn Write, depth: u32) -> fmt::Result {
        match self {
            Value::Nil => out.write_str("nil"),
            Value::Bool(true) => out.write_str("true"),
            Value::Bool(false) => out.write_str("false"),
            Value::Int(i) => write!(out, "{i}"),
            Value::Float(f) => write!(out, "{f:?}"),
            Value::Str(s) if depth == 0 => out.write_str(s),
            Value::Str(s) => write_quoted(out, s),
            Value::List(_) | Value::Map(_) if depth >= MAX_DEPTH => out.write_str("..."),
            Value::List(list) => {
                out.write_char('[')?;
                for (i, item) in list.0.borrow().iter().enumerate() {
                    out.write_str(if i > 0 { ", " } else { "" })?;
                    item.write(out, depth + 1)?;
                }
                out.write_char(']')
            }
            Value::Map(map) => {
                out.write_char('{')?;
                for (i, (key, value)) in map.0.borrow().iter().enumerate() {
                    out.write_str(if i > 0 { ", " } else { "" })?;
                    key.to_value().write(out, depth + 1)?;
                    out.write_str(": ")?;
                    value.write(out, depth + 1)?;
                }
                out.write_char('}')
            }
            Value::Function(f) => write!(out, "<fn {}>", f.proto.name),
            Value::Native(f) => write!(out, "<fn {}>", f.name()),
        }
    }
}

fn write_quoted(out: &mut dyn Write, text: &str) -> fmt::Result {
    out.write_char('"')?;
    for c in text.chars() {
        match c {
            '\n' => out.write_str("\\n")?,
            '\t' => out.write_str("\\t")?,
            '"' | '\\' => {
                out.write_char('\\')?;
                out.write_char(c)?;
            }
            _ => out.write_char(c)?,
        }
    }
    out.write_char('"')
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        self.write(f, 0)
    }
}

impl Key {
    pub fn to_value(&self) -> Value {
        match self {
            Key::Bool(b) => Value::Bool(*b),
            Key::Int(i) => Value::Int(*i),
            Key::Str(s) => Value::Str(s.clone()),
        }
    }
}

/// Frees what a list or map holds with a loop. Left to itself, Rust would call itself once for each level, and a long
/// chain of lists would overflow the stack.
fn free_all(mut pending: Vec<Value>) {
    while let Some(value) = pending.pop() {
        match value {
            Value::List(list) => {
                if let Some(list) = Rc::into_inner(list) {
                    pending.append(&mut list.0.borrow_mut());
                }
            }
            Value::Map(map) => {
                if let Some(map) = Rc::into_inner(map) {
                    pending.extend(core::mem::take(&mut *map.0.borrow_mut()).into_values());
                }
            }
            Value::Function(function) => {
                if let Some(mut function) = Rc::into_inner(function) {
                    pending.extend(core::mem::take(&mut function.captured));
                }
            }
            _ => {}
        }
    }
}

impl Drop for List {
    fn drop(&mut self) {
        let items = self.0.get_mut();
        if !items.is_empty() {
            free_all(core::mem::take(items));
        }
    }
}

impl Drop for Map {
    fn drop(&mut self) {
        let map = self.0.get_mut();
        if !map.is_empty() {
            free_all(core::mem::take(map).into_values().collect());
        }
    }
}

impl Drop for Closure {
    fn drop(&mut self) {
        if !self.captured.is_empty() {
            free_all(core::mem::take(&mut self.captured).into_vec());
        }
    }
}
