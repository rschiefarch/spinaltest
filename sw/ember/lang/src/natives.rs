//! The built-in functions.
use crate::value::{Key, Value};
use crate::vm::{Fault, Vm};
use crate::{hash, math, memory_left_for, Platform};
use alloc::format;
use alloc::string::String;
use alloc::vec::Vec;
use core::cmp::Ordering;
use core::fmt::Write;

macro_rules! natives {
    ($($name:ident $text:literal $min:literal $max:literal $help:literal)*) => {
        #[derive(Clone, Copy, Debug, PartialEq)]
        pub enum Native { $($name),* }

        impl Native {
            pub const ALL: &'static [Native] = &[$(Native::$name),*];

            pub fn name(self) -> &'static str {
                match self { $(Native::$name => $text),* }
            }
            /// The fewest and the most arguments.
            fn arity(self) -> (usize, usize) {
                match self { $(Native::$name => ($min, $max)),* }
            }
            pub fn help(self) -> &'static str {
                match self { $(Native::$name => $help),* }
            }
        }
    };
}

natives! {
    Print   "print"   0 100 "print(a, b, ...)  prints values with spaces between them"
    Write   "write"   1 1   "write(a)  the same without a new line"
    Len     "len"     1 1   "len(x)  of a text, list or map"
    Type    "type"    1 1   "type(x)  its name"
    Str     "str"     1 1   "str(x)  as text"
    Int     "int"     1 1   "int(x)  from a float, text or bool"
    Float   "float"   1 1   "float(x)"
    Push    "push"    2 2   "push(list, x)"
    Pop     "pop"     1 1   "pop(list)  takes the last one"
    Keys    "keys"    1 1   "keys(map)  in order"
    Has     "has"     2 2   "has(x, y)  whether y is in a text, list or map"
    Remove  "remove"  2 2   "remove(map, key)"
    Sort    "sort"    1 1   "sort(list)  numbers or texts, in place"
    Slice   "slice"   3 3   "slice(x, from, to)  part of a text or list"
    Split   "split"   2 2   "split(text, separator)"
    Join    "join"    2 2   "join(list, separator)"
    Upper   "upper"   1 1   "upper(text)"
    Repeat  "repeat"  2 2   "repeat(text, n)"
    Ord     "ord"     1 1   "ord(text)  the code of its first character"
    Chr     "chr"     1 1   "chr(code)"
    Hex     "hex"     1 1   "hex(n)  eight digits"
    Abs     "abs"     1 1   "abs(x)"
    Min     "min"     2 2   "min(a, b)"
    Max     "max"     2 2   "max(a, b)"
    Floor   "floor"   1 1   "floor(x)  a float"
    Sqrt    "sqrt"    1 1   "sqrt(x)"
    Sin     "sin"     1 1   "sin(x)"
    Cos     "cos"     1 1   "cos(x)"
    Bits    "bits"    1 1   "bits(x)  how a float is stored, as an int"
    Popcount "popcount" 1 1 "popcount(n)  how many bits are 1"
    Random  "random"  1 1   "random(n)  from 0 to n - 1, always the same series"
    Sha256  "sha256"  1 1   "sha256(text)"
    Crc32   "crc32"   1 1   "crc32(text)"
    GpioWrite "gpio"  1 1   "gpio(n)  sets the output pins"
    GpioRead "pins"   0 0   "pins()  the input pins"
    Presses "presses" 0 0   "presses()  how often the button was pressed"
    Millis  "millis"  0 0   "millis()  milliseconds since the start"
    Sleep   "sleep"   1 1   "sleep(ms)"
    Cycles  "cycles"  0 0   "cycles()  clock cycles, for measuring"
}

impl Native {
    pub fn find(name: &str) -> Option<Native> {
        Native::ALL.iter().copied().find(|n| n.name() == name)
    }
}

type Outcome = Result<Value, Fault>;

fn fault<T>(message: impl Into<String>) -> Result<T, Fault> {
    Err(Fault(message.into()))
}

pub fn no_memory() -> Fault {
    Fault("out of memory".into())
}

/// Before making something of a size that the program chose.
pub fn need_memory(bytes: usize) -> Result<(), Fault> {
    if memory_left_for(bytes) { Ok(()) } else { Err(no_memory()) }
}

fn wrong(native: Native, value: &Value) -> Fault {
    Fault(format!("{}() cannot use a {}", native.name(), value.type_name()))
}

fn text(value: String) -> Outcome {
    Ok(Value::str(value))
}

pub fn display(value: &Value) -> Result<String, Fault> {
    /// Text that stops growing before the memory is full.
    struct Careful(String);
    impl Write for Careful {
        fn write_str(&mut self, s: &str) -> core::fmt::Result {
            if self.0.len() + s.len() > self.0.capacity() && !memory_left_for(2 * (self.0.len() + s.len())) {
                return Err(core::fmt::Error);
            }
            self.0.push_str(s);
            Ok(())
        }
    }
    let mut out = Careful(String::new());
    match write!(out, "{value}") {
        Ok(()) => Ok(out.0),
        Err(_) => Err(no_memory()),
    }
}

/// `None`: these two have no order.
pub fn compare(a: &Value, b: &Value) -> Option<Ordering> {
    match (a, b) {
        (Value::Int(a), Value::Int(b)) => Some(a.cmp(b)),
        (Value::Float(a), Value::Float(b)) => a.partial_cmp(b),
        (Value::Int(a), Value::Float(b)) => (*a as f32).partial_cmp(b),
        (Value::Float(a), Value::Int(b)) => a.partial_cmp(&(*b as f32)),
        (Value::Str(a), Value::Str(b)) => Some(a.cmp(b)),
        _ => None,
    }
}

fn as_float(native: Native, value: &Value) -> Result<f32, Fault> {
    match value {
        Value::Int(i) => Ok(*i as f32),
        Value::Float(f) => Ok(*f),
        _ => Err(wrong(native, value)),
    }
}

fn parse_int(s: &str) -> Option<i32> {
    s.trim().parse().ok()
}

fn parse_float(s: &str) -> Option<f32> {
    let s = s.trim();
    let (negative, digits) = match s.strip_prefix('-') {
        Some(rest) => (true, rest),
        None => (false, s),
    };
    let mut lexer = crate::lexer::Lexer::new(digits);
    let value = match lexer.next().ok()?.token {
        crate::lexer::Token::Int(i) => i as f32,
        crate::lexer::Token::Float(f) => f,
        _ => return None,
    };
    let at_end = lexer.next().ok()?.token == crate::lexer::Token::End;
    at_end.then_some(if negative { -value } else { value })
}

impl<P: Platform> Vm<P> {
    pub(crate) fn call_native(&mut self, native: Native, args: &[Value]) -> Outcome {
        let (min, max) = native.arity();
        if args.len() < min || args.len() > max {
            let plural = if min == 1 { "" } else { "s" };
            return fault(format!("{}() takes {min} argument{plural}, not {}", native.name(), args.len()));
        }
        match (native, args) {
            (Native::Print, _) => {
                for (i, value) in args.iter().enumerate() {
                    if i > 0 {
                        self.platform.write(" ");
                    }
                    self.write_value(value)?;
                }
                self.platform.write("\n");
                Ok(Value::Nil)
            }
            (Native::Write, [value]) => {
                self.write_value(value)?;
                Ok(Value::Nil)
            }
            (Native::Len, [value]) => Ok(Value::Int(match value {
                Value::Str(s) => s.chars().count(),
                Value::List(l) => l.0.borrow().len(),
                Value::Map(m) => m.0.borrow().len(),
                _ => return Err(wrong(native, value)),
            } as i32)),
            (Native::Type, [value]) => text(value.type_name().into()),
            (Native::Str, [value]) => text(display(value)?),
            (Native::Int, [value]) => match value {
                Value::Int(_) => Ok(value.clone()),
                Value::Bool(b) => Ok(Value::Int(*b as i32)),
                // Rust, like the chip's instruction, cuts off the fraction and stops at the largest number.
                Value::Float(f) if f.is_nan() => fault("int() of a float that is not a number"),
                Value::Float(f) => Ok(Value::Int(*f as i32)),
                Value::Str(s) => match parse_int(s) {
                    Some(i) => Ok(Value::Int(i)),
                    None => fault(format!("\"{s}\" is not a number")),
                },
                _ => Err(wrong(native, value)),
            },
            (Native::Float, [Value::Str(s)]) => match parse_float(s) {
                Some(f) => Ok(Value::Float(f)),
                None => fault(format!("\"{s}\" is not a number")),
            },
            (Native::Float, [value]) => Ok(Value::Float(as_float(native, value)?)),

            (Native::Push, [Value::List(list), value]) => {
                let mut items = list.0.borrow_mut();
                if items.len() == items.capacity() {
                    need_memory(items.len() * 2 * size_of::<Value>())?;
                }
                items.push(value.clone());
                Ok(Value::Nil)
            }
            (Native::Pop, [Value::List(list)]) => match list.0.borrow_mut().pop() {
                Some(value) => Ok(value),
                None => fault("pop() of an empty list"),
            },
            (Native::Keys, [Value::Map(map)]) => {
                let map = map.0.borrow();
                need_memory(map.len() * size_of::<Value>())?;
                Ok(Value::list(map.keys().map(Key::to_value).collect()))
            }
            (Native::Has, [container, value]) => Ok(Value::Bool(match (container, value) {
                (Value::Str(s), Value::Str(part)) => s.contains(part.as_str()),
                (Value::List(list), _) => list.0.borrow().iter().any(|v| v.equals(value)),
                (Value::Map(map), _) => value.as_key().is_some_and(|k| map.0.borrow().contains_key(&k)),
                _ => return Err(wrong(native, container)),
            })),
            (Native::Remove, [Value::Map(map), key]) => {
                let removed = key.as_key().and_then(|k| map.0.borrow_mut().remove(&k));
                Ok(removed.unwrap_or(Value::Nil))
            }
            (Native::Sort, [Value::List(list)]) => {
                let mut items = list.0.borrow_mut();
                if let Some(first) = items.first() {
                    // Numbers and texts do not mix, and what is not a number has no place among numbers.
                    if let Some(odd) = items.iter().find(|v| compare(first, v).is_none()) {
                        return fault(format!("sort() cannot compare a {} and a {}", first.type_name(), odd.type_name()));
                    }
                    items.sort_unstable_by(|a, b| compare(a, b).unwrap_or(Ordering::Equal));
                }
                Ok(Value::Nil)
            }
            (Native::Slice, [value, Value::Int(from), Value::Int(to)]) => {
                let from = (*from).max(0) as usize;
                let count = ((*to).max(0) as usize).saturating_sub(from);
                match value {
                    Value::Str(s) => {
                        need_memory(s.len())?;
                        text(s.chars().skip(from).take(count).collect())
                    }
                    Value::List(list) => {
                        let list = list.0.borrow();
                        need_memory(list.len() * size_of::<Value>())?;
                        Ok(Value::list(list.iter().skip(from).take(count).cloned().collect()))
                    }
                    _ => Err(wrong(native, value)),
                }
            }
            (Native::Split, [Value::Str(s), Value::Str(separator)]) => {
                if separator.is_empty() {
                    return fault("split() needs a separator");
                }
                need_memory(s.len() * 4)?;
                let mut parts = Vec::new();
                for part in s.split(separator.as_str()) {
                    if parts.len() == parts.capacity() {
                        need_memory(parts.len() * 4 * size_of::<Value>())?;
                    }
                    parts.push(Value::str(part));
                }
                Ok(Value::list(parts))
            }
            (Native::Join, [Value::List(list), Value::Str(separator)]) => {
                let mut joined = String::new();
                for (i, item) in list.0.borrow().iter().enumerate() {
                    let part = display(item)?;
                    need_memory(2 * (joined.len() + part.len() + separator.len()))?;
                    if i > 0 {
                        joined.push_str(separator);
                    }
                    joined.push_str(&part);
                }
                text(joined)
            }
            (Native::Upper, [Value::Str(s)]) => {
                need_memory(s.len())?;
                text(s.to_ascii_uppercase())
            }
            (Native::Repeat, [Value::Str(s), Value::Int(n)]) => {
                let n = (*n).max(0) as usize;
                need_memory(s.len().saturating_mul(n))?;
                text(s.repeat(n))
            }
            (Native::Ord, [Value::Str(s)]) => match s.chars().next() {
                Some(c) => Ok(Value::Int(c as i32)),
                None => fault("ord() of an empty text"),
            },
            (Native::Chr, [Value::Int(code)]) => match char::from_u32(*code as u32) {
                Some(c) => text(c.into()),
                None => fault(format!("{code} is not the code of a character")),
            },
            (Native::Hex, [Value::Int(n)]) => text(format!("{n:08x}")),

            (Native::Abs, [Value::Int(i)]) => Ok(Value::Int(i.wrapping_abs())),
            (Native::Abs, [Value::Float(f)]) => Ok(Value::Float(f32::from_bits(f.to_bits() & 0x7fff_ffff))),
            (Native::Min | Native::Max, [a, b]) => match compare(a, b) {
                Some(order) => Ok(if (order == Ordering::Greater) == (native == Native::Min) { b } else { a }.clone()),
                None => fault(format!("{}() cannot compare a {} and a {}", native.name(), a.type_name(), b.type_name())),
            },
            (Native::Floor, [x]) => Ok(Value::Float(math::floor(as_float(native, x)?))),
            (Native::Sqrt, [x]) => Ok(Value::Float(self.platform.sqrt(as_float(native, x)?))),
            (Native::Sin, [x]) => Ok(Value::Float(math::sin(as_float(native, x)?))),
            (Native::Cos, [x]) => Ok(Value::Float(math::cos(as_float(native, x)?))),
            (Native::Bits, [x]) => Ok(Value::Int(as_float(native, x)?.to_bits() as i32)),
            (Native::Popcount, [Value::Int(n)]) => Ok(Value::Int(n.count_ones() as i32)),
            (Native::Random, [Value::Int(n)]) if *n > 0 => Ok(Value::Int((self.next_random() % *n as u32) as i32)),

            (Native::Sha256, [Value::Str(s)]) => {
                let mut digest = String::new();
                for word in hash::sha256(s.as_bytes()) {
                    let _ = write!(digest, "{word:08x}");
                }
                text(digest)
            }
            (Native::Crc32, [Value::Str(s)]) => Ok(Value::Int(hash::crc32(s.as_bytes()) as i32)),

            (Native::GpioWrite, [Value::Int(n)]) => {
                self.platform.gpio_write(*n as u32);
                Ok(Value::Nil)
            }
            (Native::GpioRead, []) => Ok(Value::Int(self.platform.gpio_read() as i32)),
            (Native::Presses, []) => Ok(Value::Int(self.platform.presses() as i32)),
            (Native::Millis, []) => Ok(Value::Int(self.platform.millis() as i32)),
            (Native::Sleep, [Value::Int(millis)]) => {
                self.sleep = Some((*millis).max(0) as u32);
                Ok(Value::Nil)
            }
            (Native::Cycles, []) => Ok(Value::Int(self.platform.cycles() as i32)),
            (_, [first, ..]) => {
                let types: Vec<&str> = args.iter().map(Value::type_name).collect();
                Err(if types.len() == 1 { wrong(native, first) } else {
                    Fault(format!("{}() cannot use ({})", native.name(), types.join(", ")))
                })
            }
            (_, []) => unreachable!(),
        }
    }

    /// Text goes out as it is; everything else is put together first.
    pub(crate) fn write_value(&mut self, value: &Value) -> Result<(), Fault> {
        match value {
            Value::Str(s) => self.platform.write(s),
            _ => {
                let text = display(value)?;
                self.platform.write(&text);
            }
        }
        Ok(())
    }
}
