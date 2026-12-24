//! What a person sees: a prompt, a line to type in, and the answer.
use crate::lexer::open_brackets;
use crate::natives::Native;
use crate::vm::{State, Vm};
use crate::{Error, Platform};
use alloc::format;
use alloc::string::String;

pub const PROMPT: &str = "> ";
const MORE: &str = ". ";
const MAX_SOURCE: usize = 4096;
/// How many steps of a program are done at a time.
const SLICE: u32 = 50;

#[derive(PartialEq, Debug)]
pub enum Progress {
    /// Waiting for somebody to type.
    Idle,
    /// A program is running: call `work` again.
    Busy,
    /// The same, but not before so many milliseconds have passed.
    Sleep(u32),
}

pub struct Shell<P: Platform> {
    pub vm: Vm<P>,
    /// Earlier lines of something that is not finished yet.
    source: String,
    line: String,
    busy: bool,
}

impl<P: Platform> Shell<P> {
    pub fn new(platform: P) -> Self {
        let mut vm = Vm::new(platform);
        vm.platform.write("Ember, a small language written in Rust. Type :help for help.\n");
        vm.platform.write(PROMPT);
        Shell { vm, source: String::new(), line: String::new(), busy: false }
    }

    fn write(&mut self, text: &str) {
        self.vm.platform.write(text);
    }

    /// Takes one typed character. The end of a line starts a program: call `work` until it is idle again, before the next.
    pub fn type_byte(&mut self, byte: u8) {
        match byte {
            b'\r' | b'\n' => {
                self.write("\n");
                self.finish_line();
            }
            0x08 | 0x7f => {
                if self.line.pop().is_some() {
                    self.write("\x08 \x08");
                }
            }
            0x03 => {
                // Ctrl-C: forget what was typed
                self.line.clear();
                self.source.clear();
                self.write("^C\n> ");
            }
            b' '..=b'~' if self.source.len() + self.line.len() < MAX_SOURCE => {
                self.line.push(byte as char);
                self.write(char::from(byte).encode_utf8(&mut [0; 4]));
            }
            _ => {}
        }
    }

    fn finish_line(&mut self) {
        if self.source.is_empty() && self.line.starts_with(':') {
            let command = core::mem::take(&mut self.line);
            self.command(command.trim_end());
        } else {
            if !self.source.is_empty() {
                self.source.push('\n');
            }
            self.source.push_str(&self.line);
            self.line.clear();
            if open_brackets(&self.source) > 0 {
                self.write(MORE);
                return;
            }
            let source = core::mem::take(&mut self.source);
            match self.vm.start(&source) {
                Ok(()) => {
                    self.busy = true;
                    return;
                }
                Err(error) => self.report(error),
            }
        }
        self.write(PROMPT);
    }

    fn report(&mut self, error: Error) {
        self.write(&format!("error in line {}: {}\n", error.line, error.message));
    }

    /// Runs the program for a short while, if there is one.
    pub fn work(&mut self) -> Progress {
        if !self.busy {
            return Progress::Idle;
        }
        match self.vm.advance(SLICE) {
            State::Running => return Progress::Busy,
            State::Sleeping(millis) => return Progress::Sleep(millis),
            State::Ended(Ok(())) => {}
            State::Ended(Err(error)) => self.report(error),
        }
        self.busy = false;
        self.write(PROMPT);
        Progress::Idle
    }

    fn command(&mut self, command: &str) {
        match command {
            ":help" => {
                self.write(
                    "let x = 1   x += 1   if x > 1 { } else { }   while x < 9 { }   for i in 0..9 { }\n\
                     fn f(a, b) { return a + b }   let g = fn(x) { return x * 2 }\n\
                     [1, 2.5, \"text\"]   {\"key\": 1}   and or not   & | ^ ~ << >> >>>   # comment\n",
                );
                for native in Native::ALL {
                    self.write(native.help());
                    self.write("\n");
                }
                self.write(":stats  about the machine\n");
            }
            ":stats" => self.vm.platform.stats(),
            _ => self.write("There are :help and :stats.\n"),
        }
    }
}
