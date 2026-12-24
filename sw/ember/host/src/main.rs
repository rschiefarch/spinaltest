//! Ember on a PC. Types what comes on the standard input, and prints exactly what a chip that is typed the
//! same must send. `:stats` and the clock differ, of course.
use ember::shell::{Progress, Shell};
use ember::Platform;
use std::io::{Read, Write};
use std::time::Instant;

struct Pc(Instant);

impl Platform for Pc {
    fn write(&mut self, text: &str) {
        std::io::stdout().write_all(text.as_bytes()).expect("standard output");
    }
    fn sqrt(&self, x: f32) -> f32 {
        x.sqrt()
    }
    fn cycles(&self) -> u32 {
        self.0.elapsed().as_nanos() as u32
    }
    fn presses(&self) -> u32 {
        0
    }
    fn millis(&self) -> u32 {
        self.0.elapsed().as_millis() as u32
    }
    fn gpio_write(&mut self, value: u32) {
        eprintln!("gpio {value:08x}");
    }
    fn gpio_read(&self) -> u32 {
        0
    }
    fn interrupted(&mut self) -> bool {
        false
    }
    fn stats(&mut self) {
        println!("# on a PC");
    }
}

fn main() {
    let mut shell = Shell::new(Pc(Instant::now()));
    for byte in std::io::stdin().bytes() {
        shell.type_byte(byte.expect("standard input"));
        while shell.work() != Progress::Idle {}
        std::io::stdout().flush().expect("standard output");
    }
}
