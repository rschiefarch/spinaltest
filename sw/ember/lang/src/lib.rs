//! Ember: a small programming language with an interactive shell, for a computer without an operating system.
//!
//! [`shell`] collects typed lines, [`compiler`] turns them into bytecode in one pass, [`vm`] runs it. Everything
//! that depends on the machine is behind [`Platform`], so the same code runs on the chip and on a PC.
#![cfg_attr(not(test), no_std)]
#![deny(unsafe_code)] // except in `heap`, which is a memory allocator

extern crate alloc;

pub mod compiler;
pub mod hash;
pub mod heap;
pub mod lexer;
pub mod math;
pub mod natives;
pub mod shell;
#[cfg(test)]
mod tests;
pub mod value;
pub mod vm;

use alloc::string::String;

/// What Ember needs from the machine it runs on.
pub trait Platform {
    fn write(&mut self, text: &str);
    /// The correctly rounded square root. The chip has an instruction for it; `core` offers none.
    fn sqrt(&self, x: f32) -> f32;
    /// Clock cycles since the start. Only good for measuring.
    fn cycles(&self) -> u32;
    /// Milliseconds since the start.
    fn millis(&self) -> u32;
    /// How often the button was pressed.
    fn presses(&self) -> u32;
    fn gpio_write(&mut self, value: u32);
    fn gpio_read(&self) -> u32;
    /// Whether somebody pressed Ctrl-C since the last call.
    fn interrupted(&mut self) -> bool;
    /// Prints what is worth knowing about the machine. Each line begins with '#'.
    fn stats(&mut self);
}

/// What went wrong, and in which line of what was typed.
#[derive(Debug, Clone, PartialEq)]
pub struct Error {
    pub line: u16,
    pub message: String,
}

pub type Result<T> = core::result::Result<T, Error>;

/// What a program must leave free. It is for small allocations that cannot fail gracefully, and for compiling
/// one more line, without which nobody could give back what a program has taken.
const MEMORY_RESERVE: usize = 8 * 1024;

/// Whether a program can still have this much memory. Asked before anything that it can repeat without end.
pub(crate) fn memory_left_for(bytes: usize) -> bool {
    can_allocate(bytes.saturating_add(MEMORY_RESERVE))
}

/// Whether there is a free piece of this size.
pub(crate) fn can_allocate(bytes: usize) -> bool {
    let mut probe = alloc::vec::Vec::<u8>::new();
    let possible = probe.try_reserve_exact(bytes).is_ok();
    // Without this, the optimiser may decide that memory which nobody uses is always there.
    core::hint::black_box(&mut probe);
    possible
}
