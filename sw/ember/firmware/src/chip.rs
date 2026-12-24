//! The chip's devices and registers (`hw/spinal/riscv/soc`), and what Rust needs to run on it.
use core::arch::{asm, global_asm};
use core::cell::UnsafeCell;
use core::ptr::{addr_of, addr_of_mut, read_volatile, write_volatile};
use ember::heap::Heap;

global_asm!(include_str!("start.s"));

const UART_DATA: *mut u32 = 0x1000_0000 as *mut u32;
const UART_STATUS: *mut u32 = 0x1000_0004 as *mut u32;
const GPIO_OUTPUT: *mut u32 = 0x1001_0000 as *mut u32;
const GPIO_INPUT: *mut u32 = 0x1001_0004 as *mut u32;
const TIME_LOW: *mut u32 = 0x1002_0000 as *mut u32;
const TIME_HIGH: *mut u32 = 0x1002_0004 as *mut u32;
const ALARM_LOW: *mut u32 = 0x1002_0008 as *mut u32;
const ALARM_HIGH: *mut u32 = 0x1002_000c as *mut u32;

// SAFETY, for every access below: these addresses are device registers of this chip, are aligned, and reading or
// writing them has no effect on memory.

/// Sends a byte. If 16 are waiting already, the bus makes the processor wait.
pub fn uart_send(byte: u8) {
    unsafe { write_volatile(UART_DATA, byte as u32) }
}

pub fn uart_receive() -> Option<u8> {
    let data = unsafe { read_volatile(UART_DATA) };
    (data >> 31 == 0).then_some(data as u8)
}

/// Whether the UART had to drop a byte, because nobody fetched the 16 before it.
pub fn uart_lost_a_byte() -> bool {
    unsafe { read_volatile(UART_STATUS) & 4 != 0 }
}

/// The lower 24 pins are for programs.
pub fn set_pins(value: u32) {
    unsafe {
        write_volatile(GPIO_OUTPUT as *mut u16, value as u16);
        write_volatile((GPIO_OUTPUT as *mut u8).add(2), (value >> 16) as u8);
    }
}

/// The upper 8 are lamps for the firmware.
pub fn set_lamps(value: u8) {
    unsafe { write_volatile((GPIO_OUTPUT as *mut u8).add(3), value) }
}

pub fn pins() -> u32 {
    unsafe { read_volatile(GPIO_INPUT) }
}

/// Clock cycles since the start.
pub fn time() -> u64 {
    loop {
        // The lower half may overflow in between.
        let (high, low, again) = unsafe { (read_volatile(TIME_HIGH), read_volatile(TIME_LOW), read_volatile(TIME_HIGH)) };
        if high == again {
            return (high as u64) << 32 | low as u64;
        }
    }
}

/// The timer interrupt is on from this time.
pub fn set_alarm(at: u64) {
    unsafe {
        write_volatile(ALARM_LOW, u32::MAX); // so that no value in between is earlier than both
        write_volatile(ALARM_HIGH, (at >> 32) as u32);
        write_volatile(ALARM_LOW, at as u32);
    }
}

pub fn cycles() -> u32 {
    let count: u32;
    unsafe { asm!("csrr {}, mcycle", out(reg) count, options(nomem, nostack)) };
    count
}

pub fn instructions() -> u32 {
    let count: u32;
    unsafe { asm!("csrr {}, minstret", out(reg) count, options(nomem, nostack)) };
    count
}

pub fn square_root(x: f32) -> f32 {
    let root: f32;
    unsafe { asm!("fsqrt.s {}, {}", out(freg) root, in(freg) x, options(pure, nomem, nostack)) };
    root
}

/// Lets the timer and the UART interrupt the program.
pub fn enable_interrupts() {
    const TIMER_AND_EXTERNAL: u32 = 1 << 7 | 1 << 11;
    unsafe {
        asm!("csrs mie, {}", in(reg) TIMER_AND_EXTERNAL);
        asm!("csrsi mstatus, 8");
    }
}

pub fn disable_interrupts() {
    unsafe { asm!("csrci mstatus, 8") }
}

/// How Embassy keeps interrupts out for a moment: on a single processor, it is enough to switch them off.
struct InterruptsOff;
critical_section::set_impl!(InterruptsOff);

// SAFETY: there is one processor, so nothing else runs while interrupts are off. `release` puts back what was before,
// so sections inside each other work.
unsafe impl critical_section::Impl for InterruptsOff {
    unsafe fn acquire() -> bool {
        let before: u32;
        asm!("csrrci {}, mstatus, 8", out(reg) before); // not `nomem`: memory accesses must not move out of the section
        before & 8 != 0
    }
    unsafe fn release(was_on: bool) {
        if was_on {
            asm!("csrsi mstatus, 8");
        }
    }
}

struct Memory(UnsafeCell<Heap>);

// SAFETY: interrupts never allocate or free, and there is one processor. So no two uses overlap.
unsafe impl Sync for Memory {}
unsafe impl core::alloc::GlobalAlloc for Memory {
    unsafe fn alloc(&self, layout: core::alloc::Layout) -> *mut u8 {
        (*self.0.get()).allocate(layout)
    }
    unsafe fn dealloc(&self, address: *mut u8, layout: core::alloc::Layout) {
        (*self.0.get()).free(address, layout)
    }
}

#[global_allocator]
static MEMORY: Memory = Memory(UnsafeCell::new(Heap::empty()));

extern "C" {
    static mut _heap_start: u8;
    static mut _heap_end: u8;
    static _stack_limit: u32;
    static _stack_top: u32;
}

/// Call this once, before anything is allocated.
pub fn start_heap() {
    // SAFETY: the link script leaves this memory free.
    unsafe { (*MEMORY.0.get()).init(addr_of_mut!(_heap_start) as usize, addr_of_mut!(_heap_end) as usize) }
}

pub fn heap() -> &'static Heap {
    // SAFETY: only looked at for a moment, by code that does not allocate in between.
    unsafe { &*MEMORY.0.get() }
}

/// The most bytes that the stack has held so far, and how many it may.
pub fn stack_use() -> (usize, usize) {
    // SAFETY: this only reads memory that the start code has filled.
    unsafe {
        let (limit, top) = (addr_of!(_stack_limit), addr_of!(_stack_top));
        let mut lowest = limit;
        while lowest < top && read_volatile(lowest) == 0x57AC_57AC {
            lowest = lowest.add(1);
        }
        (top as usize - lowest as usize, top as usize - limit as usize)
    }
}
