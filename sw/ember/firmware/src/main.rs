//! Ember on the chip. Three tasks share the processor, with Embassy's executor:
//!
//! * `shell` takes what is typed, and runs programs a slice at a time,
//! * `heartbeat` blinks a lamp, and measures how late it gets to do so,
//! * `button` watches an input pin, and counts how often it is really pressed.
//!
//! Received bytes and the clock come in through interrupts.
#![no_std]
#![no_main]

mod chip;
mod clock;

use core::fmt::Write;
use core::sync::atomic::{AtomicBool, AtomicU32, Ordering::Relaxed};
use critical_section::CriticalSection;
use embassy_executor::{Executor, Spawner};
use embassy_futures::select::select;
use embassy_futures::yield_now;
use embassy_sync::blocking_mutex::raw::CriticalSectionRawMutex;
use embassy_sync::pipe::Pipe;
use embassy_sync::signal::Signal;
use embassy_time::{Duration, Instant, Ticker, Timer};
use ember::shell::{Progress, Shell};
use ember::Platform;

/// Received bytes on their way from the interrupt to the shell.
static TYPED: Pipe<CriticalSectionRawMutex, 256> = Pipe::new();
/// Ctrl-C, for a program that calculates and for one that sleeps.
static STOP: AtomicBool = AtomicBool::new(false);
static STOP_SLEEPING: Signal<CriticalSectionRawMutex, ()> = Signal::new();
/// Whether a program is running. If not, Ctrl-C is a character like any other.
static RUNNING: AtomicBool = AtomicBool::new(false);
static LOST: AtomicU32 = AtomicU32::new(0);
static PRESSES: AtomicU32 = AtomicU32::new(0);
static HEARTBEATS: AtomicU32 = AtomicU32::new(0);
static WORST_DELAY: AtomicU32 = AtomicU32::new(0);

const CTRL_C: u8 = 3;
/// Short, so that a simulation sees many of them. To please the eye, use half a second.
const HEARTBEAT: Duration = Duration::from_millis(5);

struct Chip;

impl Write for Chip {
    fn write_str(&mut self, text: &str) -> core::fmt::Result {
        text.bytes().for_each(chip::uart_send);
        Ok(())
    }
}

impl Platform for Chip {
    fn write(&mut self, text: &str) {
        let _ = self.write_str(text);
    }
    fn sqrt(&self, x: f32) -> f32 {
        chip::square_root(x)
    }
    fn cycles(&self) -> u32 {
        chip::cycles()
    }
    fn millis(&self) -> u32 {
        Instant::now().as_millis() as u32
    }
    fn presses(&self) -> u32 {
        PRESSES.load(Relaxed)
    }
    fn gpio_write(&mut self, value: u32) {
        chip::set_pins(value);
    }
    fn gpio_read(&self) -> u32 {
        chip::pins()
    }
    fn interrupted(&mut self) -> bool {
        let stop = STOP.load(Relaxed);
        if stop {
            STOP.store(false, Relaxed);
        }
        stop
    }
    fn stats(&mut self) {
        let heap = chip::heap();
        let (stack, stack_size) = chip::stack_use();
        let lost = LOST.load(Relaxed) + chip::uart_lost_a_byte() as u32;
        let _ = write!(
            self,
            "# {} cycles, {} instructions\n# heap: {} of {} bytes used, at most {}\n# stack: at most {stack} of {stack_size} bytes\n\
             # {} heartbeats, at most {} cycles late\n# {lost} received bytes lost\n",
            chip::cycles(), chip::instructions(), heap.used(), heap.total(), heap.peak(),
            HEARTBEATS.load(Relaxed), WORST_DELAY.load(Relaxed),
        );
    }
}

/// Lets every task that waits for its turn run before this one goes on. A single `yield_now` does not: the executor's
/// queue is a stack, so a task that yields is on top of those that became ready before it, and runs again first.
async fn let_others_run() {
    yield_now().await;
    yield_now().await;
}

#[embassy_executor::task]
async fn shell() {
    let mut shell = Shell::new(Chip);
    let mut typed = [0; 32];
    loop {
        let count = TYPED.read(&mut typed).await;
        for byte in &typed[..count] {
            STOP.store(false, Relaxed);
            STOP_SLEEPING.reset();
            RUNNING.store(true, Relaxed);
            shell.type_byte(*byte);
            loop {
                match shell.work() {
                    Progress::Idle => break,
                    Progress::Busy => let_others_run().await,
                    Progress::Sleep(millis) => {
                        select(Timer::after_millis(millis as u64), STOP_SLEEPING.wait()).await;
                    }
                }
            }
            RUNNING.store(false, Relaxed);
            let_others_run().await;
        }
    }
}

#[embassy_executor::task]
async fn heartbeat() {
    let mut ticker = Ticker::every(HEARTBEAT);
    let mut due = Instant::now() + HEARTBEAT;
    let mut lamp = 0;
    loop {
        ticker.next().await;
        let late = Instant::now().as_ticks().saturating_sub(due.as_ticks()) as u32;
        WORST_DELAY.store(WORST_DELAY.load(Relaxed).max(late), Relaxed);
        due += HEARTBEAT;
        lamp ^= 1;
        chip::set_lamps(lamp);
        HEARTBEATS.store(HEARTBEATS.load(Relaxed) + 1, Relaxed);
    }
}

/// The contacts of a button bounce: one press looks like several. So a change counts only when it has lasted.
#[embassy_executor::task]
async fn button() {
    const LOOKS: u32 = 4;
    let mut ticker = Ticker::every(Duration::from_micros(500));
    let (mut pressed, mut different) = (false, 0);
    loop {
        ticker.next().await;
        if (chip::pins() & 1 != 0) == pressed {
            different = 0;
            continue;
        }
        different += 1;
        if different == LOOKS {
            different = 0;
            pressed = !pressed;
            if pressed {
                PRESSES.store(PRESSES.load(Relaxed) + 1, Relaxed);
            }
        }
    }
}

/// Called by `trap_entry` with interrupts off. It must not allocate or use floating point.
#[no_mangle]
extern "C" fn trap(cause: u32, address: u32, value: u32) {
    const TIMER: u32 = 1 << 31 | 7;
    const EXTERNAL: u32 = 1 << 31 | 11;
    match cause {
        // SAFETY: interrupts are off during a trap.
        TIMER => clock::alarm(unsafe { CriticalSection::new() }),
        EXTERNAL => {
            // First empty the UART, which has room for only 16, and then hand over all of it at once.
            let mut bytes = [0; 16];
            let mut count = 0;
            while count < bytes.len() {
                let Some(byte) = chip::uart_receive() else { break };
                if byte == CTRL_C && RUNNING.load(Relaxed) {
                    STOP.store(true, Relaxed);
                    STOP_SLEEPING.signal(());
                } else {
                    bytes[count] = byte;
                    count += 1;
                }
            }
            // The pipe is a ring, and takes only what fits before its end. The rest goes in at its beginning.
            let mut rest = &bytes[..count];
            while !rest.is_empty() {
                match TYPED.try_write(rest) {
                    Ok(taken) => rest = &rest[taken..],
                    Err(_) => {
                        LOST.store(LOST.load(Relaxed) + rest.len() as u32, Relaxed);
                        break;
                    }
                }
            }
        }
        _ => panic!("trap: cause {cause}, at {address:#x}, value {value:#x}"),
    }
}

#[panic_handler]
fn panic(info: &core::panic::PanicInfo) -> ! {
    chip::disable_interrupts();
    let _ = write!(Chip, "\nPANIC: {info}\n");
    loop {}
}

#[no_mangle]
extern "C" fn start_rust() -> ! {
    chip::start_heap();
    static mut EXECUTOR: Option<Executor> = None;
    // SAFETY: the start code calls this function once, and nothing else knows this variable.
    let executor = unsafe { (*core::ptr::addr_of_mut!(EXECUTOR)).insert(Executor::new()) };
    chip::enable_interrupts();
    executor.run(|spawner: Spawner| {
        spawner.spawn(heartbeat().unwrap());
        spawner.spawn(button().unwrap());
        spawner.spawn(shell().unwrap());
    })
}
