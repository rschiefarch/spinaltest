//! Embassy's clock, on the chip's timer. There is no regular tick: the alarm is set for whoever wants to wake up next.
use crate::chip;
use core::cell::RefCell;
use core::task::Waker;
use critical_section::{CriticalSection, Mutex};
use embassy_time_queue_utils::Queue;

struct Clock {
    waiting: Mutex<RefCell<Queue>>,
}

embassy_time_driver::time_driver_impl!(static CLOCK: Clock = Clock { waiting: Mutex::new(RefCell::new(Queue::new())) });

impl Clock {
    /// Wakes whoever is due, and sets the alarm for the next.
    fn update(&self, waiting: &mut Queue) {
        // If the next one is due by the time the alarm is set, the interrupt simply comes at once.
        chip::set_alarm(waiting.next_expiration(chip::time()));
    }
}

impl embassy_time_driver::Driver for Clock {
    fn now(&self) -> u64 {
        chip::time()
    }

    fn schedule_wake(&self, at: u64, waker: &Waker) {
        critical_section::with(|cs| {
            let mut waiting = self.waiting.borrow(cs).borrow_mut();
            if waiting.schedule_wake(at, waker) {
                self.update(&mut waiting);
            }
        });
    }
}

/// The timer interrupt.
pub fn alarm(cs: CriticalSection) {
    CLOCK.update(&mut CLOCK.waiting.borrow(cs).borrow_mut());
}
