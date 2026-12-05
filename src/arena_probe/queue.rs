use core::cell::UnsafeCell;
use core::mem::MaybeUninit;
use core::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

struct Slot<T> {
    ready: AtomicBool,
    value: UnsafeCell<MaybeUninit<T>>,
}

pub(super) struct Queue<T: Copy, const N: usize> {
    next: AtomicUsize,
    consumed: AtomicUsize,
    slots: [Slot<T>; N],
}

// Each producer owns its reserved slot until publishing ready. The reader
// releases the slot only after copying it out and clearing ready.
unsafe impl<T: Copy + Send, const N: usize> Sync for Queue<T, N> {}

impl<T: Copy, const N: usize> Queue<T, N> {
    const EMPTY: Slot<T> = Slot { ready: AtomicBool::new(false), value: UnsafeCell::new(MaybeUninit::uninit()) };

    pub(super) const fn new() -> Self {
        assert!(N.is_power_of_two());
        Self { next: AtomicUsize::new(0), consumed: AtomicUsize::new(0), slots: [Self::EMPTY; N] }
    }

    pub(super) fn push(&self, value: T) -> bool {
        let mut sequence = self.next.load(Ordering::Relaxed);
        loop {
            let consumed = self.consumed.load(Ordering::Acquire);
            let used = sequence.wrapping_sub(consumed);
            if used >= N {
                // This producer's starting sequence may precede the reader.
                let current = self.next.load(Ordering::Relaxed);
                if sequence != current {
                    sequence = current;
                    continue;
                }
                return false;
            }
            match self.next.compare_exchange_weak(sequence, sequence.wrapping_add(1), Ordering::Relaxed, Ordering::Relaxed) {
                Ok(_) => break,
                Err(current) => sequence = current,
            }
        }
        let slot = &self.slots[sequence % N];
        unsafe { (*slot.value.get()).write(value); }
        slot.ready.store(true, Ordering::Release);
        true
    }

    // Safety: only the log writer may call this method.
    pub(super) unsafe fn pop(&self) -> Option<T> {
        let sequence = self.consumed.load(Ordering::Relaxed);
        let slot = &self.slots[sequence % N];
        if !slot.ready.load(Ordering::Acquire) {
            return None;
        }
        let value = (*slot.value.get()).assume_init_read();
        slot.ready.store(false, Ordering::Relaxed);
        self.consumed.store(sequence.wrapping_add(1), Ordering::Release);
        Some(value)
    }
}
