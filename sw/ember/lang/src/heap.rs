//! A memory allocator for one block of RAM. It keeps no header in front of an allocation, as Rust gives the size back
//! when it frees one.
//!
//! Freed small pieces go into a bin for their size, from which the next one of that size is taken at once. All other free
//! memory is in one list in address order, so that neighbours can be merged again. If nothing in it is large
//! enough, the bins are emptied into it before giving up.
#![allow(unsafe_code)]

use core::alloc::Layout;
use core::mem::size_of;
use core::ptr::null_mut;

/// What a free piece of memory holds.
struct Free {
    next: *mut Free,
    size: usize,
}

/// Every size is a multiple of this, and every address too. 8 bytes on the chip.
pub const GRANULE: usize = size_of::<Free>();
const BINS: usize = 8;

pub struct Heap {
    /// Free memory in address order.
    list: *mut Free,
    /// Bin i holds pieces of i + 1 granules.
    bins: [*mut Free; BINS],
    total: usize,
    used: usize,
    peak: usize,
}

impl Heap {
    pub const fn empty() -> Self {
        Heap { list: null_mut(), bins: [null_mut(); BINS], total: 0, used: 0, peak: 0 }
    }

    /// Hands the memory over.
    ///
    /// # Safety
    /// Nothing else may use the memory from now on, and this must be called only once.
    pub unsafe fn init(&mut self, start: usize, end: usize) {
        let start = start.next_multiple_of(GRANULE);
        let size = (end - start) & !(GRANULE - 1);
        self.total = size;
        self.insert(start as *mut Free, size);
    }

    pub fn total(&self) -> usize {
        self.total
    }
    pub fn used(&self) -> usize {
        self.used
    }
    pub fn peak(&self) -> usize {
        self.peak
    }

    fn rounded(layout: Layout) -> usize {
        layout.size().max(1).next_multiple_of(GRANULE)
    }

    /// Null if there is no memory left.
    ///
    /// # Safety
    /// As for [`core::alloc::GlobalAlloc::alloc`].
    pub unsafe fn allocate(&mut self, layout: Layout) -> *mut u8 {
        // Near the top of the address range, rounding up could overflow; and we promise no larger alignment.
        if layout.align() > GRANULE || layout.size() > self.total {
            return null_mut();
        }
        let size = Self::rounded(layout);
        let bin = size / GRANULE - 1;
        let mut found = null_mut();
        if bin < BINS && !self.bins[bin].is_null() {
            found = self.bins[bin];
            self.bins[bin] = (*found).next;
        }
        if found.is_null() {
            found = self.take_from_list(size);
        }
        if found.is_null() {
            self.empty_bins();
            found = self.take_from_list(size);
        }
        if !found.is_null() {
            self.used += size;
            self.peak = self.peak.max(self.used);
        }
        found as *mut u8
    }

    /// # Safety
    /// As for [`core::alloc::GlobalAlloc::dealloc`].
    pub unsafe fn free(&mut self, address: *mut u8, layout: Layout) {
        let size = Self::rounded(layout);
        self.used -= size;
        let piece = address as *mut Free;
        let bin = size / GRANULE - 1;
        if bin < BINS {
            piece.write(Free { next: self.bins[bin], size });
            self.bins[bin] = piece;
        } else {
            self.insert(piece, size);
        }
    }

    /// The first piece that is large enough. What is too much stays where it is: we take the end.
    unsafe fn take_from_list(&mut self, size: usize) -> *mut Free {
        let mut link: *mut *mut Free = &mut self.list;
        while !(*link).is_null() {
            let piece = *link;
            if (*piece).size == size {
                *link = (*piece).next;
                return piece;
            }
            if (*piece).size > size {
                (*piece).size -= size;
                return (piece as *mut u8).add((*piece).size) as *mut Free;
            }
            link = &mut (*piece).next;
        }
        null_mut()
    }

    /// Puts a piece in its place in the list, and merges it with its neighbours.
    unsafe fn insert(&mut self, piece: *mut Free, size: usize) {
        let mut before: *mut Free = null_mut();
        let mut after = self.list;
        while !after.is_null() && after < piece {
            before = after;
            after = (*after).next;
        }
        piece.write(Free { next: after, size });
        if !after.is_null() && piece as usize + size == after as usize {
            (*piece).size += (*after).size;
            (*piece).next = (*after).next;
        }
        if before.is_null() {
            self.list = piece;
        } else if before as usize + (*before).size == piece as usize {
            (*before).size += (*piece).size;
            (*before).next = (*piece).next;
        } else {
            (*before).next = piece;
        }
    }

    unsafe fn empty_bins(&mut self) {
        for bin in 0..BINS {
            let mut piece = core::mem::replace(&mut self.bins[bin], null_mut());
            while !piece.is_null() {
                let next = (*piece).next;
                self.insert(piece, (*piece).size);
                piece = next;
            }
        }
    }

    /// The sizes of the free pieces after merging all that can be merged. For tests.
    pub fn free_pieces(&mut self) -> alloc::vec::Vec<usize> {
        let mut sizes = alloc::vec::Vec::new();
        // SAFETY: the list only ever holds memory that belongs to this heap and that nobody uses.
        unsafe {
            self.empty_bins();
            let mut piece = self.list;
            while !piece.is_null() {
                sizes.push((*piece).size);
                piece = (*piece).next;
            }
        }
        sizes
    }
}
