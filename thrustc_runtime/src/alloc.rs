/*

    Copyright (C) 2026  Stevens Benavides

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <https://www.gnu.org/licenses/>.

*/

use core::mem::align_of;
use core::sync::atomic::{AtomicUsize, Ordering};

static LIVE_ALLOCATIONS: AtomicUsize = AtomicUsize::new(0);

static TOTAL_ALLOCATIONS: AtomicUsize = AtomicUsize::new(0);
static TOTAL_DEALLOCATIONS: AtomicUsize = AtomicUsize::new(0);

// minimal libc requirements
unsafe extern "C" {
    fn malloc(size: usize) -> *mut u8;
    fn free(ptr: *mut u8);
    fn realloc(ptr: *mut u8, size: usize) -> *mut u8;
    fn aligned_alloc(alignment: usize, size: usize) -> *mut u8;
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_alloc(size: usize, align: usize) -> *mut u8 {
    let minimum_align: usize = align_of::<usize>();
    let safe_size: usize = if size == 0 { 1 } else { size };

    let allocated: *mut u8 = if align <= minimum_align || !align.is_power_of_two() {
        unsafe { malloc(safe_size) }
    } else {
        let remainder: usize = safe_size % align;

        let padded_size: usize = if remainder == 0 {
            safe_size
        } else {
            safe_size.saturating_add(align - remainder)
        };

        unsafe { aligned_alloc(align, padded_size) }
    };

    if !allocated.is_null() {
        LIVE_ALLOCATIONS.fetch_add(1, Ordering::Relaxed);
        TOTAL_ALLOCATIONS.fetch_add(1, Ordering::Relaxed);
    }

    allocated
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_dealloc(ptr: *mut u8, _size: usize, _align: usize) {
    if ptr.is_null() {
        return;
    }

    LIVE_ALLOCATIONS.fetch_sub(1, Ordering::Relaxed);
    TOTAL_DEALLOCATIONS.fetch_add(1, Ordering::Relaxed);
    unsafe { free(ptr) };
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_realloc(
    ptr: *mut u8,
    old_size: usize,
    align: usize,
    new_size: usize,
) -> *mut u8 {
    if ptr.is_null() {
        return unsafe { thrustc_alloc(new_size, align) };
    }

    let minimum_align: usize = align_of::<usize>();

    if align <= minimum_align || !align.is_power_of_two() {
        let safe_size: usize = if new_size == 0 { 1 } else { new_size };

        return unsafe { realloc(ptr, safe_size) };
    }

    let new_ptr: *mut u8 = unsafe { thrustc_alloc(new_size, align) };

    if new_ptr.is_null() {
        return core::ptr::null_mut();
    }

    let copy_size: usize = old_size.min(new_size);

    unsafe {
        core::ptr::copy_nonoverlapping(ptr, new_ptr, copy_size);
        thrustc_dealloc(ptr, old_size, align);
    }

    new_ptr
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_live_allocations() -> usize {
    LIVE_ALLOCATIONS.load(Ordering::Relaxed)
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_total_allocations() -> usize {
    TOTAL_ALLOCATIONS.load(Ordering::Relaxed)
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_total_deallocations() -> usize {
    TOTAL_DEALLOCATIONS.load(Ordering::Relaxed)
}
