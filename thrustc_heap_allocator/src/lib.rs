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

use std::alloc::{GlobalAlloc, Layout};
use std::io::Write;
use std::sync::atomic::{AtomicUsize, Ordering};

use mimalloc::MiMalloc;

static ALLOCATED_BYTES: AtomicUsize = AtomicUsize::new(0);
static HEAP_LIMIT_BYTES: AtomicUsize = AtomicUsize::new(16usize * 1024 * 1024 * 1024); // 16 GB

pub struct ThrustCompilerHeapAllocator;

static MIMALLOC: MiMalloc = MiMalloc;

impl ThrustCompilerHeapAllocator {
    #[inline]
    fn reserve(additional: usize) {
        let current_usage: usize = ALLOCATED_BYTES.load(Ordering::Relaxed);
        let limit: usize = HEAP_LIMIT_BYTES.load(Ordering::Relaxed);

        if limit > 0 && current_usage.saturating_add(additional) > limit {
            self::abort("Compiler out of heap space! Compilation failed.".as_bytes());
        }
    }
}

unsafe impl GlobalAlloc for ThrustCompilerHeapAllocator {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let alloc_size: usize = layout.size();

        Self::reserve(alloc_size);

        let ptr: *mut u8 = unsafe { MIMALLOC.alloc(layout) };

        if ptr.is_null() {
            self::abort("Heap memory allocation failed! Aborting. Compilation failed.".as_bytes());
        }

        ALLOCATED_BYTES.fetch_add(alloc_size, Ordering::Relaxed);

        ptr
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        let alloc_size: usize = layout.size();

        Self::reserve(alloc_size);

        let ptr: *mut u8 = unsafe { MIMALLOC.alloc_zeroed(layout) };

        if ptr.is_null() {
            self::abort("Heap memory allocation failed! Aborting. Compilation failed.".as_bytes());
        }

        ALLOCATED_BYTES.fetch_add(alloc_size, Ordering::Relaxed);

        ptr
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        let dealloc_size: usize = layout.size();

        unsafe { MIMALLOC.dealloc(ptr, layout) };

        ALLOCATED_BYTES.fetch_sub(dealloc_size, Ordering::Relaxed);
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        let old_size: usize = layout.size();

        if new_size > old_size {
            Self::reserve(new_size - old_size);
        }

        let new_ptr: *mut u8 = unsafe { MIMALLOC.realloc(ptr, layout, new_size) };

        if new_ptr.is_null() {
            self::abort("Heap memory allocation failed! Aborting. Compilation failed.".as_bytes());
        }

        if new_size >= old_size {
            ALLOCATED_BYTES.fetch_add(new_size - old_size, Ordering::Relaxed);
        } else {
            ALLOCATED_BYTES.fetch_sub(old_size - new_size, Ordering::Relaxed);
        }

        new_ptr
    }
}

fn abort(msg: &[u8]) -> ! {
    let stderr: std::io::Stderr = std::io::stderr();
    let mut handle: std::io::StderrLock<'_> = stderr.lock();

    let _ = handle.write_all(msg);
    let _ = handle.write_all(b"\n");
    let _ = handle.flush();

    std::process::exit(thrustc_constants::FAILURE_CODE);
}
