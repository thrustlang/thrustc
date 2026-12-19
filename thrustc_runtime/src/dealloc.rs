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

use core::mem::size_of;
use core::sync::atomic::AtomicUsize;

pub type ThrustDropFn = unsafe extern "C" fn(*mut u8) -> i32;

#[derive(Debug)]
#[repr(C)]
pub struct ArcHeader {
    strong: AtomicUsize,
    weak: AtomicUsize,
    drop_fn: ThrustDropFn,
    payload_offset: usize,
}

impl ArcHeader {
    #[inline]
    pub fn new(drop_fn: ThrustDropFn) -> Self {
        Self {
            strong: AtomicUsize::new(1),
            weak: AtomicUsize::new(1),
            drop_fn,
            payload_offset: size_of::<Self>(),
        }
    }
}

impl ArcHeader {
    #[inline]
    pub fn get_strong(&self) -> &AtomicUsize {
        &self.strong
    }

    #[inline]
    pub fn get_weak(&self) -> &AtomicUsize {
        &self.weak
    }

    #[inline]
    pub fn get_drop_fn(&self) -> ThrustDropFn {
        self.drop_fn
    }

    #[inline]
    pub fn get_payload_offset(&self) -> usize {
        self.payload_offset
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_null_drop(_value: *mut u8) -> i32 {
    0
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_dealloc_arc_box(ptr: *mut u8, size: usize, align: usize) {
    unsafe { crate::alloc::thrustc_dealloc(ptr, size, align) };
}
