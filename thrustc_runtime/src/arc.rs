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

use core::ptr::null_mut;
use core::sync::atomic::{AtomicUsize, Ordering, fence};

use crate::dealloc::ArcHeader;

static PAYLOAD_DROPS: AtomicUsize = AtomicUsize::new(0);
static BOXES_FREED: AtomicUsize = AtomicUsize::new(0);

#[derive(Debug, Clone, Copy)]
#[repr(C)]
pub struct ArcHandle {
    box_ptr: *mut u8,
}

impl ArcHandle {
    #[inline]
    pub fn new(box_ptr: *mut u8) -> Self {
        Self { box_ptr }
    }
}

impl ArcHandle {
    #[inline]
    pub fn get_box(&self) -> *mut u8 {
        self.box_ptr
    }
}

impl ArcHandle {
    #[inline]
    pub fn set_box(&mut self, box_ptr: *mut u8) {
        self.box_ptr = box_ptr;
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_retain(handle: *mut ArcHandle) {
    if handle.is_null() {
        return;
    }

    let box_ptr: *mut u8 = unsafe { (*handle).box_ptr };

    if box_ptr.is_null() {
        return;
    }

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { (*header).get_strong().fetch_add(1, Ordering::Relaxed) };
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_retain_box(box_ptr: *mut u8) -> *mut u8 {
    if box_ptr.is_null() {
        return box_ptr;
    }

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { (*header).get_strong().fetch_add(1, Ordering::Relaxed) };

    box_ptr
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_release(handle: *mut ArcHandle) {
    if handle.is_null() {
        return;
    }

    let box_ptr: *mut u8 = unsafe { (*handle).box_ptr };

    if box_ptr.is_null() {
        return;
    }

    unsafe { (*handle).box_ptr = null_mut() };

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();
    let previous: usize = unsafe { (*header).get_strong().fetch_sub(1, Ordering::Release) };

    if previous != 1 {
        return;
    }

    fence(Ordering::Acquire);

    let drop_fn = unsafe { (*header).get_drop_fn() };
    let payload: *mut u8 = unsafe { box_ptr.add((*header).get_payload_offset()) };

    PAYLOAD_DROPS.fetch_add(1, Ordering::Relaxed);

    let _result: i32 = unsafe { drop_fn(payload) };

    let weak_previous: usize = unsafe { (*header).get_weak().fetch_sub(1, Ordering::Release) };

    if weak_previous == 1 {
        BOXES_FREED.fetch_add(1, Ordering::Relaxed);

        unsafe { crate::alloc::thrustc_dealloc(box_ptr, 0, 0) };
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_downgrade(box_ptr: *mut u8) -> *mut u8 {
    if box_ptr.is_null() {
        return core::ptr::null_mut();
    }

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { (*header).get_weak().fetch_add(1, Ordering::Relaxed) };

    box_ptr
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_upgrade(box_ptr: *mut u8) -> *mut u8 {
    if box_ptr.is_null() {
        return core::ptr::null_mut();
    }

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();
    let strong = unsafe { (*header).get_strong() };

    loop {
        let current: usize = strong.load(Ordering::Acquire);

        if current == 0 {
            return core::ptr::null_mut();
        }

        if strong
            .compare_exchange_weak(current, current + 1, Ordering::Acquire, Ordering::Relaxed)
            .is_ok()
        {
            return box_ptr;
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_weak_retain(box_ptr: *mut u8) -> *mut u8 {
    if box_ptr.is_null() {
        return core::ptr::null_mut();
    }

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { (*header).get_weak().fetch_add(1, Ordering::Relaxed) };

    box_ptr
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_weak_release(handle: *mut ArcHandle) {
    if handle.is_null() {
        return;
    }

    let box_ptr: *mut u8 = unsafe { (*handle).box_ptr };

    if box_ptr.is_null() {
        return;
    }

    unsafe { (*handle).box_ptr = null_mut() };

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();
    let previous: usize = unsafe { (*header).get_weak().fetch_sub(1, Ordering::Release) };

    if previous == 1 {
        BOXES_FREED.fetch_add(1, Ordering::Relaxed);
        unsafe { crate::alloc::thrustc_dealloc(box_ptr, 0, 0) };
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_payload_drops() -> usize {
    PAYLOAD_DROPS.load(Ordering::Relaxed)
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_boxes_freed() -> usize {
    BOXES_FREED.load(Ordering::Relaxed)
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_weak_is_null(box_ptr: *mut u8) -> bool {
    if box_ptr.is_null() {
        return true;
    }

    let header: *const ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { (*header).get_strong().load(Ordering::Relaxed) == 0 }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_clone(handle: *mut ArcHandle) -> ArcHandle {
    if handle.is_null() {
        return ArcHandle::new(null_mut());
    }

    let box_ptr: *mut u8 = unsafe { (*handle).box_ptr };

    if box_ptr.is_null() {
        return ArcHandle::new(null_mut());
    }

    let header: *mut ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { (*header).get_strong().fetch_add(1, Ordering::Relaxed) };

    ArcHandle::new(box_ptr)
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_strong_count(handle: *const ArcHandle) -> usize {
    if handle.is_null() {
        return 0;
    }

    let box_ptr: *mut u8 = unsafe { (*handle).box_ptr };

    if box_ptr.is_null() {
        return 0;
    }

    let header: *const ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { (*header).get_strong().load(Ordering::Relaxed) }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_get(handle: *const ArcHandle) -> *mut u8 {
    if handle.is_null() {
        return null_mut();
    }

    let box_ptr: *mut u8 = unsafe { (*handle).box_ptr };

    if box_ptr.is_null() {
        return null_mut();
    }

    let header: *const ArcHeader = box_ptr.cast::<ArcHeader>();

    unsafe { box_ptr.add((*header).get_payload_offset()) }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn thrustc_arc_is_null(handle: *const ArcHandle) -> bool {
    if handle.is_null() {
        return true;
    }

    unsafe { (*handle).box_ptr.is_null() }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::alloc::{thrustc_alloc, thrustc_dealloc};
    use crate::dealloc::ArcHeader;
    use std::sync::atomic::{AtomicUsize, Ordering as TestOrdering};

    static DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C" fn count_drop(_value: *mut u8) -> i32 {
        DROP_COUNT.fetch_add(1, TestOrdering::SeqCst);

        0
    }

    fn create_test_box(value: i32) -> *mut u8 {
        let header_size: usize = core::mem::size_of::<ArcHeader>();
        let align: usize = core::mem::align_of::<ArcHeader>();
        let box_ptr: *mut u8 =
            unsafe { thrustc_alloc(header_size + core::mem::size_of::<i32>(), align) };

        assert!(!box_ptr.is_null());

        unsafe {
            core::ptr::write(box_ptr.cast::<ArcHeader>(), ArcHeader::new(count_drop));
            core::ptr::write(box_ptr.add(header_size).cast::<i32>(), value);
        }

        box_ptr
    }

    #[test]
    fn retain_clone_and_release_run_drop_once() {
        DROP_COUNT.store(0, TestOrdering::SeqCst);

        let box_ptr: *mut u8 = create_test_box(42);
        let mut handle: ArcHandle = ArcHandle::new(box_ptr);

        let mut clone: ArcHandle = unsafe { thrustc_arc_clone(&mut handle) };
        assert_eq!(unsafe { thrustc_arc_strong_count(&clone) }, 2);
        assert_eq!(unsafe { *(thrustc_arc_get(&clone).cast::<i32>()) }, 42);

        unsafe { thrustc_arc_release(&mut clone) };
        assert_eq!(unsafe { thrustc_arc_strong_count(&handle) }, 1);
        assert!(unsafe { thrustc_arc_is_null(&clone) });

        unsafe { thrustc_arc_release(&mut clone) };
        assert_eq!(unsafe { thrustc_arc_strong_count(&handle) }, 1);

        unsafe { thrustc_arc_retain(&mut handle) };
        assert_eq!(unsafe { thrustc_arc_strong_count(&handle) }, 2);

        let mut second: ArcHandle = ArcHandle::new(box_ptr);
        unsafe { thrustc_arc_release(&mut second) };
        assert_eq!(unsafe { thrustc_arc_strong_count(&handle) }, 1);
        assert!(unsafe { thrustc_arc_is_null(&second) });

        unsafe { thrustc_arc_release(&mut handle) };
        assert_eq!(DROP_COUNT.load(TestOrdering::SeqCst), 1);
        assert!(unsafe { thrustc_arc_is_null(&handle) });
    }

    #[test]
    fn weak_downgrade_upgrade_and_release_run_drop_once() {
        DROP_COUNT.store(0, TestOrdering::SeqCst);

        let box_ptr: *mut u8 = create_test_box(42);
        let mut strong: ArcHandle = ArcHandle::new(box_ptr);
        let weak_ptr: *mut u8 = unsafe { thrustc_arc_downgrade(box_ptr) };

        assert_eq!(weak_ptr, box_ptr);
        assert!(!unsafe { thrustc_arc_weak_is_null(weak_ptr) });

        let upgraded_ptr: *mut u8 = unsafe { thrustc_arc_upgrade(weak_ptr) };
        assert_eq!(upgraded_ptr, box_ptr);
        assert_eq!(unsafe { thrustc_arc_strong_count(&strong) }, 2);

        let mut upgraded: ArcHandle = ArcHandle::new(upgraded_ptr);
        unsafe { thrustc_arc_release(&mut upgraded) };
        assert_eq!(unsafe { thrustc_arc_strong_count(&strong) }, 1);

        unsafe { thrustc_arc_release(&mut strong) };
        assert_eq!(DROP_COUNT.load(TestOrdering::SeqCst), 1);
        assert!(unsafe { thrustc_arc_weak_is_null(weak_ptr) });
        assert!(unsafe { thrustc_arc_upgrade(weak_ptr) }.is_null());

        let mut weak_handle: ArcHandle = ArcHandle::new(weak_ptr);
        unsafe { thrustc_arc_weak_release(&mut weak_handle) };
        assert!(unsafe { thrustc_arc_is_null(&weak_handle) });
    }

    #[test]
    fn null_weak_operations_are_no_ops() {
        let mut handle: ArcHandle = ArcHandle::new(null_mut());

        assert!(unsafe { thrustc_arc_weak_is_null(null_mut()) });
        assert!(unsafe { thrustc_arc_downgrade(null_mut()) }.is_null());
        assert!(unsafe { thrustc_arc_upgrade(null_mut()) }.is_null());
        assert!(unsafe { thrustc_arc_weak_retain(null_mut()) }.is_null());
        unsafe { thrustc_arc_weak_release(&mut handle) };

        assert!(unsafe { thrustc_arc_is_null(&handle) });
    }

    #[test]
    fn null_handles_are_no_ops() {
        let mut handle: ArcHandle = ArcHandle::new(null_mut());

        unsafe { thrustc_arc_retain(&mut handle) };
        unsafe { thrustc_arc_release(&mut handle) };

        assert_eq!(unsafe { thrustc_arc_strong_count(&handle) }, 0);
        assert!(unsafe { thrustc_arc_is_null(&handle) });
        assert!(unsafe { thrustc_arc_get(&handle) }.is_null());
    }

    #[test]
    fn alloc_dealloc_round_trip() {
        let ptr: *mut u8 = unsafe { thrustc_alloc(64, 32) };
        assert!(!ptr.is_null());
        assert_eq!(ptr as usize % 32, 0);
        unsafe { thrustc_dealloc(ptr, 64, 32) };
    }
}
