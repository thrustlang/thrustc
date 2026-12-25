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

use crate::arch::x86_64::registers::RegisterFamily;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ABIKind {
    SystemV,
    WindowsX64,
}

#[derive(Debug, Clone, Copy)]
pub struct ABIInfo {
    kind: ABIKind,
    integer_argument_registers: &'static [RegisterFamily],
    float_argument_registers: &'static [RegisterFamily],
    integer_return_registers: &'static [RegisterFamily],
    float_return_registers: &'static [RegisterFamily],
    callee_saved_registers: &'static [RegisterFamily],
    caller_saved_registers: &'static [RegisterFamily],
    stack_pointer_register: RegisterFamily,
}

impl ABIInfo {
    #[allow(clippy::too_many_arguments)]
    pub const fn new(
        kind: ABIKind,
        integer_argument_registers: &'static [RegisterFamily],
        float_argument_registers: &'static [RegisterFamily],
        integer_return_registers: &'static [RegisterFamily],
        float_return_registers: &'static [RegisterFamily],
        callee_saved_registers: &'static [RegisterFamily],
        caller_saved_registers: &'static [RegisterFamily],
        stack_pointer_register: RegisterFamily,
    ) -> Self {
        Self {
            kind,
            integer_argument_registers,
            float_argument_registers,
            integer_return_registers,
            float_return_registers,
            callee_saved_registers,
            caller_saved_registers,
            stack_pointer_register,
        }
    }
}

impl ABIInfo {
    #[inline]
    pub const fn get_kind(&self) -> ABIKind {
        self.kind
    }

    #[inline]
    pub const fn get_integer_argument_registers(&self) -> &'static [RegisterFamily] {
        self.integer_argument_registers
    }

    #[inline]
    pub const fn get_float_argument_registers(&self) -> &'static [RegisterFamily] {
        self.float_argument_registers
    }

    #[inline]
    pub const fn get_integer_return_registers(&self) -> &'static [RegisterFamily] {
        self.integer_return_registers
    }

    #[inline]
    pub const fn get_float_return_registers(&self) -> &'static [RegisterFamily] {
        self.float_return_registers
    }

    #[inline]
    pub const fn get_callee_saved_registers(&self) -> &'static [RegisterFamily] {
        self.callee_saved_registers
    }

    #[inline]
    pub const fn get_caller_saved_registers(&self) -> &'static [RegisterFamily] {
        self.caller_saved_registers
    }

    #[inline]
    pub const fn get_stack_pointer_register(&self) -> RegisterFamily {
        self.stack_pointer_register
    }
}

impl ABIInfo {
    #[inline]
    pub fn is_integer_argument_register(&self, family: RegisterFamily) -> bool {
        self.integer_argument_registers.contains(&family)
    }

    #[inline]
    pub fn is_integer_return_register(&self, family: RegisterFamily) -> bool {
        self.integer_return_registers.contains(&family)
    }

    #[inline]
    pub fn is_float_argument_register(&self, family: RegisterFamily) -> bool {
        self.float_argument_registers.contains(&family)
    }

    #[inline]
    pub fn is_float_return_register(&self, family: RegisterFamily) -> bool {
        self.float_return_registers.contains(&family)
    }
}
