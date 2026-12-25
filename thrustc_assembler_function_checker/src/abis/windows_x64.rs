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

// Windows x64 argument, return and callee-saved register sets.
// https://github.com/llvm/llvm-project/blob/llvmorg-17.0.1/llvm/lib/Target/X86/X86CallingConv.td
// https://github.com/llvm/llvm-project/blob/llvmorg-17.0.1/llvm/lib/Target/X86/X86RegisterInfo.cpp

use crate::abis::abi::ABIInfo;
use crate::abis::abi::ABIKind;
use crate::arch::x86_64::registers::RegisterFamily;

pub const WINDOWS_X64_ABI_INFO: ABIInfo = ABIInfo::new(
    ABIKind::WindowsX64,
    &[
        RegisterFamily::RCX,
        RegisterFamily::RDX,
        RegisterFamily::R8,
        RegisterFamily::R9,
    ],
    &[
        RegisterFamily::XMM(0),
        RegisterFamily::XMM(1),
        RegisterFamily::XMM(2),
        RegisterFamily::XMM(3),
    ],
    &[RegisterFamily::RAX],
    &[RegisterFamily::XMM(0)],
    &[
        RegisterFamily::RBX,
        RegisterFamily::RBP,
        RegisterFamily::RDI,
        RegisterFamily::RSI,
        RegisterFamily::RSP,
        RegisterFamily::R12,
        RegisterFamily::R13,
        RegisterFamily::R14,
        RegisterFamily::R15,
        RegisterFamily::XMM(6),
        RegisterFamily::XMM(7),
        RegisterFamily::XMM(8),
        RegisterFamily::XMM(9),
        RegisterFamily::XMM(10),
        RegisterFamily::XMM(11),
        RegisterFamily::XMM(12),
        RegisterFamily::XMM(13),
        RegisterFamily::XMM(14),
        RegisterFamily::XMM(15),
    ],
    &[
        RegisterFamily::RAX,
        RegisterFamily::RCX,
        RegisterFamily::RDX,
        RegisterFamily::R8,
        RegisterFamily::R9,
        RegisterFamily::R10,
        RegisterFamily::R11,
        RegisterFamily::XMM(0),
        RegisterFamily::XMM(1),
        RegisterFamily::XMM(2),
        RegisterFamily::XMM(3),
        RegisterFamily::XMM(4),
        RegisterFamily::XMM(5),
    ],
    RegisterFamily::RSP,
);
