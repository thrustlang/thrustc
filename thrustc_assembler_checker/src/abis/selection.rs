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

use thrustc_abi::SpecificABI;
use thrustc_llvm_target_triple::LLVMTargetTriple;
use thrustc_options::CompilerOptions;

use crate::abis::abi::ABIInfo;
use crate::abis::system_v::SYSTEM_V_ABI_INFO;
use crate::abis::windows_x64::WINDOWS_X64_ABI_INFO;

pub fn select_abi(options: &CompilerOptions) -> Option<ABIInfo> {
    if options.abi_configuration().is_disable() {
        return None;
    }

    let target_triple: &LLVMTargetTriple = options
        .get_llvm_backend()
        .get_target()
        .get_normalized_target_triple();

    if !target_triple.is_x86_64_arch() {
        return None;
    }

    match options.abi_configuration().get_specific_abi() {
        SpecificABI::SystemV => Some(SYSTEM_V_ABI_INFO),

        SpecificABI::None if target_triple.is_windows_based() => Some(WINDOWS_X64_ABI_INFO),
        SpecificABI::None if target_triple.has_sysv_abi() => Some(SYSTEM_V_ABI_INFO),
        _ => None,
    }
}
