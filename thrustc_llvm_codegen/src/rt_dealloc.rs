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

use inkwell::values::PointerValue;
use thrustc_code_location::Span;

use crate::context::LLVMCodeGenContext;
use crate::rt;
use crate::rt::RtRuntime;

#[derive(Debug, Clone)]
pub struct RTPendingRelease<'ctx> {
    runtime: RtRuntime,
    handle: PointerValue<'ctx>,
    span: Span,
}

impl<'ctx> RTPendingRelease<'ctx> {
    pub fn new(runtime: RtRuntime, handle: PointerValue<'ctx>, span: Span) -> Self {
        Self {
            runtime,
            handle,
            span,
        }
    }
}

impl<'ctx> RTPendingRelease<'ctx> {
    #[inline]
    pub fn get_runtime(&self) -> RtRuntime {
        self.runtime
    }

    #[inline]
    pub fn get_handle(&self) -> PointerValue<'ctx> {
        self.handle
    }

    #[inline]
    pub fn get_span(&self) -> Span {
        self.span
    }
}

pub fn release_expand_from<'a, 'ctx>(context: &mut LLVMCodeGenContext<'a, 'ctx>, depth: usize) {
    let scopes: Vec<Vec<RTPendingRelease<'ctx>>> = context.get_rt_scopes().to_vec();

    for scope in scopes.iter().rev().take(scopes.len().saturating_sub(depth)) {
        for release in scope.iter().rev() {
            rt::emit_release_function_call(
                context,
                release.get_runtime(),
                release.get_handle(),
                release.get_span(),
            );
        }
    }
}

pub fn release_from<'a, 'ctx>(context: &mut LLVMCodeGenContext<'a, 'ctx>, depth: usize) {
    while context.rt_scope_depth() > depth {
        let scope: Vec<RTPendingRelease<'ctx>> = context.pop_rt_scope();

        for release in scope.iter().rev() {
            rt::emit_release_function_call(
                context,
                release.get_runtime(),
                release.get_handle(),
                release.get_span(),
            );
        }
    }
}
