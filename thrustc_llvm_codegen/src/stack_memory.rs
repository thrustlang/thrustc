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

use inkwell::targets::TargetData;
use inkwell::types::BasicTypeEnum;
use inkwell::values::PointerValue;
use thrustc_attributes::traits::ThrustAttributesExtensions;
use thrustc_attributes::{ThrustAttribute, ThrustAttributes};
use thrustc_code_location::Span;
use thrustc_typesystem::Type;

use std::path::PathBuf;

use crate::context::LLVMCodeGenContext;
use crate::{abort, heap_memory, memory, typegeneration};

pub fn allocate_variable<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    llvm_name: &str,
    kind: &Type,
    attributes: &ThrustAttributes,
    span: Span,
) -> PointerValue<'ctx> {
    let llvm_name: String = context.reserve_local_llvm_name(llvm_name, span);
    let llvm_type: BasicTypeEnum = typegeneration::generate_type(context, kind);

    let ptr: PointerValue<'ctx> = if attributes.has_heap_attr() {
        heap_memory::try_allocate_at_heap(context, &llvm_name, llvm_type, attributes, span)
    } else {
        self::try_allocate_at_stack(context, &llvm_name, llvm_type, attributes, span)
    };

    context.mark_dbg_location(span);

    ptr
}

#[inline]
fn try_allocate_at_stack<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    llvm_name: &str,
    llvm_type: BasicTypeEnum<'ctx>,
    attributes: &ThrustAttributes,
    span: Span,
) -> PointerValue<'ctx> {
    let ptr: PointerValue<'_> = memory::allocate_at_function_entry(
        context,
        llvm_type,
        llvm_name,
        span,
        "Failed to allocate at stack!",
    );

    let instruction: inkwell::values::InstructionValue<'_> =
        ptr.as_instruction().unwrap_or_else(|| {
            abort::abort_codegen(
                context,
                "Failed to get instruction from pointer!",
                span,
                PathBuf::from(file!()),
                line!(),
            )
        });

    if let Some(ThrustAttribute::Align(value, ..)) =
        attributes.get_attr(thrustc_attributes::ThrustAttributeComparator::Align)
    {
        let target_data: &TargetData = context.get_target_data();
        let preferred_alignment: u32 = target_data.get_preferred_alignment(&llvm_type);

        instruction
            .set_alignment(value.try_into().unwrap_or(preferred_alignment))
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to set type alignment!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            });
    }

    ptr
}
