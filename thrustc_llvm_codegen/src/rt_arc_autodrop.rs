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

use std::hash::{Hash, Hasher};
use std::path::PathBuf;

use inkwell::AddressSpace;
use inkwell::basic_block::BasicBlock;
use inkwell::context::Context;
use inkwell::module::Linkage;
use inkwell::types::{BasicTypeEnum, FunctionType, IntType, PointerType, VoidType};
use inkwell::values::{FunctionValue, PointerValue};

use thrustc_code_location::Span;
use thrustc_llvm_attributes::LLVMAttribute;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeIsExtensions, TypeStructExtensions};

use crate::abort;
use crate::context::LLVMCodeGenContext;
use crate::rt_arc;
use crate::traits::LLVMFunctionExtensions;

pub fn get_or_create_autodrop_function<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    struct_type: &Type,
    span: Span,
) -> FunctionValue<'ctx> {
    let mut hasher: std::hash::DefaultHasher = std::collections::hash_map::DefaultHasher::new();

    format!("autodrop:{}", struct_type).hash(&mut hasher);

    let name: String = format!("__thrustc_arc_autodrop_{:x}", hasher.finish());

    if let Some(function) = context.get_llvm_module().get_function(&name) {
        return function;
    }

    let Some(deallocator) = self::find_deallocator_function(context, struct_type) else {
        return rt_arc::get_or_create_drop_function(context, struct_type, span);
    };

    let llvm_context: &Context = context.get_llvm_context();

    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());
    let i32_type: IntType<'_> = llvm_context.i32_type();

    let function_type: FunctionType = i32_type.fn_type(&[ptr_type.into()], false);
    let function: FunctionValue =
        context
            .get_llvm_module()
            .add_function(&name, function_type, None);

    function.set_linkage(Linkage::Internal);

    let entry: BasicBlock<'_> = llvm_context.append_basic_block(function, "");
    let saved_block: Option<BasicBlock<'_>> = context.get_llvm_builder().get_insert_block();

    context.get_llvm_builder().position_at_end(entry);

    let payload_ptr: PointerValue<'_> = function
        .get_nth_param(0)
        .unwrap_or_else(|| {
            abort::abort_codegen(
                context,
                "Missing ARC autodrop payload parameter!",
                span,
                PathBuf::from(file!()),
                line!(),
            )
        })
        .into_pointer_value();

    let payload_type: BasicTypeEnum =
        rt_arc::generate_payload_type_for_arc_header(context, struct_type);

    let payload_offset: u64 = rt_arc::get_payload_offset_for_arc_header(context, &payload_type);

    let box_ptr: PointerValue<'_> = unsafe {
        context
            .get_llvm_builder()
            .build_gep(
                llvm_context.i8_type(),
                payload_ptr,
                &[llvm_context
                    .i64_type()
                    .const_int(payload_offset.wrapping_neg(), true)],
                "",
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to recover the ARC box pointer for autodrop!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            })
    };

    let deallocator_slot: PointerValue<'_> = context
        .get_llvm_builder()
        .build_alloca(ptr_type, "arc.autodrop.deallocator.slot")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to allocate ARC autodrop deallocator slot!",
                span,
                PathBuf::from(file!()),
                line!(),
            )
        });

    context
        .get_llvm_builder()
        .build_store(deallocator_slot, box_ptr)
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to store ARC autodrop deallocator handle!",
                span,
                PathBuf::from(file!()),
                line!(),
            )
        });

    context
        .get_llvm_builder()
        .build_call(deallocator, &[deallocator_slot.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call the explicit ARC deallocator!",
                span,
                PathBuf::from(file!()),
                line!(),
            )
        });

    let void_type: VoidType = llvm_context.void_type();

    let release: FunctionValue<'_> = if let Some(function) = context
        .get_llvm_module()
        .get_function("thrustc_arc_release")
    {
        function
    } else {
        let release_type: FunctionType = void_type.fn_type(&[ptr_type.into()], false);

        context
            .get_llvm_module()
            .add_function("thrustc_arc_release", release_type, None)
    };

    let weak_release: FunctionValue<'_> = if let Some(function) = context
        .get_llvm_module()
        .get_function("thrustc_arc_weak_release")
    {
        function
    } else {
        let release_type: FunctionType = void_type.fn_type(&[ptr_type.into()], false);

        context
            .get_llvm_module()
            .add_function("thrustc_arc_weak_release", release_type, None)
    };

    let fields: Vec<Type> = struct_type.get_struct_fields().unwrap_or(&[]).to_vec();

    for (index, field_type) in fields.iter().enumerate().rev() {
        let field_ptr = context
            .get_llvm_builder()
            .build_struct_gep(payload_type, payload_ptr, index as u32, "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC autodrop field slot pointer!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            });

        rt_arc::emit_struct_field_owned_releases(
            context,
            field_ptr,
            field_type,
            release,
            weak_release,
            span,
        );
    }

    context
        .get_llvm_builder()
        .build_return(Some(&i32_type.const_zero()))
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to terminate ARC autodrop function!",
                span,
                PathBuf::from(file!()),
                line!(),
            )
        });

    if let Some(block) = saved_block {
        context.get_llvm_builder().position_at_end(block);
    }

    function
}

fn find_deallocator_function<'ctx>(
    context: &LLVMCodeGenContext<'_, 'ctx>,
    struct_type: &Type,
) -> Option<FunctionValue<'ctx>> {
    let target: Type = struct_type.remove_all_constant_type();

    let mut functions: Vec<FunctionValue<'ctx>> = context
        .get_table()
        .get_all_functions()
        .values()
        .filter_map(|function| {
            let is_deallocator: bool = function
                .get_attributes()
                .iter()
                .any(|attribute| matches!(attribute, LLVMAttribute::Deallocator));

            if !is_deallocator {
                return None;
            }

            let parameters: &[Type] = function.get_parameters_types();

            if parameters.len() != 1 {
                return None;
            }

            let Type::Ptr {
                subtype: Some(subtype),
                ..
            } = &parameters[0]
            else {
                return None;
            };

            if subtype.as_ref().remove_all_constant_type() != target {
                return None;
            }

            Some(function.get_value())
        })
        .collect();

    functions.sort_by_key(|function| function.get_name().to_str().unwrap_or("").to_string());

    functions.into_iter().next()
}

pub fn is_arc_managed_std_type(context: &LLVMCodeGenContext<'_, '_>, kind: &Type) -> bool {
    if !context.get_file_options().is_arc_memory_safety_enabled() {
        return false;
    }

    let stripped: Type = kind.remove_all_constant_type();

    if !stripped.is_struct_type() {
        return false;
    }

    let Some(origin) = stripped.get_struct_origin() else {
        return false;
    };

    origin.get_module_path().starts_with("std::")
        && !thrustc_typesystem::std_type::is_arc_std_moved_listed_module_or_type(&stripped)
}
