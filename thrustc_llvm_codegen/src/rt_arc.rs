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

use inkwell::AddressSpace;
use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Linkage;
use inkwell::types::{BasicTypeEnum, FunctionType, IntType, PointerType, StructType, VoidType};
use inkwell::values::{BasicValueEnum, FunctionValue, IntValue, PointerValue};
use thrustc_ast::Ast;
use thrustc_ast::ast_logic_data::{ConstructorData, PropertyData};
use thrustc_ast::ast_metadata::PropertyMetadata;
use thrustc_ast::traits::{AstCodeLocation, AstPropertyDataFieldExtensions};
use thrustc_code_location::Span;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeIsExtensions, TypeStructExtensions};

use crate::abort;
use crate::codegen;
use crate::context::{CodeGenLocation, LLVMCodeGenContext};
use crate::memory;
use crate::traits::AstLLVMGetType;
use crate::typegeneration;

use std::hash::{Hash, Hasher};

pub fn compile_constructor<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    data: &'ctx ConstructorData,
    struct_type: &Type,
    span: Span,
) -> BasicValueEnum<'ctx> {
    let llvm_context: &Context = context.get_llvm_context();

    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());
    let size_type: IntType<'_> = llvm_context.ptr_sized_int_type(context.get_target_data(), None);

    let payload_type: BasicTypeEnum =
        self::generate_payload_type_for_arc_header(context, struct_type);

    let payload_size: u64 = context.get_target_data().get_store_size(&payload_type);
    let payload_align: u32 = context.get_target_data().get_abi_alignment(&payload_type);
    let payload_offset: u64 = self::get_payload_offset_for_arc_header(context, &payload_type);
    let total_size: u64 = payload_offset.saturating_add(payload_size);

    let alloc: FunctionValue =
        if let Some(function) = context.get_llvm_module().get_function("thrustc_alloc") {
            function
        } else {
            let function_type: FunctionType =
                ptr_type.fn_type(&[size_type.into(), size_type.into()], false);

            context
                .get_llvm_module()
                .add_function("thrustc_alloc", function_type, None)
        };

    let arc_drop: FunctionValue =
        if crate::rt_arc_autodrop::is_arc_managed_std_type(context, struct_type) {
            crate::rt_arc_autodrop::get_or_create_autodrop_function(context, struct_type, span)
        } else {
            self::get_or_create_drop_function(context, struct_type, span)
        };

    let alloc_args: [inkwell::values::BasicMetadataValueEnum; 2] = [
        size_type.const_int(total_size, false).into(),
        size_type.const_int(payload_align as u64, false).into(),
    ];

    let box_ptr: PointerValue = context
        .get_llvm_builder()
        .build_call(alloc, &alloc_args, "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call ARC allocator!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
        .try_as_basic_value()
        .left()
        .unwrap_or_else(|| {
            abort::abort_codegen(
                context,
                "ARC allocator did not return a pointer!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
        .into_pointer_value();

    let header_ptr: PointerValue = box_ptr;

    let payload_ptr: PointerValue = unsafe {
        context
            .get_llvm_builder()
            .build_gep(
                llvm_context.i8_type(),
                box_ptr,
                &[llvm_context.i64_type().const_int(payload_offset, false)],
                "",
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC payload pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            })
    };

    let header_size_word: u64 = context.get_target_data().get_store_size(&size_type);
    let header_weak_offset: u64 = header_size_word;
    let header_drop_offset: u64 = header_size_word.saturating_mul(2);
    let header_payload_offset_offset: u64 = header_size_word.saturating_mul(3);

    let header_weak_ptr: PointerValue = unsafe {
        context
            .get_llvm_builder()
            .build_gep(
                llvm_context.i8_type(),
                header_ptr,
                &[llvm_context.i64_type().const_int(header_weak_offset, false)],
                "",
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC weak count pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            })
    };

    let header_drop_ptr: PointerValue = unsafe {
        context
            .get_llvm_builder()
            .build_gep(
                llvm_context.i8_type(),
                header_ptr,
                &[llvm_context.i64_type().const_int(header_drop_offset, false)],
                "",
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC drop function pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            })
    };

    let header_payload_offset_ptr: PointerValue = unsafe {
        context
            .get_llvm_builder()
            .build_gep(
                llvm_context.i8_type(),
                header_ptr,
                &[llvm_context
                    .i64_type()
                    .const_int(header_payload_offset_offset, false)],
                "",
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC payload offset pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            })
    };

    context
        .get_llvm_builder()
        .build_store(header_ptr, size_type.const_int(1, false))
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to initialize ARC strong count!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    context
        .get_llvm_builder()
        .build_store(header_weak_ptr, size_type.const_int(1, false))
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to initialize ARC weak count!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    context
        .get_llvm_builder()
        .build_store(
            header_drop_ptr,
            arc_drop.as_global_value().as_pointer_value(),
        )
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to initialize ARC drop function!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    context
        .get_llvm_builder()
        .build_store(
            header_payload_offset_ptr,
            size_type.const_int(payload_offset, false),
        )
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to initialize ARC payload offset!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    let fields_types: &[Type] = struct_type.get_struct_fields().unwrap_or(&[]);

    let fields: Vec<BasicValueEnum<'ctx>> = data
        .iter()
        .zip(fields_types)
        .map(|((_, field, ..), field_target_type)| {
            context.add_codegen_location(CodeGenLocation::RValue);
            let value: BasicValueEnum<'ctx> =
                codegen::compile_as_value(context, field, Some(field_target_type));
            context.pop_current_codegen_location();

            value
        })
        .collect();

    for (index, (field_entry, value)) in data.iter().zip(fields.iter()).enumerate() {
        let field_ptr: PointerValue = context
            .get_llvm_builder()
            .build_struct_gep(
                payload_type,
                payload_ptr,
                u32::try_from(index).unwrap_or(0),
                "",
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC field pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

        memory::store(context, field_ptr, *value, span);

        self::emit_struct_field_reference_retains(
            context,
            field_ptr,
            &fields_types[index],
            &field_entry.1,
            span,
        );
    }

    box_ptr.into()
}

// retain = ensure the preserve of the reference to avoid unintended deallocation.
fn emit_struct_field_reference_retains<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    slot_ptr: PointerValue<'ctx>,
    value_type: &Type,
    expression: &'ctx Ast<'ctx>,
    span: Span,
) {
    let stripped: Type = value_type.remove_all_constant_type();

    let mut root: &Ast<'ctx> = expression;

    while let Ast::Group { node, .. } = root {
        root = node.as_ref();
    }

    if self::is_arc_strong_struct_type(context, &stripped)
        || self::is_arc_weak_struct_type(context, &stripped)
    {
        if self::is_borrowed_arc_expression(context, expression, &stripped) {
            let ptr_type = context.get_llvm_context().ptr_type(AddressSpace::default());
            let value: BasicValueEnum = context
                .get_llvm_builder()
                .build_load(ptr_type, slot_ptr, "")
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to load ARC field handle!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                });

            if self::is_arc_strong_struct_type(context, &stripped) {
                self::emit_retain_box_function_call(context, value.into_pointer_value(), span);
            } else {
                self::emit_weak_retain_box_function_call(context, value.into_pointer_value(), span);
            }
        }

        return;
    }

    if let Type::FixedArray {
        base_type, size, ..
    } = &stripped
    {
        if let Ast::FixedArray { items, .. } = root {
            let array_llvm_type: BasicTypeEnum = typegeneration::generate_type(context, &stripped);
            let i64_type: IntType<'_> = context.get_llvm_context().i64_type();
            let zero: IntValue<'_> = i64_type.const_zero();

            for (index, item) in items.iter().take(*size as usize).enumerate() {
                let idx: IntValue<'_> = i64_type.const_int(index as u64, false);
                let element_ptr: PointerValue = unsafe {
                    context.get_llvm_builder().build_in_bounds_gep(
                        array_llvm_type,
                        slot_ptr,
                        &[zero, idx],
                        "",
                    )
                }
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to get ARC array element slot pointer!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                });

                self::emit_struct_field_reference_retains(
                    context,
                    element_ptr,
                    base_type,
                    item,
                    span,
                );
            }
        }
    }
}

pub fn emit_struct_field_owned_releases<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    slot_ptr: PointerValue<'ctx>,
    value_type: &Type,
    release: FunctionValue<'ctx>,
    weak_release: FunctionValue<'ctx>,
    span: Span,
) {
    let stripped: Type = value_type.remove_all_constant_type();

    if self::is_arc_strong_struct_type(context, &stripped) {
        context
            .get_llvm_builder()
            .build_call(release, &[slot_ptr.into()], "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to release ARC field!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

        return;
    }

    if self::is_arc_weak_struct_type(context, &stripped) {
        context
            .get_llvm_builder()
            .build_call(weak_release, &[slot_ptr.into()], "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to release ARC weak field!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

        return;
    }

    if let Type::FixedArray {
        base_type, size, ..
    } = &stripped
    {
        let array_llvm_type: BasicTypeEnum = typegeneration::generate_type(context, &stripped);
        let i64_type: IntType<'_> = context.get_llvm_context().i64_type();
        let zero: IntValue<'_> = i64_type.const_zero();

        for index in 0..*size {
            let idx: IntValue<'_> = i64_type.const_int(index as u64, false);
            let element_ptr: PointerValue = unsafe {
                context.get_llvm_builder().build_in_bounds_gep(
                    array_llvm_type,
                    slot_ptr,
                    &[zero, idx],
                    "",
                )
            }
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC array element slot pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

            self::emit_struct_field_owned_releases(
                context,
                element_ptr,
                base_type,
                release,
                weak_release,
                span,
            );
        }
    }
}

pub fn get_or_create_drop_function<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    struct_type: &Type,
    span: Span,
) -> FunctionValue<'ctx> {
    let mut hasher: std::hash::DefaultHasher = std::collections::hash_map::DefaultHasher::new();

    format!("{}", struct_type).hash(&mut hasher);

    let name: String = format!("__thrustc_arc_drop_{:x}", hasher.finish());

    if let Some(function) = context.get_llvm_module().get_function(&name) {
        return function;
    }

    let llvm_context: &Context = context.get_llvm_context();

    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());
    let i32_type: IntType<'_> = llvm_context.i32_type();
    let void_type: inkwell::types::VoidType<'_> = llvm_context.void_type();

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
                "Missing ARC drop payload parameter!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
        .into_pointer_value();

    let payload_type: BasicTypeEnum =
        self::generate_payload_type_for_arc_header(context, struct_type);

    let fields: Vec<Type> = struct_type.get_struct_fields().unwrap_or(&[]).to_vec();

    let release: FunctionValue = if let Some(function) = context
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
    let weak_release: FunctionValue = if let Some(function) = context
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

    for (index, field_type) in fields.iter().enumerate().rev() {
        let field_ptr = context
            .get_llvm_builder()
            .build_struct_gep(payload_type, payload_ptr, index as u32, "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC field slot pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

        self::emit_struct_field_owned_releases(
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
                "Failed to terminate ARC drop function!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    if let Some(block) = saved_block {
        context.get_llvm_builder().position_at_end(block);
    }

    function
}

pub fn compile_deallocator_call<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    function_name: &str,
    function_value: FunctionValue<'ctx>,
    function_parameters_types: &[Type],
    function_body: &Ast<'ctx>,
    span: Span,
) -> bool {
    if !function_name.starts_with("__deallocator_of_") {
        return false;
    }

    let mut target_type: Option<Type> = function_parameters_types.first().and_then(|parameter| {
        let stripped: Type = parameter.remove_all_constant_type();

        match &stripped {
            Type::Ptr {
                subtype: Some(subtype),
                ..
            } if subtype.is_struct_type() => Some(subtype.as_ref().clone()),
            _ => None,
        }
    });

    // Read the released struct type from the pointer cast in the wrapper.
    if target_type.is_none() {
        if let Ast::Block { nodes, .. } = function_body {
            for node in nodes.iter() {
                if let Ast::Call { args, .. } = node {
                    if let Some(Ast::As {
                        cast:
                            Type::Ptr {
                                subtype: Some(subtype),
                                ..
                            },
                        ..
                    }) = args.first()
                    {
                        target_type = Some(subtype.as_ref().clone());
                        break;
                    }
                }
            }
        }
    }

    let Some(target_type) = target_type else {
        return false;
    };

    if !self::is_arc_strong_struct_type(context, &target_type) {
        return false;
    }

    let llvm_context: &Context = context.get_llvm_context();
    let llvm_builder: &Builder = context.get_llvm_builder();

    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());

    let value: PointerValue<'_> = function_value
        .get_nth_param(0)
        .unwrap_or_else(|| {
            abort::abort_codegen(
                context,
                "Missing ARC deallocator value parameter!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
        .into_pointer_value();

    let release: FunctionValue<'_> = if let Some(function) = context
        .get_llvm_module()
        .get_function("thrustc_arc_release")
    {
        function
    } else {
        let release_type: FunctionType =
            llvm_context.void_type().fn_type(&[ptr_type.into()], false);

        context
            .get_llvm_module()
            .add_function("thrustc_arc_release", release_type, None)
    };

    llvm_builder
        .build_call(release, &[value.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call ARC release for deallocator!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    llvm_builder
        .build_return(Some(&llvm_context.i32_type().const_zero()))
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to return from ARC deallocator wrapper!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    true
}

pub fn emit_temporary_argument_releases<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    arguments: &[Ast<'_>],
    values: &[BasicValueEnum<'ctx>],
    span: Span,
) {
    if !context.get_file_options().is_arc_memory_safety_enabled() {
        return;
    }

    for (argument, value) in arguments.iter().zip(values.iter()) {
        let kind: Type = argument.get_type_for_llvm().remove_all_constant_type();

        let is_strong: bool = self::is_arc_strong_struct_type(context, &kind);
        let is_weak: bool = self::is_arc_weak_struct_type(context, &kind);

        if !is_strong && !is_weak {
            continue;
        }

        let mut root: &Ast<'_> = argument;

        while let Ast::Group { node, .. } = root {
            root = node.as_ref();
        }

        while let Ast::As { from, .. } = root {
            root = from.as_ref();

            while let Ast::Group { node, .. } = root {
                root = node.as_ref();
            }
        }

        if !matches!(root, Ast::Call { .. } | Ast::Constructor { .. }) {
            continue;
        }

        let llvm_type: BasicTypeEnum = typegeneration::generate_type(context, &kind);

        let slot: PointerValue<'ctx> = memory::allocate_at_function_entry(
            context,
            llvm_type,
            "",
            span,
            "Failed to allocate ARC temporary release slot!",
        );

        context
            .get_llvm_builder()
            .build_store(slot, *value)
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to store ARC temporary release value!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

        if is_strong {
            self::emit_release_function_call(context, slot, span);
        } else {
            self::emit_weak_release_function_call(context, slot, span);
        }
    }
}

pub fn compile_property<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    source: &'ctx Ast<'ctx>,
    data: &'ctx PropertyData,
    metadata: &PropertyMetadata,
) -> BasicValueEnum<'ctx> {
    let source_type: &Type = source.get_type_for_llvm();
    let span: Span = source.get_code_location();

    context.add_codegen_location(CodeGenLocation::RValue);
    let source_value: BasicValueEnum = codegen::compile_as_value(context, source, None);
    context.pop_current_codegen_location();

    let mut current_type: std::borrow::Cow<'_, Type> =
        match self::get_arc_strong_struct_type(source_type) {
            Some(struct_type) => std::borrow::Cow::Owned(struct_type),
            None => std::borrow::Cow::Borrowed(source_type),
        };

    let source_ptr: PointerValue<'_> = if context
        .get_file_options()
        .is_arc_memory_safety_enabled()
        && self::is_arc_strong_struct_reference_type(context, source_type)
    {
        memory::load_pointer(context, source_value.into_pointer_value(), span).into_pointer_value()
    } else {
        source_value.into_pointer_value()
    };

    let mut current_ptr: PointerValue =
        self::get_payload_ptr(context, source_ptr, &current_type, span);

    let mut address: PointerValue = current_ptr;

    let field_count: usize = data.len();

    for (position, field) in data.iter().enumerate() {
        let property_type: BasicTypeEnum =
            self::generate_payload_type_for_arc_header(context, &current_type);

        let index: u32 = field.get_index();

        address = context
            .get_llvm_builder()
            .build_struct_gep(property_type, current_ptr, index, "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get the ARC field pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

        if position + 1 < field_count {
            let raw_field_type: Type = current_type
                .get_struct_fields()
                .and_then(|fields| fields.get(index as usize).cloned())
                .unwrap_or_else(|| field.get_property_type());

            if self::is_arc_strong_struct_type(context, &raw_field_type) {
                let field_handle = context
                    .get_llvm_builder()
                    .build_load(
                        context.get_llvm_context().ptr_type(AddressSpace::default()),
                        address,
                        "",
                    )
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to load ARC field handle!",
                            span,
                            std::path::PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into_pointer_value();

                current_ptr = self::get_payload_ptr(context, field_handle, &raw_field_type, span);

                current_type = std::borrow::Cow::Owned(raw_field_type);
            } else if self::is_arc_strong_struct_reference_type(context, &raw_field_type) {
                let field_slot: PointerValue<'_> =
                    memory::load_pointer(context, address, span).into_pointer_value();
                let field_handle: PointerValue<'_> =
                    memory::load_pointer(context, field_slot, span).into_pointer_value();

                let inner_type: Type = self::get_arc_strong_struct_type(&raw_field_type)
                    .unwrap_or_else(|| raw_field_type.clone());

                current_ptr = self::get_payload_ptr(context, field_handle, &inner_type, span);

                current_type = std::borrow::Cow::Owned(inner_type);
            } else {
                current_ptr = address;

                current_type = if raw_field_type.is_struct_type() {
                    std::borrow::Cow::Owned(raw_field_type)
                } else {
                    std::borrow::Cow::Owned(field.get_property_type())
                };
            }
        }
    }

    if context.get_codegen_location().is_direct_behavior() || !metadata.is_deref() {
        return address.into();
    }

    let value_type: Type = data
        .last()
        .map(|field| field.get_property_type())
        .unwrap_or_else(|| {
            abort::abort_codegen(
                context,
                "Failed to get the ARC property type!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    let property_value: BasicValueEnum = memory::load(context, address, &value_type, span);

    if !self::is_arc_strong_struct_type(context, &value_type)
        && !self::is_arc_weak_struct_type(context, &value_type)
    {
        self::emit_temporary_argument_releases(
            context,
            std::slice::from_ref(source),
            std::slice::from_ref(&source_value),
            span,
        );
    }

    property_value
}

pub fn emit_retain_function_call<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    slot_ptr: PointerValue<'ctx>,
    span: Span,
) {
    let llvm_context: &Context = context.get_llvm_context();
    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());
    let void_type: VoidType<'_> = llvm_context.void_type();

    let function: FunctionValue =
        if let Some(function) = context.get_llvm_module().get_function("thrustc_arc_retain") {
            function
        } else {
            let function_type: FunctionType = void_type.fn_type(&[ptr_type.into()], false);

            context
                .get_llvm_module()
                .add_function("thrustc_arc_retain", function_type, None)
        };

    context
        .get_llvm_builder()
        .build_call(function, &[slot_ptr.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call ARC retain!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });
}

pub fn emit_release_function_call<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    slot_ptr: PointerValue<'ctx>,
    span: Span,
) {
    let llvm_context: &Context = context.get_llvm_context();

    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());
    let void_type: VoidType<'_> = llvm_context.void_type();

    let function: FunctionValue = if let Some(function) = context
        .get_llvm_module()
        .get_function("thrustc_arc_release")
    {
        function
    } else {
        let function_type: FunctionType = void_type.fn_type(&[ptr_type.into()], false);

        context
            .get_llvm_module()
            .add_function("thrustc_arc_release", function_type, None)
    };

    context
        .get_llvm_builder()
        .build_call(function, &[slot_ptr.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call ARC release!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });
}

pub fn emit_retain_box_function_call<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    box_ptr: PointerValue<'ctx>,
    span: Span,
) {
    let llvm_context: &Context = context.get_llvm_context();
    let ptr_type = llvm_context.ptr_type(AddressSpace::default());
    let function: FunctionValue = if let Some(function) = context
        .get_llvm_module()
        .get_function("thrustc_arc_retain_box")
    {
        function
    } else {
        let function_type: FunctionType = ptr_type.fn_type(&[ptr_type.into()], false);

        context
            .get_llvm_module()
            .add_function("thrustc_arc_retain_box", function_type, None)
    };

    context
        .get_llvm_builder()
        .build_call(function, &[box_ptr.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call ARC box retain!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });
}

pub fn emit_weak_retain_box_function_call<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    box_ptr: PointerValue<'ctx>,
    span: Span,
) {
    let llvm_context: &Context = context.get_llvm_context();
    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());

    let function: FunctionValue = if let Some(function) = context
        .get_llvm_module()
        .get_function("thrustc_arc_weak_retain")
    {
        function
    } else {
        let function_type: FunctionType = ptr_type.fn_type(&[ptr_type.into()], false);

        context
            .get_llvm_module()
            .add_function("thrustc_arc_weak_retain", function_type, None)
    };

    context
        .get_llvm_builder()
        .build_call(function, &[box_ptr.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call ARC weak retain!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });
}

pub fn emit_weak_release_function_call<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    slot_ptr: PointerValue<'ctx>,
    span: Span,
) {
    let llvm_context: &Context = context.get_llvm_context();

    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());
    let void_type: VoidType<'_> = llvm_context.void_type();

    let function: FunctionValue = if let Some(function) = context
        .get_llvm_module()
        .get_function("thrustc_arc_weak_release")
    {
        function
    } else {
        let function_type: FunctionType = void_type.fn_type(&[ptr_type.into()], false);

        context
            .get_llvm_module()
            .add_function("thrustc_arc_weak_release", function_type, None)
    };

    context
        .get_llvm_builder()
        .build_call(function, &[slot_ptr.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to call ARC weak release!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });
}

// ARC Value:
//
// +-----------------------------+
// | Header                      |
// |  - how many owners it has   |
// |  - weak references          |
// |  - how to free it at the end|
// |  - where your data starts   |  <- offset stored here
// +-----------------------------+
// | Your data (payload)         |
// |  field, field, field...     |
// +-----------------------------+

pub fn generate_payload_type_for_arc_header<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    kind: &Type,
) -> BasicTypeEnum<'ctx> {
    let fields: &[Type] = kind.get_struct_fields().unwrap_or(&[]);

    let mut field_types: Vec<BasicTypeEnum<'ctx>> = Vec::with_capacity(fields.len());

    for field in fields.iter() {
        field_types.push(typegeneration::generate_type(context, field));
    }

    context
        .get_llvm_context()
        .struct_type(&field_types, false)
        .into()
}

pub fn get_payload_offset_for_arc_header<'ctx>(
    context: &LLVMCodeGenContext<'_, 'ctx>,
    payload_type: &BasicTypeEnum<'ctx>,
) -> u64 {
    let llvm_context: &Context = context.get_llvm_context();

    let ptr_type: PointerType<'_> = llvm_context.ptr_type(AddressSpace::default());
    let size_type: IntType<'_> = llvm_context.ptr_sized_int_type(context.get_target_data(), None);

    let header_type: StructType<'_> = llvm_context.struct_type(
        &[
            size_type.into(),
            size_type.into(),
            ptr_type.into(),
            size_type.into(),
        ],
        false,
    );
    let header_size: u64 = context.get_target_data().get_store_size(&header_type);

    let payload_align: u64 = context
        .get_target_data()
        .get_abi_alignment(payload_type)
        .max(1) as u64;

    header_size.div_ceil(payload_align) * payload_align
}

pub fn get_payload_ptr<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    box_ptr: PointerValue<'ctx>,
    struct_type: &Type,
    span: Span,
) -> PointerValue<'ctx> {
    let llvm_context: &Context = context.get_llvm_context();

    let payload_type: BasicTypeEnum =
        self::generate_payload_type_for_arc_header(context, struct_type);

    let payload_offset: u64 = self::get_payload_offset_for_arc_header(context, &payload_type);

    unsafe {
        context
            .get_llvm_builder()
            .build_gep(
                llvm_context.i8_type(),
                box_ptr,
                &[llvm_context.i64_type().const_int(payload_offset, false)],
                "",
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to get ARC payload pointer!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            })
    }
}

pub fn is_arc_strong_struct_type(context: &LLVMCodeGenContext<'_, '_>, kind: &Type) -> bool {
    if !context.get_file_options().is_arc_memory_safety_enabled() {
        return false;
    }

    let stripped: Type = kind.remove_all_constant_type();

    if !stripped.is_struct_type() {
        return false;
    }

    if stripped
        .get_struct_metadata()
        .is_some_and(|metadata| metadata.is_unsafe())
    {
        return false;
    }

    let Some(name) = stripped.get_struct_name() else {
        return false;
    };

    let Some(origin) = stripped.get_struct_origin() else {
        return false;
    };

    let module_path: &str = origin.get_module_path();

    if module_path == "std::rt::weak" && name == "Weak" {
        return false;
    }

    if module_path.starts_with("std::") {
        return crate::rt_arc_autodrop::is_arc_managed_std_type(context, &stripped);
    }

    true
}

pub fn is_arc_strong_struct_reference_type(
    context: &LLVMCodeGenContext<'_, '_>,
    kind: &Type,
) -> bool {
    if !context.get_file_options().is_arc_memory_safety_enabled() {
        return false;
    }

    let stripped: Type = kind.remove_all_constant_type();

    let Type::Ptr {
        subtype: Some(subtype),
        ..
    } = stripped
    else {
        return false;
    };

    self::is_arc_strong_struct_type(context, subtype.as_ref())
}

fn get_arc_strong_struct_type(kind: &Type) -> Option<Type> {
    let stripped: Type = kind.remove_all_constant_type();

    if stripped.is_struct_type() {
        return Some(stripped);
    }

    let Type::Ptr {
        subtype: Some(subtype),
        ..
    } = stripped
    else {
        return None;
    };

    let inner_type: Type = subtype.as_ref().remove_all_constant_type();

    if inner_type.is_struct_type() {
        return Some(inner_type);
    }

    None
}

pub fn is_arc_weak_struct_type(context: &LLVMCodeGenContext<'_, '_>, kind: &Type) -> bool {
    if !context.get_file_options().is_arc_memory_safety_enabled() {
        return false;
    }

    let stripped: Type = kind.remove_all_constant_type();

    if !stripped.is_struct_type() {
        return false;
    }

    let Some(name) = stripped.get_struct_name() else {
        return false;
    };

    let Some(origin) = stripped.get_struct_origin() else {
        return false;
    };

    origin.get_module_path() == "std::rt::weak" && name == "Weak"
}

pub fn is_borrowed_arc_expression(
    context: &LLVMCodeGenContext<'_, '_>,
    expression: &Ast,
    target_type: &Type,
) -> bool {
    let target_type: Type = target_type.remove_all_constant_type();

    let is_strong_target: bool = self::is_arc_strong_struct_type(context, &target_type);
    let is_weak_target: bool = self::is_arc_weak_struct_type(context, &target_type);

    if !is_strong_target && !is_weak_target {
        return false;
    }

    let mut root: &Ast = expression;

    while let Ast::Group { node, .. } = root {
        root = node.as_ref();
    }

    match root {
        Ast::Reference { kind, .. } => {
            if is_strong_target {
                self::is_arc_strong_struct_type(context, kind)
            } else {
                self::is_arc_weak_struct_type(context, kind)
            }
        }
        Ast::Property { .. } | Ast::Index { .. } | Ast::Deref { .. } | Ast::Load { .. } => true,
        Ast::As { from, .. } => {
            self::is_borrowed_arc_expression(context, from.as_ref(), &target_type)
        }
        Ast::Constructor { .. } | Ast::Call { .. } | Ast::Builtin { .. } => false,
        _ => false,
    }
}
