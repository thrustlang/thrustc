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

use inkwell::{
    AddressSpace,
    builder::Builder,
    types::{BasicTypeEnum, FunctionType},
    values::{BasicValueEnum, FunctionValue, IntValue, PointerValue},
};
use thrustc_ast::traits::AstCodeLocation;
use thrustc_atomic_ordering::{ThrustAtomicOrdering, ThrustAtomicRMWOperation};
use thrustc_code_location::Span;
use thrustc_llvm_codegen_atomic::context::LLVMAtomicCodeGenContext;
use thrustc_typesystem::Type;

use thrustc_ast::{Ast, ast_builtins::AstBuiltin};

use crate::{
    abort, codegen,
    context::{CodeGenLocation, LLVMCodeGenContext},
    memory,
    traits::AstLLVMGetType,
    type_cast, typegeneration,
};

#[derive(Debug, Clone)]
pub enum LLVMBuiltin<'ctx> {
    Malloc {
        of: &'ctx Type,
        span: Span,
    },
    MemCpy {
        src: &'ctx Ast<'ctx>,
        dst: &'ctx Ast<'ctx>,
        size: &'ctx Ast<'ctx>,
        span: Span,
    },
    MemMove {
        src: &'ctx Ast<'ctx>,
        dst: &'ctx Ast<'ctx>,
        size: &'ctx Ast<'ctx>,
        span: Span,
    },
    MemSet {
        dst: &'ctx Ast<'ctx>,
        new_size: &'ctx Ast<'ctx>,
        size: &'ctx Ast<'ctx>,
        span: Span,
    },
    AbiSizeOf {
        ty: &'ctx Type,
        span: Span,
    },
    BitSizeOf {
        ty: &'ctx Type,
        span: Span,
    },
    AbiAlignOf {
        ty: &'ctx Type,
        span: Span,
    },
    ArbitraryArg {
        ty: &'ctx Type,
        span: Span,
    },
    ArbitraryArgs {
        span: Span,
    },
    DeferredCompileTime {
        span: Span,
    },
    AtomicRMW {
        operation: ThrustAtomicRMWOperation,
        destination: &'ctx Ast<'ctx>,
        value: &'ctx Ast<'ctx>,
        span: Span,
    },
    AtomicCompareAndSwap {
        destination: &'ctx Ast<'ctx>,
        expected: &'ctx Ast<'ctx>,
        new_value: &'ctx Ast<'ctx>,
        success: ThrustAtomicOrdering,
        failure: ThrustAtomicOrdering,
        span: Span,
    },
    AtomicFence {
        ordering: ThrustAtomicOrdering,
        span: Span,
    },
    ARCRTWeakDowngrade {
        value: &'ctx Ast<'ctx>,
        ty: &'ctx Type,
        span: Span,
    },
    ARCRTWeakUpgrade {
        value: &'ctx Ast<'ctx>,
        ty: &'ctx Type,
        span: Span,
    },
    ARCRTWeakIsNull {
        value: &'ctx Ast<'ctx>,
        span: Span,
    },
    ArbitraryArgsStart {
        span: Span,
    },
    ArbitraryArgsCopy {
        source: &'ctx Ast<'ctx>,
        span: Span,
    },
    ArbitraryArgsEnd {
        list: &'ctx Ast<'ctx>,
        span: Span,
    },
    ArbitraryArgFrom {
        list: &'ctx Ast<'ctx>,
        ty: &'ctx Type,
        span: Span,
    },
    ArbitraryArgsCount {
        span: Span,
    },
}

pub fn into_llvm_builtin<'ctx>(ast_builtin: &'ctx AstBuiltin) -> LLVMBuiltin<'ctx> {
    match ast_builtin {
        AstBuiltin::Halloc { of, span } => LLVMBuiltin::Malloc { of, span: *span },
        AstBuiltin::MemCpy {
            src,
            dst,
            size,
            span,
        } => LLVMBuiltin::MemCpy {
            src: src.as_ref(),
            dst,
            size,
            span: *span,
        },
        AstBuiltin::MemMove {
            src,
            dst,
            size,
            span,
        } => LLVMBuiltin::MemMove {
            src,
            dst,
            size,
            span: *span,
        },
        AstBuiltin::MemSet {
            dst,
            new_size,
            size,
            span,
        } => LLVMBuiltin::MemSet {
            dst,
            new_size,
            size,
            span: *span,
        },
        AstBuiltin::BitSizeOf { ty, span } => LLVMBuiltin::BitSizeOf { ty, span: *span },
        AstBuiltin::AbiSizeOf { ty, span } => LLVMBuiltin::AbiSizeOf { ty, span: *span },
        AstBuiltin::AbiAlignOf { ty, span } => LLVMBuiltin::AbiAlignOf { ty, span: *span },
        AstBuiltin::ArbitraryArg { ty, span } => LLVMBuiltin::ArbitraryArg { ty, span: *span },
        AstBuiltin::ArbitraryArgs { span } => LLVMBuiltin::ArbitraryArgs { span: *span },
        AstBuiltin::AtomicRMW {
            operation,
            destination,
            value,
            span,
        } => LLVMBuiltin::AtomicRMW {
            operation: *operation,
            destination,
            value,
            span: *span,
        },
        AstBuiltin::AtomicCompareAndSwap {
            destination,
            expected,
            new_value,
            success,
            failure,
            span,
        } => LLVMBuiltin::AtomicCompareAndSwap {
            destination,
            expected,
            new_value,
            success: *success,
            failure: *failure,
            span: *span,
        },
        AstBuiltin::AtomicFence { ordering, span } => LLVMBuiltin::AtomicFence {
            ordering: *ordering,
            span: *span,
        },
        AstBuiltin::HasDeallocator { span, .. } | AstBuiltin::DeallocatorOf { span, .. } => {
            LLVMBuiltin::DeferredCompileTime { span: *span }
        }
        AstBuiltin::HasCopyConstructor { span, .. } | AstBuiltin::CopyConstructorOf { span, .. } => {
            LLVMBuiltin::DeferredCompileTime { span: *span }
        }
        AstBuiltin::ARCRTWeakDowngrade { value, ty, span } => LLVMBuiltin::ARCRTWeakDowngrade {
            value: value.as_ref(),
            ty,
            span: *span,
        },
        AstBuiltin::ARCRTWeakUpgrade { value, ty, span } => LLVMBuiltin::ARCRTWeakUpgrade {
            value: value.as_ref(),
            ty,
            span: *span,
        },
        AstBuiltin::ARCRTWeakIsNull { value, span } => LLVMBuiltin::ARCRTWeakIsNull {
            value: value.as_ref(),
            span: *span,
        },
        AstBuiltin::ArbitraryArgsStart { span } => LLVMBuiltin::ArbitraryArgsStart { span: *span },
        AstBuiltin::ArbitraryArgsCopy { source, span } => LLVMBuiltin::ArbitraryArgsCopy {
            source,
            span: *span,
        },
        AstBuiltin::ArbitraryArgsEnd { list, span } => {
            LLVMBuiltin::ArbitraryArgsEnd { list, span: *span }
        }
        AstBuiltin::ArbitraryArgFrom { list, ty, span } => LLVMBuiltin::ArbitraryArgFrom {
            list,
            ty,
            span: *span,
        },
        AstBuiltin::ArbitraryArgsCount { span } => LLVMBuiltin::ArbitraryArgsCount { span: *span },
        AstBuiltin::DeferredCompileTime { span, .. } => {
            LLVMBuiltin::DeferredCompileTime { span: *span }
        }
    }
}

pub fn compile<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    builtin: LLVMBuiltin<'ctx>,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    match builtin {
        LLVMBuiltin::MemCpy {
            src: source,
            dst: destination,
            size,
            span,
        } => {
            let llvm_builder: &Builder = context.get_llvm_builder();

            let src_span: Span = source.get_code_location();
            let cast_type: Option<&Type> = Some(&Type::Ptr {
                subtype: None,
                address_space: None,
                span: src_span,
            });

            let src: PointerValue =
                codegen::compile_as_ptr_value(context, source, cast_type).into_pointer_value();

            let dest_span: Span = destination.get_code_location();
            let cast_type: Option<&Type> = Some(&Type::Ptr {
                subtype: None,
                address_space: None,
                span: dest_span,
            });

            let dest: PointerValue =
                codegen::compile_as_ptr_value(context, destination, cast_type).into_pointer_value();

            let size: IntValue = codegen::compile_as_value(context, size, None).into_int_value();

            let source_type: &Type = source.get_type_for_llvm();
            let destination_type: &Type = destination.get_type_for_llvm();

            let src_type: BasicTypeEnum = typegeneration::generate_type(context, source_type);
            let dest_type: BasicTypeEnum = typegeneration::generate_type(context, destination_type);

            let src_alignment: u32 = context.get_target_data().get_preferred_alignment(&src_type);
            let dest_alignment: u32 = context
                .get_target_data()
                .get_preferred_alignment(&dest_type);

            llvm_builder
                .build_memcpy(dest, dest_alignment, src, src_alignment, size)
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to compile 'memcpy' builtin!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                })
                .into()
        }
        LLVMBuiltin::MemMove {
            src: source,
            dst: destination,
            size,
            span,
        } => {
            let llvm_builder: &Builder = context.get_llvm_builder();

            let src_span: Span = source.get_code_location();
            let cast_type: Option<&Type> = Some(&Type::Ptr {
                subtype: None,
                address_space: None,
                span: src_span,
            });

            let src: PointerValue =
                codegen::compile_as_ptr_value(context, source, cast_type).into_pointer_value();

            let dest_span: Span = destination.get_code_location();
            let cast_type: Option<&Type> = Some(&Type::Ptr {
                subtype: None,
                address_space: None,
                span: dest_span,
            });

            let dest: PointerValue =
                codegen::compile_as_ptr_value(context, destination, cast_type).into_pointer_value();

            let size: IntValue = codegen::compile_as_value(context, size, None).into_int_value();

            let source_type: &Type = source.get_type_for_llvm();
            let destination_type: &Type = destination.get_type_for_llvm();

            let src_type: BasicTypeEnum = typegeneration::generate_type(context, source_type);
            let dest_type: BasicTypeEnum = typegeneration::generate_type(context, destination_type);

            let src_alignment: u32 = context.get_target_data().get_preferred_alignment(&src_type);
            let dest_alignment: u32 = context
                .get_target_data()
                .get_preferred_alignment(&dest_type);

            llvm_builder
                .build_memmove(dest, dest_alignment, src, src_alignment, size)
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to compile 'memmove' builtin!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                })
                .into()
        }
        LLVMBuiltin::MemSet {
            dst: destination,
            new_size,
            size,
            span,
        } => {
            let llvm_builder: &Builder = context.get_llvm_builder();

            let dest_span: Span = destination.get_code_location();
            let cast_type: Option<&Type> = Some(&Type::Ptr {
                subtype: None,
                address_space: None,
                span: dest_span,
            });

            let dest: PointerValue =
                codegen::compile_as_ptr_value(context, destination, cast_type).into_pointer_value();

            let new_size: IntValue =
                codegen::compile_as_value(context, new_size, None).into_int_value();
            let size: IntValue = codegen::compile_as_value(context, size, None).into_int_value();

            let destination_type: &Type = destination.get_type_for_llvm();

            let dest_type: BasicTypeEnum = typegeneration::generate_type(context, destination_type);
            let dest_alignment: u32 = context
                .get_target_data()
                .get_preferred_alignment(&dest_type);

            llvm_builder
                .build_memset(dest, dest_alignment, new_size, size)
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to compile 'memset' builtin!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                })
                .into()
        }
        LLVMBuiltin::Malloc { of, span } => context
            .get_llvm_builder()
            .build_malloc(typegeneration::generate_type(context, of), "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to compile 'malloc' builtin!",
                    span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            })
            .into(),
        LLVMBuiltin::AbiSizeOf { ty, span } => {
            let builtin_ty: Type = Type::U64 { span };
            let cast_type: &Type = cast_type.unwrap_or(&builtin_ty);

            let llvm_type: BasicTypeEnum = typegeneration::generate_type(context, ty);

            let abi_size: u64 = context.get_target_data().get_abi_size(&llvm_type);
            let size: BasicValueEnum = context
                .get_llvm_context()
                .i64_type()
                .const_int(abi_size, false)
                .into();

            type_cast::try_smart_constant_cast(context, cast_type, &builtin_ty, size)
        }
        LLVMBuiltin::BitSizeOf { ty, span } => {
            let builtin_ty: Type = Type::U64 { span };
            let cast_type: &Type = cast_type.unwrap_or(ty);

            let llvm_type: BasicTypeEnum = typegeneration::generate_type(context, ty);

            let bit_size_bits: u64 = context.get_target_data().get_bit_size(&llvm_type);

            let size: BasicValueEnum = context
                .get_llvm_context()
                .i64_type()
                .const_int(bit_size_bits, false)
                .into();

            type_cast::try_smart_constant_cast(context, cast_type, &builtin_ty, size)
        }
        LLVMBuiltin::AbiAlignOf { ty, span } => {
            let builtin_ty: Type = Type::U32 { span };
            let cast_type: &Type = cast_type.unwrap_or(ty);

            let llvm_type: BasicTypeEnum = typegeneration::generate_type(context, ty);
            let abi_align: u32 = context.get_target_data().get_abi_alignment(&llvm_type);

            let align: BasicValueEnum = context
                .get_llvm_context()
                .i32_type()
                .const_int(abi_align.into(), false)
                .into();

            type_cast::try_smart_constant_cast(context, cast_type, &builtin_ty, align)
        }
        LLVMBuiltin::ArbitraryArg { ty, span } => {
            let llvm_ty: BasicTypeEnum = typegeneration::generate_type(context, ty);

            let value: BasicValueEnum = context
                .get_mut_variatic_context()
                .emit_va_arg(llvm_ty, span);

            type_cast::try_smart_cast(context, cast_type, ty, value, span)
        }
        LLVMBuiltin::ArbitraryArgs { span } => context
            .get_mut_variatic_context()
            .get_current_va_list(span)
            .into(),
        LLVMBuiltin::AtomicRMW {
            operation,
            destination,
            value,
            span,
        } => {
            let destination_type: &Type = destination.get_type_for_llvm();

            context.add_codegen_location(CodeGenLocation::LValue);

            let ptr: PointerValue =
                codegen::compile_as_ptr_value(context, destination, None).into_pointer_value();

            context.pop_current_codegen_location();

            let value: IntValue =
                codegen::compile_as_value(context, value, Some(destination_type)).into_int_value();

            let atomic_context: &mut LLVMAtomicCodeGenContext<'_> =
                context.get_mut_atomic_context();

            let ordering: inkwell::AtomicOrdering =
                thrustc_llvm_codegen_atomic::behavior::get_atomic_ordering(
                    atomic_context,
                    destination,
                    span,
                );

            let atomic_context: &mut thrustc_llvm_codegen_atomic::context::LLVMAtomicCodeGenContext<'_> =
                context.get_mut_atomic_context();

            let previous: IntValue = thrustc_llvm_codegen_atomic::generator::generate_atomicrmw(
                atomic_context,
                operation.to_llvm(),
                ptr,
                value,
                ordering,
                span,
            );

            type_cast::try_smart_cast(context, cast_type, destination_type, previous.into(), span)
        }
        LLVMBuiltin::AtomicCompareAndSwap {
            destination,
            expected,
            new_value,
            success,
            failure,
            span,
        } => {
            let destination_type: &Type = destination.get_type_for_llvm();

            context.add_codegen_location(CodeGenLocation::LValue);

            let ptr: PointerValue =
                codegen::compile_as_ptr_value(context, destination, None).into_pointer_value();

            context.pop_current_codegen_location();

            context.add_codegen_location(CodeGenLocation::LValue);

            let expected_ptr: PointerValue =
                codegen::compile_as_ptr_value(context, expected, None).into_pointer_value();

            context.pop_current_codegen_location();

            let expected_value: BasicValueEnum =
                memory::load(context, expected_ptr, destination_type, span);

            let new_value: BasicValueEnum =
                codegen::compile_as_value(context, new_value, Some(destination_type));

            let success: inkwell::AtomicOrdering = success.to_llvm();
            let failure: inkwell::AtomicOrdering = failure.to_llvm();

            let atomic_context: &mut thrustc_llvm_codegen_atomic::context::LLVMAtomicCodeGenContext<'_> =
                context.get_mut_atomic_context();

            let flag: IntValue = thrustc_llvm_codegen_atomic::generator::generate_cmpxchg(
                atomic_context,
                ptr,
                expected_ptr,
                expected_value,
                new_value,
                success,
                failure,
                span,
            );

            let bool_type: Type = Type::Bool { span };

            type_cast::try_smart_cast(context, cast_type, &bool_type, flag.into(), span)
        }
        LLVMBuiltin::AtomicFence { ordering, span } => {
            let atomic_context: &mut thrustc_llvm_codegen_atomic::context::LLVMAtomicCodeGenContext<'_> =
                context.get_mut_atomic_context();

            thrustc_llvm_codegen_atomic::generator::generate_fence(
                atomic_context,
                ordering.to_llvm(),
                span,
            );

            context
                .get_llvm_context()
                .ptr_type(inkwell::AddressSpace::default())
                .const_null()
                .into()
        }
        LLVMBuiltin::ARCRTWeakDowngrade { value, ty, span } => {
            let llvm_builder: &Builder = context.get_llvm_builder();

            let ptr_type: inkwell::types::PointerType<'_> =
                context.get_llvm_context().ptr_type(AddressSpace::default());

            let box_ptr: PointerValue = {
                context.add_codegen_location(CodeGenLocation::CallArgExpr);
                let argument: BasicValueEnum = codegen::compile_as_value(context, value, None);
                context.pop_current_codegen_location();

                argument.into_pointer_value()
            };

            let weak_function: FunctionValue<'_> = context
                .get_llvm_module()
                .get_function("thrustc_arc_downgrade")
                .unwrap_or_else(|| {
                    let function_type: FunctionType = ptr_type.fn_type(&[ptr_type.into()], false);

                    context.get_llvm_module().add_function(
                        "thrustc_arc_downgrade",
                        function_type,
                        None,
                    )
                });

            let result: BasicValueEnum = llvm_builder
                .build_call(weak_function, &[box_ptr.into()], "")
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to compile ARCRTWeakDowngrade builtin!",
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
                        "ARCRTWeakDowngrade did not return a value!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                });

            type_cast::try_smart_cast(context, cast_type, ty, result, span)
        }
        LLVMBuiltin::ARCRTWeakUpgrade { value, ty, span } => {
            let llvm_builder: &Builder = context.get_llvm_builder();

            let ptr_type: inkwell::types::PointerType<'_> =
                context.get_llvm_context().ptr_type(AddressSpace::default());

            let box_ptr: PointerValue = {
                context.add_codegen_location(CodeGenLocation::CallArgExpr);
                let argument: BasicValueEnum = codegen::compile_as_value(context, value, None);
                context.pop_current_codegen_location();
                argument.into_pointer_value()
            };

            let weak_function: FunctionValue<'_> = context
                .get_llvm_module()
                .get_function("thrustc_arc_upgrade")
                .unwrap_or_else(|| {
                    let function_type: FunctionType = ptr_type.fn_type(&[ptr_type.into()], false);

                    context.get_llvm_module().add_function(
                        "thrustc_arc_upgrade",
                        function_type,
                        None,
                    )
                });

            let result: BasicValueEnum = llvm_builder
                .build_call(weak_function, &[box_ptr.into()], "")
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to compile ARCRTWeakUpgrade builtin!",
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
                        "ARCRTWeakUpgrade did not return a value!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                });

            type_cast::try_smart_cast(context, cast_type, ty, result, span)
        }
        LLVMBuiltin::ARCRTWeakIsNull { value, span } => {
            let llvm_builder: &Builder = context.get_llvm_builder();

            let ptr_type: inkwell::types::PointerType<'_> =
                context.get_llvm_context().ptr_type(AddressSpace::default());

            let box_ptr: PointerValue = {
                context.add_codegen_location(CodeGenLocation::CallArgExpr);
                let argument: BasicValueEnum = codegen::compile_as_value(context, value, None);
                context.pop_current_codegen_location();

                argument.into_pointer_value()
            };

            let weak_function: FunctionValue<'_> = context
                .get_llvm_module()
                .get_function("thrustc_arc_weak_is_null")
                .unwrap_or_else(|| {
                    let function_type: FunctionType = context
                        .get_llvm_context()
                        .bool_type()
                        .fn_type(&[ptr_type.into()], false);

                    context.get_llvm_module().add_function(
                        "thrustc_arc_weak_is_null",
                        function_type,
                        None,
                    )
                });

            let result: BasicValueEnum = llvm_builder
                .build_call(weak_function, &[box_ptr.into()], "")
                .unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to compile ARCRTWeakIsNull builtin!",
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
                        "ARCRTWeakIsNull did not return a value!",
                        span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                });

            let bool_type: Type = Type::Bool { span };

            type_cast::try_smart_cast(context, cast_type, &bool_type, result, span)
        }
        LLVMBuiltin::ArbitraryArgsStart { span } => context
            .get_mut_variatic_context()
            .emit_va_start(span)
            .into(),
        LLVMBuiltin::ArbitraryArgsCopy { source, span } => {
            let source_ptr: PointerValue =
                codegen::compile_as_value(context, source, None).into_pointer_value();

            context
                .get_mut_variatic_context()
                .emit_va_copy(source_ptr, span)
                .into()
        }
        LLVMBuiltin::ArbitraryArgsEnd { list, span } => {
            let list_ptr: PointerValue =
                codegen::compile_as_value(context, list, None).into_pointer_value();

            context
                .get_mut_variatic_context()
                .emit_va_end_on(list_ptr, span);

            context
                .get_llvm_context()
                .ptr_type(inkwell::AddressSpace::default())
                .const_null()
                .into()
        }
        LLVMBuiltin::ArbitraryArgFrom { list, ty, span } => {
            let list_ptr: PointerValue =
                codegen::compile_as_value(context, list, None).into_pointer_value();

            let llvm_ty: BasicTypeEnum = typegeneration::generate_type(context, ty);

            context
                .get_mut_variatic_context()
                .emit_va_arg_from(list_ptr, llvm_ty, span)
        }
        LLVMBuiltin::ArbitraryArgsCount { span } => context
            .get_mut_variatic_context()
            .get_current_va_arg_count(span)
            .into(),

        LLVMBuiltin::DeferredCompileTime { span } => abort::abort_codegen(
            context,
            "Deferred compile-time builtin must be resolved before codegen",
            span,
            std::path::PathBuf::from(file!()),
            line!(),
        ),
    }
}
