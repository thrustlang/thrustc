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
use inkwell::context::Context;
use inkwell::debug_info::AsDIScope;
use inkwell::debug_info::DIFlagsConstants;
use inkwell::debug_info::DIType;
use inkwell::targets::TargetData;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::types::BasicType;
use inkwell::types::BasicTypeEnum;
use inkwell::types::FunctionType;

use thrustc_ast::Ast;
use thrustc_code_location::Span;
use thrustc_llvm_abi::LLVMABIConfiguration;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::TypeCodeLocation;
use thrustc_typesystem::traits::TypeExtensions;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeIsExtensions};
use thrustc_typesystem::traits::TypePointerExtensions;
use thrustc_typesystem::type_modificators::StructureTypeModificator;

use std::path::PathBuf;

use crate::abort;
use crate::context::CodeGenLocation;
use crate::context::LLVMCodeGenContext;
use crate::debug_context::LLVMDebugContext;
use crate::rt_arc;
use crate::toplevel::function::CompilerFunctionVariant;

#[inline]
pub fn compile_as_function_type<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    kind: &'ctx Type,
    parameters: &'ctx [Ast<'ctx>],
    is_variatic: bool,
    has_extern: bool,
    has_no_arg_count: bool,
    variant: CompilerFunctionVariant,
) -> (FunctionType<'ctx>, Option<LLVMABIConfiguration<'ctx>>) {
    let llvm_context: &Context = context.get_llvm_context();

    let has_available_abi: bool = context.has_abi();

    let lowers_variadic_functions: bool = matches!(
        context.get_abi(),
        Some(thrustc_llvm_abi_representation::LLVMABIRepresentation::WebAssemblyABI { .. })
    );

    let has_hidden_count: bool =
        is_variatic && !has_extern && !has_no_arg_count && !lowers_variadic_functions;

    let has_arc_managed_struct_type_signature: bool =
        if context.get_file_options().is_arc_memory_safety_enabled() {
            let mut pending_types: Vec<Type> = vec![kind.clone()];

            for parameter in parameters.iter() {
                match parameter {
                    Ast::FunctionParameter { kind, .. }
                    | Ast::CompilerIntrinsicParameter { kind, .. }
                    | Ast::AssemblerFunctionParameter { kind, .. } => {
                        pending_types.push(kind.clone());
                    }
                    _ => {}
                }
            }

            let mut contains_managed_struct: bool = false;

            while let Some(current) = pending_types.pop() {
                let stripped: Type = current.remove_all_constant_type();

                if rt_arc::is_arc_strong_struct_type(context, &stripped)
                    || rt_arc::is_arc_weak_struct_type(context, &stripped)
                {
                    contains_managed_struct = true;
                    break;
                }

                match &stripped {
                    Type::Struct { fields, .. } => {
                        pending_types.extend(fields.iter().cloned());
                    }
                    Type::FixedArray { base_type, .. } | Type::Array { base_type, .. } => {
                        pending_types.push(base_type.as_ref().clone());
                    }
                    Type::NativeVector { element_type, .. } => {
                        pending_types.push(element_type.as_ref().clone());
                    }
                    _ => {}
                }
            }

            contains_managed_struct
        } else {
            false
        };

    let mut standard_type_generation = |parameters: &[Ast<'ctx>], return_kind: &Type| {
        let mut llvm_parameters_types: Vec<BasicMetadataTypeEnum<'ctx>> =
            Vec::with_capacity(parameters.len());

        if has_hidden_count {
            let hidden_count_ty: BasicTypeEnum<'ctx> = self::generate_type(
                context,
                &Type::USize {
                    span: Span::nothing(),
                },
            );

            llvm_parameters_types.push(hidden_count_ty.into());
        }

        for parameter in parameters {
            match parameter {
                Ast::FunctionParameter { kind, .. }
                | Ast::CompilerIntrinsicParameter { kind, .. }
                | Ast::AssemblerFunctionParameter { kind, .. } => {
                    let generated_type: BasicTypeEnum<'ctx> = self::generate_type(context, kind);
                    llvm_parameters_types.push(generated_type.into());
                }

                _ => (),
            }
        }

        if return_kind.is_void_type() {
            (
                llvm_context
                    .void_type()
                    .fn_type(&llvm_parameters_types, is_variatic),
                None,
            )
        } else {
            (
                self::generate_type(context, return_kind)
                    .fn_type(&llvm_parameters_types, is_variatic),
                None,
            )
        }
    };

    if !has_available_abi || has_arc_managed_struct_type_signature {
        standard_type_generation(parameters, kind)
    } else {
        if variant.is_assembler_function() {
            return standard_type_generation(parameters, kind);
        }

        if variant.is_compiler_intrinsic() {
            return standard_type_generation(parameters, kind);
        }

        if is_variatic && !lowers_variadic_functions {
            return standard_type_generation(parameters, kind);
        }

        let abi: &thrustc_llvm_abi_representation::LLVMABIRepresentation<'_> =
            context.get_abi().unwrap_or_else(|| {
                abort::abort_codegen(
                    context,
                    "Failed to compile as a function type, expected an ABI!",
                    kind.get_code_location(),
                    PathBuf::from(file!()),
                    line!(),
                )
            });

        let codegen_location: thrustc_llvm_abi::LLVMABICodeGenLocation =
            context.get_codegen_location().to_abi_representation();

        let function_type: (FunctionType<'_>, LLVMABIConfiguration<'_>) =
            thrustc_llvm_abi::create_function_type(
                llvm_context,
                abi,
                kind,
                parameters,
                is_variatic,
                codegen_location,
            )
            .unwrap_or_else(|| {
                abort::abort_codegen(
                    context,
                    "Failed to compile as a function type, failed to decompose function type using the ABI!",
                    kind.get_code_location(),
                    PathBuf::from(file!()),
                    line!(),
                )
            });

        (function_type.0, Some(function_type.1))
    }
}

#[inline]
pub fn generate_type_function_type_to_function_type<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    kind: &Type,
    parameter_types: &[Type],
    is_variatic: bool,
) -> FunctionType<'ctx> {
    let llvm_context: &Context = context.get_llvm_context();

    let mut llvm_parameters_types: Vec<BasicMetadataTypeEnum> =
        Vec::with_capacity(parameter_types.len());

    for ty in parameter_types.iter() {
        let generated_type: BasicTypeEnum<'_> = self::generate_type(context, ty);
        llvm_parameters_types.push(generated_type.into())
    }

    if kind.is_void_type() {
        llvm_context
            .void_type()
            .fn_type(&llvm_parameters_types, is_variatic)
    } else {
        self::generate_type(context, kind).fn_type(&llvm_parameters_types, is_variatic)
    }
}

pub fn generate_type<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    kind: &Type,
) -> BasicTypeEnum<'ctx> {
    let llvm_context: &Context = context.get_llvm_context();
    let codegen_location: CodeGenLocation = context.get_codegen_location();

    match kind {
        t if t.is_integer_type() || t.is_char_type() || t.is_bool_type() => match kind {
            Type::S8 { .. } | Type::U8 { .. } | Type::Char { .. } => llvm_context.i8_type().into(),
            Type::S16 { .. } | Type::U16 { .. } => llvm_context.i16_type().into(),
            Type::S32 { .. } | Type::U32 { .. } => llvm_context.i32_type().into(),
            Type::S64 { .. } | Type::U64 { .. } => llvm_context.i64_type().into(),
            Type::U128 { .. } => llvm_context.i128_type().into(),
            Type::USize { .. } | Type::SSize { .. } => llvm_context
                .ptr_sized_int_type(context.get_target_data(), None)
                .into(),

            Type::Bool { .. } => llvm_context.bool_type().into(),
            Type::Const(subtype, ..) => self::generate_type(context, subtype),

            any => abort::abort_codegen(
                context,
                &format!("Failed to compile '{}' as a type!", any),
                any.get_code_location(),
                PathBuf::from(file!()),
                line!(),
            ),
        },

        t if t.is_float_type() => match kind {
            Type::F32 { .. } => llvm_context.f32_type().into(),
            Type::F64 { .. } => llvm_context.f64_type().into(),
            Type::F128 { .. } => llvm_context.f128_type().into(),
            Type::FX8680 { .. } => llvm_context.x86_f80_type().into(),
            Type::FPPC128 { .. } => llvm_context.ppc_f128_type().into(),

            Type::Const(subtype, ..) => self::generate_type(context, subtype),

            any => abort::abort_codegen(
                context,
                &format!("Failed to compile '{}' as a type!", any),
                any.get_code_location(),
                PathBuf::from(file!()),
                line!(),
            ),
        },

        Type::Array {
            infered_type: Some((infered_type, ..)),
            ..
        } if !matches!(codegen_location, CodeGenLocation::CallArgExpr) => {
            self::generate_type(context, infered_type)
        }

        t if t.is_ptr_type() => {
            if let Type::Ptr {
                address_space: Some(address_space),
                ..
            } = t
            {
                llvm_context
                    .ptr_type(AddressSpace::from(*address_space))
                    .into()
            } else {
                llvm_context.ptr_type(AddressSpace::default()).into()
            }
        }

        t if t.is_ptr_like_type() => {
            let address_space: Option<u16> = t.get_address_space();

            if let Some(address_space) = address_space {
                llvm_context
                    .ptr_type(AddressSpace::from(address_space))
                    .into()
            } else {
                llvm_context.ptr_type(AddressSpace::default()).into()
            }
        }

        Type::Const(subtype, ..) => self::generate_type(context, subtype),

        Type::Struct {
            fields, metadata, ..
        } => {
            if rt_arc::is_arc_strong_struct_type(context, kind)
                || rt_arc::is_arc_weak_struct_type(context, kind)
            {
                return llvm_context.ptr_type(AddressSpace::default()).into();
            }

            let mut field_types: Vec<BasicTypeEnum> = Vec::new();

            let modifications: &StructureTypeModificator = metadata.get_struct_type_modificator();
            let packed: bool = modifications.llvm().is_packed();

            {
                for ty in fields.iter() {
                    field_types.push(self::generate_type(context, ty));
                }
            }

            llvm_context.struct_type(&field_types, packed).into()
        }

        Type::FixedArray {
            base_type, size, ..
        } => {
            let array_type: BasicTypeEnum = self::generate_type(context, base_type);

            array_type.array_type(*size).into()
        }

        Type::NativeVector {
            element_type,
            element_count,
            ..
        } => {
            let vector_type: BasicTypeEnum = self::generate_type(context, element_type);

            self::generate_native_vector_type(
                context,
                vector_type,
                *element_count,
                kind.get_code_location(),
            )
        }

        any => abort::abort_codegen(
            context,
            &format!("Failed to compile '{}' as a type!", any),
            any.get_code_location(),
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

#[inline]
pub fn generate_dereference_type<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    kind: &Type,
) -> BasicTypeEnum<'ctx> {
    let llvm_context: &Context = context.get_llvm_context();

    match kind {
        t if t.is_integer_type() || t.is_char_type() || t.is_bool_type() => match kind {
            Type::S8 { .. } | Type::U8 { .. } | Type::Char { .. } => llvm_context.i8_type().into(),
            Type::S16 { .. } | Type::U16 { .. } => llvm_context.i16_type().into(),
            Type::S32 { .. } | Type::U32 { .. } => llvm_context.i32_type().into(),
            Type::S64 { .. } | Type::U64 { .. } => llvm_context.i64_type().into(),
            Type::U128 { .. } => llvm_context.i128_type().into(),
            Type::USize { .. } | Type::SSize { .. } => llvm_context
                .ptr_sized_int_type(context.get_target_data(), None)
                .into(),

            Type::Bool { .. } => llvm_context.bool_type().into(),
            Type::Const(subtype, ..) => self::generate_dereference_type(context, subtype),

            any => abort::abort_codegen(
                context,
                &format!("Failed to compile '{}' as a type!", any),
                any.get_code_location(),
                PathBuf::from(file!()),
                line!(),
            ),
        },

        t if t.is_float_type() => match kind {
            Type::F32 { .. } => llvm_context.f32_type().into(),
            Type::F64 { .. } => llvm_context.f64_type().into(),
            Type::F128 { .. } => llvm_context.f128_type().into(),
            Type::FX8680 { .. } => llvm_context.x86_f80_type().into(),
            Type::FPPC128 { .. } => llvm_context.ppc_f128_type().into(),

            Type::Const(subtype, ..) => self::generate_dereference_type(context, subtype),

            any => abort::abort_codegen(
                context,
                &format!("Failed to compile '{}' as a type!", any),
                any.get_code_location(),
                PathBuf::from(file!()),
                line!(),
            ),
        },

        t if t.is_ptr_type() => {
            if let Type::Ptr {
                address_space: Some(address_space),
                ..
            } = t
            {
                llvm_context
                    .ptr_type(AddressSpace::from(*address_space))
                    .into()
            } else {
                llvm_context.ptr_type(AddressSpace::default()).into()
            }
        }

        t if t.is_ptr_like_type() => llvm_context.ptr_type(AddressSpace::default()).into(),

        Type::Const(subtype, ..) => self::generate_dereference_type(context, subtype),

        Type::Struct {
            fields, metadata, ..
        } => {
            if rt_arc::is_arc_strong_struct_type(context, kind)
                || rt_arc::is_arc_weak_struct_type(context, kind)
            {
                return llvm_context.ptr_type(AddressSpace::default()).into();
            }

            let mut field_types: Vec<BasicTypeEnum> = Vec::new();

            let modifications: &StructureTypeModificator = metadata.get_struct_type_modificator();
            let packed: bool = modifications.llvm().is_packed();

            {
                for ty in fields.iter() {
                    field_types.push(self::generate_dereference_type(context, ty));
                }
            }

            llvm_context.struct_type(&field_types, packed).into()
        }

        Type::FixedArray {
            base_type, size, ..
        } => {
            let array_type: BasicTypeEnum = self::generate_dereference_type(context, base_type);

            array_type.array_type(*size).into()
        }

        Type::NativeVector {
            element_type,
            element_count,
            ..
        } => {
            let vector_type: BasicTypeEnum = self::generate_dereference_type(context, element_type);

            self::generate_native_vector_type(
                context,
                vector_type,
                *element_count,
                kind.get_code_location(),
            )
        }

        any => abort::abort_codegen(
            context,
            &format!("Failed to compile '{}' as a type!", any),
            any.get_code_location(),
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

fn generate_native_vector_type<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    element_type: BasicTypeEnum<'ctx>,
    element_count: u32,
    span: Span,
) -> BasicTypeEnum<'ctx> {
    match element_type {
        BasicTypeEnum::FloatType(ty) => ty.vec_type(element_count).into(),
        BasicTypeEnum::IntType(ty) => ty.vec_type(element_count).into(),
        BasicTypeEnum::PointerType(ty) => ty.vec_type(element_count).into(),

        any => abort::abort_codegen(
            context,
            &format!(
                "Failed to compile '{:?}' as a native vector element type!",
                any
            ),
            span,
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

#[inline]
pub fn generate_pointer_arithmetic_type<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    kind: &Type,
) -> BasicTypeEnum<'ctx> {
    match kind {
        Type::Const(subtype, ..) => self::generate_pointer_arithmetic_type(context, subtype),
        Type::Array {
            infered_type: Some((infered_type, _)),
            ..
        } => self::generate_type(context, infered_type),
        Type::Array {
            base_type: subtype, ..
        } => self::generate_type(context, subtype),
        Type::Ptr {
            subtype: Some(subtype),
            ..
        } => self::generate_type(context, subtype),

        Type::Struct { .. }
            if context.get_file_options().is_arc_memory_safety_enabled()
                && (rt_arc::is_arc_strong_struct_type(context, kind)
                    || rt_arc::is_arc_weak_struct_type(context, kind)) =>
        {
            rt_arc::generate_payload_type_for_arc_header(context, kind)
        }

        _ => self::generate_type(context, kind),
    }
}

pub fn compile_as_dbg_type<'ctx>(
    context: &mut LLVMDebugContext<'_, 'ctx>,
    from_type: &Type,
    llvm_type: BasicTypeEnum<'ctx>,
) -> DIType<'ctx> {
    let target_data: TargetData = context.get_target_data();

    match llvm_type {
        BasicTypeEnum::ArrayType(array_ty) => {
            let mut subscripts: Vec<std::ops::Range<i64>> = Vec::new();

            fn calculate_inner_size<'ctx>(
                array_ty: BasicTypeEnum<'ctx>,
                calculated_size: &mut Vec<std::ops::Range<i64>>,
            ) {
                if let BasicTypeEnum::ArrayType(array_ty) = array_ty {
                    let size: i64 = array_ty.len().saturating_sub(1) as i64;

                    calculated_size.push(0..size);

                    calculate_inner_size(array_ty.get_element_type(), calculated_size)
                }
            }

            calculate_inner_size(array_ty.get_element_type(), &mut subscripts);

            let inner_type: DIType<'_> =
                self::compile_as_dbg_type(context, from_type, array_ty.get_element_type());

            let size_in_bits: u64 = target_data.get_bit_size(&array_ty);
            let align_in_bits: u32 = target_data.get_abi_alignment(&array_ty);

            context
                .get_debug_builder()
                .create_array_type(inner_type, size_in_bits, align_in_bits, &subscripts)
                .as_type()
        }

        BasicTypeEnum::FloatType(fp_ty) => context
            .get_debug_builder()
            .create_basic_type(
                format!("{}", from_type).trim(),
                target_data.get_bit_size(&fp_ty),
                0x04,
                DIFlagsConstants::PUBLIC,
            )
            .unwrap_or_else(|_| {
                abort::abort_codegen_dbg(
                    context,
                    &format!("Failed to compile '{}' as a debuggable type!", from_type),
                    from_type.get_code_location(),
                    PathBuf::from(file!()),
                    line!(),
                )
            })
            .as_type(),

        BasicTypeEnum::IntType(int_ty) => {
            // include/llvm/BinaryFormat/Dwarf.def:958-966.
            // 0x02 boolean, 0x08 unsigned_char, 0x07 unsigned, 0x05 signed; emitted as enum TypeKind in Dwarf.h:154-159.
            let encoding: u32 = {
                let ty: &Type = from_type;

                if ty.is_bool_type() {
                    0x02
                } else if ty.is_char_type() {
                    0x08
                } else if ty.is_unsigned_integer_type() {
                    0x07
                } else if ty.is_signed_integer_type() {
                    0x05
                } else {
                    0x07
                }
            };

            context
                .get_debug_builder()
                .create_basic_type(
                    format!("{}", from_type).trim(),
                    target_data.get_bit_size(&int_ty),
                    encoding,
                    DIFlagsConstants::PUBLIC,
                )
                .unwrap_or_else(|_| {
                    abort::abort_codegen_dbg(
                        context,
                        &format!("Failed to compile '{}' as a debuggable type!", from_type),
                        from_type.get_code_location(),
                        PathBuf::from(file!()),
                        line!(),
                    )
                })
                .as_type()
        }

        BasicTypeEnum::PointerType(pt_ty) => {
            let void_type: DIType = context
                .get_debug_builder()
                .create_basic_type("void", 8, 0x00, DIFlagsConstants::PUBLIC)
                .unwrap_or_else(|_| {
                    abort::abort_codegen_dbg(
                        context,
                        &format!("Failed to compile '{}' as a debuggable type!", from_type),
                        from_type.get_code_location(),
                        PathBuf::from(file!()),
                        line!(),
                    )
                })
                .as_type();

            context
                .get_debug_builder()
                .create_pointer_type(
                    format!("{}", from_type).trim(),
                    void_type,
                    target_data.get_bit_size(&pt_ty),
                    target_data.get_abi_alignment(&pt_ty),
                    pt_ty.get_address_space(),
                )
                .as_type()
        }

        BasicTypeEnum::StructType(struct_ty) => {
            let elements: Vec<DIType<'_>> = struct_ty
                .get_field_types_iter()
                .map(|field_type| self::compile_as_dbg_type(context, from_type, field_type))
                .collect();

            let line: u32 = from_type.get_code_location().get_line();

            context
                .get_debug_builder()
                .create_struct_type(
                    context.get_debug_unit().get_file().as_debug_info_scope(),
                    format!("{}", from_type).trim(),
                    context.get_debug_unit().get_file(),
                    line,
                    target_data.get_bit_size(&struct_ty),
                    target_data.get_abi_alignment(&struct_ty),
                    DIFlagsConstants::PUBLIC,
                    None,
                    &elements,
                    0,
                    None,
                    &uuid::Uuid::new_v4().to_string(),
                )
                .as_type()
        }

        BasicTypeEnum::VectorType(vector_ty) => {
            let element_type: &Type = match from_type {
                Type::NativeVector { element_type, .. } => element_type.as_ref(),
                Type::Const(subtype, ..) => match subtype.as_ref() {
                    Type::NativeVector { element_type, .. } => element_type.as_ref(),
                    _ => from_type,
                },
                _ => from_type,
            };

            let inner_type: DIType<'_> =
                self::compile_as_dbg_type(context, element_type, vector_ty.get_element_type());

            let subscripts: Vec<std::ops::Range<i64>> =
                std::iter::once(0..vector_ty.get_size() as i64).collect();

            context
                .get_debug_builder()
                .create_array_type(
                    inner_type,
                    target_data.get_bit_size(&vector_ty),
                    target_data.get_abi_alignment(&vector_ty),
                    &subscripts,
                )
                .as_type()
        }
    }
}
