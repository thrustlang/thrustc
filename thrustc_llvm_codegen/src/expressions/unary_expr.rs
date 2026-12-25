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

use thrustc_ast::Ast;
use thrustc_ast::traits::AstCodeLocation;
use thrustc_code_location::Span;
use thrustc_entities::UnaryOperation;
use thrustc_token_type::TokenType;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeIsExtensions};

use crate::abort;
use crate::codegen;
use crate::context::{CodeGenLocation, LLVMCodeGenContext};
use crate::memory;
use crate::memory::SymbolAllocated;
use crate::type_cast;

use crate::traits::AstLLVMGetType;
use crate::typegeneration;

use inkwell::types::{FloatType, VectorType};
use inkwell::values::PointerValue;
use inkwell::{
    builder::Builder,
    values::{BasicValueEnum, FloatValue, IntValue, VectorValue},
};

use std::path::PathBuf;

pub fn compile<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    unary: UnaryOperation<'ctx>,
    before: bool,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let unary_type: Type = unary.1.remove_all_constant_type();

    if unary_type.is_native_vector_type() {
        return self::compile_native_vector(context, unary, cast_type);
    }

    match unary {
        (
            TokenType::PlusPlus | TokenType::MinusMinus,
            _,
            Ast::Reference {
                name, kind, span, ..
            },
        ) => self::compile_increment_decrement_ref(
            context, name, unary.0, kind, *span, before, cast_type,
        ),
        (TokenType::PlusPlus | TokenType::MinusMinus, _, expr) => {
            self::compile_increment_decrement(context, unary.0, expr, before, cast_type)
        }

        (TokenType::Bang, _, expr) => self::compile_logical_negation(context, expr, cast_type),
        (TokenType::Minus, _, expr) => self::compile_arithmetic_negation(context, expr, cast_type),
        (TokenType::Not, _, expr) => self::compile_bitwise_not(context, expr, cast_type),

        what => abort::abort_codegen(
            context,
            "Failed to compile the operation!",
            what.2.get_code_location(),
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

pub fn compile_const<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    unary: UnaryOperation<'ctx>,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    let unary_type: Type = unary.1.remove_all_constant_type();

    if unary_type.is_native_vector_type() {
        return self::compile_native_vector_constant(context, unary, cast_type);
    }

    match unary {
        (TokenType::PlusPlus | TokenType::MinusMinus, _, expr) => {
            self::compile_increment_decrement_const(context, unary.0, expr, cast_type)
        }
        (TokenType::Bang, _, expr) => {
            self::compile_logical_negation_const(context, expr, cast_type)
        }
        (TokenType::Minus, _, expr) => {
            self::compile_arithmetic_negation_const(context, expr, cast_type)
        }
        (TokenType::Not, _, expr) => {
            self::compile_arithmetic_bitwise_not_const(context, expr, cast_type)
        }

        what => abort::abort_codegen(
            context,
            "Failed to compile the operation!",
            what.2.get_code_location(),
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

fn compile_increment_decrement_ref<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    name: &str,
    operator: &TokenType,
    kind: &Type,
    span: Span,
    before: bool,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let llvm_builder: &Builder = context.get_llvm_builder();
    let symbol: SymbolAllocated = context.get_table().get_symbol(name);

    let atomic_config: Option<thrustc_llvm_codegen_atomic::modificators::LLVMAtomicModificators> =
        symbol.determinate_atomic_configuration();

    if let Some(config) = atomic_config {
        context.push_atomic_modificators(config);
    }

    let kind: Type = kind.remove_all_constant_type();

    match &kind {
        kind if kind.is_integer_type() => {
            let old_value: IntValue = symbol.load(context).into_int_value();
            let modifier: IntValue = old_value.get_type().const_int(1, false);
            let is_signed: bool = kind.is_signed_integer_type();

            let disable_safe_math: bool = context.get_file_options().disable_safe_math()
                || context.is_current_function_no_safe_math();

            let result: BasicValueEnum = match operator {
                TokenType::PlusPlus if is_signed && !disable_safe_math => llvm_builder
                    .build_int_nsw_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::PlusPlus if !is_signed && !disable_safe_math => llvm_builder
                    .build_int_nuw_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                TokenType::PlusPlus if !disable_safe_math => llvm_builder
                    .build_int_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                TokenType::MinusMinus if is_signed && !disable_safe_math => llvm_builder
                    .build_int_nsw_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::MinusMinus if !is_signed && !disable_safe_math => llvm_builder
                    .build_int_nuw_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::MinusMinus if disable_safe_math => llvm_builder
                    .build_int_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                _ => abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                ),
            };

            symbol.store(context, result);

            let result: BasicValueEnum = if before { result } else { old_value.into() };

            let result: BasicValueEnum =
                type_cast::try_smart_cast(context, cast_type, kind, result, span);

            if atomic_config.is_some() {
                context.pop_atomic_modificators();
            }

            result
        }
        _ => {
            let old_value: FloatValue = symbol.load(context).into_float_value();
            let modifier: FloatValue = typegeneration::generate_type(context, &kind)
                .into_float_type()
                .const_float(1.0);

            let result: BasicValueEnum = match operator {
                TokenType::PlusPlus => llvm_builder
                    .build_float_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::MinusMinus => llvm_builder
                    .build_float_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                _ => abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                ),
            };

            symbol.store(context, result);

            let result: BasicValueEnum = if before { result } else { old_value.into() };

            let result: BasicValueEnum =
                type_cast::try_smart_cast(context, cast_type, &kind, result, span);

            if atomic_config.is_some() {
                context.pop_atomic_modificators();
            }

            result
        }
    }
}

fn compile_increment_decrement<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    operator: &TokenType,
    expression: &'ctx Ast,
    before: bool,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let llvm_builder: &Builder = context.get_llvm_builder();

    let value: BasicValueEnum = codegen::compile_as_value(context, expression, cast_type);
    let kind: Type = expression.get_type_for_llvm().remove_all_constant_type();

    let span: Span = expression.get_code_location();

    match &kind {
        kind if kind.is_integer_type() => {
            let old_value: IntValue = value.into_int_value();
            let modifier: IntValue = old_value.get_type().const_int(1, false);
            let is_signed: bool = kind.is_signed_integer_type();

            let disable_safe_math: bool = context.get_file_options().disable_safe_math()
                || context.is_current_function_no_safe_math();

            let result: BasicValueEnum = match operator {
                TokenType::PlusPlus if is_signed && !disable_safe_math => llvm_builder
                    .build_int_nsw_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::PlusPlus if !is_signed && !disable_safe_math => llvm_builder
                    .build_int_nuw_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::PlusPlus if disable_safe_math => llvm_builder
                    .build_int_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                TokenType::MinusMinus if is_signed && !disable_safe_math => llvm_builder
                    .build_int_nsw_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::MinusMinus if !is_signed && !disable_safe_math => llvm_builder
                    .build_int_nuw_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),
                TokenType::MinusMinus if disable_safe_math => llvm_builder
                    .build_int_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                _ => abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                ),
            };

            context.add_codegen_location(CodeGenLocation::LValue);

            let address: BasicValueEnum = match expression {
                Ast::Deref { value, .. } => {
                    let inner: BasicValueEnum =
                        codegen::compile_as_value(context, value, cast_type);

                    if inner.is_pointer_value() {
                        inner
                    } else {
                        codegen::compile_as_ptr_value(context, value, cast_type)
                    }
                }

                _ => codegen::compile_as_ptr_value(context, expression, cast_type),
            };

            context.pop_current_codegen_location();

            if address.is_pointer_value() {
                memory::store(
                    context,
                    address.into_pointer_value(),
                    result,
                    span,
                );
            } else {
                abort::abort_codegen(
                    context,
                    "Failed to store the increment/decrement result!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                );
            }

            let emitted: BasicValueEnum = if before {
                result
            } else {
                old_value.into()
            };

            type_cast::try_smart_cast(context, cast_type, kind, emitted, span)
        }
        _ => {
            let old_value: FloatValue = value.into_float_value();
            let modifier: FloatValue = old_value.get_type().const_float(1.0);

            let result: BasicValueEnum = match operator {
                TokenType::PlusPlus => llvm_builder
                    .build_float_add(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                TokenType::MinusMinus => llvm_builder
                    .build_float_sub(old_value, modifier, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    })
                    .into(),

                _ => abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                ),
            };

            context.add_codegen_location(CodeGenLocation::LValue);

            let address: BasicValueEnum = match expression {
                Ast::Deref { value, .. } => {
                    let inner: BasicValueEnum =
                        codegen::compile_as_value(context, value, cast_type);

                    if inner.is_pointer_value() {
                        inner
                    } else {
                        codegen::compile_as_ptr_value(context, value, cast_type)
                    }
                }

                _ => codegen::compile_as_ptr_value(context, expression, cast_type),
            };

            context.pop_current_codegen_location();

            if address.is_pointer_value() {
                memory::store(
                    context,
                    address.into_pointer_value(),
                    result,
                    span,
                );
            } else {
                abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                );
            }

            let emitted: BasicValueEnum = if before {
                result
            } else {
                old_value.into()
            };

            type_cast::try_smart_cast(context, cast_type, &kind, emitted, span)
        }
    }
}

fn compile_logical_negation<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let llvm_builder: &Builder = context.get_llvm_builder();

    let kind: Type = expr.get_type_for_llvm().remove_all_constant_type();

    let value: BasicValueEnum = codegen::compile_as_value(context, expr, cast_type);

    let span: Span = expr.get_code_location();

    match &kind {
        kind if kind.is_bool_type() => {
            let int_value: IntValue = value.into_int_value();

            let new_value: IntValue = llvm_builder.build_not(int_value, "").unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            });

            type_cast::try_smart_cast(context, cast_type, kind, new_value.into(), span)
        }

        kind if kind.is_ptr_type() => {
            let ptr_value: PointerValue<'_> = value.into_pointer_value();

            let new_value: IntValue<'_> =
                llvm_builder
                    .build_is_null(ptr_value, "")
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            context,
                            "Failed to compile the operation!",
                            span,
                            PathBuf::from(file!()),
                            line!(),
                        )
                    });

            type_cast::try_smart_cast(context, cast_type, kind, new_value.into(), span)
        }

        _ => abort::abort_codegen(
            context,
            "Failed to compile the operation!",
            span,
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

fn compile_arithmetic_negation<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let llvm_builder: &Builder = context.get_llvm_builder();

    let value: BasicValueEnum = codegen::compile_as_value(context, expr, cast_type);
    let kind: Type = expr.get_type_for_llvm().remove_all_constant_type();

    let span: Span = expr.get_code_location();

    match &kind {
        kind if kind.is_integer_type() => {
            let int: IntValue = value.into_int_value();

            let result: IntValue<'_> = llvm_builder.build_int_neg(int, "").unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            });

            type_cast::try_smart_cast(context, cast_type, kind, result.into(), span)
        }

        _ => {
            let float: FloatValue = value.into_float_value();

            let result: FloatValue<'_> =
                llvm_builder.build_float_neg(float, "").unwrap_or_else(|_| {
                    abort::abort_codegen(
                        context,
                        "Failed to compile the operation!",
                        span,
                        PathBuf::from(file!()),
                        line!(),
                    )
                });

            type_cast::try_smart_cast(context, cast_type, &kind, result.into(), span)
        }
    }
}

fn compile_bitwise_not<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let llvm_builder: &Builder = context.get_llvm_builder();

    let value: BasicValueEnum = codegen::compile_as_value(context, expr, cast_type);
    let kind: Type = expr.get_type_for_llvm().remove_all_constant_type();

    let span: Span = expr.get_code_location();

    match &kind {
        kind if kind.is_integer_type() => {
            let int: IntValue = value.into_int_value();

            let result: IntValue = llvm_builder.build_not(int, "").unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            });

            type_cast::try_smart_cast(context, cast_type, kind, result.into(), span)
        }

        _ => {
            let ptr: PointerValue = value.into_pointer_value();

            let result: PointerValue<'_> = llvm_builder.build_not(ptr, "").unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            });

            type_cast::try_smart_cast(context, cast_type, &kind, result.into(), span)
        }
    }
}

fn compile_increment_decrement_const<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    operator: &TokenType,
    expression: &'ctx Ast,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    let value: BasicValueEnum = codegen::compile_constant_as_value(context, expression, cast_type);

    let kind: Type = expression.get_type_for_llvm().remove_all_constant_type();
    let span: Span = expression.get_code_location();

    match &kind {
        kind if kind.is_integer_type() => {
            let int: IntValue = value.into_int_value();

            let modifier: IntValue = int.get_type().const_int(1, false);

            match operator {
                TokenType::PlusPlus => int.const_add(modifier).into(),
                TokenType::MinusMinus => int.const_sub(modifier).into(),

                _ => abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                ),
            }
        }
        _ => {
            let float: FloatValue = value.into_float_value();

            match operator {
                TokenType::PlusPlus => {
                    if let Some(constant_float) = float.get_constant() {
                        let value: f64 = constant_float.0;
                        let new_value: f64 = value + 1.0;

                        return float.get_type().const_float(new_value).into();
                    }

                    float.into()
                }

                TokenType::MinusMinus => {
                    if let Some(constant_float) = float.get_constant() {
                        let value: f64 = constant_float.0;
                        let new_value: f64 = value - 1.0;

                        return float.get_type().const_float(new_value).into();
                    }

                    float.into()
                }

                _ => abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                ),
            }
        }
    }
}

fn compile_logical_negation_const<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    let value: BasicValueEnum = codegen::compile_constant_as_value(context, expr, cast_type);

    let kind: Type = expr.get_type_for_llvm().remove_all_constant_type();
    let span: Span = expr.get_code_location();

    match &kind {
        kind if kind.is_bool_type() => {
            let int_value: IntValue = value.into_int_value();

            int_value.const_not().into()
        }

        _ => abort::abort_codegen(
            context,
            "Failed to compile the operation!",
            span,
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

fn compile_arithmetic_negation_const<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    let value: BasicValueEnum = codegen::compile_constant_as_value(context, expr, cast_type);
    let kind: Type = expr.get_type_for_llvm().remove_all_constant_type();

    match &kind {
        kind if kind.is_integer_type() => value.into_int_value().const_neg().into(),
        _ => {
            let float_value: FloatValue = value.into_float_value();
            let float_type: FloatType = float_value.get_type();

            if let Some((value, ..)) = float_value.get_constant() {
                float_type.const_float(-value).into()
            } else {
                abort::abort_codegen(
                    context,
                    "Failed to compile the operation!",
                    expr.get_code_location(),
                    PathBuf::from(file!()),
                    line!(),
                )
            }
        }
    }
}

fn compile_arithmetic_bitwise_not_const<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    let value: BasicValueEnum = codegen::compile_constant_as_value(context, expr, cast_type);
    let kind: Type = expr.get_type_for_llvm().remove_all_constant_type();

    match &kind {
        kind if kind.is_integer_type() => value.into_int_value().const_not().into(),

        _ => abort::abort_codegen(
            context,
            "Failed to compile the operation!",
            expr.get_code_location(),
            PathBuf::from(file!()),
            line!(),
        ),
    }
}

fn compile_native_vector<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    unary: UnaryOperation<'ctx>,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let operator: &TokenType = unary.0;
    let kind: &Type = unary.1;
    let node: &Ast = unary.2;
    let span: Span = node.get_code_location();

    let value: BasicValueEnum = codegen::compile_as_value(context, node, None);
    let vector: VectorValue = value.into_vector_value();

    let Some((element_type, _)) = kind.get_native_vector_parts() else {
        abort::abort_codegen(
            context,
            "Expected native vector type for native vector unary operation.",
            span,
            PathBuf::from(file!()),
            line!(),
        );
    };

    let result: BasicValueEnum = match operator {
        TokenType::Minus if element_type.is_float_type() => context
            .get_llvm_builder()
            .build_float_neg(vector, "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to negate a native vector.",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            })
            .into(),

        TokenType::Minus => context
            .get_llvm_builder()
            .build_int_neg(vector, "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to negate a native vector.",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            })
            .into(),

        TokenType::Not | TokenType::Bang => context
            .get_llvm_builder()
            .build_not(vector, "")
            .unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to apply logical not to a native vector.",
                    span,
                    PathBuf::from(file!()),
                    line!(),
                )
            })
            .into(),

        _ => abort::abort_codegen(
            context,
            "Failed to compile a native vector unary operation.",
            span,
            PathBuf::from(file!()),
            line!(),
        ),
    };

    type_cast::try_smart_cast(context, cast_type, kind, result, span)
}

fn compile_native_vector_constant<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    unary: UnaryOperation<'ctx>,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    let operator: &TokenType = unary.0;
    let kind: &Type = unary.1;
    let node: &Ast = unary.2;
    let span: Span = node.get_code_location();

    let value: BasicValueEnum = codegen::compile_constant_as_value(context, node, kind);
    let vector: VectorValue = value.into_vector_value();

    let Some((element_type, element_count)) = kind.get_native_vector_parts() else {
        abort::abort_codegen(
            context,
            "Expected native vector type for constant native vector unary operation.",
            span,
            PathBuf::from(file!()),
            line!(),
        );
    };

    let mut values: Vec<BasicValueEnum> = Vec::with_capacity(element_count as usize);

    for index in 0..element_count {
        let index: IntValue = context
            .get_llvm_context()
            .i32_type()
            .const_int(u64::from(index), false);

        let lane: BasicValueEnum = vector.const_extract_element(index);

        let result: BasicValueEnum = match operator {
            TokenType::Minus if element_type.is_float_type() => {
                let float: FloatValue = lane.into_float_value();

                let (value, ..) = float.get_constant().unwrap_or_else(|| {
                    abort::abort_codegen(
                        context,
                        "Expected a constant float native vector lane.",
                        span,
                        PathBuf::from(file!()),
                        line!(),
                    )
                });

                float.get_type().const_float(-value).into()
            }

            TokenType::Minus => lane.into_int_value().const_neg().into(),
            TokenType::Not | TokenType::Bang => lane.into_int_value().const_not().into(),

            _ => abort::abort_codegen(
                context,
                "Failed to compile a constant native vector unary operation.",
                span,
                PathBuf::from(file!()),
                line!(),
            ),
        };

        values.push(result);
    }

    let result: BasicValueEnum = VectorType::const_vector(&values).into();

    type_cast::try_smart_cast(context, Some(cast_type), kind, result, span)
}
