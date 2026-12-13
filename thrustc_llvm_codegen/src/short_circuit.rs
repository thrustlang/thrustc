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

use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::values::BasicValueEnum;
use inkwell::values::FunctionValue;
use inkwell::values::IntValue;

use thrustc_code_location::Span;
use thrustc_entities::BinaryOperation;

use crate::abort;
use crate::block;
use crate::codegen;
use crate::context::LLVMCodeGenContext;
use crate::traits::LLVMFunctionExtensions;

pub fn compile_logical_short_circuit<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    binary: BinaryOperation<'ctx>,
    short_on_true: bool,
) -> BasicValueEnum<'ctx> {
    let (left, _operator, right, span): (_, _, _, Span) = binary;

    let llvm_builder: &Builder<'ctx> = context.get_llvm_builder();

    let llvm_function: FunctionValue<'ctx> = context.get_current_function(span).get_value();

    let rhs_block: BasicBlock<'ctx> = block::append_block(context, llvm_function);
    let merge_block: BasicBlock<'ctx> = block::append_block(context, llvm_function);

    let left_value: BasicValueEnum<'ctx> = codegen::compile_as_value(context, left, None);

    let left_block: BasicBlock<'ctx> = llvm_builder.get_insert_block().unwrap_or_else(|| {
        abort::abort_codegen(
            context,
            "Failed to get the short circuit left block!",
            span,
            std::path::PathBuf::from(file!()),
            line!(),
        )
    });

    let left_condition: IntValue<'ctx> = left_value.into_int_value();

    let (true_target, false_target): (BasicBlock<'ctx>, BasicBlock<'ctx>) = if short_on_true {
        (merge_block, rhs_block)
    } else {
        (rhs_block, merge_block)
    };

    llvm_builder
        .build_conditional_branch(left_condition, true_target, false_target)
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to compile the short circuit left branch!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    llvm_builder.position_at_end(rhs_block);

    let right_value: BasicValueEnum<'ctx> = codegen::compile_as_value(context, right, None);

    let right_block: BasicBlock<'ctx> = llvm_builder.get_insert_block().unwrap_or_else(|| {
        abort::abort_codegen(
            context,
            "Failed to get the short circuit right block!",
            span,
            std::path::PathBuf::from(file!()),
            line!(),
        )
    });

    let right_condition: IntValue<'ctx> = right_value.into_int_value();

    llvm_builder
        .build_unconditional_branch(merge_block)
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to compile the short circuit right branch!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    llvm_builder.position_at_end(merge_block);

    let phi: inkwell::values::PhiValue<'ctx> = llvm_builder
        .build_phi(context.get_llvm_context().bool_type(), "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to compile the short circuit merge!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });

    phi.add_incoming(&[
        (&left_condition, left_block),
        (&right_condition, right_block),
    ]);

    phi.as_basic_value()
}
