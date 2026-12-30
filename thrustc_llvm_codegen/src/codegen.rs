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

#![allow(clippy::collapsible_if)]
#![allow(clippy::collapsible_match)]

use inkwell::AddressSpace;
use inkwell::basic_block::BasicBlock;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::types::{ArrayType, BasicTypeEnum, StructType};
use inkwell::values::{GlobalValue, PointerValue, StructValue};
use inkwell::{builder::Builder, values::BasicValueEnum};
use thrustc_ast::ast_metadata::{ConstantMetadata, LocalMetadata, ReferenceType, StaticMetadata};
use thrustc_attributes::ThrustAttributes;
use thrustc_code_location::Span;
use thrustc_entities::{GlobalConstant, GlobalStatic, LocalConstant, LocalStatic, LocalVariable};
use thrustc_llvm_attribute_architecture::LLVMArchitectureAttribute;
use thrustc_llvm_attributes::LLVMAttributes;
use thrustc_llvm_target_triple::LLVMTargetTriple;
use thrustc_token_type::TokenType;

use crate::compiler_builtins::LLVMBuiltin;
use crate::context::{CodeGenLocation, LLVMCodeGenContext};
use crate::expressions::unary_expr;
use crate::memory::SymbolAllocated;
use crate::metadata::LLVMMetadata;
use crate::pointer_anchor::PointerAnchor;
use crate::rt_dealloc;
use crate::rt_dealloc::RTPendingRelease;
use crate::short_circuit;
use crate::statements::{conditional, forloop, infloop, whileloop};
use crate::toplevel::{asm_function, function, intrinsic};
use crate::traits::{AstLLVMGetType, LLVMFunctionExtensions};
use crate::types::LLVMFunction;
use crate::{
    abort, block, codegen, compiler_builtins, expressions, memory, stack_memory, static_memory,
    type_cast, typegeneration,
};
use crate::{rt, rt_arc};
use thrustc_llvm_codegen_atomic::modificators::LLVMAtomicModificators;

use thrustc_ast::Ast;
use thrustc_ast::traits::AstCodeLocation;
use thrustc_ast::traits::AstMemoryExtensions;
use thrustc_ast::traits::AstStandardExtensions;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{
    ConstantTypeExtensions, DereferenceExtensions, TypeIsExtensions, TypePointerExtensions,
    TypeStructExtensions,
};

#[derive(Debug)]
pub struct LLVMCodegen<'a, 'ctx> {
    context: &'a mut LLVMCodeGenContext<'a, 'ctx>,
    ast: &'ctx [Ast<'ctx>],
}

impl<'a, 'ctx> LLVMCodegen<'a, 'ctx> {
    pub fn codegen(context: &'a mut LLVMCodeGenContext<'a, 'ctx>, ast: &'ctx [Ast<'ctx>]) {
        Self { context, ast }.compile();
    }
}

impl<'a, 'ctx> LLVMCodegen<'a, 'ctx> {
    fn compile(&mut self) {
        self.init_top_entities();

        self::compile_entry_point_constructors(self.get_mut_context());
        self::compile_entry_point_desctructors(self.get_mut_context());

        {
            for node in self.ast.iter() {
                self.codegen_top(node);
            }
        }

        {
            if let Some(dbg_context) = self.get_context().get_debug_context() {
                dbg_context.finalize()
            }

            LLVMMetadata::setup_platform_specific_metadata(self.get_context());
        }

        {
            let context: &LLVMCodeGenContext = self.get_context();
            let target_triple: &inkwell::targets::TargetTriple = context.get_target_triple();
            let target_triple_string: &std::ffi::CStr = target_triple.as_str();
            let target_triple_lossy: std::borrow::Cow<'_, str> =
                target_triple_string.to_string_lossy();
            let target_triple_formatted: String = target_triple_lossy.into_owned();
            let llvm_target_triple: LLVMTargetTriple =
                LLVMTargetTriple::new(target_triple_formatted);
            let module: &Module = context.get_llvm_module();

            LLVMArchitectureAttribute::apply(module, &llvm_target_triple);
        }
    }
}

impl<'a, 'ctx> LLVMCodegen<'a, 'ctx> {
    fn init_top_entities(&mut self) {
        {
            for node in self.ast.iter() {
                match node {
                    Ast::CompilerIntrinsic { .. } => {
                        intrinsic::compile(
                            self.context,
                            thrustc_entities::compiler_intrinsic_from_ast(node),
                        );
                    }
                    Ast::AssemblerFunction { .. } => asm_function::compile(
                        self.context,
                        thrustc_entities::assembler_function_from_ast(node),
                    ),
                    Ast::Function { .. } => function::compile_top(
                        self.context,
                        thrustc_entities::function_from_ast(node),
                    ),
                    Ast::Const { .. } => {
                        self.get_mut_context()
                            .get_mut_expressions_optimizations()
                            .setup_all_constant_optimizations();

                        let constant: GlobalConstant =
                            thrustc_entities::global_constant_from_ast(node);

                        let name: &str = constant.0;
                        let ascii_name: &str = &constant.1.replace("\0", "");
                        let ty: &Type = constant.2;
                        let value: &Ast = constant.3;
                        let value_ty: &Type = value.get_type_for_llvm();
                        let attributes: LLVMAttributes =
                            thrustc_llvm_attributes::into_llvm_attributes(constant.4);
                        let metadata: ConstantMetadata = constant.5;
                        let span: Span = constant.6;

                        let llvm_type: BasicTypeEnum =
                            typegeneration::generate_type(self.get_mut_context(), ty);

                        let value: BasicValueEnum =
                            codegen::compile_constant_as_value(self.get_mut_context(), value, ty);

                        let value: BasicValueEnum = type_cast::try_smart_constant_cast(
                            self.get_mut_context(),
                            ty,
                            value_ty,
                            value,
                        );

                        let ptr: PointerValue = static_memory::allocate_global_constant(
                            self.get_mut_context(),
                            ascii_name,
                            ty,
                            llvm_type,
                            value,
                            attributes,
                            metadata,
                            span,
                        );

                        let symbol: SymbolAllocated = SymbolAllocated::new_constant(
                            ptr.into(),
                            ty,
                            value,
                            metadata.get_llvm_metadata(),
                            span,
                        );

                        self.context.add_global_constant(name, symbol);

                        self.context
                            .get_mut_expressions_optimizations()
                            .denegate_all_expression_optimizations();
                    }
                    Ast::Static { .. } => {
                        self.context
                            .get_mut_expressions_optimizations()
                            .denegate_all_expression_optimizations();

                        let static_: GlobalStatic = thrustc_entities::global_static_from_ast(node);

                        let name: &str = static_.0;
                        let ascii_name: &str = &static_.1.replace("\0", "");

                        let ty: &Type = static_.2;
                        let value: Option<&Ast> = static_.3;

                        let attributes: LLVMAttributes =
                            thrustc_llvm_attributes::into_llvm_attributes(static_.4);
                        let metadata: StaticMetadata = static_.5;
                        let span: Span = static_.6;

                        if let Some(value) = value {
                            let value_type: &Type = value.get_type_for_llvm();
                            let llvm_type: inkwell::types::BasicTypeEnum =
                                typegeneration::generate_type(self.get_mut_context(), ty);

                            let llvm_value: BasicValueEnum = codegen::compile_constant_as_value(
                                self.get_mut_context(),
                                value,
                                ty,
                            );

                            let value: BasicValueEnum = type_cast::try_smart_constant_cast(
                                self.get_mut_context(),
                                ty,
                                value_type,
                                llvm_value,
                            );

                            let ptr: PointerValue = static_memory::allocate_global_static(
                                self.get_mut_context(),
                                ascii_name,
                                ty,
                                llvm_type,
                                Some(value),
                                attributes,
                                metadata,
                                span,
                            );

                            let symbol: SymbolAllocated = SymbolAllocated::new_static(
                                ptr.into(),
                                ty,
                                Some(value),
                                metadata.get_llvm_metadata(),
                                span,
                            );

                            self.context.add_global_static(name, symbol);
                        } else {
                            let llvm_type: inkwell::types::BasicTypeEnum =
                                typegeneration::generate_type(self.get_mut_context(), ty);

                            let ptr: PointerValue = static_memory::allocate_global_static(
                                self.get_mut_context(),
                                ascii_name,
                                ty,
                                llvm_type,
                                None,
                                attributes,
                                metadata,
                                span,
                            );

                            let symbol: SymbolAllocated = SymbolAllocated::new_static(
                                ptr.into(),
                                ty,
                                None,
                                metadata.get_llvm_metadata(),
                                span,
                            );

                            self.context.add_global_static(name, symbol);
                        }
                    }

                    Ast::CString { .. }
                    | Ast::CNString { .. }
                    | Ast::Char { .. }
                    | Ast::Boolean { .. }
                    | Ast::Integer { .. }
                    | Ast::Float { .. }
                    | Ast::NullPtr { .. }
                    | Ast::GlobalAssembler { .. }
                    | Ast::FixedArray { .. }
                    | Ast::NativeVector { .. }
                    | Ast::Array { .. }
                    | Ast::Index { .. }
                    | Ast::Embedded { .. }
                    | Ast::Struct { .. }
                    | Ast::Constructor { .. }
                    | Ast::Property { .. }
                    | Ast::If { .. }
                    | Ast::Elif { .. }
                    | Ast::Else { .. }
                    | Ast::CompileTimeIf { .. }
                    | Ast::For { .. }
                    | Ast::While { .. }
                    | Ast::Loop { .. }
                    | Ast::Continue { .. }
                    | Ast::Break { .. }
                    | Ast::ContinueAll { .. }
                    | Ast::BreakAll { .. }
                    | Ast::Block { .. }
                    | Ast::Defer { .. }
                    | Ast::CustomType { .. }
                    | Ast::Enum { .. }
                    | Ast::EnumValue { .. }
                    | Ast::CompilerIntrinsicParameter { .. }
                    | Ast::AssemblerFunctionParameter { .. }
                    | Ast::FunctionParameter { .. }
                    | Ast::Return { .. }
                    | Ast::Var { .. }
                    | Ast::Reference { .. }
                    | Ast::Mutation { .. }
                    | Ast::Address { .. }
                    | Ast::Write { .. }
                    | Ast::Load { .. }
                    | Ast::Deref { .. }
                    | Ast::As { .. }
                    | Ast::GetLocation { .. }
                    | Ast::ModuleExpression { .. }
                    | Ast::Call { .. }
                    | Ast::IndirectCall { .. }
                    | Ast::AsmValue { .. }
                    | Ast::BinaryOp { .. }
                    | Ast::UnaryOp { .. }
                    | Ast::Group { .. }
                    | Ast::Builtin { .. }
                    | Ast::Import { .. }
                    | Ast::ImportC { .. }
                    | Ast::Unreachable { .. }
                    | Ast::Invalid { .. } => {}
                }
            }
        }
    }
}

impl<'a, 'ctx> LLVMCodegen<'a, 'ctx> {
    fn codegen_top(&mut self, node: &'ctx Ast) {
        self.codegen_declaration(node);
    }

    fn codegen_declaration(&mut self, node: &'ctx Ast) {
        match node {
            Ast::Function { body: Some(_), .. } => {
                function::compile_body(self, thrustc_entities::function_from_ast(node));
            }
            Ast::GlobalAssembler { asm, .. } => {
                self.context.get_llvm_module().set_inline_assembly(asm);
            }

            Ast::Function { body: None, .. } => {}
            Ast::CompilerIntrinsic { .. }
            | Ast::AssemblerFunction { .. }
            | Ast::Const { .. }
            | Ast::Static { .. }
            | Ast::CString { .. }
            | Ast::CNString { .. }
            | Ast::Char { .. }
            | Ast::Boolean { .. }
            | Ast::Integer { .. }
            | Ast::Float { .. }
            | Ast::NullPtr { .. }
            | Ast::FixedArray { .. }
            | Ast::NativeVector { .. }
            | Ast::Array { .. }
            | Ast::Index { .. }
            | Ast::Embedded { .. }
            | Ast::Struct { .. }
            | Ast::Constructor { .. }
            | Ast::Property { .. }
            | Ast::If { .. }
            | Ast::Elif { .. }
            | Ast::Else { .. }
            | Ast::CompileTimeIf { .. }
            | Ast::For { .. }
            | Ast::While { .. }
            | Ast::Loop { .. }
            | Ast::Continue { .. }
            | Ast::Break { .. }
            | Ast::ContinueAll { .. }
            | Ast::BreakAll { .. }
            | Ast::Block { .. }
            | Ast::Defer { .. }
            | Ast::CustomType { .. }
            | Ast::Enum { .. }
            | Ast::EnumValue { .. }
            | Ast::CompilerIntrinsicParameter { .. }
            | Ast::AssemblerFunctionParameter { .. }
            | Ast::FunctionParameter { .. }
            | Ast::Return { .. }
            | Ast::Var { .. }
            | Ast::Reference { .. }
            | Ast::Mutation { .. }
            | Ast::Address { .. }
            | Ast::Write { .. }
            | Ast::Load { .. }
            | Ast::Deref { .. }
            | Ast::As { .. }
            | Ast::GetLocation { .. }
            | Ast::ModuleExpression { .. }
            | Ast::Call { .. }
            | Ast::IndirectCall { .. }
            | Ast::AsmValue { .. }
            | Ast::BinaryOp { .. }
            | Ast::UnaryOp { .. }
            | Ast::Group { .. }
            | Ast::Builtin { .. }
            | Ast::Import { .. }
            | Ast::ImportC { .. }
            | Ast::Unreachable { .. }
            | Ast::Invalid { .. } => {}
        }
    }
}

impl<'a, 'ctx> LLVMCodegen<'a, 'ctx> {
    pub fn codegen_block(&mut self, node: &'ctx Ast) {
        match node {
            Ast::Block {
                nodes,
                post,
                post_positions,
                span,
                ..
            } => {
                self.get_mut_context().add_dbg_block_data(*span);

                self.context.begin_scope();

                let stack_depth: usize = self.context.pending_defer_scope_depth();

                let mut post_index: usize = 0;

                self.context.push_rt_scope();

                {
                    let nodes_size: usize = nodes.len();

                    for (idx, node) in nodes.iter().enumerate() {
                        while let Some(defer) = post.get(post_index) {
                            let activates_here: bool = post_positions
                                .get(post_index)
                                .is_some_and(|position| (*position as usize) <= idx);

                            if !activates_here {
                                break;
                            }

                            self.context.push_pending_defer_node(defer);

                            post_index = post_index.saturating_add(1);
                        }

                        let is_final_node: bool = idx == nodes_size.saturating_sub(1);

                        let is_terminator_node: bool = node.is_unreacheable_keyword()
                            || node.is_break_keyword()
                            || node.is_breakall_keyword()
                            || node.is_continue_keyword()
                            || node.is_continueall_keyword();

                        if is_final_node {
                            if node.is_terminator_keyword() {
                                self.codegen_block(node);
                            } else if is_terminator_node {
                                self.codegen_block_defers_from(stack_depth);

                                self.codegen_block(node);
                            } else {
                                self.codegen_block(node);

                                // A final nested block can already end with a return.
                                // Emitting defers here would add instructions after the terminator.
                                let current_block: Option<BasicBlock> =
                                    self.get_mut_context().get_llvm_builder().get_insert_block();

                                if current_block
                                    .is_some_and(|block| block.get_terminator().is_none())
                                {
                                    while post_index < post.len() {
                                        self.context.push_pending_defer_node(&post[post_index]);

                                        post_index = post_index.saturating_add(1);
                                    }

                                    self.codegen_block_defers_from(stack_depth);
                                }
                            }

                            continue;
                        }

                        self.codegen_block(node);
                    }

                    if nodes.is_empty() {
                        while post_index < post.len() {
                            self.context.push_pending_defer_node(&post[post_index]);
                            post_index = post_index.saturating_add(1);
                        }

                        self.codegen_block_defers_from(stack_depth);
                    }
                }

                // Clean the pending defer scope
                while self.context.pending_defer_scope_depth() > stack_depth {
                    self.context.pop_pending_defer_scope();
                }

                while self.context.rt_scope_depth() > stack_depth {
                    self.context.pop_rt_scope();
                }

                self.context.end_scope();

                block::move_terminator_to_end(self.get_mut_context(), *span);
            }

            node => {
                self.get_mut_context()
                    .mark_dbg_location(node.get_code_location());

                if matches!(node, Ast::Defer { .. }) {
                    self.context.push_pending_defer_node(node);
                    return;
                }

                self.codegen_post_executation(node);
            }
        }
    }

    fn codegen_block_defers_from(&mut self, stack_depth: usize) {
        loop {
            let depth: usize = self.context.pending_defer_scope_depth();

            if depth <= stack_depth {
                break;
            }

            let pending_scopes: Vec<&[Ast<'ctx>]> =
                self.context.get_pending_defer_scopes().to_vec();

            let scope: &[Ast<'ctx>] = pending_scopes[depth.saturating_sub(1)];

            for postnode in scope.iter().rev() {
                self.codegen_post_executation(postnode);
            }

            self.context.pop_pending_defer_scope();
        }

        rt_dealloc::release_from(self.get_mut_context(), stack_depth);
    }

    fn codegen_post_executation(&mut self, node: &'ctx Ast) {
        match node {
            Ast::Defer { node, .. } => {
                self.codegen_block(node);
            }

            node => self.codegen_conditionals(node),
        }
    }

    fn codegen_conditionals(&mut self, node: &'ctx Ast) {
        match node {
            Ast::If { .. } => conditional::compile(self, node),
            node => self.codegen_loops(node),
        }
    }

    fn codegen_loops(&mut self, node: &'ctx Ast) {
        match node {
            // Loops
            Ast::While { .. } => whileloop::compile(self, node),
            Ast::Loop { .. } => infloop::compile(self, node),
            Ast::For { .. } => forloop::compile(self, node),

            // Control Flow
            Ast::Break { span, .. } => {
                self.get_mut_context().mark_dbg_location(*span);

                let loop_rt_depth: usize = self.context.get_loop_ctx().get_last_rt_depth();

                rt_dealloc::release_expand_from(self.get_mut_context(), loop_rt_depth);

                let llvm_builder: &Builder = self.context.get_llvm_builder();
                let break_block: BasicBlock = self.context.get_loop_ctx().get_last_break_branch();

                llvm_builder
                    .build_unconditional_branch(break_block)
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            self.context,
                            "Failed to compile 'break' loop control flow!",
                            *span,
                            std::path::PathBuf::from(file!()),
                            line!(),
                        )
                    });
            }
            Ast::BreakAll { span, .. } => {
                self.get_mut_context().mark_dbg_location(*span);

                let outer_rt_depth: usize = self.context.get_loop_ctx().get_first_rt_depth();

                rt_dealloc::release_expand_from(self.get_mut_context(), outer_rt_depth);

                let llvm_builder: &Builder = self.context.get_llvm_builder();
                let breakall_block: BasicBlock = self.context.get_loop_ctx().get_breakall_branch();

                llvm_builder
                    .build_unconditional_branch(breakall_block)
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            self.context,
                            "Failed to compile 'breakall' loop control flow!",
                            *span,
                            std::path::PathBuf::from(file!()),
                            line!(),
                        )
                    });
            }
            Ast::Continue { span, .. } => {
                self.get_mut_context().mark_dbg_location(*span);

                let loop_rt_depth: usize = self.context.get_loop_ctx().get_last_rt_depth();

                rt_dealloc::release_expand_from(self.get_mut_context(), loop_rt_depth);

                let llvm_builder: &Builder = self.context.get_llvm_builder();
                let continue_block: BasicBlock =
                    self.context.get_loop_ctx().get_last_continue_branch();

                llvm_builder
                    .build_unconditional_branch(continue_block)
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            self.context,
                            "Failed to compile 'continue' loop control flow!",
                            *span,
                            std::path::PathBuf::from(file!()),
                            line!(),
                        )
                    });
            }
            Ast::ContinueAll { span, .. } => {
                self.get_mut_context().mark_dbg_location(*span);

                let outer_rt_depth: usize = self.context.get_loop_ctx().get_first_rt_depth();

                rt_dealloc::release_expand_from(self.get_mut_context(), outer_rt_depth);

                let llvm_builder: &Builder = self.context.get_llvm_builder();
                let continueall_block: BasicBlock =
                    self.context.get_loop_ctx().get_continueall_branch();

                llvm_builder
                    .build_unconditional_branch(continueall_block)
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            self.context,
                            "Failed to compile 'continueall' loop control flow!",
                            *span,
                            std::path::PathBuf::from(file!()),
                            line!(),
                        )
                    });
            }

            node => self.codegen_variables(node),
        }
    }

    pub fn codegen_variables(&mut self, node: &'ctx Ast) {
        match node {
            Ast::Var { metadata, .. } => {
                self.context
                    .get_mut_expressions_optimizations()
                    .denegate_all_expression_optimizations();

                if metadata.is_unitialized() {
                    let var: LocalVariable = thrustc_entities::local_variable_from_ast(node);

                    let name: &str = var.0;
                    let ascii_name: &str = &var.1.replace("\0", "");

                    let kind: &Type = var.2;

                    let is_arc_strong_struct_type: bool =
                        rt_arc::is_arc_strong_struct_type(self.context, kind);
                    let is_arc_weak_struct_type: bool =
                        rt_arc::is_arc_weak_struct_type(self.context, kind);

                    let attributes: &ThrustAttributes = var.4;
                    let metadata: LocalMetadata = var.5;
                    let span: Span = var.6;

                    let llvm_attributes: Vec<thrustc_llvm_attributes::LLVMAttribute<'_>> =
                        thrustc_llvm_attributes::into_llvm_attributes(attributes);

                    let symbol_attributes: memory::SymbolAttributes =
                        memory::into_symbol_attributes(&llvm_attributes);

                    let ptr: PointerValue = stack_memory::allocate_variable(
                        self.get_mut_context(),
                        ascii_name,
                        kind,
                        attributes,
                        span,
                    );

                    if is_arc_strong_struct_type || is_arc_weak_struct_type {
                        let null_value: BasicValueEnum = self
                            .get_mut_context()
                            .get_llvm_context()
                            .ptr_type(inkwell::AddressSpace::default())
                            .const_null()
                            .into();

                        memory::store(self.get_mut_context(), ptr, null_value, span);
                    }

                    let symbol: SymbolAllocated = SymbolAllocated::new_local(
                        ptr,
                        kind,
                        metadata.get_llvm_metadata(),
                        symbol_attributes,
                        span,
                    );

                    self.context.add_local_variable(name, symbol);

                    let llvm_type: BasicTypeEnum =
                        typegeneration::generate_type(self.get_mut_context(), kind);

                    self.get_mut_context()
                        .emit_local_debug_declare(name, kind, llvm_type, ptr, span);

                    if let Some(runtime) = rt::is_runtime_dealloction_type(kind) {
                        self.context
                            .push_rt_release(RTPendingRelease::new(runtime, ptr, span));
                    } else if is_arc_strong_struct_type {
                        self.context.push_rt_release(RTPendingRelease::new(
                            rt::RtRuntime::ManagedArc,
                            ptr,
                            span,
                        ));
                    } else if is_arc_weak_struct_type {
                        self.context.push_rt_release(RTPendingRelease::new(
                            rt::RtRuntime::ManagedWeak,
                            ptr,
                            span,
                        ));
                    }
                } else {
                    let var: LocalVariable = thrustc_entities::local_variable_from_ast(node);

                    let name: &str = var.0;
                    let ascii_name: &str = &var.1.replace("\0", "");

                    let kind: &Type = var.2;

                    let value: Option<&Ast> = var.3;

                    let attributes: &ThrustAttributes = var.4;
                    let metadata: LocalMetadata = var.5;
                    let span: Span = var.6;

                    let is_arc_strong_struct_type: bool =
                        rt_arc::is_arc_strong_struct_type(self.context, kind);

                    let weak_struct: bool = rt_arc::is_arc_weak_struct_type(self.context, kind);

                    let llvm_attributes: Vec<thrustc_llvm_attributes::LLVMAttribute<'_>> =
                        thrustc_llvm_attributes::into_llvm_attributes(attributes);

                    let symbol_attributes: memory::SymbolAttributes =
                        memory::into_symbol_attributes(&llvm_attributes);

                    let ptr: PointerValue = stack_memory::allocate_variable(
                        self.get_mut_context(),
                        ascii_name,
                        kind,
                        attributes,
                        span,
                    );

                    if is_arc_strong_struct_type || weak_struct {
                        let null_value: BasicValueEnum = self
                            .get_mut_context()
                            .get_llvm_context()
                            .ptr_type(inkwell::AddressSpace::default())
                            .const_null()
                            .into();

                        memory::store(self.get_mut_context(), ptr, null_value, span);
                    }

                    let symbol: SymbolAllocated = SymbolAllocated::new_local(
                        ptr,
                        kind,
                        metadata.get_llvm_metadata(),
                        symbol_attributes,
                        span,
                    );

                    self.context.add_local_variable(name, symbol);

                    let llvm_type: BasicTypeEnum =
                        typegeneration::generate_type(self.get_mut_context(), kind);

                    self.get_mut_context()
                        .emit_local_debug_declare(name, kind, llvm_type, ptr, span);

                    if let Some(runtime) = rt::is_runtime_dealloction_type(kind) {
                        self.context
                            .push_rt_release(RTPendingRelease::new(runtime, ptr, span));
                    } else if is_arc_strong_struct_type {
                        self.context.push_rt_release(RTPendingRelease::new(
                            rt::RtRuntime::ManagedArc,
                            ptr,
                            span,
                        ));
                    } else if weak_struct {
                        self.context.push_rt_release(RTPendingRelease::new(
                            rt::RtRuntime::ManagedWeak,
                            ptr,
                            span,
                        ));
                    }

                    let Some(expr) = value else {
                        return;
                    };

                    let symbol: SymbolAllocated = self.context.get_table().get_symbol(name);

                    let mut root_expression: &Ast = expr;

                    while let Ast::Group { node, .. } = root_expression {
                        root_expression = node;
                    }

                    let direct_constructor: bool = !is_arc_strong_struct_type
                        && matches!(root_expression, Ast::Constructor { .. });

                    if direct_constructor {
                        self.context
                            .set_pointer_anchor(PointerAnchor::new(symbol.get_ptr_value(), false));
                    }

                    let value: BasicValueEnum =
                        codegen::compile_as_value(self.get_mut_context(), expr, Some(kind));

                    let anchor_consumed: bool = direct_constructor
                        && self
                            .context
                            .get_pointer_anchor()
                            .is_some_and(|anchor| anchor.is_triggered());

                    if !anchor_consumed {
                        let atomic_config: Option<LLVMAtomicModificators> =
                            symbol.determinate_atomic_configuration();

                        if let Some(config) = atomic_config {
                            self.context.push_atomic_modificators(config);
                        }

                        symbol.store(self.context, value);

                        if atomic_config.is_some() {
                            self.context.pop_atomic_modificators();
                        }
                    }

                    self.context.clear_pointer_anchor();

                    if is_arc_strong_struct_type {
                        let borrowed_managed: bool =
                            rt_arc::is_borrowed_arc_expression(self.context, expr, kind);

                        if borrowed_managed {
                            rt_arc::emit_retain_box_function_call(
                                self.get_mut_context(),
                                value.into_pointer_value(),
                                span,
                            );
                        }
                    }

                    if weak_struct {
                        let borrowed_weak: bool =
                            rt_arc::is_borrowed_arc_expression(self.context, expr, kind);

                        if borrowed_weak {
                            rt_arc::emit_weak_retain_box_function_call(
                                self.get_mut_context(),
                                value.into_pointer_value(),
                                span,
                            );
                        }
                    }
                }
            }
            Ast::Const { .. } => {
                self.context
                    .get_mut_expressions_optimizations()
                    .setup_all_constant_optimizations();

                let constant: LocalConstant = thrustc_entities::local_constant_from_ast(node);

                let name: &str = constant.0;
                let ascii_name: &str = &constant.1.replace("\0", "");
                let kind: &Type = constant.2;
                let value: &Ast = constant.3;
                let attributes: &ThrustAttributes = constant.4;
                let metadata: ConstantMetadata = constant.5;
                let span: Span = constant.6;

                let llvm_attributes: LLVMAttributes =
                    thrustc_llvm_attributes::into_llvm_attributes(attributes);

                let llvm_type: BasicTypeEnum =
                    typegeneration::generate_type(self.get_mut_context(), kind);
                let value_type: &Type = value.get_type_for_llvm();

                let llvm_value: BasicValueEnum =
                    codegen::compile_constant_as_value(self.get_mut_context(), value, kind);

                let value: BasicValueEnum = type_cast::try_smart_constant_cast(
                    self.get_mut_context(),
                    kind,
                    value_type,
                    llvm_value,
                );

                let ptr: PointerValue = static_memory::allocate_local_constant(
                    self.get_mut_context(),
                    ascii_name,
                    kind,
                    llvm_type,
                    value,
                    llvm_attributes,
                    metadata,
                );

                let symbol: SymbolAllocated = SymbolAllocated::new_constant(
                    ptr.into(),
                    kind,
                    value,
                    metadata.get_llvm_metadata(),
                    span,
                );

                self.context.add_local_constant(name, symbol);

                self.context
                    .get_mut_expressions_optimizations()
                    .denegate_all_expression_optimizations();
            }
            Ast::Static { .. } => {
                self.context
                    .get_mut_expressions_optimizations()
                    .denegate_all_expression_optimizations();

                let static_: LocalStatic = thrustc_entities::local_static_from_ast(node);

                let name: &str = static_.0;
                let ascii_name: &str = &static_.1.replace("\0", "");

                let kind: &Type = static_.2;
                let value: Option<&Ast> = static_.3;
                let attributes: &ThrustAttributes = static_.4;
                let metadata: StaticMetadata = static_.5;
                let span: Span = static_.6;

                let llvm_attributes: LLVMAttributes =
                    thrustc_llvm_attributes::into_llvm_attributes(attributes);

                if let Some(value) = value {
                    let llvm_type: BasicTypeEnum =
                        typegeneration::generate_type(self.get_mut_context(), kind);
                    let value_type: &Type = value.get_type_for_llvm();

                    let llvm_value: BasicValueEnum =
                        codegen::compile_constant_as_value(self.get_mut_context(), value, kind);

                    let value: BasicValueEnum = type_cast::try_smart_constant_cast(
                        self.get_mut_context(),
                        kind,
                        value_type,
                        llvm_value,
                    );

                    let ptr: PointerValue = static_memory::allocate_local_static(
                        self.get_mut_context(),
                        ascii_name,
                        kind,
                        llvm_type,
                        Some(value),
                        llvm_attributes,
                        metadata,
                    );

                    let symbol: SymbolAllocated = SymbolAllocated::new_static(
                        ptr.into(),
                        kind,
                        Some(value),
                        metadata.get_llvm_metadata(),
                        span,
                    );

                    self.context.add_local_static(name, symbol);
                } else {
                    let llvm_type: BasicTypeEnum =
                        typegeneration::generate_type(self.get_mut_context(), kind);

                    let ptr: PointerValue = static_memory::allocate_local_static(
                        self.get_mut_context(),
                        ascii_name,
                        kind,
                        llvm_type,
                        None,
                        llvm_attributes,
                        metadata,
                    );

                    let symbol: SymbolAllocated = SymbolAllocated::new_static(
                        ptr.into(),
                        kind,
                        None,
                        metadata.get_llvm_metadata(),
                        span,
                    );

                    self.context.add_local_static(name, symbol);
                }
            }

            stmt => self.codegen_terminator(stmt),
        }
    }

    fn codegen_terminator(&mut self, node: &'ctx Ast) {
        match node {
            Ast::Return {
                expression, span, ..
            } => {
                let has_abi: bool = self.get_context().has_abi();

                if self.get_context().get_file_options().stack_protector() {
                    function::emit_stack_protector_epilogue(self.context, *span);
                }

                self.get_mut_context().mark_dbg_location(*span);

                let llvm_builder: &Builder = self.context.get_llvm_builder();
                let llvm_context: &Context = self.context.get_llvm_context();

                let return_value: Option<BasicValueEnum<'_>> = if let Some(expr) = expression {
                    let cast_type: &Type = self
                        .get_mut_context()
                        .get_current_function(*span)
                        .get_return_type();

                    let expr_type: &Type = expr.get_type_for_llvm();

                    let return_value: BasicValueEnum<'_> =
                        self::compile_as_value(self.context, expr, Some(cast_type));

                    let auto_casted_value: BasicValueEnum<'_> = type_cast::try_smart_cast(
                        self.context,
                        Some(cast_type),
                        expr_type,
                        return_value,
                        *span,
                    );

                    Some(auto_casted_value)
                } else {
                    None
                };

                if let (Some(value), Some(expression)) = (return_value, expression) {
                    let current_function: LLVMFunction = self.context.get_current_function(*span);
                    let return_type: &Type = current_function.get_return_type();

                    let borrowed: bool = rt_arc::is_borrowed_arc_expression(
                        self.context,
                        expression.as_ref(),
                        return_type,
                    );

                    if rt_arc::is_arc_strong_struct_type(self.context, return_type) && borrowed {
                        rt_arc::emit_retain_box_function_call(
                            self.get_mut_context(),
                            value.into_pointer_value(),
                            *span,
                        );
                    } else if rt_arc::is_arc_weak_struct_type(self.context, return_type) && borrowed
                    {
                        rt_arc::emit_weak_retain_box_function_call(
                            self.get_mut_context(),
                            value.into_pointer_value(),
                            *span,
                        );
                    }
                }

                self.codegen_pending_defers();

                if self
                    .get_context()
                    .get_variatic_context()
                    .has_current_va_list()
                {
                    self.get_mut_context()
                        .get_mut_variatic_context()
                        .emit_va_end(*span);
                }

                let current_function: LLVMFunction = self.context.get_current_function(*span);

                let lowers_variadic_functions: bool = matches!(
                    self.context.get_abi(),
                    Some(
                        thrustc_llvm_abi_representation::LLVMABIRepresentation::WebAssemblyABI { .. }
                    )
                );

                if has_abi
                    && current_function.get_abi_configuration().is_some()
                    && (!current_function.is_variadic() || lowers_variadic_functions)
                {
                    let abi: &thrustc_llvm_abi_representation::LLVMABIRepresentation<'_> =
                        self.context.get_abi().unwrap_or_else(|| {
                            abort::abort_codegen(
                                self.context,
                                "Failed to compile as a return, expected an ABI!",
                                *span,
                                std::path::PathBuf::from(file!()),
                                line!(),
                            )
                        });

                    let function_value: inkwell::values::FunctionValue<'_> =
                        current_function.get_value();

                    let configuration: &thrustc_llvm_abi::LLVMABIConfiguration<'_> =
                        current_function.get_abi_configuration().unwrap_or_else(|| {
                            abort::abort_codegen(
                                self.context,
                                "Failed to compile as a return, expected a function with ABI configuration!",
                                *span,
                                std::path::PathBuf::from(file!()),
                                line!(),
                            )
                        });

                    let codegen_location: thrustc_llvm_abi::LLVMABICodeGenLocation =
                        self.context.get_codegen_location().to_abi_representation();

                    let lowered: bool = thrustc_llvm_abi::lower_terminator(
                        llvm_context,
                        llvm_builder,
                        abi,
                        configuration,
                        function_value,
                        return_value,
                        codegen_location,
                        *span,
                    );

                    if lowered {
                    } else {
                        if return_value.is_none() {
                            if llvm_builder.build_return(None).is_err() {
                                abort::abort_codegen(
                                    self.context,
                                    "Failed to compile a function terminator!",
                                    *span,
                                    std::path::PathBuf::from(file!()),
                                    line!(),
                                );
                            }
                        }

                        if let Some(return_value) = return_value {
                            if llvm_builder.build_return(Some(&return_value)).is_err() {
                                abort::abort_codegen(
                                    self.context,
                                    "Failed to compile a function terminator!",
                                    *span,
                                    std::path::PathBuf::from(file!()),
                                    line!(),
                                );
                            }
                        }
                    }
                } else {
                    if return_value.is_none() {
                        if llvm_builder.build_return(None).is_err() {
                            abort::abort_codegen(
                                self.context,
                                "Failed to compile a function terminator!",
                                *span,
                                std::path::PathBuf::from(file!()),
                                line!(),
                            );
                        }
                    }

                    if let Some(return_value) = return_value {
                        if llvm_builder.build_return(Some(&return_value)).is_err() {
                            abort::abort_codegen(
                                self.context,
                                "Failed to compile a function terminator!",
                                *span,
                                std::path::PathBuf::from(file!()),
                                line!(),
                            );
                        }
                    }
                }
            }

            node => self.expressions(node),
        }
    }

    fn codegen_pending_defers(&mut self) {
        let pending_scopes: Vec<&[Ast<'ctx>]> = self.context.get_pending_defer_scopes().to_vec();

        for scope in pending_scopes.iter().rev() {
            for postnode in scope.iter().rev() {
                self.codegen_post_executation(postnode);
            }
        }

        rt_dealloc::release_expand_from(self.get_mut_context(), 0);
    }

    fn expressions(&mut self, node: &'ctx Ast) {
        self.codegen_loose(node);
    }

    fn codegen_loose(&mut self, node: &'ctx Ast) {
        match node {
            Ast::UnaryOp {
                operator,
                kind,
                node,
                before,
                ..
            } => {
                expressions::unary_expr::compile(
                    self.context,
                    (operator, kind, node),
                    *before,
                    None,
                );
            }

            Ast::BinaryOp {
                left,
                operator,
                right,
                kind,
                span,
                ..
            } => {
                let ty: Type = kind.remove_all_constant_type();
                let left_type: Type = left.get_type_for_llvm().remove_all_constant_type();
                let right_type: Type = right.get_type_for_llvm().remove_all_constant_type();

                if left_type.is_native_vector_type() || right_type.is_native_vector_type() {
                    expressions::binaryop::native_vector::compile(
                        self.context,
                        (left, operator, right, *span),
                        None,
                    );
                } else if ty.is_integer_type() {
                    expressions::binaryop::integer_operation::compile(
                        self.context,
                        (left, operator, right, *span),
                        None,
                    );
                } else if ty.is_float_type() {
                    expressions::binaryop::floatingpoint_operation::compile(
                        self.context,
                        (left, operator, right, *span),
                        None,
                    );
                } else if ty.is_bool_type() {
                    match operator {
                        TokenType::And => {
                            short_circuit::compile_logical_short_circuit(
                                self.context,
                                (left, operator, right, *span),
                                false,
                            );
                        }
                        TokenType::Or => {
                            short_circuit::compile_logical_short_circuit(
                                self.context,
                                (left, operator, right, *span),
                                true,
                            );
                        }
                        _ => {
                            expressions::binaryop::boolean_operation::compile(
                                self.context,
                                (left, operator, right, *span),
                            );
                        }
                    }
                } else {
                    abort::abort_codegen(
                        self.context,
                        "Failed to compile binary operation!",
                        *span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    )
                }
            }

            Ast::Mutation {
                source,
                value,
                span,
                ..
            } => {
                self.context
                    .get_mut_expressions_optimizations()
                    .denegate_all_expression_optimizations();

                if let Ast::Index {
                    source: indexed_source,
                    index,
                    ..
                } = source.as_ref()
                {
                    let ty: Type = indexed_source
                        .get_type_for_llvm()
                        .remove_all_constant_type();

                    let atomic_config: Option<LLVMAtomicModificators> = match source.as_ref() {
                        Ast::Reference { name, .. } => self
                            .context
                            .get_table()
                            .get_symbol(name)
                            .determinate_atomic_configuration(),

                        _ => None,
                    };

                    if let Type::NativeVector {
                        ref element_type, ..
                    } = ty
                    {
                        let index_type: Type = Type::U32 { span: *span };

                        self.context.add_codegen_location(CodeGenLocation::LValue);
                        let ptr: BasicValueEnum =
                            self::compile_as_ptr_value(self.context, indexed_source, None);
                        self.context.pop_current_codegen_location();

                        let old_vector: BasicValueEnum =
                            memory::load(self.context, ptr.into_pointer_value(), &ty, *span);

                        self.context.add_codegen_location(CodeGenLocation::RValue);
                        let index: inkwell::values::IntValue =
                            self::compile_as_value(self.context, index, Some(&index_type))
                                .into_int_value();
                        self.context.pop_current_codegen_location();

                        let value_type: &Type = value.get_type_for_llvm();

                        let value: BasicValueEnum =
                            self::compile_as_value(self.context, value, Some(element_type));

                        let value: BasicValueEnum = type_cast::try_smart_cast(
                            self.context,
                            Some(element_type),
                            value_type,
                            value,
                            *span,
                        );

                        let new_vector: inkwell::values::VectorValue = self
                            .context
                            .get_llvm_builder()
                            .build_insert_element(old_vector.into_vector_value(), value, index, "")
                            .unwrap_or_else(|_| {
                                abort::abort_codegen(
                                    self.context,
                                    "Failed to insert native vector element.",
                                    *span,
                                    std::path::PathBuf::from(file!()),
                                    line!(),
                                )
                            });

                        if let Some(config) = atomic_config {
                            self.context.push_atomic_modificators(config);
                        }

                        memory::store(
                            self.context,
                            ptr.into_pointer_value(),
                            new_vector.into(),
                            *span,
                        );

                        if atomic_config.is_some() {
                            self.context.pop_atomic_modificators();
                        }

                        return;
                    }
                }

                let source_type: &Type = source.get_type_for_llvm();

                let cast_type: std::borrow::Cow<'_, Type> = {
                    // determinates the cast type from source type in mutation.
                    if let Ast::Index { metadata, .. } = source.as_ref() {
                        if !metadata.is_deref() {
                            std::borrow::Cow::Owned(source_type.dereference())
                        } else {
                            std::borrow::Cow::Borrowed(source_type)
                        }
                    } else {
                        std::borrow::Cow::Borrowed(source_type)
                    }
                };

                self.context.add_codegen_location(CodeGenLocation::LValue);
                let ptr: BasicValueEnum = self::compile_as_ptr_value(self.context, source, None);
                self.context.pop_current_codegen_location();

                let mutation_value: &Ast = value.as_ref();

                let value: BasicValueEnum =
                    codegen::compile_as_value(self.context, value, Some(&cast_type));

                // atomic config
                let mut atomic_config: Option<LLVMAtomicModificators> = match source.as_ref() {
                    Ast::Reference { name, .. } => self
                        .context
                        .get_table()
                        .get_symbol(name)
                        .determinate_atomic_configuration(),

                    _ => None,
                };

                // atomic stuff
                {
                    let source_is_volatile: bool = match source.as_ref() {
                        Ast::Property { metadata, .. } => metadata.is_volatile(),
                        Ast::Index { metadata, .. } => metadata.is_volatile(),
                        _ => false,
                    };

                    if source_is_volatile {
                        let atomic_ord: Option<inkwell::AtomicOrdering> =
                            atomic_config.and_then(|config| config.get_atomic_ord());

                        atomic_config = Some(LLVMAtomicModificators::new(true, atomic_ord));
                    }
                }

                // arc
                {
                    if rt_arc::is_arc_strong_struct_type(self.context, &cast_type) {
                        let borrowed_managed: bool = rt_arc::is_borrowed_arc_expression(
                            self.context,
                            mutation_value,
                            &cast_type,
                        );

                        if borrowed_managed {
                            rt_arc::emit_retain_box_function_call(
                                self.get_mut_context(),
                                value.into_pointer_value(),
                                *span,
                            );
                        }

                        rt_arc::emit_release_function_call(
                            self.get_mut_context(),
                            ptr.into_pointer_value(),
                            *span,
                        );
                    } else if rt_arc::is_arc_weak_struct_type(self.context, &cast_type) {
                        let borrowed_weak: bool = rt_arc::is_borrowed_arc_expression(
                            self.context,
                            mutation_value,
                            &cast_type,
                        );

                        if borrowed_weak {
                            rt_arc::emit_weak_retain_box_function_call(
                                self.get_mut_context(),
                                value.into_pointer_value(),
                                *span,
                            );
                        }

                        rt_arc::emit_weak_release_function_call(
                            self.get_mut_context(),
                            ptr.into_pointer_value(),
                            *span,
                        );
                    }

                    if let Some(config) = atomic_config {
                        self.context.push_atomic_modificators(config);
                    }
                }

                memory::store(self.context, ptr.into_pointer_value(), value, *span);

                if atomic_config.is_some() {
                    self.context.pop_atomic_modificators();
                }
            }

            Ast::Write { .. } => {
                self::compile_as_value(self.context, node, None);
            }

            Ast::Call { .. } => {
                self::compile_as_value(self.context, node, None);
            }

            Ast::IndirectCall { .. } => {
                self::compile_as_value(self.context, node, None);
            }

            Ast::AsmValue { .. } => {
                self::compile_as_value(self.context, node, None);
            }

            Ast::Builtin {
                builtin: thrust_builtin,
                ..
            } => {
                let llvm_builtin: LLVMBuiltin =
                    compiler_builtins::into_llvm_builtin(thrust_builtin);

                compiler_builtins::compile(self.context, llvm_builtin, None);
            }

            Ast::Unreachable { span, .. } => {
                self.context
                    .get_llvm_builder()
                    .build_unreachable()
                    .unwrap_or_else(|_| {
                        abort::abort_codegen(
                            self.context,
                            "Failed to compile unreacheable instruction!",
                            *span,
                            std::path::PathBuf::from(file!()),
                            line!(),
                        )
                    });
            }

            Ast::CString { .. }
            | Ast::CNString { .. }
            | Ast::Char { .. }
            | Ast::Boolean { .. }
            | Ast::Integer { .. }
            | Ast::Float { .. }
            | Ast::NullPtr { .. }
            | Ast::GlobalAssembler { .. }
            | Ast::FixedArray { .. }
            | Ast::NativeVector { .. }
            | Ast::Array { .. }
            | Ast::Index { .. }
            | Ast::Embedded { .. }
            | Ast::Struct { .. }
            | Ast::Constructor { .. }
            | Ast::Property { .. }
            | Ast::If { .. }
            | Ast::Elif { .. }
            | Ast::Else { .. }
            | Ast::CompileTimeIf { .. }
            | Ast::For { .. }
            | Ast::While { .. }
            | Ast::Loop { .. }
            | Ast::Continue { .. }
            | Ast::Break { .. }
            | Ast::ContinueAll { .. }
            | Ast::BreakAll { .. }
            | Ast::Block { .. }
            | Ast::Defer { .. }
            | Ast::CustomType { .. }
            | Ast::Enum { .. }
            | Ast::EnumValue { .. }
            | Ast::CompilerIntrinsic { .. }
            | Ast::CompilerIntrinsicParameter { .. }
            | Ast::AssemblerFunction { .. }
            | Ast::AssemblerFunctionParameter { .. }
            | Ast::Function { .. }
            | Ast::FunctionParameter { .. }
            | Ast::Return { .. }
            | Ast::Static { .. }
            | Ast::Const { .. }
            | Ast::Var { .. }
            | Ast::Reference { .. }
            | Ast::Address { .. }
            | Ast::Load { .. }
            | Ast::Deref { .. }
            | Ast::As { .. }
            | Ast::GetLocation { .. }
            | Ast::ModuleExpression { .. }
            | Ast::Group { .. }
            | Ast::Import { .. }
            | Ast::ImportC { .. }
            | Ast::Invalid { .. } => (),
        }
    }
}

impl<'a, 'ctx> LLVMCodegen<'a, 'ctx> {
    #[inline]
    pub fn get_mut_context(&mut self) -> &mut LLVMCodeGenContext<'a, 'ctx> {
        self.context
    }

    #[inline]
    pub fn get_context(&self) -> &LLVMCodeGenContext<'a, 'ctx> {
        self.context
    }
}

/* ######################################################################


                    COMPILER - EXPRESSION CODEGEN


########################################################################*/

pub fn compile_as_value<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    let cast_type: Option<Type> = cast_type.map(|ty| ty.remove_all_constant_type());

    match expr {
        // Literal Expressions
        Ast::Float {
            kind: float_ty,
            value,
            span,
            ..
        } => {
            let ty: Type = type_cast::select_ssa_float_type(cast_type.as_ref(), float_ty);

            let float_value: BasicValueEnum =
                expressions::literal_floatingpoint_expr::compile(context, &ty, *value, *span)
                    .into();

            let auto_casted_value: BasicValueEnum<'_> = type_cast::try_smart_cast(
                context,
                cast_type.as_ref(),
                float_ty,
                float_value,
                *span,
            );

            auto_casted_value
        }

        Ast::Integer {
            kind: integer_ty,
            value,
            span,
            ..
        } => {
            let ty: Type = type_cast::select_ssa_integer_type(cast_type.as_ref(), integer_ty);

            let int_value: BasicValueEnum =
                expressions::literal_integer_expr::compile(context, &ty, *value, *span).into();

            let auto_casted_value: BasicValueEnum<'_> = type_cast::try_smart_cast(
                context,
                cast_type.as_ref(),
                integer_ty,
                int_value,
                *span,
            );

            auto_casted_value
        }

        Ast::NullPtr { .. } => context
            .get_llvm_context()
            .ptr_type(AddressSpace::default())
            .const_null()
            .into(),

        Ast::CString { bytes, span, .. } => {
            expressions::literal_string_expr::compile(context, bytes, true, *span).into()
        }

        Ast::CNString { bytes, span, .. } => {
            expressions::literal_string_expr::compile(context, bytes, false, *span).into()
        }

        Ast::Char { byte, .. } => context
            .get_llvm_context()
            .i8_type()
            .const_int(*byte, false)
            .into(),

        Ast::Boolean { value, .. } => context
            .get_llvm_context()
            .bool_type()
            .const_int(*value, false)
            .into(),

        // Function
        // Compiles a function call
        Ast::Call {
            name,
            args,
            kind,
            span,
            ..
        } => {
            let value: BasicValueEnum<'_> =
                expressions::call_expr::compile(context, name, args, kind, cast_type.as_ref());

            type_cast::try_smart_cast(context, cast_type.as_ref(), kind, value, *span)
        }

        // Function
        // Compiles a indirect function call
        Ast::IndirectCall {
            function,
            function_type,
            args,
            span,
            ..
        } => expressions::indirect_call_expr::compile(
            context,
            function,
            args,
            function_type,
            *span,
            cast_type.as_ref(),
        ),

        // Expressions
        // Compiles a grouped expression (e.g., parenthesized)
        Ast::Group { node, .. } => self::compile_as_value(context, node, cast_type.as_ref()),

        Ast::BinaryOp {
            left,
            operator,
            right,
            kind: binaryop_type,
            span,
            ..
        } => {
            let ty: Type = binaryop_type.remove_all_constant_type();
            let left_type: Type = left.get_type_for_llvm().remove_all_constant_type();
            let right_type: Type = right.get_type_for_llvm().remove_all_constant_type();

            if left_type.is_native_vector_type() || right_type.is_native_vector_type() {
                return expressions::binaryop::native_vector::compile(
                    context,
                    (left, operator, right, *span),
                    cast_type.as_ref(),
                );
            }

            let value: BasicValueEnum<'_> = match ty {
                t if t.is_float_type() => expressions::binaryop::floatingpoint_operation::compile(
                    context,
                    (left, operator, right, *span),
                    cast_type.as_ref(),
                ),
                t if t.is_integer_type() => expressions::binaryop::integer_operation::compile(
                    context,
                    (left, operator, right, *span),
                    cast_type.as_ref(),
                ),
                t if t.is_bool_type() => match operator {
                    TokenType::And => short_circuit::compile_logical_short_circuit(
                        context,
                        (left, operator, right, *span),
                        false,
                    ),
                    TokenType::Or => short_circuit::compile_logical_short_circuit(
                        context,
                        (left, operator, right, *span),
                        true,
                    ),
                    _ => expressions::binaryop::boolean_operation::compile(
                        context,
                        (left, operator, right, *span),
                    ),
                },

                _ => {
                    abort::abort_codegen(
                        context,
                        "Can't be compiled as binary operation!.",
                        *span,
                        std::path::PathBuf::from(file!()),
                        line!(),
                    );
                }
            };

            value
        }

        Ast::UnaryOp {
            operator,
            kind,
            node,
            before,
            ..
        } => expressions::unary_expr::compile(
            context,
            (operator, kind, node),
            *before,
            cast_type.as_ref(),
        ),

        // Direct Reference
        Ast::GetLocation { expr, .. } => {
            context.add_codegen_location(CodeGenLocation::LValue);

            let value: BasicValueEnum<'_> =
                self::compile_as_ptr_value(context, expr, cast_type.as_ref());

            context.pop_current_codegen_location();

            value
        }

        // Symbol/Property Access
        // Compiles a reference to a variable or symbol
        Ast::Reference {
            name,
            kind: ty,
            span,
            ..
        } => {
            let symbol: SymbolAllocated<'_> = context.get_table().get_symbol(name);

            if matches!(symbol, SymbolAllocated::Function { .. }) {
                let function_pointer: BasicValueEnum<'_> = symbol.get_ptr_value().into();

                return type_cast::try_smart_cast(
                    context,
                    cast_type.as_ref(),
                    ty,
                    function_pointer,
                    *span,
                );
            }

            let atomic_config: Option<LLVMAtomicModificators> =
                symbol.determinate_atomic_configuration();

            if let Some(config) = atomic_config {
                context.push_atomic_modificators(config);
            }

            let value: BasicValueEnum<'_> = symbol.load(context);

            if atomic_config.is_some() {
                context.pop_atomic_modificators();
            }

            type_cast::try_smart_cast(context, cast_type.as_ref(), ty, value, *span)
        }

        // Compiles property access (e.g., struct field or array)
        Ast::Property {
            source,
            data,
            metadata,
            ..
        } => expressions::struct_property_expr::compile(context, source, data, metadata),

        // Memory Access Operations
        // Compiles an indexing operation (e.g., array access)
        Ast::Index {
            source,
            index,
            metadata,
            ..
        } => expressions::index_expr::compile(context, source, index, metadata),

        // Compiles a dereference operation (e.g., *pointer)
        Ast::Deref {
            value,
            kind,
            metadata,
            span,
            ..
        } => {
            let value_type: Type = value.get_type_for_llvm().remove_all_constant_type();

            if value_type.is_ptr_like_type() {
                let mut pointer_reference: &Ast<'_> = value.as_ref();

                while let Ast::Group { node, .. } = pointer_reference {
                    pointer_reference = node.as_ref();
                }

                let should_load_pointer_reference: bool =
                    matches!(pointer_reference, Ast::Reference { .. })
                        && value_type.is_flat_ptr_type();

                let dereference_pointer: BasicValueEnum = if should_load_pointer_reference {
                    self::compile_as_value(context, value, Some(&value_type))
                } else {
                    context.add_codegen_location(CodeGenLocation::LValue);

                    let pointer_value: BasicValueEnum =
                        self::compile_as_ptr_value(context, value, Some(kind));

                    context.pop_current_codegen_location();

                    pointer_value
                };

                let deref_value: BasicValueEnum = if dereference_pointer.is_pointer_value() {
                    let deref_metadata: thrustc_ast::ast_metadata::LLVMDereferenceMetadata =
                        metadata.get_llvm_metadata();

                    let atomic_config: LLVMAtomicModificators = LLVMAtomicModificators::new(
                        deref_metadata.volatile,
                        deref_metadata.atomic_ord.map(|ord| ord.to_llvm()),
                    );

                    context.push_atomic_modificators(atomic_config);

                    let deref_value: BasicValueEnum = memory::dereference(
                        context,
                        dereference_pointer.into_pointer_value(),
                        kind,
                        *span,
                    );

                    context.pop_atomic_modificators();

                    deref_value
                } else {
                    dereference_pointer
                };

                type_cast::try_smart_cast(context, cast_type.as_ref(), kind, deref_value, *span)
            } else {
                let value: BasicValueEnum = self::compile_as_value(context, value, Some(kind));

                type_cast::try_smart_cast(context, cast_type.as_ref(), kind, value, *span)
            }
        }

        // Compiles a pointer load operation (e.g., load p), which loads the
        // pointer value stored at the memory location of the operand.
        Ast::Load {
            source,
            kind,
            metadata,
            span,
            ..
        } => {
            let is_in_memory: bool = source.is_memory_assigned_value().unwrap_or_else(|_| {
                abort::abort_codegen(
                    context,
                    "Failed to determine whether the load operand is in memory!",
                    source.get_code_location(),
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

            let loaded_value: BasicValueEnum = if is_in_memory {
                context.add_codegen_location(CodeGenLocation::LValue);
                let address: BasicValueEnum = self::compile_as_ptr_value(context, source, None);
                context.pop_current_codegen_location();

                if address.is_pointer_value() {
                    let load_metadata: thrustc_ast::ast_metadata::LLVMLoadMetadata =
                        metadata.get_llvm_metadata();

                    let atomic_config: LLVMAtomicModificators = LLVMAtomicModificators::new(
                        load_metadata.volatile,
                        load_metadata.atomic_ord.map(|ord| ord.to_llvm()),
                    );

                    context.push_atomic_modificators(atomic_config);

                    let loaded: BasicValueEnum =
                        memory::load_pointer(context, address.into_pointer_value(), *span);

                    context.pop_atomic_modificators();

                    loaded
                } else {
                    address
                }
            } else {
                self::compile_as_value(context, source, Some(kind))
            };

            type_cast::try_smart_cast(context, cast_type.as_ref(), kind, loaded_value, *span)
        }

        // Array Operations
        // Compiles a fixed-size array
        Ast::FixedArray {
            items, kind, span, ..
        } => expressions::fixed_array::compile(context, items, kind, *span, cast_type.as_ref()),

        Ast::NativeVector {
            items, kind, span, ..
        } => expressions::native_vector::compile(context, items, kind, *span, cast_type.as_ref()),

        // Compiles a dynamic array
        Ast::Array {
            items, kind, span, ..
        } => expressions::array_expr::compile(context, items, kind, *span, cast_type.as_ref()),

        // Compiles a struct constructor
        Ast::Constructor {
            data, kind, span, ..
        } => expressions::struct_expr::compile(context, data, kind, *span),

        // Compiles a type cast_type operation
        Ast::As {
            from: expr, cast, ..
        } => type_cast::compile_type_cast(context, expr, cast),

        // Low-Level Operations
        // Compiles inline assembly code
        Ast::AsmValue {
            assembler,
            parameters_types,
            args,
            kind,
            attributes,
            span,
            ..
        } => expressions::inlineasm_expr::compile(
            context,
            assembler,
            parameters_types,
            args,
            kind,
            thrustc_llvm_attributes::into_llvm_attributes(attributes),
            *span,
        ),

        // Enum Value Access
        Ast::EnumValue { value, .. } => {
            let cast_type: &Type = if let Some(cast_type) = cast_type.as_ref() {
                cast_type
            } else {
                value.get_type_for_llvm()
            };

            codegen::compile_constant_as_value(context, value, cast_type)
        }

        // Builtins
        Ast::Builtin {
            builtin: thrust_builtin,
            ..
        } => {
            let llvm_builtin: LLVMBuiltin = compiler_builtins::into_llvm_builtin(thrust_builtin);

            compiler_builtins::compile(context, llvm_builtin, cast_type.as_ref())
        }

        // Fallback, Unknown expressions or statements
        what => {
            abort::abort_codegen(
                context,
                "Unknown expression or statement!",
                what.get_code_location(),
                std::path::PathBuf::from(file!()),
                line!(),
            );
        }
    }
}

pub fn compile_constant_as_value<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    ast: &'ctx Ast,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    let cast_type: Type = cast_type.remove_all_constant_type();

    match ast {
        // Handle integer literals
        Ast::NullPtr { .. } => context
            .get_llvm_context()
            .ptr_type(AddressSpace::default())
            .const_null()
            .into(),

        // Character literal compilation
        Ast::Char { byte, .. } => context
            .get_llvm_context()
            .i8_type()
            .const_int(*byte, false)
            .into(),

        // Floating-point constant handling
        Ast::Float {
            value,
            kind: float_ty,
            span,
            ..
        } => {
            let ty: Type = type_cast::select_ssa_float_type(Some(&cast_type), float_ty);

            let float_value: BasicValueEnum =
                expressions::literal_floatingpoint_expr::compile(context, &ty, *value, *span)
                    .into();

            let auto_casted_value: BasicValueEnum<'_> =
                type_cast::try_smart_constant_cast(context, &cast_type, &ty, float_value);

            auto_casted_value
        }

        Ast::Integer {
            value,
            kind: integer_ty,
            span,
            ..
        } => {
            let ty: Type = type_cast::select_ssa_integer_type(Some(&cast_type), integer_ty);

            let int_value: BasicValueEnum =
                expressions::literal_integer_expr::compile(context, &ty, *value, *span).into();

            let auto_casted_value: BasicValueEnum<'_> =
                type_cast::try_smart_constant_cast(context, &cast_type, &ty, int_value);

            auto_casted_value
        }

        // Boolean true/false cases
        Ast::Boolean { value, .. } => context
            .get_llvm_context()
            .bool_type()
            .const_int(*value, false)
            .into(),

        // Fixed-size array
        Ast::FixedArray { items, span, .. } => {
            expressions::fixed_array::compile_constant(context, items, &cast_type, *span)
        }

        Ast::NativeVector { items, span, .. } => {
            expressions::native_vector::compile_constant(context, items, &cast_type, *span)
        }

        // Dynamic-size array
        Ast::Array { items, span, .. } => {
            expressions::array_expr::compile_const(context, items, &cast_type, *span)
        }

        Ast::CString { bytes, span, .. } => {
            expressions::literal_string_expr::compile(context, bytes, true, *span).into()
        }
        Ast::CNString { bytes, span, .. } => {
            expressions::literal_string_expr::compile(context, bytes, false, *span).into()
        }

        // Struct constructor handling
        Ast::Constructor {
            data, kind, span, ..
        } => {
            let llvm_context: &Context = context.get_llvm_context();

            let fields_expr: Vec<&Ast> = data.iter().map(|raw_arg| &raw_arg.1).collect();
            let fields_types: &[Type] = kind.get_struct_fields().unwrap_or_else(|| {
                abort::abort_codegen(
                    context,
                    "Failed get structure type fields!",
                    *span,
                    std::path::PathBuf::from(file!()),
                    line!(),
                )
            });

            let field_values: Vec<BasicValueEnum> = fields_expr
                .iter()
                .zip(fields_types)
                .map(|(field, cast_type)| {
                    codegen::compile_constant_as_value(context, field, cast_type)
                })
                .collect();

            llvm_context.const_struct(&field_values, false).into()
        }

        // Type cast_typeing operations
        Ast::As {
            from: expr, cast, ..
        } => type_cast::compile_constant_type_cast(context, expr, cast),

        // Variable reference resolution
        Ast::Reference { name, .. } => context
            .get_table()
            .get_symbol(name)
            .get_symbol_value(context),

        // Grouped expression compilation
        Ast::Group { node, .. } => codegen::compile_constant_as_value(context, node, &cast_type),

        // Binary operation dispatch
        Ast::BinaryOp {
            left,
            operator,
            right,
            kind: binaryop_type,
            span,
            ..
        } => {
            let ty: Type = binaryop_type.remove_all_constant_type();
            let left_type: Type = left.get_type_for_llvm().remove_all_constant_type();
            let right_type: Type = right.get_type_for_llvm().remove_all_constant_type();

            if left_type.is_native_vector_type() || right_type.is_native_vector_type() {
                return expressions::binaryop::native_vector::compile_constant(
                    context,
                    (left, operator, right, *span),
                    &cast_type,
                );
            }

            if ty.is_integer_type() {
                return expressions::binaryop::integer_operation::compile_constant(
                    context,
                    (left, operator, right, *span),
                    &cast_type,
                );
            }

            if ty.is_bool_type() {
                return expressions::binaryop::boolean_operation::compile_constant(
                    context,
                    (left, operator, right, *span),
                    &cast_type,
                );
            }

            if ty.is_float_type() {
                return expressions::binaryop::floatingpoint_operation::compile_constant(
                    context,
                    (left, operator, right, *span),
                    &cast_type,
                );
            }

            abort::abort_codegen(
                context,
                "Failed to compile the binary operation!",
                *span,
                std::path::PathBuf::from(file!()),
                line!(),
            );
        }

        // Unary operation dispatch
        Ast::UnaryOp {
            operator,
            node,
            kind,
            ..
        } => unary_expr::compile_const(context, (operator, kind, node), &cast_type),

        // Direct Reference
        Ast::GetLocation { expr, .. } => codegen::compile_as_ptr_value(context, expr, None),

        // Builtins
        Ast::Builtin { builtin, .. } => {
            let llvm_builtin: LLVMBuiltin<'_> = compiler_builtins::into_llvm_builtin(builtin);

            compiler_builtins::compile(context, llvm_builtin, Some(&cast_type))
        }

        // Enum Value Access
        Ast::EnumValue { value, .. } => {
            codegen::compile_constant_as_value(context, value, &cast_type)
        }

        // Fallback for unsupported AST nodes
        what => abort::abort_codegen(
            context,
            "Unknown expression or statement!",
            what.get_code_location(),
            std::path::PathBuf::from(file!()),
            line!(),
        ),
    }
}

#[inline]
pub fn compile_constant_as_ptr_value<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: &Type,
) -> BasicValueEnum<'ctx> {
    match expr {
        Ast::Group { node, .. } => self::compile_constant_as_ptr_value(context, node, cast_type),

        Ast::Reference { name, .. } => context.get_table().get_symbol(name).get_ptr_value().into(),

        _ => codegen::compile_constant_as_value(context, expr, cast_type),
    }
}

#[inline]
pub fn compile_as_ptr_value<'ctx>(
    context: &mut LLVMCodeGenContext<'_, 'ctx>,
    expr: &'ctx Ast,
    cast_type: Option<&Type>,
) -> BasicValueEnum<'ctx> {
    match expr {
        Ast::Group { node, .. } => self::compile_as_ptr_value(context, node, cast_type),

        Ast::Reference {
            name,
            kind: ty,
            span,
            metadata,
            ..
        } => {
            let codegen_location: CodeGenLocation = context.get_codegen_location();
            let reference_ty: thrustc_ast::ast_metadata::ReferenceType = metadata.get_type();

            let symbol: SymbolAllocated<'_> = context.get_table().get_symbol(name);
            let base_ptr: PointerValue<'_> = symbol.get_ptr_value();
            let ptr_type: &Type = &ty.remove_all_constant_type();
            let nested_ptr_count: usize = ty.get_nested_ptr_type_count(0);

            let is_ptr_like_type: bool = ptr_type.is_ptr_like_type();
            let is_pointer_array: bool = !ptr_type.is_array_type_with_inference();

            if matches!(symbol, SymbolAllocated::Function { .. }) {
                return base_ptr.into();
            }

            if codegen_location.is_direct_behavior() {
                return base_ptr.into();
            }

            if matches!(reference_ty, ReferenceType::Parameter) {
                return base_ptr.into();
            }

            if codegen_location.is_load_behavior() && is_ptr_like_type && is_pointer_array {
                let atomic_config: Option<LLVMAtomicModificators> =
                    symbol.determinate_atomic_configuration();

                if let Some(config) = atomic_config {
                    context.push_atomic_modificators(config);
                }

                let result: BasicValueEnum = if nested_ptr_count <= 1 {
                    memory::load_pointer(context, base_ptr, *span)
                } else {
                    memory::auto_deference_a_nested_pointer(
                        context,
                        base_ptr,
                        ptr_type,
                        nested_ptr_count,
                        *span,
                    )
                };

                if atomic_config.is_some() {
                    context.pop_atomic_modificators();
                }

                result
            } else {
                base_ptr.into()
            }
        }

        Ast::Property { .. } | Ast::Index { .. } => {
            let expr_type: Type = expr.get_type_for_llvm().remove_all_constant_type();

            if expr_type.is_ptr_like_type() {
                return self::compile_as_value(context, expr, cast_type);
            }

            context.add_codegen_location(CodeGenLocation::LValue);

            let value: BasicValueEnum<'ctx> = self::compile_as_value(context, expr, cast_type);

            context.pop_current_codegen_location();

            value
        }

        _ => codegen::compile_as_value(context, expr, cast_type),
    }
}

pub fn compile_entry_point_constructors<'ctx>(context: &mut LLVMCodeGenContext<'_, 'ctx>) {
    if context.get_llvm_ctors().is_empty() {
        return;
    }

    let llvm_context: &Context = context.get_llvm_context();
    let llvm_module: &Module = context.get_llvm_module();

    let ctor_type: StructType = llvm_context.struct_type(
        &[
            llvm_context.i32_type().into(),
            llvm_context.ptr_type(AddressSpace::default()).into(),
            llvm_context.ptr_type(AddressSpace::default()).into(),
        ],
        false,
    );

    let mut llvm_ctors: Vec<StructValue> = Vec::with_capacity(context.get_llvm_ctors().len());
    let mut last_counter: u32 = 0;
    let mut last_code_location: Span = Span::nothing();

    for (ctor, span, counter) in context.get_llvm_ctors().iter() {
        if *counter > last_counter {
            let ctor_value: StructValue = ctor_type.const_named_struct(&[
                llvm_context
                    .i32_type()
                    .const_int((*counter).into(), false)
                    .into(),
                (*ctor).into(),
                llvm_context
                    .ptr_type(AddressSpace::default())
                    .const_null()
                    .into(),
            ]);

            last_code_location = *span;
            llvm_ctors.push(ctor_value);
            last_counter = *counter;
        }
    }

    let size: u32 = u32::try_from(llvm_ctors.len()).unwrap_or_else(|_| {
        abort::abort_codegen(
            context,
            "Failed to determinate main constructors!",
            last_code_location,
            std::path::PathBuf::from(file!()),
            line!(),
        )
    });

    let llvm_ctors_type: ArrayType = ctor_type.array_type(size);
    let global: GlobalValue = llvm_module.add_global(llvm_ctors_type, None, "llvm.global_ctors");

    global.set_linkage(Linkage::Appending);
    global.set_initializer(&ctor_type.const_array(&llvm_ctors));
}

pub fn compile_entry_point_desctructors<'ctx>(context: &mut LLVMCodeGenContext<'_, 'ctx>) {
    if context.get_llvm_dtors().is_empty() {
        return;
    }

    let llvm_context: &Context = context.get_llvm_context();
    let llvm_module: &Module = context.get_llvm_module();

    let dtor_type: StructType = llvm_context.struct_type(
        &[
            llvm_context.i32_type().into(),
            llvm_context.ptr_type(AddressSpace::default()).into(),
            llvm_context.ptr_type(AddressSpace::default()).into(),
        ],
        false,
    );

    let mut llvm_dtors: Vec<StructValue> = Vec::with_capacity(context.get_llvm_dtors().len());
    let mut last_counter: u32 = 0;
    let mut last_code_location: Span = Span::nothing();

    for (ctor, span, counter) in context.get_llvm_dtors().iter() {
        if *counter > last_counter {
            let dtor_value: StructValue = dtor_type.const_named_struct(&[
                llvm_context
                    .i32_type()
                    .const_int((*counter).into(), false)
                    .into(),
                (*ctor).into(),
                llvm_context
                    .ptr_type(AddressSpace::default())
                    .const_null()
                    .into(),
            ]);

            last_code_location = *span;
            llvm_dtors.push(dtor_value);
            last_counter = *counter;
        }
    }

    let size: u32 = u32::try_from(llvm_dtors.len()).unwrap_or_else(|_| {
        abort::abort_codegen(
            context,
            "Failed to determinate main destructors!",
            last_code_location,
            std::path::PathBuf::from(file!()),
            line!(),
        )
    });

    let llvm_dtors_type: ArrayType = dtor_type.array_type(size);
    let global: GlobalValue = llvm_module.add_global(llvm_dtors_type, None, "llvm.global_dtors");

    global.set_linkage(Linkage::Appending);
    global.set_initializer(&dtor_type.const_array(&llvm_dtors));
}
