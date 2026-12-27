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

#![allow(clippy::too_many_arguments)]

use ahash::AHashSet as HashSet;
use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::targets::TargetData;
use inkwell::targets::TargetMachine;
use inkwell::targets::TargetTriple;
use inkwell::types::BasicTypeEnum;
use inkwell::values::BasicValueEnum;
use inkwell::values::GlobalValue;
use inkwell::values::PointerValue;

use thrustc_ast::Ast;
use thrustc_code_location::Span;
use thrustc_diagnostician::Diagnostician;
use thrustc_directive::FileOptions;
use thrustc_llvm_abi::LLVMABICodeGenLocation;
use thrustc_llvm_abi_representation::LLVMABIRepresentation;
use thrustc_llvm_codegen_variatic::context::LLVMVariaticContext;
use thrustc_llvm_target_triple::LLVMTargetTriple;
use thrustc_options::CompilationUnit;
use thrustc_options::CompilerOptions;
use thrustc_typesystem::Type;
use thrustc_typesystem::type_layout::TargetInfo;

use thrustc_llvm_codegen_atomic::context::LLVMAtomicCodeGenContext;

use crate::abort;
use crate::branch_context::LLVMLoopContext;
use crate::debug_context::LLVMDebugContext;
use crate::memory::SymbolAllocated;
use crate::memory::SymbolToAllocate;
use crate::optimizer::LLVMExpressionOptimization;
use crate::pointer_anchor::PointerAnchor;
use crate::rt_dealloc;
use crate::table::LLVMSymbolsTable;
use crate::toplevel::function::LLVMFunctionTweaks;
use crate::typegeneration;
use crate::types::LLVMCtors;
use crate::types::LLVMDBGFunction;
use crate::types::LLVMDtors;
use crate::types::LLVMFunction;
use crate::types::LLVMStackProtectorPointer;
use crate::utils;

#[derive(Debug)]
pub struct LLVMCodeGenContext<'a, 'ctx> {
    module: &'a Module<'ctx>,
    context: &'ctx Context,
    builder: &'ctx Builder<'ctx>,
    target_info: TargetInfo,
    target_data: &'ctx TargetData,
    target_triple: &'ctx TargetTriple,
    target_machine: &'a TargetMachine,
    target_abi: Option<&'ctx LLVMABIRepresentation<'ctx>>,

    dbg_context: Option<LLVMDebugContext<'a, 'ctx>>,

    table: LLVMSymbolsTable<'ctx>,
    loop_ctx: LLVMLoopContext<'ctx>,
    ctors: LLVMCtors<'ctx>,
    dtors: LLVMDtors<'ctx>,

    codegen_location: Vec<CodeGenLocation>,

    atomic_context: LLVMAtomicCodeGenContext<'ctx>,
    local_llvm_names: HashSet<String>,

    ptr_anchor: Option<PointerAnchor<'ctx>>,

    current_function: Option<LLVMFunction<'ctx>>,
    function_tweaks: LLVMFunctionTweaks,
    function_stack_protector_ptr: Option<LLVMStackProtectorPointer<'ctx>>,
    variatic_context: LLVMVariaticContext<'a, 'ctx>,

    pending_defer_scopes: Vec<&'ctx [thrustc_ast::Ast<'ctx>]>,

    rt_scopes: Vec<Vec<rt_dealloc::RTPendingRelease<'ctx>>>,

    expression_optimizations: LLVMExpressionOptimization,

    diagnostician: Diagnostician,
    options: &'ctx CompilerOptions,
    file_options: &'ctx FileOptions<'ctx, 'ctx>,
}

impl<'a, 'ctx> LLVMCodeGenContext<'a, 'ctx> {
    pub fn new(
        module: &'a Module<'ctx>,
        context: &'ctx Context,
        builder: &'ctx Builder<'ctx>,
        target_data: &'ctx TargetData,
        target_triple: &'ctx TargetTriple,
        target_machine: &'a TargetMachine,
        target_abi: Option<&'ctx LLVMABIRepresentation<'ctx>>,
        diagnostician: Diagnostician,
        options: &'ctx CompilerOptions,
        file_options: &'ctx FileOptions<'ctx, 'ctx>,
        file: &'ctx CompilationUnit,
    ) -> Self {
        let dbg_context: Option<LLVMDebugContext> = if file_options.debug_mode() {
            Some(LLVMDebugContext::new(
                module,
                target_machine,
                file_options,
                file,
            ))
        } else {
            None
        };

        let target_triple_formatted: String = target_triple.as_str().to_string_lossy().to_string();

        let llvm_target_triple: LLVMTargetTriple = LLVMTargetTriple::new(target_triple_formatted);

        let variatic_context: LLVMVariaticContext =
            LLVMVariaticContext::new(module, context, builder, &llvm_target_triple, file, options);

        let mut target_info: TargetInfo = TargetInfo::new(llvm_target_triple);

        target_info.set_arc_memory_safety_enabled(options.is_arc_memory_safety_enabled());

        let atomic_context: LLVMAtomicCodeGenContext<'ctx> =
            LLVMAtomicCodeGenContext::new(builder, target_data, file, options);

        Self {
            module,
            context,
            builder,
            target_info,
            target_data,
            target_triple,
            target_machine,
            target_abi,
            dbg_context,

            table: LLVMSymbolsTable::new(),
            loop_ctx: LLVMLoopContext::new(),

            ctors: LLVMCtors::new(),
            dtors: LLVMDtors::new(),

            codegen_location: Vec::new(),

            atomic_context,
            local_llvm_names: HashSet::with_capacity(u8::MAX as usize),

            ptr_anchor: None,

            current_function: None,
            function_tweaks: LLVMFunctionTweaks::default(),
            function_stack_protector_ptr: None,
            variatic_context,

            pending_defer_scopes: Vec::with_capacity(u8::MAX as usize),

            rt_scopes: Vec::with_capacity(u8::MAX as usize),

            expression_optimizations: LLVMExpressionOptimization::new(),

            diagnostician,
            options,
            file_options,
        }
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    pub fn add_local_constant(&mut self, name: &'ctx str, symbol: SymbolAllocated<'ctx>) {
        if let Some(last_block) = self.table.get_mut_all_local_constants().last_mut() {
            last_block.insert(name, symbol);
        } else {
            abort::abort_codegen(
                self,
                "Failed to get the scope!",
                symbol.get_symbol_span(),
                std::path::PathBuf::from(file!()),
                line!(),
            );
        }
    }

    #[inline]
    pub fn add_global_constant(&mut self, name: &'ctx str, symbol: SymbolAllocated<'ctx>) {
        self.table.add_global_constant(name, symbol);
    }
}

impl LLVMCodeGenContext<'_, '_> {
    #[must_use]
    pub fn get_new_local_llvm_name(&mut self, base_name: &str) -> String {
        let base_name: String = format!("local.{}", base_name);

        if !self.local_llvm_names.contains(&base_name) {
            self.local_llvm_names.insert(base_name.clone());

            return base_name;
        }

        let mut attempt: usize = 0;

        loop {
            let mut discriminator: String =
                utils::generate_string(self, utils::SHORT_RANGE_OBFUSCATION);

            if discriminator.is_empty() {
                discriminator = attempt.to_string();
            }

            let name: String = format!(
                "local.{}.{}",
                discriminator,
                base_name.trim_start_matches("local.")
            );

            if !self.local_llvm_names.contains(&name) {
                self.local_llvm_names.insert(name.clone());

                return name;
            }

            attempt = attempt.saturating_add(1);
        }
    }

    #[inline]
    pub fn clear_local_llvm_names(&mut self) {
        self.local_llvm_names.clear();
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    pub fn add_local_static(&mut self, name: &'ctx str, symbol: SymbolAllocated<'ctx>) {
        if let Some(scope) = self.table.get_mut_all_local_statics().last_mut() {
            scope.insert(name, symbol);
        } else {
            abort::abort_codegen(
                self,
                "Failed to get the scope!",
                symbol.get_symbol_span(),
                std::path::PathBuf::from(file!()),
                line!(),
            )
        }
    }

    #[inline]
    pub fn add_global_static(&mut self, name: &'ctx str, static_: SymbolAllocated<'ctx>) {
        self.table.add_global_static(name, static_);
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn add_local_variable(&mut self, name: &'ctx str, symbol: SymbolAllocated<'ctx>) {
        if let Some(last_block) = self.table.get_mut_all_locals().last_mut() {
            last_block.insert(name, symbol);
        } else {
            abort::abort_codegen(
                self,
                "Failed to get the scope!",
                symbol.get_symbol_span(),
                std::path::PathBuf::from(file!()),
                line!(),
            )
        }
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    pub fn add_allocated_parameter(
        &mut self,
        name: &'ctx str,
        kind: &'ctx Type,
        ptr: PointerValue<'ctx>,
        span: Span,
    ) {
        let allocated_parameter: SymbolAllocated =
            SymbolAllocated::new(SymbolToAllocate::AllocatedParameter, kind, ptr.into(), span);

        self.table
            .add_allocated_parameter(name, allocated_parameter);
    }

    #[inline]
    pub fn add_parameter(
        &mut self,
        name: &'ctx str,
        ascii_name: String,
        kind: &'ctx Type,
        value: BasicValueEnum<'ctx>,
        span: Span,
    ) {
        let ascii_name: String = ascii_name.replace("\0", "");

        value.set_name(&ascii_name);

        let parameter: SymbolAllocated =
            SymbolAllocated::new(SymbolToAllocate::Parameter, kind, value, span);

        self.table.add_parameter(name, parameter);
    }

    #[inline]
    pub fn add_function(&mut self, name: &'ctx str, function: LLVMFunction<'ctx>) {
        self.table.add_function(name, function);
    }
}

impl LLVMCodeGenContext<'_, '_> {
    #[inline]
    pub fn begin_scope(&mut self) {
        self.table.begin_scope();
    }

    #[inline]
    pub fn end_scope(&mut self) {
        self.table.end_scope();

        self.pop_dbg_block_data();
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn push_pending_defer_scope(&mut self, scope: &'ctx [Ast<'ctx>]) {
        self.pending_defer_scopes.push(scope);
    }

    #[inline]
    pub fn push_pending_defer_node(&mut self, node: &'ctx Ast<'ctx>) {
        self.pending_defer_scopes.push(std::slice::from_ref(node));
    }

    #[inline]
    pub fn pop_pending_defer_scope(&mut self) {
        self.pending_defer_scopes.pop();
    }

    #[inline]
    pub fn pending_defer_scope_depth(&self) -> usize {
        self.pending_defer_scopes.len()
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn push_rt_scope(&mut self) {
        self.rt_scopes.push(Vec::new());
    }

    #[inline]
    pub fn pop_rt_scope(&mut self) -> Vec<crate::rt_dealloc::RTPendingRelease<'ctx>> {
        self.rt_scopes.pop().unwrap_or_default()
    }

    #[inline]
    pub fn rt_scope_depth(&self) -> usize {
        self.rt_scopes.len()
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn push_rt_release(&mut self, release: crate::rt_dealloc::RTPendingRelease<'ctx>) {
        if let Some(scope) = self.rt_scopes.last_mut() {
            scope.push(release);
        }
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn get_rt_scopes(&self) -> &[Vec<crate::rt_dealloc::RTPendingRelease<'ctx>>] {
        &self.rt_scopes
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn take_pending_defer_scopes(&mut self) -> Vec<&'ctx [Ast<'ctx>]> {
        std::mem::take(&mut self.pending_defer_scopes)
    }

    #[inline]
    pub fn set_pending_defer_scopes(&mut self, scopes: Vec<&'ctx [Ast<'ctx>]>) {
        self.pending_defer_scopes = scopes;
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn get_pending_defer_scopes(&self) -> &[&'ctx [Ast<'ctx>]] {
        &self.pending_defer_scopes
    }
}

impl<'a, 'ctx> LLVMCodeGenContext<'a, 'ctx> {
    #[inline]
    pub fn set_pointer_anchor(&mut self, anchor: PointerAnchor<'ctx>) {
        self.ptr_anchor = Some(anchor);
    }

    #[inline]
    pub fn mark_pointer_anchor(&mut self) {
        if let Some(anchor) = &mut self.ptr_anchor {
            anchor.triggered = true;
        }
    }

    #[inline]
    pub fn clear_pointer_anchor(&mut self) {
        self.ptr_anchor = None;
    }

    #[inline]
    pub fn set_current_function(&mut self, new_function: LLVMFunction<'ctx>) {
        self.current_function = Some(new_function);
    }

    #[inline]
    pub fn unset_current_function(&mut self) {
        self.current_function = None;
        self.reset_function_tweaks();
    }

    #[inline]
    pub fn set_function_stackguard_protector_pointer(&mut self, ptr: PointerValue<'ctx>) {
        self.function_stack_protector_ptr = Some(ptr);
    }

    #[inline]
    pub fn unset_function_stackguard_protector_pointer(&mut self) {
        self.function_stack_protector_ptr = None;
    }

    #[inline]
    pub fn get_variatic_context(&self) -> &LLVMVariaticContext<'a, 'ctx> {
        &self.variatic_context
    }

    #[inline]
    pub fn get_mut_variatic_context(&mut self) -> &mut LLVMVariaticContext<'a, 'ctx> {
        &mut self.variatic_context
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn get_function_tweaks(&self) -> &LLVMFunctionTweaks {
        &self.function_tweaks
    }

    #[inline]
    pub fn is_current_function_no_safe_math(&self) -> bool {
        self.function_tweaks.is_no_safe_math()
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn get_mut_function_tweaks(&mut self) -> &mut LLVMFunctionTweaks {
        &mut self.function_tweaks
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn set_function_tweaks(&mut self, tweaks: LLVMFunctionTweaks) {
        self.function_tweaks = tweaks;
    }

    #[inline]
    pub fn set_no_safe_math(&mut self, value: bool) {
        self.function_tweaks.set_no_safe_math(value);
    }

    #[inline]
    pub fn reset_function_tweaks(&mut self) {
        self.function_tweaks = LLVMFunctionTweaks::default();
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn add_ctor(&mut self, ctor: PointerValue<'ctx>, span: Span) {
        let last: Option<&(PointerValue, Span, u32)> = self.ctors.iter().last();

        let order: u32 = if let Some((_, _, counter)) = last {
            counter.saturating_add(1)
        } else {
            1
        };

        self.ctors.insert((ctor, span, order));
    }

    #[inline]
    pub fn add_dtor(&mut self, dtor: PointerValue<'ctx>, span: Span) {
        let last: Option<&(PointerValue, Span, u32)> = self.ctors.iter().last();

        let order: u32 = if let Some((_, _, counter)) = last {
            counter.saturating_add(1)
        } else {
            1
        };

        self.dtors.insert((dtor, span, order));
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn add_codegen_location(&mut self, location: CodeGenLocation) {
        self.codegen_location.push(location);
    }

    #[inline]
    pub fn pop_current_codegen_location(&mut self) {
        self.codegen_location.pop();
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn push_atomic_modificators(
        &mut self,
        modificators: thrustc_llvm_codegen_atomic::modificators::LLVMAtomicModificators,
    ) {
        self.atomic_context.push_atomic_modificators(modificators);
    }

    #[inline]
    pub fn pop_atomic_modificators(&mut self) {
        self.atomic_context.pop_atomic_modificators();
    }

    #[inline]
    pub fn get_atomic_modificators(
        &self,
    ) -> Option<thrustc_llvm_codegen_atomic::modificators::LLVMAtomicModificators> {
        self.atomic_context.get_atomic_modificators()
    }

    #[inline]
    pub fn get_atomic_context(&self) -> &LLVMAtomicCodeGenContext<'ctx> {
        &self.atomic_context
    }

    #[inline]
    pub fn get_mut_atomic_context(&mut self) -> &mut LLVMAtomicCodeGenContext<'ctx> {
        &mut self.atomic_context
    }
}

impl<'a, 'ctx> LLVMCodeGenContext<'a, 'ctx> {
    #[inline]
    pub fn get_llvm_module(&self) -> &'a Module<'ctx> {
        self.module
    }

    #[inline]
    pub fn get_llvm_context(&self) -> &'ctx Context {
        self.context
    }

    #[inline]
    pub fn get_llvm_builder(&self) -> &'ctx Builder<'ctx> {
        self.builder
    }

    #[inline]
    pub fn get_target_info(&self) -> &TargetInfo {
        &self.target_info
    }

    #[inline]
    pub fn get_target_data(&self) -> &TargetData {
        self.target_data
    }

    #[inline]
    pub fn get_target_triple(&self) -> &TargetTriple {
        self.target_triple
    }

    #[inline]
    pub fn get_target_machine(&self) -> &TargetMachine {
        self.target_machine
    }

    #[inline]
    pub fn get_debug_context(&self) -> Option<&LLVMDebugContext<'a, 'ctx>> {
        self.dbg_context.as_ref()
    }

    #[inline]
    pub fn get_compiler_options(&self) -> &CompilerOptions {
        self.options
    }

    #[inline]
    pub fn get_file_options(&self) -> &FileOptions<'ctx, 'ctx> {
        self.file_options
    }

    #[inline]
    pub fn get_loop_ctx(&self) -> &LLVMLoopContext<'ctx> {
        &self.loop_ctx
    }

    #[inline]
    pub fn get_pointer_anchor(&self) -> Option<&PointerAnchor<'ctx>> {
        self.ptr_anchor.as_ref()
    }

    #[inline]
    pub fn get_function_stack_protector_pointer(&self) -> Option<&PointerValue<'ctx>> {
        self.function_stack_protector_ptr.as_ref()
    }

    #[inline]
    pub fn get_llvm_ctors(&self) -> &LLVMCtors<'ctx> {
        &self.ctors
    }

    #[inline]
    pub fn get_llvm_dtors(&self) -> &LLVMDtors<'ctx> {
        &self.dtors
    }

    #[inline]
    pub fn get_table(&self) -> &LLVMSymbolsTable<'ctx> {
        &self.table
    }

    #[inline]
    pub fn get_codegen_location(&self) -> CodeGenLocation {
        *(self
            .codegen_location
            .last()
            .unwrap_or(&CodeGenLocation::None))
    }

    #[inline]
    pub fn get_current_function(&mut self, span: Span) -> LLVMFunction<'ctx> {
        self.current_function.clone().unwrap_or_else(|| {
            abort::abort_codegen(
                self,
                "Failed to compile a function internal reference!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
    }

    #[inline]
    pub fn get_last_builder_block(&mut self, span: Span) -> BasicBlock<'ctx> {
        self.builder.get_insert_block().unwrap_or_else(|| {
            abort::abort_codegen(
                self,
                "Failed to get the last builder block!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
    }
}

impl<'a, 'ctx> LLVMCodeGenContext<'a, 'ctx> {
    #[inline]
    pub fn get_mut_diagnostician(&mut self) -> &mut Diagnostician {
        &mut self.diagnostician
    }

    #[inline]
    pub fn get_mut_target_info(&mut self) -> &mut TargetInfo {
        &mut self.target_info
    }

    #[inline]
    pub fn get_mut_loop_context(&mut self) -> &mut LLVMLoopContext<'ctx> {
        &mut self.loop_ctx
    }

    #[inline]
    pub fn get_mut_debug_context(&mut self) -> Option<&mut LLVMDebugContext<'a, 'ctx>> {
        self.dbg_context.as_mut()
    }

    #[inline]
    pub fn get_mut_pointer_anchor(&mut self) -> Option<&mut PointerAnchor<'ctx>> {
        self.ptr_anchor.as_mut()
    }
}

impl<'a, 'ctx> LLVMCodeGenContext<'a, 'ctx> {
    #[inline]
    pub fn get_abi(&self) -> Option<&'ctx LLVMABIRepresentation<'ctx>> {
        self.target_abi
    }

    #[inline]
    pub fn has_abi(&self) -> bool {
        self.target_abi.is_some()
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn start_function_debug_data(&mut self, dbg_proto: &LLVMDBGFunction<'ctx>) {
        let mut dbg_opt: Option<LLVMDebugContext<'_, '_>> = self.dbg_context.take();

        if let Some(ref mut dbg) = dbg_opt {
            dbg.dispatch_function_debug_data(dbg_proto, self);
        }

        self.dbg_context = dbg_opt;
    }

    #[inline]
    pub fn finish_function_debug_data(&mut self) {
        if let Some(dbg_context) = self.get_mut_debug_context() {
            dbg_context.finish_subprogram();
        }
    }

    #[inline]
    pub fn add_dbg_block_data(&mut self, span: Span) {
        let mut dbg_opt: Option<LLVMDebugContext<'_, '_>> = self.dbg_context.take();

        if let Some(ref mut dbg) = dbg_opt {
            dbg.add_dbg_block(span);
        }

        self.dbg_context = dbg_opt;
    }

    #[inline]
    pub fn pop_dbg_block_data(&mut self) {
        let mut dbg_opt: Option<LLVMDebugContext<'_, '_>> = self.dbg_context.take();

        if let Some(ref mut dbg) = dbg_opt {
            dbg.pop_dbg_block();
        }

        self.dbg_context = dbg_opt;
    }

    #[inline]
    pub fn mark_dbg_location(&mut self, span: Span) {
        let mut dbg_opt: Option<LLVMDebugContext<'_, '_>> = self.dbg_context.take();

        if let Some(ref mut dbg) = dbg_opt {
            dbg.add_dbg_location(self, span);
        }

        self.dbg_context = dbg_opt;
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    pub fn emit_local_debug_declare(
        &mut self,
        name: &str,
        kind: &Type,
        llvm_type: BasicTypeEnum<'ctx>,
        storage: PointerValue<'ctx>,
        span: Span,
    ) {
        let mut dbg_opt: Option<LLVMDebugContext<'_, '_>> = self.dbg_context.take();

        if let Some(ref mut dbg) = dbg_opt {
            let ty: inkwell::debug_info::DIType<'ctx> =
                typegeneration::compile_as_dbg_type(dbg, kind, llvm_type);

            dbg.emit_auto_variable(self, name, span, ty, storage);
        }

        self.dbg_context = dbg_opt;
    }

    pub fn emit_parameter_debug(
        &mut self,
        name: &str,
        position: u32,
        kind: &Type,
        llvm_type: BasicTypeEnum<'ctx>,
        value: BasicValueEnum<'ctx>,
        span: Span,
    ) {
        let mut dbg_opt: Option<LLVMDebugContext<'_, '_>> = self.dbg_context.take();

        if let Some(ref mut dbg) = dbg_opt {
            let ty: inkwell::debug_info::DIType<'ctx> =
                typegeneration::compile_as_dbg_type(dbg, kind, llvm_type);

            dbg.emit_parameter_variable(self, name, position, span, ty, value);
        }

        self.dbg_context = dbg_opt;
    }

    pub fn emit_global_debug(
        &mut self,
        global: GlobalValue<'ctx>,
        name: &str,
        linkage: &str,
        kind: &Type,
        llvm_type: BasicTypeEnum<'ctx>,
        span: Span,
    ) {
        let mut dbg_opt: Option<LLVMDebugContext<'_, '_>> = self.dbg_context.take();

        if let Some(ref mut dbg) = dbg_opt {
            let ty: inkwell::debug_info::DIType<'ctx> =
                typegeneration::compile_as_dbg_type(dbg, kind, llvm_type);

            dbg.emit_global_variable(self, global, name, linkage, span, ty);
        }

        self.dbg_context = dbg_opt;
    }
}

impl<'ctx> LLVMCodeGenContext<'_, 'ctx> {
    #[inline]
    pub fn get_expressions_optimizations(&self) -> &LLVMExpressionOptimization {
        &self.expression_optimizations
    }

    #[inline]
    pub fn get_mut_expressions_optimizations(&mut self) -> &mut LLVMExpressionOptimization {
        &mut self.expression_optimizations
    }
}

#[derive(Debug, Clone, Copy)]
pub enum CodeGenLocation {
    LValue,
    RValue,

    CallArgExpr,

    None,
}

impl CodeGenLocation {
    #[inline]
    pub fn to_abi_representation(&self) -> LLVMABICodeGenLocation {
        match self {
            CodeGenLocation::CallArgExpr => LLVMABICodeGenLocation::CallArgExpr,
            CodeGenLocation::LValue => LLVMABICodeGenLocation::LValue,
            CodeGenLocation::RValue => LLVMABICodeGenLocation::RValue,
            CodeGenLocation::None => LLVMABICodeGenLocation::None,
        }
    }

    #[inline]
    pub fn is_direct_behavior(&self) -> bool {
        matches!(self, CodeGenLocation::LValue)
    }

    #[inline]
    pub fn is_load_behavior(&self) -> bool {
        matches!(self, CodeGenLocation::CallArgExpr | CodeGenLocation::RValue)
    }
}
