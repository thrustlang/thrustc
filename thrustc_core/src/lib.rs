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

pub mod cleaner;
pub mod emit;
pub mod emitters;
pub mod file;
pub mod finisher;
pub mod interrupt;
pub mod linkage;
pub mod print;
pub mod printers;
pub mod rt;
pub mod starter;
pub mod utils;
pub mod validate;

use inkwell::OptimizationLevel;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::execution_engine::ExecutionEngine;
use inkwell::memory_buffer::MemoryBuffer;
use inkwell::module::Module;
use inkwell::targets::InitializationConfig;
use inkwell::targets::Target;
use inkwell::targets::TargetData;
use inkwell::targets::TargetMachine;
use inkwell::targets::TargetTriple;

use thrustc_ast::Ast;
use thrustc_backends::ThrustOptimization;
use thrustc_backends::llvm::LLVMBackend;
use thrustc_backends::llvm::Sanitizer;
use thrustc_backends::llvm::jit;
use thrustc_backends::llvm::jit::JITConfiguration;
use thrustc_backends::llvm::target::LLVMTarget;
use thrustc_builtins::BuiltinRegistry;
use thrustc_code_location::Span;
use thrustc_diagnostician::Diagnostician;
use thrustc_directive::{FileDirectives, FileOptions};
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_lexer::Lexer;
use thrustc_llvm_abi_representation::LLVMABIRepresentation;
use thrustc_llvm_call_conventions_checker::LLVMCallConventionsChecker;
use thrustc_llvm_codegen::context::LLVMCodeGenContext;
use thrustc_llvm_codegen::jit::LLVMJITCompiler;
use thrustc_llvm_codegen::optimizer::LLVMOptimizationConfig;
use thrustc_llvm_codegen::optimizer::LLVMOptimizerFlags;
use thrustc_llvm_codegen::optimizer::LLVMOptimizerPasses;
use thrustc_llvm_compiler_intrinsic_checker::LLVMIntrinsicChecker;
use thrustc_llvm_target_triple::LLVMTargetTriple;
use thrustc_options::CompilationPhase;
use thrustc_options::CompilationUnit;
use thrustc_options::CompilerOptions;
use thrustc_options::Emited;
use thrustc_options::linkage::LinkingCompilersConfiguration;
use thrustc_parser::Parser;
use thrustc_parser::ParserContext;
use thrustc_preprocessor::Preprocessor;
use thrustc_preprocessor::registry::ModuleCacheScope;
use thrustc_preprocessor::registry::ModuleRegistry;
use thrustc_preprocessor::registry::SharedModuleRegistry;
use thrustc_semantic_analysis::SemanticAnalysis;
use thrustc_typesystem::type_layout::TargetInfo;

use crate::file::{FileCompilation, FileCompilationFailure, FileCompilationMessage};

#[derive(Debug)]
pub struct ThrustCompiler<'thrustc> {
    /// Archivos objeto listos para ser enlazados, en orden de compilación.
    linked_objects: Vec<std::path::PathBuf>,
    unready: &'thrustc [CompilationUnit],

    /// Ruta del archivo fuente -> ruta del archivo objeto generado.
    /// Índice de deduplicación: cuando se reprocesa una unidad (p. ej., un módulo
    /// recompilado tras quedar pendientes instanciaciones genéricas), su archivo
    /// objeto anterior se reemplaza para que el enlazador no encuentre símbolos duplicados.
    source_to_object: std::collections::HashMap<std::path::PathBuf, std::path::PathBuf>,
    compiled_std_modules: std::collections::HashSet<std::path::PathBuf>,
    module_registry: SharedModuleRegistry,
    linked_sanitizers: Vec<Sanitizer>,

    file_output_requested: bool,
    requires_arc_runtime: bool,

    options: &'thrustc CompilerOptions,

    linking_time: std::time::Duration,
    thrustc_frontend_time: std::time::Duration,
    thrustc_backend_time: std::time::Duration,
    thrustc_time: std::time::Duration,
    file_frontend_time: std::time::Duration,
    file_backend_time: std::time::Duration,
}

pub type CompileTime = (
    bool,
    std::time::Duration,
    std::time::Duration,
    std::time::Duration,
    std::time::Duration,
);

impl<'thrustc> ThrustCompiler<'thrustc> {
    pub fn new(units: &'thrustc [CompilationUnit], options: &'thrustc CompilerOptions) -> Self {
        let module_cache_scope: ModuleCacheScope = ModuleCacheScope::from_options(options);

        let registry: SharedModuleRegistry = std::sync::Arc::new(std::sync::RwLock::new(
            ModuleRegistry::with_scope(module_cache_scope),
        ));

        Self::with_module_registry(units, options, registry)
    }

    pub fn with_module_registry(
        units: &'thrustc [CompilationUnit],
        options: &'thrustc CompilerOptions,
        module_registry: SharedModuleRegistry,
    ) -> Self {
        Self {
            linked_objects: Vec::with_capacity(units.len()),
            unready: units,

            source_to_object: std::collections::HashMap::with_capacity(units.len()),
            compiled_std_modules: std::collections::HashSet::with_capacity(u8::MAX as usize),
            module_registry,
            linked_sanitizers: Vec::with_capacity(5),

            file_output_requested: false,
            requires_arc_runtime: false,

            options,

            linking_time: std::time::Duration::default(),
            thrustc_frontend_time: std::time::Duration::default(),
            thrustc_backend_time: std::time::Duration::default(),
            thrustc_time: std::time::Duration::default(),
            file_frontend_time: std::time::Duration::default(),
            file_backend_time: std::time::Duration::default(),
        }
    }
}

impl ThrustCompiler<'_> {
    pub fn compile(&mut self) -> CompileTime {
        thrustc_generics::reset_pending_instantiations();

        if self.unready.is_empty() {
            thrustc_logging::print_critical_error(
                thrustc_logging::LoggingType::Error,
                "No input files",
            );
        }

        if self.get_compilation_options().llvm() {
            Target::initialize_all(&InitializationConfig::default());

            let is_jit: bool = self
                .get_compilation_options()
                .get_llvm_backend()
                .is_execution_in_jit();

            {
                let use_one_compilation_serial_pending: bool =
                    is_jit || self.get_compilation_options().get_compiler_workers() <= 1;

                let _serial_pending_guard: Option<thrustc_generics::SerialPendingGuard> =
                    if use_one_compilation_serial_pending {
                        Some(thrustc_generics::SerialPendingGuard::new())
                    } else {
                        None
                    };
            }

            if is_jit {
                return self.compile_jit_llvm();
            } else {
                return self.compile_aot_llvm();
            }
        } else {
            thrustc_logging::print_warning(
                thrustc_logging::LoggingType::Warning,
                "Unrecognizable code generator selection. You should select either LLVM or GCC.",
            );
        }

        let compiler_report: CompileTime = (
            false,
            self.thrustc_time,
            self.thrustc_frontend_time,
            self.thrustc_backend_time,
            self.linking_time,
        );

        compiler_report
    }
}

impl ThrustCompiler<'_> {
    fn discover_std_modules(&mut self) {
        for file in self.unready.iter() {
            let Ok(tokens) = Lexer::lex_for_preprocessor(file, self.options) else {
                continue;
            };

            let Ok(directives) = thrustc_directive::apply_file_directives(
                &tokens,
                self.options.get_compiler_features(),
            ) else {
                continue;
            };

            let file_options: FileOptions<'_, '_> = FileOptions::new(self.options, &directives);

            let mut preprocessor: Preprocessor =
                Preprocessor::with_module_registry(self.module_registry.clone());

            let builtins: BuiltinRegistry = {
                let llvm_backend: &LLVMBackend = self.options.get_llvm_backend();
                let mut target_info: TargetInfo =
                    TargetInfo::new(llvm_backend.get_normalized_target_triple_with_cpu());

                target_info
                    .set_arc_memory_safety_enabled(self.options.is_arc_memory_safety_enabled());

                thrustc_builtins::default_registry(target_info)
            };

            let _ = preprocessor.discover_modules(&tokens, &file_options, file, &builtins);
        }
    }

    fn discover_file_modules_for_jit(&self, file: &CompilationUnit) -> Vec<std::path::PathBuf> {
        let Ok(tokens) = Lexer::lex_for_preprocessor(file, self.options) else {
            return Vec::new();
        };

        let Ok(directives) =
            thrustc_directive::apply_file_directives(&tokens, self.options.get_compiler_features())
        else {
            return Vec::new();
        };

        let file_options: FileOptions<'_, '_> = FileOptions::new(self.options, &directives);

        let mut preprocessor: Preprocessor =
            Preprocessor::with_module_registry(self.module_registry.clone());

        let builtins: BuiltinRegistry = {
            let llvm_backend: &LLVMBackend = self.options.get_llvm_backend();

            let mut target_info: TargetInfo =
                TargetInfo::new(llvm_backend.get_normalized_target_triple_with_cpu());

            target_info.set_arc_memory_safety_enabled(self.options.is_arc_memory_safety_enabled());

            thrustc_builtins::default_registry(target_info)
        };

        let Ok(modules) = preprocessor.discover_modules(&tokens, &file_options, file, &builtins)
        else {
            return Vec::new();
        };

        let std_paths: std::collections::HashSet<std::path::PathBuf> =
            thrustc_preprocessor::std_library::get_imported_std_module_paths()
                .into_iter()
                .map(|path| path.canonicalize().unwrap_or(path))
                .collect();

        let own_path: std::path::PathBuf = file
            .get_path()
            .canonicalize()
            .unwrap_or_else(|_| file.get_path().to_path_buf());

        let mut paths: Vec<std::path::PathBuf> = Vec::new();
        let mut stack: Vec<&thrustc_preprocessor::module::Module> = modules.iter().collect();

        while let Some(module) = stack.pop() {
            let path: std::path::PathBuf = module
                .get_path()
                .canonicalize()
                .unwrap_or_else(|_| module.get_path().to_path_buf());

            if module.get_path().is_file() && path != own_path && !std_paths.contains(&path) {
                paths.push(path);
            }

            for submodule in module.get_submodules() {
                stack.push(submodule);
            }
        }

        paths.sort();
        paths.dedup();

        paths
    }

    fn discover_project_modules_jit(&mut self) -> Vec<std::path::PathBuf> {
        let unready_paths: std::collections::HashSet<std::path::PathBuf> = self
            .unready
            .iter()
            .map(|file| {
                file.get_path()
                    .canonicalize()
                    .unwrap_or_else(|_| file.get_path().to_path_buf())
            })
            .collect();

        let mut paths: Vec<std::path::PathBuf> = Vec::new();

        for file in self.unready.iter() {
            paths.extend(self.discover_file_modules_for_jit(file));
        }

        paths.retain(|path| !unready_paths.contains(path));
        paths.sort();
        paths.dedup();

        paths
    }
}

impl ThrustCompiler<'_> {
    fn compile_module_paths(&mut self, paths: &[std::path::PathBuf]) -> bool {
        if paths.len() <= 1 || self.get_compilation_options().get_compiler_workers() <= 1 {
            let mut it_failed: bool = false;

            for path in paths.iter() {
                let name: String = path
                    .file_name()
                    .map_or_else(String::new, |name| name.to_string_lossy().to_string());

                let base_name: String = path.file_stem().map_or_else(String::new, |base_name| {
                    base_name.to_string_lossy().to_string()
                });

                let content: String = thrustc_reader::get_file_source_code(path);

                let unit: CompilationUnit =
                    CompilationUnit::new(name, path.to_path_buf(), content, base_name);

                it_failed |= self.compile_file_with_llvm_aot(&unit).is_err();
            }

            return it_failed;
        }

        let mut units: Vec<CompilationUnit> = Vec::with_capacity(paths.len());

        for path in paths.iter() {
            let name: String = path
                .file_name()
                .map_or_else(String::new, |name| name.to_string_lossy().to_string());

            let base_name: String = path.file_stem().map_or_else(String::new, |base_name| {
                base_name.to_string_lossy().to_string()
            });

            let content: String = thrustc_reader::get_file_source_code(path);

            units.push(CompilationUnit::new(
                name,
                path.to_path_buf(),
                content,
                base_name,
            ));
        }

        self.compiler_file_units_in_parallel(&units)
    }
}

impl ThrustCompiler<'_> {
    fn compile_modules_jit<'a>(
        &mut self,
        context: &'a Context,
    ) -> Result<Vec<(std::path::PathBuf, Module<'a>)>, ()> {
        let mut modules: Vec<(std::path::PathBuf, Module<'a>)> = Vec::new();
        let mut pending: Vec<std::path::PathBuf> = self.discover_project_modules_jit();
        let mut compiled: std::collections::HashSet<std::path::PathBuf> =
            std::collections::HashSet::new();

        while let Some(path) = pending.pop() {
            let canonical: std::path::PathBuf =
                path.canonicalize().unwrap_or_else(|_| path.clone());

            if !compiled.insert(canonical) {
                continue;
            }

            let name: String = path
                .file_name()
                .map_or_else(String::new, |name| name.to_string_lossy().to_string());

            let base_name: String = path.file_stem().map_or_else(String::new, |base_name| {
                base_name.to_string_lossy().to_string()
            });

            let content: String = thrustc_reader::get_file_source_code(&path);

            let unit: CompilationUnit =
                CompilationUnit::new(name, path.to_path_buf(), content, base_name);

            pending.extend(self.discover_file_modules_for_jit(&unit));

            if let Some(compiled_module) = self.compiler_file_unit_in_jit(context, &unit)? {
                modules.push(compiled_module);
            }
        }

        Ok(modules)
    }

    fn compile_imported_std(&mut self) -> Result<(), ()> {
        loop {
            let mut pending: Vec<std::path::PathBuf> =
                thrustc_preprocessor::std_library::get_imported_std_module_paths()
                    .into_iter()
                    .filter(|path| path.is_file() && !self.compiled_std_modules.contains(path))
                    .collect();

            pending.sort();
            pending.dedup();

            if pending.is_empty() {
                break;
            }

            for path in pending.iter() {
                self.compiled_std_modules.insert(path.clone());
            }

            if self.compile_module_paths(&pending) {
                return Err(());
            }
        }

        Ok(())
    }

    fn compile_imported_std_jit<'a>(
        &mut self,
        context: &'a Context,
    ) -> Result<Vec<(std::path::PathBuf, Module<'a>)>, ()> {
        if thrustc_preprocessor::std_library::get_imported_std_module_paths().is_empty() {
            return Ok(Vec::with_capacity(0));
        }

        let mut modules: Vec<(std::path::PathBuf, Module<'a>)> =
            Vec::with_capacity(u8::MAX as usize);

        let mut compiled_paths: std::collections::HashSet<std::path::PathBuf> =
            std::collections::HashSet::new();

        loop {
            let mut pending: Vec<std::path::PathBuf> = Vec::new();

            for path in thrustc_preprocessor::std_library::get_imported_std_module_paths() {
                if path.is_file() && compiled_paths.insert(path.clone()) {
                    pending.push(path);
                }
            }

            if pending.is_empty() {
                break;
            }

            for path in pending.iter() {
                if !path.is_file() {
                    continue;
                }

                let name: String = path
                    .file_name()
                    .map_or_else(String::new, |name| name.to_string_lossy().to_string());

                let base_name: String = path.file_stem().map_or_else(String::new, |base_name| {
                    base_name.to_string_lossy().to_string()
                });

                let content: String = thrustc_reader::get_file_source_code(path);

                let unit: CompilationUnit =
                    CompilationUnit::new(name, path.to_path_buf(), content, base_name);

                if let Some(compiled) = self.compiler_file_unit_in_jit(context, &unit)? {
                    modules.push(compiled);
                }
            }
        }

        Ok(modules)
    }

    fn compiler_file_unit_in_jit<'a>(
        &mut self,
        context: &'a Context,
        unit: &CompilationUnit,
    ) -> Result<Option<(std::path::PathBuf, Module<'a>)>, ()> {
        let compiled_file: either::Either<MemoryBuffer, ()> =
            self.compile_file_with_llvm_jit(unit)?;

        let Some(memory_buffer) = compiled_file.left() else {
            return Ok(None);
        };

        let module: Module<'a> = context
            .create_module_from_ir(memory_buffer)
            .map_err(|error| {
                thrustc_logging::print_error(
                    thrustc_logging::LoggingType::Error,
                    &format!(
                        "The JIT could not parse the bitcode of '{}': '{}'.",
                        unit.get_path().display(),
                        error
                    ),
                );
            })?;

        let module_path: std::path::PathBuf = unit
            .get_path()
            .canonicalize()
            .unwrap_or_else(|_| unit.get_path().to_path_buf());

        Ok(Some((module_path, module)))
    }
}

impl<'thrustc> ThrustCompiler<'thrustc> {
    fn compile_aot_llvm(&mut self) -> CompileTime {
        cleaner::auto_clean(self.get_compilation_options());

        self.discover_std_modules();

        if self.compile_imported_std().is_err() {
            return (
                true,
                self.thrustc_time,
                self.thrustc_frontend_time,
                self.thrustc_backend_time,
                self.linking_time,
            );
        }

        let units: &[CompilationUnit] = self.unready;

        let mut it_failed: bool = self.compiler_file_units_in_parallel(units);

        let mut pending_std_paths: Vec<std::path::PathBuf> =
            thrustc_preprocessor::std_library::get_imported_std_module_paths()
                .into_iter()
                .filter(|path| path.is_file() && !self.compiled_std_modules.contains(path))
                .collect();

        pending_std_paths.sort();
        pending_std_paths.dedup();

        let has_pending_std: bool = !pending_std_paths.is_empty();

        if has_pending_std && self.compile_imported_std().is_err() {
            it_failed = true;
        }

        it_failed = it_failed
            || self
                .reprocess_pending_generics_type_instantiations_in_parallel()
                .is_err();

        let output_requested: bool = self.get_compilation_options().was_printed()
            || self.get_compilation_options().was_emited()
            || self.file_output_requested;

        it_failed = it_failed || (self.get_compiled_files().is_empty() && !output_requested);

        if it_failed {
            return (
                it_failed,
                self.thrustc_time,
                self.thrustc_frontend_time,
                self.thrustc_backend_time,
                self.linking_time,
            );
        }

        if output_requested {
            return (
                false,
                self.thrustc_time,
                self.thrustc_frontend_time,
                self.thrustc_backend_time,
                self.linking_time,
            );
        }

        starter::linking_phase(self.get_compilation_options(), self.get_compiled_files());

        let linking_compiler_config: &LinkingCompilersConfiguration =
            self.options.get_linking_compilers_configuration();

        if linking_compiler_config.get_use_clang() {
            it_failed = linkage::link_with_clang(self).is_err();
        } else if linking_compiler_config.get_use_gcc() {
            it_failed = linkage::link_with_gcc(self).is_err();
        } else {
            thrustc_logging::print_warning(
                thrustc_logging::LoggingType::Warning,
                "Unknown linking method, ignoring linking.",
            );
        }

        (
            it_failed,
            self.thrustc_time,
            self.thrustc_frontend_time,
            self.thrustc_backend_time,
            self.linking_time,
        )
    }

    fn compile_file_with_llvm_aot(&mut self, file: &CompilationUnit) -> Result<(), ()> {
        let file_time: std::time::Instant = std::time::Instant::now();
        let frontend_time: std::time::Instant = std::time::Instant::now();

        starter::archive_compilation_unit(self.get_compilation_options(), file);

        let llvm_backend: &LLVMBackend = self.options.get_llvm_backend();
        let build_dir: &std::path::PathBuf = self.options.get_build_dir();

        let Ok(tokens) = Lexer::lex(file, self.options) else {
            return interrupt::archive_compilation_module(self, file, file_time);
        };

        let directives: FileDirectives = match thrustc_directive::apply_file_directives(
            &tokens,
            self.options.get_compiler_features(),
        ) {
            Ok(directives) => directives,
            Err(error) => {
                let mut diagnostician: Diagnostician = Diagnostician::new(file, self.options);

                diagnostician.dispatch_diagnostic(&error, thrustc_logging::LoggingType::Error);

                return interrupt::archive_compilation_module(self, file, file_time);
            }
        };

        let file_options: FileOptions<'_, '_> = FileOptions::new(self.options, &directives);

        if file_options.is_arc_memory_safety_enabled() {
            self.requires_arc_runtime = true;
        }

        self.register_linked_sanitizer(&file_options);

        self.file_output_requested |=
            !directives.emit().is_empty() || !directives.print().is_empty();

        self.update_thrustc_frontend_time(frontend_time.elapsed());

        if print::before_frontend(self, &file_options, file, Emited::Tokens(&tokens))? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if emit::before_frontend(
            self,
            &file_options,
            build_dir,
            file,
            Emited::Tokens(&tokens),
        )? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if file_options.stop_compilation_at(CompilationPhase::Lexer) {
            return finisher::archive_compilation(self, file_time, file);
        }

        let mut builtins: BuiltinRegistry = {
            let llvm_backend: &LLVMBackend = self.options.get_llvm_backend();

            let mut target_info: TargetInfo =
                TargetInfo::new(llvm_backend.get_normalized_target_triple_with_cpu());

            target_info.set_arc_memory_safety_enabled(self.options.is_arc_memory_safety_enabled());

            thrustc_builtins::default_registry(target_info)
        };

        let mut preprocessor: Preprocessor =
            Preprocessor::with_module_registry(self.module_registry.clone());

        let modules: Result<&[thrustc_preprocessor::module::Module], ()> =
            preprocessor.generate_modules(&tokens, &file_options, file, &builtins);

        self.update_thrustc_frontend_time(frontend_time.elapsed());

        if modules.is_err() {
            return interrupt::archive_compilation_module(self, file, file_time);
        }

        let modules: &[thrustc_preprocessor::module::Module] = modules.map_err(|_| {
            let _ = interrupt::archive_compilation_unit_with_message(
                self,
                thrustc_logging::LoggingType::Error,
                "Failed to get all modules from the preprocessor. Maybe this is a issue.",
                file,
                file_time,
            );
        })?;

        let parser: (ParserContext, bool) = Parser::parse(
            &tokens,
            modules,
            file,
            self.options,
            &file_options,
            &mut builtins,
        );

        let parser_result: (ParserContext, bool) = parser;
        let parser_failed: bool = parser_result.1;

        let parser_context: ParserContext = parser_result.0;

        let ast: &[Ast] = parser_context.get_ast();

        if let Some(issue) = thrustc_errors::simd::check_simd_usage_issue(ast, || {
            self.options.get_llvm_backend().validate_cpu_features()
        }) {
            let mut diagnostician: Diagnostician = Diagnostician::new(file, self.options);

            diagnostician.dispatch_diagnostic(&issue, thrustc_logging::LoggingType::Error);

            return interrupt::archive_compilation_module(self, file, file_time);
        }

        if emit::before_frontend(self, &file_options, build_dir, file, Emited::Ast(ast))? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if print::before_frontend(self, &file_options, file, Emited::Ast(ast))? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if file_options.stop_compilation_at(CompilationPhase::Parser) {
            return finisher::archive_compilation(self, file_time, file);
        }

        {
            let mut semantic_analysis: SemanticAnalysis<'_> =
                SemanticAnalysis::new(ast, file, &file_options, parser_context.get_symbols());

            let semantic_analysis_failed: either::Either<bool, ()> =
                semantic_analysis.execute(parser_failed);

            self.update_thrustc_frontend_time(frontend_time.elapsed());

            match semantic_analysis_failed {
                either::Either::Left(semantic_analysis_failed) => {
                    if parser_failed || semantic_analysis_failed {
                        return interrupt::archive_compilation_module(self, file, file_time);
                    }
                }
                either::Either::Right(()) => {
                    return finisher::archive_compilation(self, file_time, file);
                }
            }
        }

        {
            let mut intrinsic_checker: LLVMIntrinsicChecker<'_> =
                LLVMIntrinsicChecker::new(ast, file, self.options);

            let mut call_conv_checker: LLVMCallConventionsChecker<'_> =
                LLVMCallConventionsChecker::new(ast, self.options, file);

            let intrinsic_checker_fail: bool = intrinsic_checker.analyze();

            self.update_thrustc_frontend_time(frontend_time.elapsed());

            if file_options.stop_compilation_at(CompilationPhase::LLVMIntrinsicChecker) {
                return finisher::archive_compilation(self, file_time, file);
            }

            let call_convention_checker_fail: bool = call_conv_checker.analyze();

            self.update_thrustc_frontend_time(frontend_time.elapsed());

            if file_options.stop_compilation_at(CompilationPhase::LLVMCallConventionChecker) {
                return finisher::archive_compilation(self, file_time, file);
            }

            if intrinsic_checker_fail || call_convention_checker_fail {
                return interrupt::archive_compilation_module(self, file, file_time);
            }
        }

        if print::after_frontend(self, &file_options, file, Emited::Ast(ast))? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if emit::after_frontend(self, &file_options, build_dir, file, Emited::Ast(ast))? {
            return finisher::archive_compilation(self, file_time, file);
        }

        let backend_time: std::time::Instant = std::time::Instant::now();

        let target: &LLVMTarget = llvm_backend.get_target();
        let llvm_triple: &TargetTriple = target.get_target_triple();

        let llvm_target_triple: LLVMTargetTriple =
            llvm_backend.get_normalized_target_triple_with_cpu();

        let (llvm_cpu_name, llvm_cpu_features): (&str, &str) = llvm_backend.get_cross_target_cpu();

        let compiler_optimization: ThrustOptimization = file_options.optimization();
        let llvm_opt: OptimizationLevel = compiler_optimization.to_llvm_opt();

        let target: Target = Target::from_triple(llvm_triple).map_err(|_| {
            let _ = interrupt::archive_compilation_unit_with_message(
                self,
                thrustc_logging::LoggingType::Error,
                "The compiler couldn't be configured correctly. The target is possibly unrecognizable. Try again another target or try to fix it.",
                file,
                file_time,
            );
        })?;

        if !target.has_target_machine() {
            interrupt::archive_compilation_unit_with_message(
                self,
                thrustc_logging::LoggingType::Error,
                "The compiler couldn't be configured correctly. The specified target cannot be used for code generation. Try with another target.",
                file,
                file_time,
            )?;
        }

        let target_machine: TargetMachine = target
            .create_target_machine(
                llvm_triple,
                llvm_cpu_name,
                llvm_cpu_features,
                llvm_opt,
                file_options.reloc_model(),
                file_options.code_model(),
            )
            .ok_or_else(|| {
                let _ = interrupt::archive_compilation_unit_with_message(
                    self,
                    thrustc_logging::LoggingType::Error,
                    "The compiler couldn't be configured correctly. Possibly the target is not supported for code generation.",
                    file,
                    file_time,
                );
            })?;

        let mut target_info: TargetInfo = TargetInfo::new(llvm_target_triple.clone());

        target_info.set_arc_memory_safety_enabled(self.options.is_arc_memory_safety_enabled());

        let raw_data_layout: String = target_machine
            .get_target_data()
            .get_data_layout()
            .as_str()
            .to_string_lossy()
            .into_owned();

        let data_layout: String = target_info.normalize_llvm_data_layout(&raw_data_layout);

        let target_data: TargetData = TargetData::create(&data_layout);

        let target_triple: TargetTriple = target_machine.get_triple();

        let mut target_abi: Option<LLVMABIRepresentation> = thrustc_llvm_abi::get_abi(
            self.options.abi_configuration().get_specific_abi(),
            file,
            self.options,
            &llvm_target_triple,
            &target_info,
            &target_data,
        );

        if self.options.abi_configuration().is_disable() {
            target_abi = None;
        }

        let llvm_context: Context = Context::create();
        let llvm_builder: Builder = llvm_context.create_builder();
        let llvm_module: Module = llvm_context.create_module(file.get_name());

        llvm_module.set_triple(llvm_triple);
        llvm_module.set_data_layout(&target_data.get_data_layout());

        let mut llvm_codegen_context: LLVMCodeGenContext = LLVMCodeGenContext::new(
            &llvm_module,
            &llvm_context,
            &llvm_builder,
            &target_data,
            &target_triple,
            &target_machine,
            target_abi.as_ref(),
            Diagnostician::new(file, self.options),
            self.options,
            &file_options,
            file,
        );

        thrustc_llvm_codegen::LLVMCompiler::compile(&mut llvm_codegen_context, ast);

        validate::llvm_codegen(&llvm_module, file)?;

        self.update_thrustc_backend_time(backend_time.elapsed());

        if print::llvm_before_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            file,
            file_time,
        )? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if emit::llvm_before_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            build_dir,
            file,
            file_time,
        )? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if file_options.stop_compilation_at(CompilationPhase::LLVMCodegen) {
            return finisher::archive_compilation(self, file_time, file);
        }

        self.update_thrustc_backend_time(backend_time.elapsed());

        let llvm_optimizer_config: LLVMOptimizationConfig = LLVMOptimizationConfig::new(
            compiler_optimization,
            file_options.sanitizer(),
            file_options.symbol_linkage_strategy(),
            file_options.denormal_fp(),
            file_options.denormal_fp_32(),
        );

        let llvm_optimizer_passes: LLVMOptimizerPasses<'_> = LLVMOptimizerPasses::new(
            file_options.opt_passes(),
            file_options.modificator_opt_passes(),
        );

        let llvm_optimizer_flags: LLVMOptimizerFlags = LLVMOptimizerFlags::new(
            file_options.omit_default_optimizations(),
            file_options.disable_all_sanitizers(),
        );

        thrustc_llvm_codegen::optimizer::LLVMOptimizer::new(
            &llvm_module,
            &llvm_context,
            &target_machine,
            llvm_optimizer_config,
            llvm_optimizer_flags,
            llvm_optimizer_passes,
        )
        .optimize();

        self.update_thrustc_backend_time(backend_time.elapsed());

        if print::llvm_after_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            file,
            file_time,
        )? {
            return finisher::archive_compilation(self, file_time, file);
        }

        if emit::llvm_after_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            build_dir,
            file,
            file_time,
        )? {
            return finisher::archive_compilation(self, file_time, file);
        }

        let obj_file: std::path::PathBuf = finisher::llvm_obj_compilation(
            self.options,
            &llvm_module,
            &target_machine,
            build_dir,
            file.get_name(),
        );

        self.register_compiled_unit(file.get_path().to_path_buf(), obj_file);

        self.update_thrustc_backend_time(backend_time.elapsed());

        finisher::archive_compilation(self, file_time, file)?;

        Ok(())
    }
}

impl<'thrustc> ThrustCompiler<'thrustc> {
    fn compile_jit_llvm(&mut self) -> CompileTime {
        cleaner::auto_clean(self.get_compilation_options());

        self.discover_std_modules();

        let context: Context = Context::create();

        let mut it_failed: bool = false;
        let mut modules: Vec<(std::path::PathBuf, Module)> = Vec::with_capacity(u8::MAX as usize);

        let std_modules: Result<Vec<(std::path::PathBuf, Module)>, ()> =
            self.compile_imported_std_jit(&context);

        let std_modules: Vec<(std::path::PathBuf, Module)> = match std_modules {
            Ok(std_modules) => std_modules,
            Err(()) => {
                return (
                    true,
                    self.thrustc_time,
                    self.thrustc_frontend_time,
                    self.thrustc_backend_time,
                    self.linking_time,
                );
            }
        };

        modules.extend(std_modules);

        for file in self.unready.iter() {
            let compiled_file: either::Either<MemoryBuffer, ()> =
                match self.compile_file_with_llvm_jit(file) {
                    Ok(compiled_file) => compiled_file,
                    Err(()) => {
                        it_failed = true;
                        continue;
                    }
                };

            let Some(memory_buffer) = compiled_file.left() else {
                continue;
            };

            let module: Module = match context.create_module_from_ir(memory_buffer) {
                Ok(module) => module,
                Err(error) => {
                    thrustc_logging::print_error(
                        thrustc_logging::LoggingType::Error,
                        &format!(
                            "The JIT could not parse the bitcode of '{}': '{}'.",
                            file.get_path().display(),
                            error
                        ),
                    );

                    return (
                        true,
                        self.thrustc_time,
                        self.thrustc_frontend_time,
                        self.thrustc_backend_time,
                        self.linking_time,
                    );
                }
            };

            let path: std::path::PathBuf = file
                .get_path()
                .canonicalize()
                .unwrap_or_else(|_| file.get_path().to_path_buf());

            if let Some(index) = modules.iter().position(|(candidate, _)| candidate == &path) {
                modules[index] = (path, module);
            } else {
                modules.push((path, module));
            }
        }

        let project_modules: Result<Vec<(std::path::PathBuf, Module)>, ()> =
            self.compile_modules_jit(&context);

        let project_modules: Vec<(std::path::PathBuf, Module)> = match project_modules {
            Ok(project_modules) => project_modules,
            Err(()) => {
                return (
                    true,
                    self.thrustc_time,
                    self.thrustc_frontend_time,
                    self.thrustc_backend_time,
                    self.linking_time,
                );
            }
        };

        for (path, module) in project_modules {
            if let Some(index) = modules.iter().position(|(candidate, _)| candidate == &path) {
                modules[index] = (path, module);
            } else {
                modules.push((path, module));
            }
        }

        let reprocess_generics_result: Result<(), ()> = self
            .reprocess_pending_generics_type_instantiations(|compiler, path| {
                let name: String = path
                    .file_name()
                    .map_or_else(String::new, |name| name.to_string_lossy().to_string());

                let base_name: String = path.file_stem().map_or_else(String::new, |base_name| {
                    base_name.to_string_lossy().to_string()
                });

                let content: String = thrustc_reader::get_file_source_code(path);

                let unit: CompilationUnit =
                    CompilationUnit::new(name, path.to_path_buf(), content, base_name);

                let compiled_file: either::Either<MemoryBuffer, ()> =
                    compiler.compile_file_with_llvm_jit(&unit)?;

                let Some(memory_buffer) = compiled_file.left() else {
                    return Ok(());
                };

                let module: Module =
                    context
                        .create_module_from_ir(memory_buffer)
                        .map_err(|error| {
                            thrustc_logging::print_error(
                                thrustc_logging::LoggingType::Error,
                                &format!(
                                    "The JIT could not parse the bitcode of '{}': '{}'.",
                                    path.display(),
                                    error
                                ),
                            );
                        })?;

                let module_path: std::path::PathBuf =
                    path.canonicalize().unwrap_or_else(|_| path.to_path_buf());

                if let Some(index) = modules
                    .iter()
                    .position(|(candidate, _)| candidate == &module_path)
                {
                    modules[index] = (module_path, module);
                } else {
                    modules.push((module_path, module));
                }

                Ok(())
            });

        it_failed = it_failed || reprocess_generics_result.is_err();

        let output_requested: bool = self.get_compilation_options().was_printed()
            || self.get_compilation_options().was_emited()
            || self.file_output_requested;

        it_failed = it_failed || (modules.is_empty() && !output_requested);

        if it_failed {
            return (
                it_failed,
                self.thrustc_time,
                self.thrustc_frontend_time,
                self.thrustc_backend_time,
                self.linking_time,
            );
        }

        if output_requested {
            return (
                false,
                self.thrustc_time,
                self.thrustc_frontend_time,
                self.thrustc_backend_time,
                self.linking_time,
            );
        }

        let mut modules: Vec<(std::path::PathBuf, Module)> = modules;

        modules.reverse();

        let Some((_, first_module)) = modules.first() else {
            thrustc_logging::print_warning(
                thrustc_logging::LoggingType::Warning,
                "There's nothing to compile for the JIT compiler. Skipping compilation.",
            );

            return (
                it_failed,
                self.thrustc_time,
                self.thrustc_frontend_time,
                self.thrustc_backend_time,
                self.linking_time,
            );
        };

        let engine_module: Module = context.create_module("thrustc.jit.engine");

        engine_module.set_triple(&first_module.get_triple());
        engine_module.set_data_layout(&first_module.get_data_layout());

        let engine: ExecutionEngine =
            match engine_module.create_jit_execution_engine(OptimizationLevel::None) {
                Ok(engine) => engine,
                Err(error) => {
                    thrustc_logging::print_error(
                        thrustc_logging::LoggingType::Error,
                        &format!(
                            "The JIT compiler couldn't be created correctly: '{}'.",
                            error.to_string()
                        ),
                    );

                    return (
                        it_failed,
                        self.thrustc_time,
                        self.thrustc_frontend_time,
                        self.thrustc_backend_time,
                        self.linking_time,
                    );
                }
            };

        let mut config: JITConfiguration = self.options.get_llvm_backend().get_jit_config().clone();

        {
            for library in utils::get_os_sanitizer_runtime_libraries(self.get_linked_sanitizers()) {
                config.add_library(library);
            }
        }

        let llvm_jit: LLVMJITCompiler =
            thrustc_llvm_codegen::jit::LLVMJITCompiler::new(engine, config, modules);

        match llvm_jit.compile_and_run() {
            Ok(result) => std::process::exit(result),
            Err(error) => {
                match error {
                    thrustc_llvm_codegen::jit::JITError::ExternalTlsUnsupported(symbols) => {
                        let mut grouped: std::collections::BTreeMap<
                            std::path::PathBuf,
                            Vec<String>,
                        > = std::collections::BTreeMap::new();

                        for (path, symbol) in symbols.iter() {
                            grouped
                                .entry(path.clone())
                                .or_default()
                                .push(symbol.clone());
                        }

                        for (path, names) in grouped {
                            let content: String = thrustc_reader::get_file_source_code(&path);

                            let name: String = path.file_name().map_or_else(String::new, |name| {
                                name.to_string_lossy().to_string()
                            });

                            let base_name: String =
                                path.file_stem().map_or_else(String::new, |base_name| {
                                    base_name.to_string_lossy().to_string()
                                });

                            let unit: CompilationUnit =
                                CompilationUnit::new(name, path, content, base_name);
                            let mut diagnostician: Diagnostician =
                                Diagnostician::new(&unit, self.options);

                            let listed: String = names
                                .iter()
                                .map(|name| format!("'{}'", name))
                                .collect::<Vec<String>>()
                                .join(", ");

                            let issue: CompilationIssue = CompilationIssue::Error(
                                CompilationIssueCode::E0120,
                                format!(
                                    "external thread-local symbol(s) {} cannot be resolved by the JIT.",
                                    listed
                                ),
                                "Build without '-jit', or remove the external TLS dependency."
                                    .to_string(),
                                None,
                                Span::nothing(),
                            );

                            diagnostician.dispatch_diagnostic_without_span(
                                &issue,
                                thrustc_logging::LoggingType::Error,
                            );
                        }
                    }

                    thrustc_llvm_codegen::jit::JITError::EntrypointNotFound(name) => {
                        let path: std::path::PathBuf = self
                            .unready
                            .first()
                            .map_or_else(std::path::PathBuf::new, |file| {
                                file.get_path().to_path_buf()
                            });

                        let content: String = thrustc_reader::get_file_source_code(&path);

                        let unit_name: String = path
                            .file_name()
                            .map_or_else(String::new, |name| name.to_string_lossy().to_string());

                        let base_name: String =
                            path.file_stem().map_or_else(String::new, |base_name| {
                                base_name.to_string_lossy().to_string()
                            });

                        let unit: CompilationUnit =
                            CompilationUnit::new(unit_name, path, content, base_name);

                        let mut diagnostician: Diagnostician =
                            Diagnostician::new(&unit, self.options);

                        let issue: CompilationIssue = CompilationIssue::Error(
                            CompilationIssueCode::E0121,
                            format!("The JIT entrypoint '{}' was not found.", name),
                            "Define the entrypoint function or pass the correct name to '-jit-entry'."
                                .to_string(),
                            None,
                            Span::nothing(),
                        );

                        diagnostician.dispatch_diagnostic_without_span(
                            &issue,
                            thrustc_logging::LoggingType::Error,
                        );
                    }

                    thrustc_llvm_codegen::jit::JITError::Other(message) => {
                        thrustc_logging::print_error(thrustc_logging::LoggingType::Error, &message);
                    }
                }

                (
                    true,
                    self.thrustc_time,
                    self.thrustc_frontend_time,
                    self.thrustc_backend_time,
                    self.linking_time,
                )
            }
        }
    }

    fn compile_file_with_llvm_jit(
        &mut self,
        file: &CompilationUnit,
    ) -> Result<either::Either<MemoryBuffer, ()>, ()> {
        let file_time: std::time::Instant = std::time::Instant::now();
        let frontend_time: std::time::Instant = std::time::Instant::now();

        starter::archive_compilation_unit(self.get_compilation_options(), file);

        let llvm_backend: &LLVMBackend = self.options.get_llvm_backend();
        let build_dir: &std::path::PathBuf = self.options.get_build_dir();

        let Ok(tokens) = Lexer::lex(file, self.options) else {
            return interrupt::archive_compilation_module_jit(self, file, file_time);
        };

        let directives: FileDirectives = match thrustc_directive::apply_file_directives(
            &tokens,
            self.options.get_compiler_features(),
        ) {
            Ok(directives) => directives,
            Err(error) => {
                let mut diagnostician: Diagnostician = Diagnostician::new(file, self.options);

                diagnostician.dispatch_diagnostic(&error, thrustc_logging::LoggingType::Error);

                return interrupt::archive_compilation_module_jit(self, file, file_time);
            }
        };

        let file_options: FileOptions<'_, '_> = FileOptions::new(self.options, &directives);

        if file_options.is_arc_memory_safety_enabled() {
            self.requires_arc_runtime = true;
        }

        self.register_linked_sanitizer(&file_options);

        self.file_output_requested |=
            !directives.emit().is_empty() || !directives.print().is_empty();

        self.update_thrustc_frontend_time(frontend_time.elapsed());

        if print::before_frontend(self, &file_options, file, Emited::Tokens(&tokens))? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if emit::before_frontend(
            self,
            &file_options,
            build_dir,
            file,
            Emited::Tokens(&tokens),
        )? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if file_options.stop_compilation_at(CompilationPhase::Lexer) {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        let mut builtins: BuiltinRegistry = {
            let llvm_backend: &LLVMBackend = self.options.get_llvm_backend();
            let mut target_info: TargetInfo =
                TargetInfo::new(llvm_backend.get_normalized_target_triple_with_cpu());

            target_info.set_arc_memory_safety_enabled(self.options.is_arc_memory_safety_enabled());

            thrustc_builtins::default_registry(target_info)
        };

        let mut preprocessor: Preprocessor =
            Preprocessor::with_module_registry(self.module_registry.clone());

        let modules: Result<&[thrustc_preprocessor::module::Module], ()> =
            preprocessor.generate_modules(&tokens, &file_options, file, &builtins);

        self.update_thrustc_frontend_time(frontend_time.elapsed());

        if modules.is_err() {
            return interrupt::archive_compilation_module_jit(self, file, file_time);
        }

        let modules: &[thrustc_preprocessor::module::Module] = modules.map_err(|_| {
            let _ = interrupt::archive_compilation_unit_with_message(
                self,
                thrustc_logging::LoggingType::Error,
                "Failed to get all modules from the preprocessor. Maybe this is a issue.",
                file,
                file_time,
            );
        })?;

        let parser: (ParserContext, bool) = Parser::parse(
            &tokens,
            modules,
            file,
            self.options,
            &file_options,
            &mut builtins,
        );

        let parser_result: (ParserContext, bool) = parser;
        let parser_failed: bool = parser_result.1;

        let parser_context: ParserContext = parser_result.0;

        let ast: &[Ast] = parser_context.get_ast();

        if let Some(issue) = thrustc_errors::simd::check_simd_usage_issue(ast, || {
            self.options.get_llvm_backend().validate_cpu_features()
        }) {
            let mut diagnostician: Diagnostician = Diagnostician::new(file, self.options);

            diagnostician.dispatch_diagnostic(&issue, thrustc_logging::LoggingType::Error);

            return interrupt::archive_compilation_module_jit(self, file, file_time);
        }

        if print::before_frontend(self, &file_options, file, Emited::Ast(ast))? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if emit::before_frontend(self, &file_options, build_dir, file, Emited::Ast(ast))? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if file_options.stop_compilation_at(CompilationPhase::Parser) {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        {
            let mut semantic_analysis: SemanticAnalysis<'_> =
                SemanticAnalysis::new(ast, file, &file_options, parser_context.get_symbols());

            let semantic_analysis_failed: either::Either<bool, ()> =
                semantic_analysis.execute(parser_failed);

            self.update_thrustc_frontend_time(frontend_time.elapsed());

            match semantic_analysis_failed {
                either::Either::Left(semantic_analysis_failed) => {
                    if parser_failed || semantic_analysis_failed {
                        return interrupt::archive_compilation_module_jit(self, file, file_time);
                    }
                }
                either::Either::Right(()) => {
                    return finisher::archive_compilation_module_jit(self, file_time, file);
                }
            }
        }

        {
            let mut intrinsic_checker: LLVMIntrinsicChecker<'_> =
                LLVMIntrinsicChecker::new(ast, file, self.options);

            let mut call_conv_checker: LLVMCallConventionsChecker<'_> =
                LLVMCallConventionsChecker::new(ast, self.options, file);

            let intrinsic_checker_fail: bool = intrinsic_checker.analyze();

            if file_options.stop_compilation_at(CompilationPhase::LLVMIntrinsicChecker) {
                return finisher::archive_compilation_module_jit(self, file_time, file);
            }

            let call_convention_fail: bool = call_conv_checker.analyze();

            if file_options.stop_compilation_at(CompilationPhase::LLVMCallConventionChecker) {
                return finisher::archive_compilation_module_jit(self, file_time, file);
            }

            self.update_thrustc_frontend_time(frontend_time.elapsed());

            if intrinsic_checker_fail || call_convention_fail {
                return interrupt::archive_compilation_module_jit(self, file, file_time);
            }
        }

        if print::after_frontend(self, &file_options, file, Emited::Ast(ast))? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if emit::after_frontend(self, &file_options, build_dir, file, Emited::Ast(ast))? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        let backend_time: std::time::Instant = std::time::Instant::now();

        let target: &LLVMTarget = llvm_backend.get_target();
        let llvm_triple: &TargetTriple = target.get_target_triple();

        let llvm_target_triple: LLVMTargetTriple =
            llvm_backend.get_normalized_target_triple_with_cpu();

        let (llvm_cpu_name, llvm_cpu_features): (&str, &str) = llvm_backend.get_cross_target_cpu();

        let compiler_optimization: ThrustOptimization = file_options.optimization();
        let llvm_opt: OptimizationLevel = compiler_optimization.to_llvm_opt();

        let target: Target = Target::from_triple(llvm_triple).map_err(|_| {
            let _ = interrupt::archive_compilation_unit_with_message(
                self,
            thrustc_logging::LoggingType::Error,
                "Target-triple could not be built correctly. Maybe this target triple is invalid. Try another.",
                file,
                file_time,
            );
        })?;

        let target_machine: TargetMachine = target
            .create_target_machine(
                llvm_triple,
                llvm_cpu_name,
                llvm_cpu_features,
                llvm_opt,
                file_options.reloc_model(),
                file_options.code_model(),
            )
            .ok_or_else(|| {
                let _ = interrupt::archive_compilation_unit_with_message(
                    self,
                    thrustc_logging::LoggingType::Error,
                    "Target machine could not be built correctly.",
                    file,
                    file_time,
                );
            })?;

        let mut target_info: TargetInfo = TargetInfo::new(llvm_target_triple.clone());

        target_info.set_arc_memory_safety_enabled(self.options.is_arc_memory_safety_enabled());

        let raw_data_layout: String = target_machine
            .get_target_data()
            .get_data_layout()
            .as_str()
            .to_string_lossy()
            .into_owned();

        let data_layout: String = target_info.normalize_llvm_data_layout(&raw_data_layout);

        let target_data: TargetData = TargetData::create(&data_layout);

        let target_triple: TargetTriple = target_machine.get_triple();

        let mut target_abi: Option<LLVMABIRepresentation> = thrustc_llvm_abi::get_abi(
            self.options.abi_configuration().get_specific_abi(),
            file,
            self.options,
            &llvm_target_triple,
            &target_info,
            &target_data,
        );

        if self.options.abi_configuration().is_disable() {
            target_abi = None;
        }

        let llvm_context: Context = Context::create();
        let llvm_builder: Builder = llvm_context.create_builder();
        let llvm_module: Module = llvm_context.create_module(file.get_name());

        llvm_module.set_triple(llvm_triple);
        llvm_module.set_data_layout(&target_data.get_data_layout());

        jit::has_jit_available(&target)?;

        let mut llvm_codegen_context: LLVMCodeGenContext = LLVMCodeGenContext::new(
            &llvm_module,
            &llvm_context,
            &llvm_builder,
            &target_data,
            &target_triple,
            &target_machine,
            target_abi.as_ref(),
            Diagnostician::new(file, self.options),
            self.options,
            &file_options,
            file,
        );

        thrustc_llvm_codegen::LLVMCompiler::compile(&mut llvm_codegen_context, ast);

        validate::llvm_codegen(&llvm_module, file)?;

        self.update_thrustc_backend_time(backend_time.elapsed());

        if print::llvm_before_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            file,
            file_time,
        )? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if emit::llvm_before_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            build_dir,
            file,
            file_time,
        )? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if file_options.stop_compilation_at(CompilationPhase::LLVMCodegen) {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        let llvm_optimizer_config: LLVMOptimizationConfig = LLVMOptimizationConfig::new(
            compiler_optimization,
            file_options.sanitizer(),
            file_options.symbol_linkage_strategy(),
            file_options.denormal_fp(),
            file_options.denormal_fp_32(),
        );

        let llvm_optimizer_passes: LLVMOptimizerPasses<'_> = LLVMOptimizerPasses::new(
            file_options.opt_passes(),
            file_options.modificator_opt_passes(),
        );

        let llvm_optimizer_flags: LLVMOptimizerFlags = LLVMOptimizerFlags::new(
            file_options.omit_default_optimizations(),
            file_options.disable_all_sanitizers(),
        );

        thrustc_llvm_codegen::optimizer::LLVMOptimizer::new(
            &llvm_module,
            &llvm_context,
            &target_machine,
            llvm_optimizer_config,
            llvm_optimizer_flags,
            llvm_optimizer_passes,
        )
        .optimize();

        self.update_thrustc_backend_time(backend_time.elapsed());

        if print::llvm_after_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            file,
            file_time,
        )? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        if emit::llvm_after_optimization(
            self,
            &file_options,
            &llvm_module,
            &target_machine,
            build_dir,
            file,
            file_time,
        )? {
            return finisher::archive_compilation_module_jit(self, file_time, file);
        }

        self.update_thrustc_backend_time(backend_time.elapsed());

        finisher::archive_compilation(self, file_time, file)?;

        Ok(either::Either::Left(llvm_module.write_bitcode_to_memory()))
    }
}

impl<'thrustc> ThrustCompiler<'thrustc> {
    fn reprocess_pending_generics_type_instantiations<F>(
        &mut self,
        mut compile: F,
    ) -> Result<(), ()>
    where
        F: FnMut(&mut Self, &std::path::Path) -> Result<(), ()>,
    {
        let mut reprocesses: usize = 0;

        while thrustc_generics::has_pending_instantiations() && reprocesses < 1024 {
            let paths: Vec<std::path::PathBuf> = thrustc_generics::pending_module_paths();

            for path in paths {
                compile(self, &path)?;
            }

            reprocesses = reprocesses.saturating_add(1);
        }

        if thrustc_generics::has_pending_instantiations() {
            return Err(());
        }

        Ok(())
    }
}

impl<'thrustc> ThrustCompiler<'thrustc> {
    fn compiler_file_units_in_parallel(&mut self, units: &[CompilationUnit]) -> bool {
        let unit_count: usize = units.len();

        if unit_count == 0 {
            return false;
        }

        let requested_workers: usize = self.get_compilation_options().get_compiler_workers();
        let workers: usize = requested_workers.min(unit_count);

        let uses_translate: bool = !self
            .get_compilation_options()
            .get_translate_c_to_thrust_inputs()
            .is_empty();

        let can_run_in_parallel: bool = workers > 1 && unit_count > 1 && !uses_translate;

        let uses_import_c: bool = can_run_in_parallel
            && units
                .iter()
                .any(|unit| unit.get_unit_content().contains("importC"));

        let run_in_parallel: bool = can_run_in_parallel && !uses_import_c;

        if !run_in_parallel {
            let mut it_failed: bool = false;

            for unit in units.iter() {
                it_failed |= self.compile_file_with_llvm_aot(unit).is_err();
            }

            return it_failed;
        }

        let options: &CompilerOptions = self.options;
        let stack_size: usize = 16 * 1024 * 1024;

        let next_index: std::sync::Mutex<usize> = std::sync::Mutex::new(0);

        let (sender, receiver): (
            std::sync::mpsc::Sender<FileCompilationMessage>,
            std::sync::mpsc::Receiver<FileCompilationMessage>,
        ) = std::sync::mpsc::channel();

        let mut results: Vec<Option<Result<FileCompilation, FileCompilationFailure>>> =
            (0..unit_count).map(|_| None).collect();

        let mut spawn_error: Option<String> = None;

        std::thread::scope(|scope| {
            let next_index: &std::sync::Mutex<usize> = &next_index;

            for _ in 0..workers {
                let sender: std::sync::mpsc::Sender<FileCompilationMessage> = sender.clone();
                let worker_module_registry: SharedModuleRegistry = self.module_registry.clone();

                let builder: std::thread::Builder = std::thread::Builder::new()
                    .name(String::from("thrustc-worker"))
                    .stack_size(stack_size);

                if let Err(error) = builder.spawn_scoped(scope, move || {
                    loop {
                        let index: usize = {
                            let mut cursor: std::sync::MutexGuard<'_, usize> =
                                match next_index.lock() {
                                    Ok(cursor) => cursor,
                                    Err(poisoned) => poisoned.into_inner(),
                                };

                            if *cursor >= unit_count {
                                break;
                            }

                            let current: usize = *cursor;

                            *cursor += 1;
                            current
                        };

                        let worker_module_registry: SharedModuleRegistry =
                            worker_module_registry.clone();

                        let worker_result: Result<FileCompilation, FileCompilationFailure> =
                            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                                let slice: &[CompilationUnit] = &units[index..index + 1];

                                let mut compiler: ThrustCompiler<'_> =
                                    ThrustCompiler::with_module_registry(
                                        slice,
                                        options,
                                        worker_module_registry,
                                    );

                                let mut failed: bool = false;

                                for file in compiler.unready.iter() {
                                    failed |= compiler.compile_file_with_llvm_aot(file).is_err();
                                }

                                let mut source_objects: Vec<(
                                    std::path::PathBuf,
                                    std::path::PathBuf,
                                )> = compiler.source_to_object.into_iter().collect();

                                source_objects.sort();

                                FileCompilation::new(
                                    source_objects,
                                    compiler.linked_sanitizers,
                                    compiler.file_output_requested,
                                    compiler.requires_arc_runtime,
                                    !failed,
                                    compiler.thrustc_frontend_time,
                                    compiler.thrustc_backend_time,
                                    compiler.thrustc_time,
                                )
                            }))
                            .map_err(|payload| {
                                let message: String =
                                    if let Some(message) = payload.downcast_ref::<&str>() {
                                        (*message).to_string()
                                    } else if let Some(message) = payload.downcast_ref::<String>() {
                                        message.clone()
                                    } else {
                                        String::from("unknown panic payload")
                                    };

                                FileCompilationFailure::new(message)
                            });

                        let should_stop: bool = worker_result.is_err();

                        if sender.send((index, worker_result)).is_err() || should_stop {
                            break;
                        }
                    }
                }) {
                    spawn_error = Some(error.to_string());

                    break;
                }
            }
        });

        drop(sender);

        for (index, result) in receiver {
            results[index] = Some(result);
        }

        let worker_start_failed: bool = spawn_error.is_some();
        let mut it_failed: bool = worker_start_failed;

        if let Some(error) = spawn_error {
            thrustc_logging::print_error(
                thrustc_logging::LoggingType::Panic,
                &format!("The compiler worker thread could not be started: '{error}'."),
            );
        }

        for (index, result) in results.into_iter().enumerate() {
            match result {
                Some(Ok(file_compilation)) => {
                    it_failed |= !file_compilation.is_success();

                    self.merge_file_compilation(file_compilation);
                }
                Some(Err(failure)) => {
                    it_failed = true;

                    thrustc_logging::print_error(
                        thrustc_logging::LoggingType::Panic,
                        &format!(
                            "The compiler worker panicked while compiling '{}': '{}'.",
                            units[index].get_path().display(),
                            failure.get_message()
                        ),
                    );
                }
                None => {
                    it_failed = true;

                    if !worker_start_failed {
                        thrustc_logging::print_error(
                            thrustc_logging::LoggingType::Error,
                            &format!(
                                "The compiler worker did not return a result for '{}'.",
                                units[index].get_path().display()
                            ),
                        );
                    }
                }
            }
        }

        it_failed
    }
}

impl<'thrustc> ThrustCompiler<'thrustc> {
    fn reprocess_pending_generics_type_instantiations_in_parallel(&mut self) -> Result<(), ()> {
        let mut reprocesses: usize = 0;

        while thrustc_generics::has_pending_instantiations() && reprocesses < 1024 {
            let mut paths: Vec<std::path::PathBuf> = thrustc_generics::pending_module_paths();

            paths.sort();
            paths.dedup();

            if paths.is_empty() {
                break;
            }

            if self.compile_module_paths(&paths) {
                return Err(());
            }

            reprocesses = reprocesses.saturating_add(1);
        }

        if thrustc_generics::has_pending_instantiations() {
            return Err(());
        }

        Ok(())
    }
}

impl ThrustCompiler<'_> {
    fn merge_file_compilation(&mut self, file_compilation: FileCompilation) {
        for (source, object) in file_compilation.get_source_objects().iter().cloned() {
            if let Some(previous) = self.source_to_object.insert(source, object.clone()) {
                self.linked_objects
                    .retain(|candidate| candidate != &previous);

                let _ = std::fs::remove_file(&previous);
            }

            self.linked_objects.push(object);
        }

        for sanitizer in file_compilation.get_sanitizers().iter().cloned() {
            let already_linked: bool = sanitizer.is_none()
                || self.linked_sanitizers.iter().any(|candidate| {
                    std::mem::discriminant(candidate) == std::mem::discriminant(&sanitizer)
                });

            if !already_linked {
                self.linked_sanitizers.push(sanitizer);
            }
        }

        self.file_output_requested |= file_compilation.is_output_requested();

        self.requires_arc_runtime |= file_compilation.requires_arc_runtime();

        self.thrustc_frontend_time = self
            .thrustc_frontend_time
            .saturating_add(file_compilation.get_frontend_time());

        self.thrustc_backend_time = self
            .thrustc_backend_time
            .saturating_add(file_compilation.get_backend_time());

        self.thrustc_time = self
            .thrustc_time
            .saturating_add(file_compilation.get_total());
    }
}

impl ThrustCompiler<'_> {
    fn register_compiled_unit(&mut self, source: std::path::PathBuf, object: std::path::PathBuf) {
        let source: std::path::PathBuf = source.canonicalize().unwrap_or(source);

        if let Some(previous) = self.source_to_object.insert(source, object.clone()) {
            self.linked_objects
                .retain(|candidate| candidate != &previous);

            let _ = std::fs::remove_file(&previous);
        }

        self.linked_objects.push(object);
    }

    fn register_linked_sanitizer(&mut self, file_options: &FileOptions<'_, '_>) {
        if file_options.disable_all_sanitizers() {
            return;
        }

        fn contains_any_sanitzer_type(sanitizers: &[Sanitizer], sanitizer: Sanitizer) -> bool {
            sanitizers.iter().any(|candidate| {
                matches!(
                    (candidate, sanitizer),
                    (Sanitizer::Address(..), Sanitizer::Address(..))
                        | (Sanitizer::Memory(..), Sanitizer::Memory(..))
                        | (Sanitizer::Thread(..), Sanitizer::Thread(..))
                        | (Sanitizer::Hwaddress(..), Sanitizer::Hwaddress(..))
                        | (Sanitizer::Memtag(..), Sanitizer::Memtag(..))
                )
            })
        }

        let sanitizer: Sanitizer = file_options.sanitizer();

        if sanitizer.is_none() || contains_any_sanitzer_type(&self.linked_sanitizers, sanitizer) {
            return;
        }

        self.linked_sanitizers.push(sanitizer);
    }
}

impl ThrustCompiler<'_> {
    #[inline]
    pub fn finish_file_times(&mut self, file_time: std::time::Instant) {
        self.thrustc_time = self.thrustc_time.saturating_add(file_time.elapsed());

        self.thrustc_frontend_time = self
            .thrustc_frontend_time
            .saturating_add(self.file_frontend_time);

        self.thrustc_backend_time = self
            .thrustc_backend_time
            .saturating_add(self.file_backend_time);

        self.file_frontend_time = std::time::Duration::ZERO;
        self.file_backend_time = std::time::Duration::ZERO;
    }

    #[inline]
    pub fn update_thrustc_frontend_time(&mut self, elapsed: std::time::Duration) {
        self.file_frontend_time = elapsed;
    }

    #[inline]
    pub fn update_thrustc_backend_time(&mut self, elapsed: std::time::Duration) {
        self.file_backend_time = elapsed;
    }
}

impl ThrustCompiler<'_> {
    #[inline]
    pub fn get_compiled_files(&self) -> &[std::path::PathBuf] {
        &self.linked_objects
    }

    pub fn get_compilation_options(&self) -> &CompilerOptions {
        self.options
    }

    #[inline]
    pub fn get_linked_sanitizers(&self) -> &[Sanitizer] {
        &self.linked_sanitizers
    }
}

impl ThrustCompiler<'_> {
    #[inline]
    pub fn requires_arc_runtime(&self) -> bool {
        self.requires_arc_runtime
    }
}
