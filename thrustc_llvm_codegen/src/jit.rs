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

#![allow(clippy::result_unit_err)]

use thrustc_backends::llvm::jit::JITConfiguration;

use inkwell::execution_engine::ExecutionEngine;
use inkwell::module::Linkage;
use inkwell::module::Module;
use inkwell::values::BasicValue;
use inkwell::values::FunctionValue;
use inkwell::values::GlobalValue;

use ahash::AHashSet as HashSet;

use std::path::PathBuf;

#[derive(Debug)]
pub enum JITError {
    ExternalTlsUnsupported(Vec<(PathBuf, String)>),
    EntrypointNotFound(String),
    Other(String),
}

#[derive(Debug)]
pub struct LLVMJITCompiler<'ctx> {
    engine: ExecutionEngine<'ctx>,
    config: JITConfiguration,
    modules: Vec<(PathBuf, Module<'ctx>)>,
    mapped_symbols: HashSet<Vec<u8>>,
    libraries: Vec<libloading::Library>,
    external_tls: Vec<(PathBuf, String)>,
}

impl<'ctx> LLVMJITCompiler<'ctx> {
    #[inline]
    pub fn new(
        engine: ExecutionEngine<'ctx>,
        config: JITConfiguration,
        modules: Vec<(PathBuf, Module<'ctx>)>,
    ) -> Self {
        Self {
            engine,
            modules,
            config,
            mapped_symbols: HashSet::with_capacity(u8::MAX as usize),
            libraries: Vec::with_capacity(u8::MAX as usize),
            external_tls: Vec::with_capacity(u8::MAX as usize),
        }
    }
}

impl<'ctx> LLVMJITCompiler<'ctx> {
    pub fn compile_and_run(mut self) -> Result<i32, JITError> {
        self.setup_all_modules()?;

        self.load_with_libc()?;
        self.load_with_external_libraries();

        self.verify_external_symbols_availability()?;

        if !self.external_tls.is_empty() {
            return Err(JITError::ExternalTlsUnsupported(self.external_tls));
        }

        let entrypoint_v: FunctionValue = self.get_entrypoint()?;

        let program_path: PathBuf = std::env::current_exe().unwrap_or_default();
        let start_path: &str = program_path.to_str().unwrap_or_default();

        let mut args: Vec<String> = vec![start_path.into()];
        args.extend(self.config.get_args().iter().cloned());

        self.engine.run_static_constructors();
        let result: i32 = unsafe { self.engine.run_function_as_main(entrypoint_v, &args) };
        self.engine.run_static_destructors();

        Ok(result)
    }
}

impl LLVMJITCompiler<'_> {
    fn verify_external_symbols_availability(&self) -> Result<(), JITError> {
        let mut definitions: HashSet<Vec<u8>> = HashSet::with_capacity(u8::MAX as usize);

        for (_, module) in self.modules.iter() {
            for function in module.get_functions() {
                if !function.as_global_value().is_declaration() {
                    definitions.insert(function.get_name().to_bytes().to_vec());
                }
            }

            for global in module.get_globals() {
                if !global.is_declaration() {
                    definitions.insert(global.get_name().to_bytes().to_vec());
                }
            }
        }

        let mut existing: HashSet<Vec<u8>> = HashSet::with_capacity(u8::MAX as usize);
        let mut missing: Vec<(PathBuf, String)> = Vec::new();

        for (path, module) in self.modules.iter() {
            for function in module.get_functions() {
                let name: &[u8] = function.get_name().to_bytes();

                let is_compiler_intrinsic: bool = name.starts_with(b"llvm.");

                let is_sanitizer_machinery: bool = name.starts_with(b"__asan")
                    || name.starts_with(b"__msan")
                    || name.starts_with(b"__tsan")
                    || name.starts_with(b"__hwasan")
                    || name.starts_with(b"__memtag");

                if !function.as_global_value().is_declaration()
                    || function.as_global_value().get_first_use().is_none()
                    || definitions.contains(name)
                    || self.mapped_symbols.contains(name)
                    || is_compiler_intrinsic
                    || is_sanitizer_machinery
                    || !existing.insert(name.to_vec())
                {
                    continue;
                }

                missing.push((path.clone(), String::from_utf8_lossy(name).to_string()));
            }

            for global in module.get_globals() {
                let name: &[u8] = global.get_name().to_bytes();

                if !global.is_declaration()
                    || global.get_first_use().is_none()
                    || definitions.contains(name)
                    || self.mapped_symbols.contains(name)
                    || name.starts_with(b"llvm.")
                    || !existing.insert(name.to_vec())
                {
                    continue;
                }

                missing.push((path.clone(), String::from_utf8_lossy(name).to_string()));
            }
        }

        if missing.is_empty() {
            return Ok(());
        }

        let mut message: String = String::from("The JIT could not resolve external symbols:");

        for (path, name) in missing.iter() {
            message.push_str(&format!("\n  '{}' in '{}'", name, path.display()));
        }

        Err(JITError::Other(message))
    }
}

impl LLVMJITCompiler<'_> {
    fn setup_all_modules(&self) -> Result<(), JITError> {
        for (path, module) in self.modules.iter() {
            self.engine.add_module(module).map_err(|_| {
                JITError::Other(format!(
                    "The JIT could not add the module '{}'.",
                    path.display()
                ))
            })?;
        }

        Ok(())
    }
}

impl<'ctx> LLVMJITCompiler<'ctx> {
    fn load_with_libc(&mut self) -> Result<(), JITError> {
        let libc: libloading::Library = unsafe {
            libloading::Library::new(self.config.get_libc_path())
        }
        .map_err(|error| JITError::Other(format!("The C runtime can't be loaded: '{}'.", error)))?;

        self.map_library(&libc);
        self.libraries.push(libc);

        Ok(())
    }

    fn load_with_external_libraries(&mut self) {
        let library_paths: Vec<PathBuf> = self.config.get_libraries().to_vec();

        for library_path in library_paths.iter() {
            match unsafe { libloading::Library::new(library_path) } {
                Ok(library) => {
                    self.map_library(&library);
                    self.libraries.push(library);
                }
                Err(error) => {
                    thrustc_logging::print_warning(
                        thrustc_logging::LoggingType::Warning,
                        &format!(
                            "The dynamic library '{}' can't be loaded: '{}'.",
                            library_path.display(),
                            error
                        ),
                    );
                }
            }
        }
    }
}

impl<'ctx> LLVMJITCompiler<'ctx> {
    fn map_library(&mut self, library: &libloading::Library) {
        let Self {
            engine,
            modules,
            mapped_symbols,
            external_tls,
            ..
        } = self;

        for (path, module) in modules.iter() {
            for function in module.get_functions() {
                if !self::is_resolvable_symbol(function.as_global_value(), function.get_linkage()) {
                    continue;
                }

                let name: Vec<u8> = function.get_name().to_bytes().to_vec();

                if mapped_symbols.contains(&name) {
                    continue;
                }

                if let Ok(address) = unsafe { library.get::<usize>(&name) } {
                    engine.add_global_mapping(&function, *address);
                    mapped_symbols.insert(name);
                }
            }

            for global in module.get_globals() {
                if !self::is_resolvable_symbol(global, global.get_linkage()) {
                    continue;
                }

                let name: Vec<u8> = global.get_name().to_bytes().to_vec();

                if mapped_symbols.contains(&name) {
                    continue;
                }

                if global.is_thread_local() {
                    external_tls.push((
                        path.clone(),
                        global.get_name().to_string_lossy().to_string(),
                    ));

                    continue;
                }

                if let Ok(address) = unsafe { library.get::<usize>(&name) } {
                    engine.add_global_mapping(&global, *address);
                    mapped_symbols.insert(name);
                }
            }
        }
    }
}

impl<'ctx> LLVMJITCompiler<'ctx> {
    fn get_entrypoint(&self) -> Result<FunctionValue<'ctx>, JITError> {
        let entrypoint_name: &[u8] = self.config.get_entry();

        self.modules
            .iter()
            .flat_map(|(_, module)| module.get_functions())
            .find(|function| function.get_name().to_bytes() == entrypoint_name)
            .ok_or_else(|| {
                JITError::EntrypointNotFound(String::from_utf8_lossy(entrypoint_name).to_string())
            })
    }
}

fn is_resolvable_symbol(value: GlobalValue, linkage: Linkage) -> bool {
    let is_externally_visible: bool = matches!(
        linkage,
        Linkage::External
            | Linkage::WeakAny
            | Linkage::WeakODR
            | Linkage::LinkOnceAny
            | Linkage::LinkOnceODR
            | Linkage::Common
            | Linkage::AvailableExternally
            | Linkage::ExternalWeak
            | Linkage::DLLImport
            | Linkage::DLLExport
    );

    if !is_externally_visible {
        return false;
    }

    value.is_declaration() || linkage == Linkage::AvailableExternally
}
