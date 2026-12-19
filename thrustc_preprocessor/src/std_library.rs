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

use std::cell::RefCell;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::{Arc, Mutex, OnceLock};

use ahash::AHashMap as HashMap;
use ahash::AHashSet as HashSet;

use thrustc_backends::llvm::LLVMBackend;
use thrustc_backends::llvm::target::LLVMTarget;
use thrustc_builtins::BuiltinRegistry;
use thrustc_builtins::default_registry;
use thrustc_diagnostician::Diagnostician;
use thrustc_lexer::Lexer;
use thrustc_llvm_target_triple::LLVMTargetTriple;
use thrustc_options::{CompilationUnit, CompilerOptions};
use thrustc_token::Token;
use thrustc_typesystem::type_layout::TargetInfo;

use crate::module::Module;
use crate::parser::ModuleParser;
use crate::registry::{ModuleRegistry, SharedModuleRegistry};

// SIMD std modules use NativeVector, native[...] and @simd, so they need unstable mode.
// The ARC runtime uses atomic builtins, so it needs unstable mode too.
const UNSTABLE_STD_MODULES: &[&[&str]] = &[
    &["simd"],
    &["intrinsics", "x86_64", "simd"],
    &["net", "httpx"],
    &["net", "httpx_simd"],
    &["rt", "arc"],
    &["rt", "weak"],
    &["threads"],
    &["async"],
];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StdModuleError {
    NotFound,
    Unstable,
}

type StdLibraryKey = (PathBuf, String);
type SharedStdLibrary = Arc<StdLibrary>;
type StdLibraryMap = Mutex<HashMap<StdLibraryKey, SharedStdLibrary>>;

#[derive(Debug)]
pub struct StdLibrary {
    registry: SharedModuleRegistry,
    imported: Mutex<Vec<Module>>,
}

#[derive(Debug)]
struct BuildingStd {
    root: RefCell<Module>,
    registry: SharedModuleRegistry,
    builtins: BuiltinRegistry,
    version_dir: PathBuf,
    parsed: RefCell<HashMap<PathBuf, Module>>,
    parsing: RefCell<HashSet<PathBuf>>,
}

static STD_LIBRARIES: OnceLock<StdLibraryMap> = OnceLock::new();

thread_local! {
    static STD_BUILDING_STATE: RefCell<Option<Rc<BuildingStd>>> = const { RefCell::new(None) };
}

pub fn find_std_module(
    access: &[String],
    options: &CompilerOptions,
) -> Result<Module, StdModuleError> {
    let relative: &[String] = if access.first().map(String::as_str) == Some("std") {
        &access[1..]
    } else {
        access
    };

    if options.get_compiler_features().is_stable_mode() && self::is_unstable_std_module(relative) {
        return Err(StdModuleError::Unstable);
    }

    let building_state: Option<Rc<BuildingStd>> =
        STD_BUILDING_STATE.with(|cell| cell.borrow().as_ref().cloned());

    if let Some(state) = building_state {
        return self::find_std_module_while_building_std_itself(&state, relative, options);
    }

    StdLibrary::prepare_std_library(options).map_err(|_| StdModuleError::NotFound)?;

    let key: StdLibraryKey = StdLibrary::library_key(options);

    let libraries: std::sync::MutexGuard<'_, HashMap<StdLibraryKey, SharedStdLibrary>> =
        STD_LIBRARIES
            .get()
            .ok_or(StdModuleError::NotFound)?
            .lock()
            .unwrap();

    let library: SharedStdLibrary = libraries
        .get(&key)
        .cloned()
        .ok_or(StdModuleError::NotFound)?;

    drop(libraries);

    let root: Arc<Module> = library
        .registry
        .read()
        .unwrap()
        .find_module("std")
        .ok_or(StdModuleError::NotFound)?;

    let module: Module = if relative.is_empty() {
        (*root).clone()
    } else {
        root.find_submodule(relative.to_vec())
            .ok_or(StdModuleError::NotFound)?
            .clone()
    };

    let module_path: PathBuf = module.get_path().to_path_buf();

    let modules_to_track: Vec<Module> = if module_path.is_file() {
        vec![module.clone()]
    } else {
        let mut leaves: Vec<Module> = Vec::new();

        let mut pending: Vec<&Module> = vec![&module];

        while let Some(current) = pending.pop() {
            if current.get_path().is_file() {
                leaves.push(current.clone());
            }

            let submodules: &[Module] = current.get_submodules();

            for submodule in submodules.iter().rev() {
                pending.push(submodule);
            }
        }

        leaves
    };

    let mut imported: std::sync::MutexGuard<'_, Vec<Module>> = library.imported.lock().unwrap();

    for tracked in modules_to_track {
        let already_imported: bool = imported
            .iter()
            .any(|item| item.get_path() == tracked.get_path());

        if !already_imported {
            imported.push(tracked);
        }
    }

    Ok(module)
}

fn find_std_module_while_building_std_itself(
    state: &Rc<BuildingStd>,
    relative: &[String],
    options: &CompilerOptions,
) -> Result<Module, StdModuleError> {
    if relative.is_empty() {
        return Ok(state.root.borrow().clone());
    }

    if options.get_compiler_features().is_stable_mode() && self::is_unstable_std_module(relative) {
        return Err(StdModuleError::Unstable);
    }

    {
        let root: std::cell::Ref<'_, Module> = state.root.borrow();

        if let Some(module) = root.find_submodule(relative.to_vec()) {
            return Ok(module.clone());
        }
    }

    let file_path: PathBuf =
        self::resolve_std_path(state, relative).map_err(|_| StdModuleError::NotFound)?;

    let module: Module =
        self::ensure_std_is_parsed_one_time_without_recursion(state, &file_path, options)
            .map_err(|_| StdModuleError::NotFound)?;

    self::attach_module_into_the_remaining_std(state, &file_path, module.clone())
        .map_err(|_| StdModuleError::NotFound)?;

    Ok(module)
}

fn resolve_std_path(state: &Rc<BuildingStd>, relative: &[String]) -> Result<PathBuf, ()> {
    if relative.is_empty() {
        thrustc_logging::print_error(
            thrustc_logging::LoggingType::Error,
            &format!(
                "The standard library module path is empty in '{}'.",
                state.version_dir.display()
            ),
        );

        return Err(());
    }

    let mut path: PathBuf = state.version_dir.clone();

    for (index, part) in relative.iter().enumerate() {
        let is_last: bool = index + 1 == relative.len();

        if !is_last {
            path.push(part);
            continue;
        }

        for extension in thrustc_constants::COMPILER_OWN_FILE_EXTENSIONS {
            let candidate: PathBuf = path.join(format!("{part}.{extension}"));

            if candidate.is_file() {
                return Ok(candidate);
            }
        }

        thrustc_logging::print_error(
            thrustc_logging::LoggingType::Error,
            &format!(
                "The standard library module '{}' was not found in '{}'.",
                relative.join("::"),
                state.version_dir.display()
            ),
        );

        return Err(());
    }

    Err(())
}

fn ensure_std_is_parsed_one_time_without_recursion(
    state: &Rc<BuildingStd>,
    file_path: &Path,
    options: &CompilerOptions,
) -> Result<Module, ()> {
    if let Some(module) = state.parsed.borrow().get(file_path) {
        return Ok(module.clone());
    }

    if !state.parsing.borrow_mut().insert(file_path.to_path_buf()) {
        thrustc_logging::print_error(
            thrustc_logging::LoggingType::Error,
            &format!(
                "A circular standard library import was detected at '{}'.",
                file_path.display()
            ),
        );

        return Err(());
    }

    let result: Result<Module, ()> =
        self::parse_std_module_file(file_path, options, &state.registry, &state.builtins);

    state.parsing.borrow_mut().remove(file_path);

    let module: Module = result?;

    state
        .parsed
        .borrow_mut()
        .insert(file_path.to_path_buf(), module.clone());

    state.registry.write().unwrap().register(&module);

    Ok(module)
}

fn attach_module_into_the_remaining_std(
    state: &Rc<BuildingStd>,
    file_path: &Path,
    module: Module,
) -> Result<(), ()> {
    let relative: &Path = file_path
        .strip_prefix(state.version_dir.as_path())
        .map_err(|_| {
            thrustc_logging::print_error(
                thrustc_logging::LoggingType::Error,
                &format!(
                    "The standard library file '{}' is outside '{}'.",
                    file_path.display(),
                    state.version_dir.display()
                ),
            );
        })?;

    let components: Vec<String> = relative
        .components()
        .map(|component| component.as_os_str().to_string_lossy().into_owned())
        .collect();

    let folder_parts: usize = components.len().saturating_sub(1);

    let mut root: std::cell::RefMut<'_, Module> = state.root.borrow_mut();
    let mut current: &mut Module = &mut root;

    let mut current_path: PathBuf = state.version_dir.clone();

    for (index, part) in components.iter().enumerate() {
        if index >= folder_parts {
            break;
        }

        current_path.push(part);

        if current.get_submodule_mut(part).is_none() {
            current.add_submodule(Module::new(part.clone(), current_path.clone()));
        }

        current = current.get_submodule_mut(part).ok_or_else(|| {
            thrustc_logging::print_error(
                thrustc_logging::LoggingType::Error,
                &format!(
                    "The standard library submodule '{}' could not be attached for '{}'.",
                    part,
                    file_path.display()
                ),
            );
        })?;
    }

    current.merge_submodule(module);

    Ok(())
}

pub fn get_imported_std_modules() -> Vec<Module> {
    let libraries: Option<&StdLibraryMap> = STD_LIBRARIES.get();

    let Some(libraries) = libraries else {
        return Vec::new();
    };

    let guard: std::sync::MutexGuard<'_, HashMap<StdLibraryKey, SharedStdLibrary>> =
        libraries.lock().unwrap();

    let mut modules: Vec<Module> = Vec::new();

    for library in guard.values() {
        let imported: std::sync::MutexGuard<'_, Vec<Module>> = library.imported.lock().unwrap();

        modules.extend(imported.iter().cloned());
    }

    modules
}

pub fn get_imported_std_module_paths() -> Vec<PathBuf> {
    let libraries: Option<&StdLibraryMap> = STD_LIBRARIES.get();

    let Some(libraries) = libraries else {
        return Vec::new();
    };

    let guard: std::sync::MutexGuard<'_, HashMap<StdLibraryKey, SharedStdLibrary>> =
        libraries.lock().unwrap();

    let mut paths: Vec<PathBuf> = Vec::new();

    for library in guard.values() {
        let imported: std::sync::MutexGuard<'_, Vec<Module>> = library.imported.lock().unwrap();

        paths.extend(
            imported
                .iter()
                .map(|module| module.get_path().to_path_buf()),
        );
    }

    paths
}

impl StdLibrary {
    fn library_key(options: &CompilerOptions) -> StdLibraryKey {
        let version: String = thrustc_std::resolve_target_version(options.get_std_version());
        let root: PathBuf = thrustc_std::resolve_std_root(options.get_std_root_path(), &version);

        (root, version)
    }
}

impl StdLibrary {
    pub fn prepare_std_library(options: &CompilerOptions) -> Result<(), ()> {
        let key: StdLibraryKey = Self::library_key(options);

        let libraries: &StdLibraryMap = STD_LIBRARIES.get_or_init(|| Mutex::new(HashMap::new()));

        let mut guard: std::sync::MutexGuard<'_, HashMap<StdLibraryKey, SharedStdLibrary>> =
            libraries.lock().unwrap();

        if guard.contains_key(&key) {
            return Ok(());
        }

        let library: StdLibrary = self::build_library(options)?;

        guard.insert(key, Arc::new(library));

        Ok(())
    }
}

fn build_library(options: &CompilerOptions) -> Result<StdLibrary, ()> {
    let version: String = thrustc_std::resolve_target_version(options.get_std_version());
    let root: PathBuf = thrustc_std::resolve_std_root(options.get_std_root_path(), &version);

    let version_dir: PathBuf =
        thrustc_std::ensure_std_is_present(&root, &version).map_err(|error| {
            thrustc_logging::print_error(
                thrustc_logging::LoggingType::Error,
                &format!(
                    "The standard library in '{}' could not be prepared: {}",
                    root.display(),
                    error
                ),
            );
        })?;

    thrustc_std::validate_specific_std_version(&root, &version).map_err(|error| {
        thrustc_logging::print_error(
            thrustc_logging::LoggingType::Error,
            &format!(
                "The standard library version '{}' in '{}' could not be validated: {}",
                version,
                root.display(),
                error
            ),
        );
    })?;

    let registry: SharedModuleRegistry = Arc::new(std::sync::RwLock::new(ModuleRegistry::new()));

    let llvm_backend: &LLVMBackend = options.get_llvm_backend();
    let target: &LLVMTarget = llvm_backend.get_target();
    let target_triple: &LLVMTargetTriple = target.get_normalized_target_triple();

    let target_info: TargetInfo = TargetInfo::new(target_triple.clone());

    let builtins: BuiltinRegistry = default_registry(target_info);

    let state: Rc<BuildingStd> = Rc::new(BuildingStd {
        root: RefCell::new(Module::new("std".to_string(), root.clone())),
        registry: registry.clone(),
        builtins,
        version_dir: version_dir.clone(),
        parsed: RefCell::new(HashMap::with_capacity(u8::MAX as usize)),
        parsing: RefCell::new(HashSet::with_capacity(u8::MAX as usize)),
    });

    STD_BUILDING_STATE.with(|cell| *cell.borrow_mut() = Some(state.clone()));

    let result: Result<(), ()> = {
        let version_dir: PathBuf = state.version_dir.clone();

        self::walk_and_attach(&state, &version_dir, options)
    };

    STD_BUILDING_STATE.with(|cell| *cell.borrow_mut() = None);

    result?;

    let root_borrow: std::cell::Ref<'_, Module> = state.root.borrow();

    registry.write().unwrap().register(&root_borrow);

    Ok(StdLibrary {
        registry,
        imported: Mutex::new(Vec::new()),
    })
}

fn parse_std_module_file(
    path: &Path,
    options: &CompilerOptions,
    registry: &SharedModuleRegistry,
    builtins: &BuiltinRegistry,
) -> Result<Module, ()> {
    let name: String = path
        .file_name()
        .map_or_else(String::new, |name| name.to_string_lossy().to_string());

    let base_name: String = path.file_stem().map_or_else(String::new, |base_name| {
        base_name.to_string_lossy().to_string()
    });

    let content: String = thrustc_reader::get_file_source_code(path);

    let file: CompilationUnit =
        CompilationUnit::new(name, path.to_path_buf(), content, base_name.clone());

    let tokens: Vec<Token> = match Lexer::lex_for_preprocessor(&file, options) {
        Ok(tokens) => tokens,
        Err(errors) => {
            let mut diagnostician: Diagnostician = Diagnostician::new(&file, options);

            for error in errors.iter() {
                diagnostician.dispatch_diagnostic(error, thrustc_logging::LoggingType::Error);
            }

            return Err(());
        }
    };

    let directives: thrustc_directive::FileDirectives =
        thrustc_directive::apply_file_directives(&tokens, options.get_compiler_features())
            .map_err(|error| {
                let mut diagnostician: Diagnostician = Diagnostician::new(&file, options);
                diagnostician.dispatch_diagnostic(&error, thrustc_logging::LoggingType::Error);
            })?;

    let file_options: thrustc_directive::FileOptions<'_, '_> =
        thrustc_directive::FileOptions::new(options, &directives);

    let subparser: ModuleParser = ModuleParser::new(
        base_name,
        tokens,
        options,
        &file_options,
        &file,
        Default::default(),
        registry.clone(),
        builtins,
    );

    subparser.parse()
}

fn walk_and_attach(
    state: &Rc<BuildingStd>,
    directory: &Path,
    options: &CompilerOptions,
) -> Result<(), ()> {
    let entries: std::fs::ReadDir = match std::fs::read_dir(directory) {
        Ok(entries) => entries,
        Err(error) => {
            thrustc_logging::print_error(
                thrustc_logging::LoggingType::Error,
                &format!(
                    "The standard library directory '{}' could not be read: {}",
                    directory.display(),
                    error
                ),
            );

            return Err(());
        }
    };

    let mut had_error: bool = false;

    for entry in entries {
        let entry: std::fs::DirEntry = match entry {
            Ok(entry) => entry,
            Err(error) => {
                thrustc_logging::print_error(
                    thrustc_logging::LoggingType::Error,
                    &format!(
                        "An entry in the standard library directory '{}' could not be read: {}",
                        directory.display(),
                        error
                    ),
                );

                had_error = true;
                continue;
            }
        };

        let path: PathBuf = entry.path();

        if options.get_compiler_features().is_stable_mode()
            && self::is_unstable_std_path(&state.version_dir, &path)
        {
            continue;
        }

        if path.is_dir() {
            let is_nested_version_dir: bool = path.file_name().and_then(|name| name.to_str())
                == state.version_dir.file_name().and_then(|name| name.to_str());

            if is_nested_version_dir {
                continue;
            }

            if self::walk_and_attach(state, &path, options).is_err() {
                had_error = true;
            }
        } else if self::is_thrust_file(&path) {
            match self::ensure_std_is_parsed_one_time_without_recursion(state, &path, options) {
                Ok(module) => {
                    if self::attach_module_into_the_remaining_std(state, &path, module).is_err() {
                        had_error = true;
                    }
                }
                Err(()) => {
                    had_error = true;
                }
            }
        }
    }

    if had_error { Err(()) } else { Ok(()) }
}

fn is_unstable_std_path(version_dir: &Path, path: &Path) -> bool {
    let Ok(relative_path): Result<&Path, std::path::StripPrefixError> =
        path.strip_prefix(version_dir)
    else {
        return false;
    };

    let mut file_components: Vec<String> = relative_path
        .components()
        .map(|component| component.as_os_str().to_string_lossy().into_owned())
        .collect();

    if path.is_file() {
        if let Some(last) = file_components.last_mut() {
            let stem: String = Path::new(last.as_str())
                .file_stem()
                .map_or_else(|| last.clone(), |stem| stem.to_string_lossy().into_owned());

            *last = stem;
        }
    }

    self::is_unstable_std_module(&file_components)
}

fn is_unstable_std_module(relative: &[String]) -> bool {
    UNSTABLE_STD_MODULES.iter().any(|prefix| {
        relative.len() >= prefix.len()
            && relative
                .iter()
                .zip(prefix.iter())
                .all(|(part, expected)| part == expected)
    })
}

fn is_thrust_file(path: &Path) -> bool {
    path.extension()
        .and_then(|extension| extension.to_str())
        .is_some_and(|extension| {
            thrustc_constants::COMPILER_OWN_FILE_EXTENSIONS.contains(&extension)
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::signatures::Variant;
    use thrustc_options::CompilerOptions;

    fn with_temp_std(files: &[(&str, &str)], run: impl FnOnce(&CompilerOptions, &std::path::Path)) {
        let root: PathBuf = std::env::temp_dir().join(format!(
            "thrustc_std_reexport_test_{}_{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|duration| duration.subsec_nanos())
                .unwrap_or_default()
        ));

        let version_dir: PathBuf = root.join("vtest");

        std::fs::create_dir_all(&version_dir).unwrap();
        std::fs::write(root.join("VERSION.txt"), "test\n").unwrap();

        for (name, content) in files {
            std::fs::write(version_dir.join(name), content).unwrap();
        }

        let mut options: CompilerOptions = CompilerOptions::new();

        options.set_std_root_path(root.clone());
        options.set_std_version("test".to_string());

        run(&options, &root);

        std::fs::remove_dir_all(&root).ok();
    }

    // spec/types/primitives.md:87 marks NativeVector unstable, and SIMD std modules also use @simd. https://github.com/thrustlang/thrustc/blob/master/spec/types/primitives.md#L87
    // The test pins the simd prefix and the low-level intrinsic path as unstable before std parsing.
    #[test]
    fn unstable_std_modules_match_simd_paths() {
        assert!(super::is_unstable_std_module(&[
            "simd".to_string(),
            "x86_64".to_string(),
        ]));
        assert!(super::is_unstable_std_module(&[
            "intrinsics".to_string(),
            "x86_64".to_string(),
            "simd".to_string(),
        ]));
        assert!(super::is_unstable_std_module(&[
            "net".to_string(),
            "httpx".to_string(),
        ]));
        assert!(super::is_unstable_std_module(&[
            "net".to_string(),
            "httpx_simd".to_string(),
            "x86_64".to_string(),
        ]));
        assert!(!super::is_unstable_std_module(&[
            "intrinsics".to_string(),
            "float".to_string(),
        ]));
    }

    // A std module must see symbols from another std module it imports.
    #[test]
    fn std_module_can_import_another_std_module() {
        with_temp_std(
            &[
                ("a.thrust", "import std::b;\n"),
                ("b.thrust", "type Foo = u8;\n"),
            ],
            |options, _| {
                let module: Module =
                    super::find_std_module(&["std".to_string(), "a".to_string()], options)
                        .expect("std::a should resolve");

                assert_eq!(module.get_name(), "a");

                let b: &Module = module
                    .get_submodules()
                    .iter()
                    .find(|submodule| submodule.get_name() == "b")
                    .expect("std::a should reexport std::b");

                assert!(
                    b.search_symbol("Foo".to_string(), Variant::CustomType)
                        .is_some(),
                    "std::b symbols must be resolvable through std::a"
                );
            },
        );
    }
}
