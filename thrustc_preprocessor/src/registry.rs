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

use ahash::AHashMap as HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, RwLock};

use thrustc_options::CompilerOptions;

use crate::module::Module;

pub type SharedModuleRegistry = Arc<RwLock<ModuleRegistry>>;

#[derive(Debug)]
pub struct ModuleRegistry {
    modules: HashMap<String, Vec<Arc<Module>>>,
    paths: HashMap<ModuleCacheKey, Arc<Module>>,
    scope: ModuleCacheScope,
}

impl ModuleRegistry {
    #[inline]
    pub fn new() -> Self {
        Self::with_scope(ModuleCacheScope::default())
    }

    #[inline]
    pub fn with_scope(scope: ModuleCacheScope) -> Self {
        Self {
            modules: HashMap::new(),
            paths: HashMap::new(),
            scope,
        }
    }
}

impl ModuleRegistry {
    #[inline]
    pub fn register(&mut self, module: &Module) {
        let name: String = module.get_name().to_string();

        let modules: &mut Vec<Arc<Module>> = self.modules.entry(name).or_default();

        if let Some(index) = modules.iter().position(|candidate| {
            candidate.get_path() == module.get_path() && candidate.get_alias() == module.get_alias()
        }) {
            modules[index] = Arc::new(module.clone());
        } else {
            modules.push(Arc::new(module.clone()));
        }
    }
}

impl ModuleRegistry {
    #[inline]
    pub fn find_by_path(&self, path: &Path) -> Option<Arc<Module>> {
        let path: PathBuf = path.canonicalize().unwrap_or_else(|_| path.to_path_buf());
        let key: ModuleCacheKey = ModuleCacheKey {
            path,
            scope: self.scope.clone(),
        };

        self.paths.get(&key).cloned()
    }

    #[inline]
    pub fn register_path(&mut self, module: Module) -> Arc<Module> {
        let path: PathBuf = module
            .get_path()
            .canonicalize()
            .unwrap_or_else(|_| module.get_path().to_path_buf());
        let key: ModuleCacheKey = ModuleCacheKey {
            path,
            scope: self.scope.clone(),
        };
        let module: Arc<Module> = Arc::new(module);

        self.paths
            .entry(key)
            .or_insert_with(|| module.clone())
            .clone()
    }
}

impl ModuleRegistry {
    #[inline]
    pub fn find_module(&self, name: &str) -> Option<Arc<Module>> {
        self.modules.get(name).and_then(|modules| {
            modules
                .iter()
                .min_by_key(|module| module.get_path().components().count())
                .cloned()
        })
    }
}

impl ModuleRegistry {
    pub fn resolve(&self, access: &[String]) -> Option<Arc<Module>> {
        for modules in self.modules.values() {
            for module in modules {
                if let Some(length) = module.alias_prefix_len(access) {
                    let rest: &[String] = &access[length..];

                    if rest.is_empty() {
                        return Some(module.clone());
                    }

                    if let Some(submodule) = module.find_submodule(rest.to_vec()) {
                        return Some(Arc::new(submodule.clone()));
                    }
                }
            }
        }

        let first: &String = access.first()?;

        let module: Arc<Module> = self.find_module(first)?;

        if access.len() == 1 {
            return Some(module);
        }

        module
            .find_submodule(access[1..].to_vec())
            .map(|submodule| Arc::new(submodule.clone()))
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct ModuleCacheScope {
    compiler_features: String,
    target: String,
    std_root: String,
    std_version: String,
    safe_mode: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct ModuleCacheKey {
    path: PathBuf,
    scope: ModuleCacheScope,
}

impl ModuleCacheScope {
    pub fn from_options(options: &CompilerOptions) -> Self {
        let llvm_backend: &thrustc_backends::llvm::LLVMBackend = options.get_llvm_backend();
        let target: &thrustc_llvm_target_triple::LLVMTargetTriple =
            llvm_backend.get_target().get_normalized_target_triple();
        let (cpu_name, cpu_features): (&str, &str) = llvm_backend.get_cross_target_cpu();

        Self {
            compiler_features: format!("{:?}", options.get_compiler_features()),
            target: format!("{:?}:{cpu_name}:{cpu_features}", target),
            std_root: options
                .get_std_root_path()
                .map(|root| root.to_string_lossy().into_owned())
                .unwrap_or_default(),
            std_version: options.get_std_version().unwrap_or_default().to_string(),
            safe_mode: options.is_safe_mode(),
        }
    }
}
