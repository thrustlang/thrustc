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

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use uuid::Uuid;

use thrustc_c_transpiler_macro_api::types::Macro;
use thrustc_directive::WarningScope;

use crate::signatures::{Symbol, Variant};

#[derive(Debug, Clone)]
pub struct Module {
    data: Arc<ModuleData>,
    alias: Option<Vec<String>>,
    only: Option<Vec<String>>,
}

#[derive(Debug, Clone)]
struct ModuleData {
    base_name: String,
    symbols: Vec<Symbol>,
    macros: Vec<Macro>,
    submodules: Vec<Module>,
    path: PathBuf,
    warning_scope: WarningScope,
    unique_id: Uuid,
}

impl Module {
    pub fn new(base_name: String, path: PathBuf) -> Self {
        Self {
            data: Arc::new(ModuleData {
                base_name,
                symbols: Vec::new(),
                macros: Vec::new(),
                submodules: Vec::new(),
                path,
                warning_scope: WarningScope::default(),
                unique_id: Uuid::new_v4(),
            }),

            alias: None,
            only: None,
        }
    }
}

impl Module {
    #[inline]
    pub fn get_warning_scope(&self) -> &WarningScope {
        &self.data.warning_scope
    }
}

impl Module {
    #[inline]
    pub fn set_warning_scope(&mut self, warning_scope: WarningScope) {
        Arc::make_mut(&mut self.data).warning_scope = warning_scope;
    }
}

#[derive(Debug, Clone, Default)]
pub struct WarningScopeTable {
    scopes: HashMap<PathBuf, WarningScope>,
}

impl WarningScopeTable {
    pub fn new(modules: &[Module]) -> Self {
        let mut table: Self = Self::default();
        let mut pending: Vec<&Module> = modules.iter().collect();

        while let Some(module) = pending.pop() {
            let path: PathBuf = module.get_path().to_path_buf();

            table
                .scopes
                .insert(path, module.get_warning_scope().clone());
            pending.extend(module.get_submodules().iter());
        }

        table
    }
}

impl WarningScopeTable {
    #[inline]
    pub fn get(&self, path: &Path) -> Option<&WarningScope> {
        self.scopes.get(path)
    }
}

impl Module {
    #[inline]
    pub fn merge_import(&mut self, other: Module) {
        if other.only.is_none() {
            self.only = None;
        } else if let Some(names) = self.only.as_mut() {
            for name in other.only.unwrap_or_default() {
                if !names.contains(&name) {
                    names.push(name);
                }
            }
        }

        if self.alias.is_none() && other.alias.is_some() {
            self.alias = other.alias;
        }

        let macros: Vec<Macro> = other.data.macros.clone();

        if macros.is_empty() {
            return;
        }

        let data: &mut ModuleData = Arc::make_mut(&mut self.data);

        for macro_definition in macros.into_iter() {
            data.macros
                .retain(|existing| existing.get_name() != macro_definition.get_name());

            data.macros.push(macro_definition);
        }
    }
}

impl Module {
    #[inline]
    pub fn set_alias(&mut self, alias: Vec<String>) {
        self.alias = Some(alias);
    }

    #[inline]
    pub fn set_only(&mut self, only: Vec<String>) {
        self.only = Some(only);
    }
}

impl Module {
    #[inline]
    pub fn get_only(&self) -> Option<&[String]> {
        self.only.as_deref()
    }
}

impl Module {
    #[inline]
    pub fn is_only_restricted(&self) -> bool {
        self.only.is_some()
    }
}

impl Module {
    #[inline]
    pub fn add_submodule(&mut self, module: Module) {
        Arc::make_mut(&mut self.data).submodules.push(module);
    }

    #[inline]
    pub fn add_symbol(&mut self, symbol: Symbol) {
        Arc::make_mut(&mut self.data).symbols.push(symbol);
    }

    #[inline]
    pub fn add_macro(&mut self, macro_definition: Macro) {
        let data: &mut ModuleData = Arc::make_mut(&mut self.data);

        data.macros
            .retain(|existing| existing.get_name() != macro_definition.get_name());

        data.macros.push(macro_definition);
    }
}

impl Module {
    #[inline]
    pub fn merge_submodule(&mut self, module: Module) {
        let path: PathBuf = module.get_path().to_path_buf();
        let data: &mut ModuleData = Arc::make_mut(&mut self.data);

        if let Some(existing) = data
            .submodules
            .iter_mut()
            .find(|submodule| submodule.get_path() == path)
        {
            existing.merge_import(module);
        } else {
            data.submodules.push(module);
        }
    }
}

impl Module {
    #[inline]
    pub fn get_submodule_mut(&mut self, name: &str) -> Option<&mut Module> {
        Arc::make_mut(&mut self.data)
            .submodules
            .iter_mut()
            .find(|submodule| submodule.matches_name(name))
    }
}

impl Module {
    #[inline]
    pub fn get_path(&self) -> &Path {
        &self.data.path
    }

    #[inline]
    pub fn get_symbols(&self) -> &[Symbol] {
        &self.data.symbols
    }

    #[inline]
    pub fn get_macros(&self) -> &[Macro] {
        &self.data.macros
    }

    #[inline]
    pub fn get_submodules(&self) -> &[Module] {
        &self.data.submodules
    }
}

impl Module {
    #[inline]
    pub fn find_macro(&self, name: &str) -> Option<&Macro> {
        self.data
            .macros
            .iter()
            .find(|macro_definition| macro_definition.get_name() == name)
    }
}

impl Module {
    pub fn search_symbol(&self, hint: String, target_variant: Variant) -> Option<&Symbol> {
        if self.is_only_restricted() {
            return None;
        }

        {
            for symbol in self.data.symbols.iter() {
                let name: &str = symbol.get_name();
                let variant: &Variant = symbol.get_variant();

                if hint == *name && *variant == target_variant {
                    return Some(symbol);
                }
            }
        }

        None
    }

    #[inline]
    pub fn search_exported_symbol(&self, hint: String, target_variant: Variant) -> Option<&Symbol> {
        self.search_symbol(hint, target_variant)
            .filter(|symbol| symbol.is_public())
    }

    pub fn find_submodule(&self, access: Vec<String>) -> Option<&Module> {
        let mut current_module: &Module = self;
        let mut index: usize = 0;

        while index < access.len() {
            let mut matched: bool = false;

            if current_module.is_only_restricted() {
                return None;
            }

            for submodule in &current_module.data.submodules {
                if let Some(length) = submodule.alias_prefix_len(&access[index..]) {
                    current_module = submodule;
                    index += length;
                    matched = true;
                    break;
                }
            }

            if matched {
                continue;
            }

            for submodule in &current_module.data.submodules {
                if submodule.matches_name(&access[index]) {
                    current_module = submodule;
                    index += 1;
                    matched = true;
                    break;
                }
            }

            if !matched {
                return None;
            }
        }

        Some(current_module)
    }
}

impl Module {
    #[inline]
    pub fn get_name(&self) -> &str {
        &self.data.base_name
    }

    #[inline]
    pub fn get_alias(&self) -> Option<&[String]> {
        self.alias.as_deref()
    }

    #[inline]
    pub fn get_unique_id(&self) -> &Uuid {
        &self.data.unique_id
    }
}

impl Module {
    #[inline]
    pub fn matches_name(&self, name: &str) -> bool {
        self.data.base_name == name
            || self
                .alias
                .as_ref()
                .is_some_and(|alias| alias.len() == 1 && alias[0] == name)
    }

    #[inline]
    pub fn alias_prefix_len(&self, access: &[String]) -> Option<usize> {
        let alias: &[String] = self.alias.as_ref()?;

        if access.len() < alias.len() {
            return None;
        }

        let (prefix, _) = access.split_at(alias.len());

        (prefix == alias).then_some(alias.len())
    }
}
