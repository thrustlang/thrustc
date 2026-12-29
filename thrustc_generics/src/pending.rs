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

use std::cell::{Cell, RefCell};
use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::sync::{LazyLock, Mutex, MutexGuard};

use crate::hashing;
use crate::solve::TypeEnv;

static PENDING_INSTANTIATIONS: LazyLock<Mutex<PendingInstantiations>> =
    LazyLock::new(|| Mutex::new(PendingInstantiations::default()));

thread_local! {
    static SERIAL_PENDING_ENABLED: Cell<bool> = const { Cell::new(false) };

    static SERIAL_PENDING_INSTANTIATIONS: RefCell<PendingInstantiations> =
        RefCell::new(PendingInstantiations::default());
}

#[derive(Debug, Clone)]
pub struct PendingInstantiation {
    module: PathBuf,
    function: String,
    env: TypeEnv,
}

impl PendingInstantiation {
    #[inline]
    pub fn new(module: PathBuf, function: String, env: TypeEnv) -> Self {
        Self {
            module,
            function,
            env,
        }
    }
}

impl PendingInstantiation {
    #[inline]
    pub fn get_module(&self) -> &PathBuf {
        &self.module
    }

    #[inline]
    pub fn get_function(&self) -> &String {
        &self.function
    }

    #[inline]
    pub fn get_env(&self) -> &TypeEnv {
        &self.env
    }
}

impl PendingInstantiation {
    #[inline]
    pub fn get_mut_module(&mut self) -> &mut PathBuf {
        &mut self.module
    }

    #[inline]
    pub fn get_mut_function(&mut self) -> &mut String {
        &mut self.function
    }

    #[inline]
    pub fn get_mut_env(&mut self) -> &mut TypeEnv {
        &mut self.env
    }
}

impl PendingInstantiation {
    #[inline]
    pub fn set_module(&mut self, module: PathBuf) {
        self.module = module;
    }

    #[inline]
    pub fn set_function(&mut self, function: String) {
        self.function = function;
    }

    #[inline]
    pub fn set_env(&mut self, env: TypeEnv) {
        self.env = env;
    }
}

#[derive(Debug, Default)]
struct PendingInstantiations {
    required: Vec<PendingInstantiation>,
    dirty: HashSet<PathBuf>,
}

impl PendingInstantiations {
    fn reset(&mut self) {
        self.required.clear();
        self.dirty.clear();
    }
}

struct PendingStorage;

impl PendingStorage {
    fn with<R>(callback: impl FnOnce(&mut PendingInstantiations) -> R) -> R {
        if SERIAL_PENDING_ENABLED.with(Cell::get) {
            SERIAL_PENDING_INSTANTIATIONS.with(|pending| callback(&mut pending.borrow_mut()))
        } else {
            let mut pending: MutexGuard<'_, PendingInstantiations> =
                PENDING_INSTANTIATIONS.lock().unwrap();

            callback(&mut pending)
        }
    }
}

#[derive(Debug)]
pub struct SerialPendingGuard {
    previous: bool,
}

impl SerialPendingGuard {
    #[inline]
    pub fn new() -> Self {
        let previous: bool = SERIAL_PENDING_ENABLED.with(|enabled| enabled.replace(true));

        SERIAL_PENDING_INSTANTIATIONS.with(|pending| pending.borrow_mut().reset());

        Self { previous }
    }
}

impl Drop for SerialPendingGuard {
    fn drop(&mut self) {
        SERIAL_PENDING_INSTANTIATIONS.with(|pending| pending.borrow_mut().reset());
        SERIAL_PENDING_ENABLED.with(|enabled| enabled.set(self.previous));
    }
}

pub fn record_pending_module(module: PathBuf, function: String, env: TypeEnv) {
    PendingStorage::with(|pending| {
        let key: String = hashing::get_type_env_hash_fingerprint(&env);

        if !pending.required.iter().any(|entry| {
            entry.get_module() == &module
                && entry.get_function() == &function
                && hashing::get_type_env_hash_fingerprint(entry.get_env()) == key
        }) {
            pending
                .required
                .push(PendingInstantiation::new(module.clone(), function, env));

            pending.dirty.insert(module);
        }
    });
}

pub fn take_pending(module: &Path) -> Vec<PendingInstantiation> {
    PendingStorage::with(|pending| {
        pending.dirty.remove(module);

        pending
            .required
            .iter()
            .filter(|entry| entry.get_module() == module)
            .cloned()
            .collect()
    })
}

pub fn pending_module_paths() -> Vec<PathBuf> {
    PendingStorage::with(|pending| pending.dirty.iter().cloned().collect())
}

pub fn reset_pending_instantiations() {
    PENDING_INSTANTIATIONS.lock().unwrap().reset();
    SERIAL_PENDING_INSTANTIATIONS.with(|pending| pending.borrow_mut().reset());
}

#[inline]
pub fn has_pending_instantiations() -> bool {
    PendingStorage::with(|pending| !pending.dirty.is_empty())
}

#[inline]
pub fn has_pending_for(module: &Path) -> bool {
    PendingStorage::with(|pending| pending.dirty.contains(module))
}
