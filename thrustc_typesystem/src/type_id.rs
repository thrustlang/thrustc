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
use std::sync::Mutex;
use std::sync::OnceLock;
use std::sync::atomic::AtomicU32;
use std::sync::atomic::Ordering;

use serde::Serialize;

pub const UNKNOWN_TYPE_ID: u32 = 0;

static TYPE_ID_COUNTER: AtomicU32 = AtomicU32::new(1);
static TYPE_ID_STRUCT_TYPE_REGISTRY: OnceLock<Mutex<HashMap<(String, String), u32>>> =
    OnceLock::new();

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
pub struct TypeIdGenerator;

impl TypeIdGenerator {
    pub fn next() -> u32 {
        if TYPE_ID_COUNTER.load(Ordering::Relaxed) == u32::MAX {
            thrustc_logging::print_critical_error(
                thrustc_logging::LoggingType::Panic,
                &format!("Current StructTypeOrigin id exceeds {}!.", u32::MAX),
            );
        }

        TYPE_ID_COUNTER.fetch_add(1, Ordering::Relaxed)
    }
}

impl TypeIdGenerator {
    pub fn next_for_struct_type_origin(module_path: &str, source_path: &str) -> u32 {
        let registry: &Mutex<HashMap<(String, String), u32>> =
            TYPE_ID_STRUCT_TYPE_REGISTRY.get_or_init(|| Mutex::new(HashMap::new()));

        let key: (String, String) = (module_path.to_string(), source_path.to_string());

        let mut ids: std::sync::MutexGuard<'_, HashMap<(String, String), u32>> = registry
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());

        if let Some(id) = ids.get(&key) {
            return *id;
        }

        let id: u32 = Self::next();

        ids.insert(key, id);

        id
    }
}
