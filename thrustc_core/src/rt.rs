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

use std::path::PathBuf;

use crate::ThrustCompiler;

pub fn append_arc_runtime_static_library_to_linking(
    compiler: &ThrustCompiler,
    link_files: &mut Vec<PathBuf>,
) -> Result<(), ()> {
    if !compiler.requires_arc_runtime() {
        return Ok(());
    }

    let Some(library) = self::get_arc_runtime_static_library_path() else {
        thrustc_logging::print_error(
            thrustc_logging::LoggingType::Error,
            &format!(
                "ARC runtime static library '{}' was not found next to the compiler.",
                self::get_arc_runtime_static_library_name()
            ),
        );

        return Err(());
    };

    link_files.push(library);

    Ok(())
}

#[inline]
pub fn get_arc_runtime_static_library_name() -> &'static str {
    if cfg!(all(target_os = "windows", target_env = "msvc")) {
        "thrustc_arc_runtime.lib"
    } else {
        "libthrustc_arc_runtime.a"
    }
}

#[inline]
pub fn get_arc_runtime_dynamic_library_name() -> &'static str {
    if cfg!(target_os = "windows") {
        "thrustc_arc_runtime.dll"
    } else if cfg!(target_os = "macos") {
        "libthrustc_arc_runtime.dylib"
    } else {
        "libthrustc_arc_runtime.so"
    }
}

#[inline]
pub fn get_arc_runtime_static_library_path() -> Option<PathBuf> {
    self::get_arc_runtime_library_path(
        "THRUSTC_ARC_RUNTIME_LIB",
        self::get_arc_runtime_static_library_name(),
    )
}

#[inline]
pub fn get_arc_runtime_dynamic_library_path() -> Option<PathBuf> {
    self::get_arc_runtime_library_path(
        "THRUSTC_ARC_RUNTIME_DLL",
        self::get_arc_runtime_dynamic_library_name(),
    )
}

fn get_arc_runtime_library_path(environment_variable: &str, library_name: &str) -> Option<PathBuf> {
    if let Some(explicit) = std::env::var_os(environment_variable) {
        let path: PathBuf = PathBuf::from(explicit);

        if path.is_file() {
            return Some(path);
        }
    }

    let executable: PathBuf = std::env::current_exe().ok()?;
    let executable: PathBuf = std::fs::canonicalize(&executable).unwrap_or(executable);

    let directory: &std::path::Path = executable.parent()?;
    let candidate: PathBuf = directory.join(library_name);

    if candidate.is_file() {
        return Some(candidate);
    }

    None
}
