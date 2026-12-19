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

use std::path::PathBuf;
use std::time::Duration;

use thrustc_backends::llvm::Sanitizer;

pub type FileCompilationMessage = (usize, Result<FileCompilation, FileCompilationFailure>);

#[derive(Debug)]
pub struct FileCompilationFailure {
    message: String,
}

#[derive(Debug)]
pub struct FileCompilation {
    source_objects: Vec<(PathBuf, PathBuf)>,
    sanitizers: Vec<Sanitizer>,
    output_requested: bool,
    requires_arc_runtime: bool,
    success: bool,
    frontend_time: Duration,
    backend_time: Duration,
    total: Duration,
}

impl FileCompilationFailure {
    #[inline]
    pub fn new(message: String) -> Self {
        Self { message }
    }
}

impl FileCompilationFailure {
    #[inline]
    pub fn get_message(&self) -> &str {
        &self.message
    }
}

impl FileCompilation {
    pub fn new(
        source_objects: Vec<(PathBuf, PathBuf)>,
        sanitizers: Vec<Sanitizer>,
        output_requested: bool,
        requires_arc_runtime: bool,
        success: bool,
        frontend_time: Duration,
        backend_time: Duration,
        total: Duration,
    ) -> Self {
        Self {
            source_objects,
            sanitizers,
            output_requested,
            requires_arc_runtime,
            success,
            frontend_time,
            backend_time,
            total,
        }
    }
}

impl FileCompilation {
    #[inline]
    pub fn get_source_objects(&self) -> &[(PathBuf, PathBuf)] {
        &self.source_objects
    }

    #[inline]
    pub fn get_sanitizers(&self) -> &[Sanitizer] {
        &self.sanitizers
    }

    #[inline]
    pub fn get_frontend_time(&self) -> Duration {
        self.frontend_time
    }

    #[inline]
    pub fn get_backend_time(&self) -> Duration {
        self.backend_time
    }

    #[inline]
    pub fn get_total(&self) -> Duration {
        self.total
    }
}

impl FileCompilation {
    #[inline]
    pub fn is_output_requested(&self) -> bool {
        self.output_requested
    }

    #[inline]
    pub fn is_success(&self) -> bool {
        self.success
    }
}

impl FileCompilation {
    #[inline]
    pub fn requires_arc_runtime(&self) -> bool {
        self.requires_arc_runtime
    }
}
