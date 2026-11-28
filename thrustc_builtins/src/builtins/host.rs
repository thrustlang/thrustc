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

use std::time::{SystemTime, UNIX_EPOCH};

use thrustc_code_location::Span;
use thrustc_errors::CompilationIssue;
use thrustc_typesystem::Type;

use crate::builtins::location;
use crate::context::BuiltinContext;
use crate::traits::BuiltinFunctionSignature;
use crate::traits::BuiltinKind;
use crate::traits::CompileTimeBuiltinFunction;

use thrustc_compile_time::{BuiltinArgument, BuiltinValue};

#[derive(Debug)]
pub struct HostOsName {
    kind: BuiltinKind,
}

impl HostOsName {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for HostOsName {
    #[inline]
    fn name(&self) -> &'static str {
        "hostOsName"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::CString(
            std::env::consts::OS.as_bytes().to_vec(),
        ))
    }
}

#[derive(Debug)]
pub struct HostArch {
    kind: BuiltinKind,
}

impl HostArch {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for HostArch {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "hostArch"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::CString(
            std::env::consts::ARCH.as_bytes().to_vec(),
        ))
    }
}

#[derive(Debug)]
pub struct HostEndian {
    kind: BuiltinKind,
}

impl HostEndian {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for HostEndian {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "hostEndian"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let endian: &str = self::host_endian();

        Ok(BuiltinValue::CString(endian.as_bytes().to_vec()))
    }
}

#[cfg(target_endian = "big")]
fn host_endian() -> &'static str {
    "big"
}

#[cfg(target_endian = "little")]
fn host_endian() -> &'static str {
    "little"
}

#[derive(Debug)]
pub struct CurrentTimestamp {
    kind: BuiltinKind,
}

impl CurrentTimestamp {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for CurrentTimestamp {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "currentTimestamp"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(
            Type::USize {
                span: Span::nothing(),
            },
            Vec::new(),
        )
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let now: u64 = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|duration| duration.as_secs())
            .unwrap_or(0);

        Ok(BuiltinValue::Integer(now))
    }
}

#[derive(Debug)]
pub struct ProcessorCount {
    kind: BuiltinKind,
}

impl ProcessorCount {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for ProcessorCount {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "processorCount"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(
            Type::USize {
                span: Span::nothing(),
            },
            Vec::new(),
        )
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let count: usize = std::thread::available_parallelism()
            .map(|value| value.get())
            .unwrap_or(1);

        Ok(BuiltinValue::Integer(count as u64))
    }
}

#[derive(Debug)]
pub struct HostName {
    kind: BuiltinKind,
}

impl HostName {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for HostName {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "hostName"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let result: std::ffi::OsString = gethostname::gethostname();
        let name: String = result.to_string_lossy().to_string();

        Ok(BuiltinValue::CString(name.into()))
    }
}
