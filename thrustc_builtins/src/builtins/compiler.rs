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

use thrustc_code_location::Span;
use thrustc_errors::CompilationIssue;
use thrustc_typesystem::Type;

use crate::builtins::location::cstring_type;
use crate::context::BuiltinContext;
use crate::traits::BuiltinFunctionSignature;
use crate::traits::BuiltinKind;
use crate::traits::CompileTimeBuiltinFunction;
use thrustc_compile_time::{BuiltinArgument, BuiltinValue};

#[derive(Debug)]
pub struct CompilerVersion {
    kind: BuiltinKind,
}

impl CompilerVersion {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for CompilerVersion {
    #[inline]
    fn name(&self) -> &'static str {
        "compilerVersion"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(self::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::CString(
            env!("CARGO_PKG_VERSION").as_bytes().to_vec(),
        ))
    }
}

#[derive(Debug)]
pub struct IsArcSafetyActive {
    kind: BuiltinKind,
}

impl IsArcSafetyActive {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsArcSafetyActive {
    #[inline]
    fn name(&self) -> &'static str {
        "isArcSafetyActive"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(
            Type::Bool {
                span: Span::nothing(),
            },
            Vec::new(),
        )
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::Bool(
            context
                .get_options()
                .is_arc_memory_safety_enabled(),
        ))
    }
}

#[derive(Debug)]
pub struct IsDebugBuild {
    kind: BuiltinKind,
}

impl IsDebugBuild {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsDebugBuild {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "isDebugBuild"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(
            Type::Bool {
                span: Span::nothing(),
            },
            Vec::new(),
        )
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::Bool(
            context.get_options().omit_default_optimizations(),
        ))
    }
}
