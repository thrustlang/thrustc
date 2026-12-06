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
use thrustc_errors::CompilationIssueCode;
use thrustc_typesystem::Type;
use thrustc_typesystem::type_metadata::ArrayTypeMetadata;
use thrustc_typesystem::type_metadata::StructTypeOrigin;

use crate::context::BuiltinContext;
use crate::traits::BuiltinFunctionSignature;
use crate::traits::BuiltinKind;
use crate::traits::CompileTimeBuiltinFunction;
use thrustc_compile_time::{BuiltinArgument, BuiltinValue};

#[derive(Debug)]
pub struct File {
    kind: BuiltinKind,
}

impl File {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for File {
    #[inline]
    fn name(&self) -> &'static str {
        "file"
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let path: std::path::PathBuf = context.get_file().get_path().to_path_buf();

        Ok(BuiltinValue::CString(
            path.to_string_lossy().into_owned().into_bytes(),
        ))
    }
}

#[derive(Debug)]
pub struct FileLine {
    kind: BuiltinKind,
}

impl FileLine {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for FileLine {
    #[inline]
    fn name(&self) -> &'static str {
        "fileLine"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(
            Type::U32 {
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
        Ok(BuiltinValue::Integer(
            context.get_call_span().get_line() as u64
        ))
    }
}

#[derive(Debug)]
pub struct CurrentCallLocation {
    kind: BuiltinKind,
}

impl CurrentCallLocation {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for CurrentCallLocation {
    #[inline]
    fn name(&self) -> &'static str {
        "currentCallLocation"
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let source_path: &std::path::Path = context.get_file().get_path();

        let absolute: std::path::PathBuf = std::path::absolute(source_path).map_err(|_| {
            CompilationIssue::Error(
                CompilationIssueCode::E0019,
                "The 'currentCallLocation' compiler builtin could not resolve the source file to an absolute path.".into(),
                "You should compile a file saved on a filesystem with a readable working directory.".into(),
                None,
                context.get_call_span(),
            )
        })?;

        let span: Span = context.get_call_span();

        let location: String = format!(
            "{}:{}:{}",
            absolute.to_string_lossy(),
            span.get_line(),
            span.get_span_start()
        );

        Ok(BuiltinValue::CString(location.into_bytes()))
    }
}

#[derive(Debug)]
pub struct CurrentFuncName {
    kind: BuiltinKind,
}

impl CurrentFuncName {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for CurrentFuncName {
    #[inline]
    fn name(&self) -> &'static str {
        "currentFuncName"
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let name: &str = context.get_current_function().unwrap_or("");

        Ok(BuiltinValue::CString(name.as_bytes().to_vec()))
    }
}

#[derive(Debug)]
pub struct CurrentModulePath {
    kind: BuiltinKind,
}

impl CurrentModulePath {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for CurrentModulePath {
    #[inline]
    fn name(&self) -> &'static str {
        "currentModulePath"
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let path: std::path::PathBuf = context.get_file().get_path().to_path_buf();

        let origin: StructTypeOrigin = StructTypeOrigin::from_source_path(&path.to_string_lossy());

        let module_path: &str = origin.get_module_path();

        if module_path.is_empty() {
            return Ok(BuiltinValue::CString(
                context.get_file().get_base_name().as_bytes().to_vec(),
            ));
        }

        Ok(BuiltinValue::CString(module_path.as_bytes().to_vec()))
    }
}

pub fn cstring_type() -> Type {
    Type::Const(
        Type::Array {
            base_type: Type::Char {
                span: Span::nothing(),
            }
            .into(),
            infered_type: None,
            metadata: ArrayTypeMetadata::new(None, None),
            span: Span::nothing(),
        }
        .into(),
        Span::nothing(),
    )
}
