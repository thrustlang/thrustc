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
use thrustc_llvm_target_triple::LLVMTargetTriple;
use thrustc_typesystem::Type;

use crate::builtins::location;
use crate::context::BuiltinContext;
use crate::traits::BuiltinFunctionSignature;
use crate::traits::BuiltinKind;
use crate::traits::BuiltinParameter;
use crate::traits::CompileTimeBuiltinFunction;

use thrustc_compile_time::{BuiltinArgument, BuiltinValue};

#[derive(Debug)]
pub struct TargetOS {
    kind: BuiltinKind,
}

impl TargetOS {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for TargetOS {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "targetOS"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let os: &str = self::get_target_triple(context).get_os();

        Ok(BuiltinValue::CString(os.as_bytes().to_vec()))
    }
}

#[derive(Debug)]
pub struct TargetArch {
    kind: BuiltinKind,
}

impl TargetArch {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for TargetArch {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "targetArch"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let arch: &str = self::get_target_triple(context).get_arch();

        Ok(BuiltinValue::CString(arch.as_bytes().to_vec()))
    }
}

#[derive(Debug)]
pub struct TargetVendor {
    kind: BuiltinKind,
}

impl TargetVendor {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for TargetVendor {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "targetVendor"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let vendor: &str = self::get_target_triple(context).get_vendor();

        Ok(BuiltinValue::CString(vendor.as_bytes().to_vec()))
    }
}

#[derive(Debug)]
pub struct TargetAbi {
    kind: BuiltinKind,
}

impl TargetAbi {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for TargetAbi {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "targetAbi"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(location::cstring_type(), Vec::new())
    }

    fn evaluate(
        &self,
        _args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let abi: &str = self::get_target_triple(context).get_abi();

        Ok(BuiltinValue::CString(abi.as_bytes().to_vec()))
    }
}

#[derive(Debug)]
pub struct TargetTriple {
    kind: BuiltinKind,
}

impl TargetTriple {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for TargetTriple {
    #[inline]
    fn name(&self) -> &'static str {
        "targetTriple"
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let normalized: String = self::get_target_triple(context).get_normalized();

        Ok(BuiltinValue::CString(normalized.into_bytes()))
    }
}

#[derive(Debug)]
pub struct IsLinux {
    kind: BuiltinKind,
}

impl IsLinux {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsLinux {
    #[inline]
    fn name(&self) -> &'static str {
        "isLinux"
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
            self::get_target_triple(context).is_linux_based(),
        ))
    }
}

#[derive(Debug)]
pub struct IsWindows {
    kind: BuiltinKind,
}

impl IsWindows {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsWindows {
    #[inline]
    fn name(&self) -> &'static str {
        "isWindows"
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
            self::get_target_triple(context).is_windows_based(),
        ))
    }
}

#[derive(Debug)]
pub struct IsDarwin {
    kind: BuiltinKind,
}

impl IsDarwin {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsDarwin {
    #[inline]
    fn name(&self) -> &'static str {
        "isDarwin"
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
            self::get_target_triple(context).is_darwin_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsApple {
    kind: BuiltinKind,
}

impl IsApple {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsApple {
    #[inline]
    fn name(&self) -> &'static str {
        "isApple"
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
            self::get_target_triple(context).is_apple_based(),
        ))
    }
}

#[derive(Debug)]
pub struct IsAix {
    kind: BuiltinKind,
}

impl IsAix {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsAix {
    #[inline]
    fn name(&self) -> &'static str {
        "isAix"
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
            self::get_target_triple(context).is_os_aix(),
        ))
    }
}

#[derive(Debug)]
pub struct IsUnix {
    kind: BuiltinKind,
}

impl IsUnix {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsUnix {
    #[inline]
    fn name(&self) -> &'static str {
        "isUnix"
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
            self::get_target_triple(context).is_unix_based(),
        ))
    }
}

#[derive(Debug)]
pub struct IsBSD {
    kind: BuiltinKind,
}

impl IsBSD {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsBSD {
    #[inline]
    fn name(&self) -> &'static str {
        "isBSD"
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
            self::get_target_triple(context).is_bsd_based(),
        ))
    }
}

#[derive(Debug)]
pub struct IsFreeBSD {
    kind: BuiltinKind,
}

impl IsFreeBSD {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsFreeBSD {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "isFreeBSD"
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
            self::get_target_triple(context).is_freebsd_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsNetBSD {
    kind: BuiltinKind,
}

impl IsNetBSD {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsNetBSD {
    #[inline]
    fn name(&self) -> &'static str {
        "isNetBSD"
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
            self::get_target_triple(context).is_netbsd_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsOpenBSD {
    kind: BuiltinKind,
}

impl IsOpenBSD {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsOpenBSD {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "isOpenBSD"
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
            self::get_target_triple(context).is_openbsd_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsAndroid {
    kind: BuiltinKind,
}

impl IsAndroid {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsAndroid {
    #[inline]
    fn name(&self) -> &'static str {
        "isAndroid"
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
            self::get_target_triple(context).is_android_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsIOS {
    kind: BuiltinKind,
}

impl IsIOS {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsIOS {
    #[inline]
    fn name(&self) -> &'static str {
        "isIOS"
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
            self::get_target_triple(context).is_ios_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsSolaris {
    kind: BuiltinKind,
}

impl IsSolaris {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsSolaris {
    #[inline]
    fn name(&self) -> &'static str {
        "isSolaris"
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
            self::get_target_triple(context).is_solaris_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsHaiku {
    kind: BuiltinKind,
}

impl IsHaiku {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsHaiku {
    #[inline]
    fn name(&self) -> &'static str {
        "isHaiku"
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
            self::get_target_triple(context).is_haiku_os(),
        ))
    }
}

#[derive(Debug)]
pub struct IsWasm32 {
    kind: BuiltinKind,
}

impl IsWasm32 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsWasm32 {
    #[inline]
    fn name(&self) -> &'static str {
        "isWasm32"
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
            self::get_target_triple(context).is_wasm32_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsWasm64 {
    kind: BuiltinKind,
}

impl IsWasm64 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsWasm64 {
    #[inline]
    fn name(&self) -> &'static str {
        "isWasm64"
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
            self::get_target_triple(context).is_wasm64_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct Is64Bit {
    kind: BuiltinKind,
}

impl Is64Bit {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for Is64Bit {
    #[inline]
    fn name(&self) -> &'static str {
        "is64Bit"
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
            self::get_target_triple(context).is_64_bit(),
        ))
    }
}

#[derive(Debug)]
pub struct Is32Bit {
    kind: BuiltinKind,
}

impl Is32Bit {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for Is32Bit {
    #[inline]
    fn name(&self) -> &'static str {
        "is32Bit"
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
            self::get_target_triple(context).is_32_bit(),
        ))
    }
}

#[derive(Debug)]
pub struct IsBigEndian {
    kind: BuiltinKind,
}

impl IsBigEndian {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsBigEndian {
    #[inline]
    fn name(&self) -> &'static str {
        "isBigEndian"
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
            self::get_target_triple(context).is_big_endian(),
        ))
    }
}

#[derive(Debug)]
pub struct IsLittleEndian {
    kind: BuiltinKind,
}

impl IsLittleEndian {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsLittleEndian {
    #[inline]
    fn name(&self) -> &'static str {
        "isLittleEndian"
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
            !self::get_target_triple(context).is_big_endian(),
        ))
    }
}

#[derive(Debug)]
pub struct IsX86 {
    kind: BuiltinKind,
}

impl IsX86 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsX86 {
    #[inline]
    fn name(&self) -> &'static str {
        "isX86"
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
            self::get_target_triple(context).is_x86_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsX86_64 {
    kind: BuiltinKind,
}

impl IsX86_64 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsX86_64 {
    #[inline]
    fn name(&self) -> &'static str {
        "isX86_64"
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
            self::get_target_triple(context).is_x86_64_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsArm {
    kind: BuiltinKind,
}

impl IsArm {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsArm {
    #[inline]
    fn name(&self) -> &'static str {
        "isArm"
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
            self::get_target_triple(context).is_arm_family(),
        ))
    }
}

#[derive(Debug)]
pub struct IsAarch64 {
    kind: BuiltinKind,
}

impl IsAarch64 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsAarch64 {
    #[inline]
    fn name(&self) -> &'static str {
        "isAarch64"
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
            self::get_target_triple(context).is_aarch64_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsRiscV64 {
    kind: BuiltinKind,
}

impl IsRiscV64 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsRiscV64 {
    #[inline]
    fn name(&self) -> &'static str {
        "isRiscV64"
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
            self::get_target_triple(context).is_riscv64_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsPPC {
    kind: BuiltinKind,
}

impl IsPPC {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsPPC {
    #[inline]
    fn name(&self) -> &'static str {
        "isPPC"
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
            self::get_target_triple(context).is_ppc_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsPPC64 {
    kind: BuiltinKind,
}

impl IsPPC64 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsPPC64 {
    #[inline]
    fn name(&self) -> &'static str {
        "isPPC64"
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
            self::get_target_triple(context).is_ppc64_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsMips64 {
    kind: BuiltinKind,
}

impl IsMips64 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsMips64 {
    #[inline]
    fn name(&self) -> &'static str {
        "isMips64"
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
            self::get_target_triple(context).is_mips64_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsSystemZ {
    kind: BuiltinKind,
}

impl IsSystemZ {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsSystemZ {
    #[inline]
    fn name(&self) -> &'static str {
        "isSystemZ"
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
            self::get_target_triple(context).is_systemz_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsLoongarch64 {
    kind: BuiltinKind,
}

impl IsLoongarch64 {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsLoongarch64 {
    #[inline]
    fn name(&self) -> &'static str {
        "isLoongarch64"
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
            self::get_target_triple(context).is_loongarch64_arch(),
        ))
    }
}

#[derive(Debug)]
pub struct IsWasm {
    kind: BuiltinKind,
}

impl IsWasm {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsWasm {
    #[inline]
    fn name(&self) -> &'static str {
        "isWasm"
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
            self::get_target_triple(context).get_arch().contains("wasm"),
        ))
    }
}

#[derive(Debug)]
pub struct IsElf {
    kind: BuiltinKind,
}

impl IsElf {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsElf {
    #[inline]
    fn name(&self) -> &'static str {
        "isElf"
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
            self::get_target_triple(context).is_object_format_elf(),
        ))
    }
}

#[derive(Debug)]
pub struct IsMachO {
    kind: BuiltinKind,
}

impl IsMachO {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsMachO {
    #[inline]
    fn name(&self) -> &'static str {
        "isMachO"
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
            self::get_target_triple(context).is_object_format_mach_o(),
        ))
    }
}

#[derive(Debug)]
pub struct IsCoff {
    kind: BuiltinKind,
}

impl IsCoff {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsCoff {
    #[inline]
    fn name(&self) -> &'static str {
        "isCoff"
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
            self::get_target_triple(context).is_coff_object_format(),
        ))
    }
}

#[derive(Debug)]
pub struct HasPosixThreads {
    kind: BuiltinKind,
}

impl HasPosixThreads {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for HasPosixThreads {
    #[inline]
    fn name(&self) -> &'static str {
        "hasPosixThreads"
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
            self::get_target_triple(context).has_posix_thread_model(),
        ))
    }
}

#[derive(Debug)]
pub struct HasSysVABI {
    kind: BuiltinKind,
}

impl HasSysVABI {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for HasSysVABI {
    #[inline]
    fn name(&self) -> &'static str {
        "hasSysVABI"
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
            self::get_target_triple(context).has_sysv_abi(),
        ))
    }
}

#[derive(Debug)]
pub struct PointerWidth {
    kind: BuiltinKind,
}

impl PointerWidth {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for PointerWidth {
    #[inline]
    fn name(&self) -> &'static str {
        "pointerWidth"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::Integer(
            context.get_target_info().ptr_width() as u64
        ))
    }
}

#[derive(Debug)]
pub struct IsizeWidth {
    kind: BuiltinKind,
}

impl IsizeWidth {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsizeWidth {
    #[inline]
    fn name(&self) -> &'static str {
        "isizeWidth"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::Integer(
            context.get_target_info().isize_width() as u64,
        ))
    }
}

#[derive(Debug)]
pub struct UsizeWidth {
    kind: BuiltinKind,
}

impl UsizeWidth {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for UsizeWidth {
    #[inline]
    fn name(&self) -> &'static str {
        "usizeWidth"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::Integer(
            context.get_target_info().usize_width() as u64,
        ))
    }
}

#[derive(Debug)]
pub struct PointerAlign {
    kind: BuiltinKind,
}

impl PointerAlign {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for PointerAlign {
    #[inline]
    fn name(&self) -> &'static str {
        "pointerAlign"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        Ok(BuiltinValue::Integer(
            context.get_target_info().ptr_align() as u64
        ))
    }
}

#[derive(Debug)]
pub struct MaxAlignment {
    kind: BuiltinKind,
}

impl MaxAlignment {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for MaxAlignment {
    #[inline]
    fn name(&self) -> &'static str {
        "maxAlignment"
    }

    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let info: &thrustc_typesystem::type_layout::TargetInfo = context.get_target_info();

        let max: u32 = [
            info.bool_align(),
            info.i8_align(),
            info.i16_align(),
            info.i32_align(),
            info.i64_align(),
            info.i128_align(),
            info.f16_align(),
            info.f32_align(),
            info.f64_align(),
            info.f128_align(),
            info.isize_align(),
            info.usize_align(),
            info.ptr_align(),
        ]
        .into_iter()
        .max()
        .unwrap_or(0);

        Ok(BuiltinValue::Integer(max as u64))
    }
}

#[derive(Debug)]
pub struct TargetCPU {
    kind: BuiltinKind,
}

impl TargetCPU {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for TargetCPU {
    #[inline]
    fn name(&self) -> &'static str {
        "targetCPU"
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let llvm_backend = context.get_options().get_llvm_backend();
        let (cpu, _): (&str, &str) = llvm_backend.get_cross_target_cpu();

        Ok(BuiltinValue::CString(cpu.as_bytes().to_vec()))
    }
}

#[derive(Debug)]
pub struct TargetCpuFeatures {
    kind: BuiltinKind,
}

impl TargetCpuFeatures {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for TargetCpuFeatures {
    #[inline]
    fn name(&self) -> &'static str {
        "targetCpuFeatures"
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
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let llvm_backend = context.get_options().get_llvm_backend();
        let (_, features): (&str, &str) = llvm_backend.get_cross_target_cpu();

        Ok(BuiltinValue::CString(features.as_bytes().to_vec()))
    }
}

#[derive(Debug)]
pub struct HasFeature {
    kind: BuiltinKind,
}

impl HasFeature {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for HasFeature {
    #[inline]
    fn name(&self) -> &'static str {
        "hasFeature"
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
            vec![BuiltinParameter::Value(location::cstring_type())],
        )
    }

    fn evaluate(
        &self,
        args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let feature: String = match &args[0] {
            BuiltinArgument::Value {
                value: BuiltinValue::CString(bytes),
                ..
            } => String::from_utf8_lossy(bytes).to_string(),
            _ => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'hasFeature' compiler builtin expects a string argument.".into(),
                    "You should pass a feature name, like hasFeature(\"sse2\").".into(),
                    None,
                    context.get_call_span(),
                ));
            }
        };

        let llvm_backend = context.get_options().get_llvm_backend();
        let (_, features): (&str, &str) = llvm_backend.get_cross_target_cpu();

        let enabled: bool = features.split(',').any(|entry| {
            let entry: &str = entry.trim();
            entry == format!("+{}", feature) || entry == feature
        });

        Ok(BuiltinValue::Bool(enabled))
    }
}

fn get_target_triple<'a>(context: &'a mut BuiltinContext<'_>) -> &'a LLVMTargetTriple {
    context.get_target_info().get_triple()
}
