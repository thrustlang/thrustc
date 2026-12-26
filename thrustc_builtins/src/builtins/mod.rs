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

mod alignof;
mod compile_time;
mod compiler;
mod host;
mod layout;
mod location;
mod predicates;
mod sizeof;
mod strings;
mod target;
mod typeinfo;

use thrustc_code_location::Span;
use thrustc_typesystem::Type;
use thrustc_typesystem::type_metadata::ArrayTypeMetadata;

use crate::builtin_type::BuiltinTypeInfo;
use crate::registry::BuiltinRegistry;
use crate::traits::BuiltinKind;

pub fn register_default_builtins(registry: &mut BuiltinRegistry) {
    registry.register_function(alignof::AlignOf::new(BuiltinKind::Normal));
    registry.register_function(sizeof::SizeOf::new(BuiltinKind::Normal));
    registry.register_function(location::File::new(BuiltinKind::Normal));
    registry.register_function(location::FileLine::new(BuiltinKind::Normal));
    registry.register_function(location::CurrentFuncName::new(BuiltinKind::Normal));
    registry.register_function(location::CurrentCallLocation::new(BuiltinKind::Normal));
    registry.register_function(location::CurrentModulePath::new(BuiltinKind::Normal));
    registry.register_function(compile_time::StaticAssert::new(BuiltinKind::Deferred));
    registry.register_function(compile_time::CompileError::new(BuiltinKind::Deferred));
    registry.register_function(compile_time::CompileWarning::new(BuiltinKind::Deferred));

    registry.register_function(predicates::IsSigned::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsUnsigned::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsInteger::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsFloat::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsBool::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsChar::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsPointer::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsArray::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsFixedArray::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsStruct::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsVoid::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsConst::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsNumeric::new(BuiltinKind::Normal));
    registry.register_function(predicates::IsFunction::new(BuiltinKind::Normal));

    registry.register_function(layout::TypeWidth::new(BuiltinKind::Normal));
    registry.register_function(layout::FieldCount::new(BuiltinKind::Normal));

    registry.register_function(typeinfo::FixedArraySize::new(BuiltinKind::Normal));
    registry.register_function(typeinfo::IsSameType::new(BuiltinKind::Normal));
    registry.register_function(typeinfo::IsPtrLike::new(BuiltinKind::Normal));
    registry.register_function(typeinfo::IsFixedArrayOfSize::new(BuiltinKind::Normal));
    registry.register_function(typeinfo::TypeInfo::new(BuiltinKind::Normal));
    registry.register_function(typeinfo::IsStructTypeFromModule::new(BuiltinKind::Normal));

    registry.register_function(compiler::CompilerVersion::new(BuiltinKind::Normal));
    registry.register_function(compiler::IsArcSafetyActive::new(BuiltinKind::Normal));
    registry.register_function(compiler::IsDebugBuild::new(BuiltinKind::Normal));

    registry.register_function(strings::StringLength::new(BuiltinKind::Normal));

    registry.register_function(target::TargetOS::new(BuiltinKind::Normal));
    registry.register_function(target::TargetArch::new(BuiltinKind::Normal));
    registry.register_function(target::TargetVendor::new(BuiltinKind::Normal));
    registry.register_function(target::TargetAbi::new(BuiltinKind::Normal));
    registry.register_function(target::TargetTriple::new(BuiltinKind::Normal));
    registry.register_function(target::IsLinux::new(BuiltinKind::Normal));
    registry.register_function(target::IsWindows::new(BuiltinKind::Normal));
    registry.register_function(target::IsDarwin::new(BuiltinKind::Normal));
    registry.register_function(target::IsApple::new(BuiltinKind::Normal));
    registry.register_function(target::IsAix::new(BuiltinKind::Normal));
    registry.register_function(target::IsUnix::new(BuiltinKind::Normal));
    registry.register_function(target::IsBSD::new(BuiltinKind::Normal));
    registry.register_function(target::IsFreeBSD::new(BuiltinKind::Normal));
    registry.register_function(target::IsNetBSD::new(BuiltinKind::Normal));
    registry.register_function(target::IsOpenBSD::new(BuiltinKind::Normal));
    registry.register_function(target::IsAndroid::new(BuiltinKind::Normal));
    registry.register_function(target::IsIOS::new(BuiltinKind::Normal));
    registry.register_function(target::IsSolaris::new(BuiltinKind::Normal));
    registry.register_function(target::IsHaiku::new(BuiltinKind::Normal));
    registry.register_function(target::IsWasm32::new(BuiltinKind::Normal));
    registry.register_function(target::IsWasm64::new(BuiltinKind::Normal));
    registry.register_function(target::Is64Bit::new(BuiltinKind::Normal));
    registry.register_function(target::Is32Bit::new(BuiltinKind::Normal));
    registry.register_function(target::IsBigEndian::new(BuiltinKind::Normal));
    registry.register_function(target::IsLittleEndian::new(BuiltinKind::Normal));
    registry.register_function(target::IsX86::new(BuiltinKind::Normal));
    registry.register_function(target::IsX86_64::new(BuiltinKind::Normal));
    registry.register_function(target::IsArm::new(BuiltinKind::Normal));
    registry.register_function(target::IsAarch64::new(BuiltinKind::Normal));
    registry.register_function(target::IsRiscV64::new(BuiltinKind::Normal));
    registry.register_function(target::IsPPC::new(BuiltinKind::Normal));
    registry.register_function(target::IsPPC64::new(BuiltinKind::Normal));
    registry.register_function(target::IsMips64::new(BuiltinKind::Normal));
    registry.register_function(target::IsSystemZ::new(BuiltinKind::Normal));
    registry.register_function(target::IsLoongarch64::new(BuiltinKind::Normal));
    registry.register_function(target::IsWasm::new(BuiltinKind::Normal));
    registry.register_function(target::IsElf::new(BuiltinKind::Normal));
    registry.register_function(target::IsMachO::new(BuiltinKind::Normal));
    registry.register_function(target::IsCoff::new(BuiltinKind::Normal));
    registry.register_function(target::HasPosixThreads::new(BuiltinKind::Normal));
    registry.register_function(target::HasSysVABI::new(BuiltinKind::Normal));

    registry.register_function(target::PointerWidth::new(BuiltinKind::Normal));
    registry.register_function(target::IsizeWidth::new(BuiltinKind::Normal));
    registry.register_function(target::UsizeWidth::new(BuiltinKind::Normal));
    registry.register_function(target::PointerAlign::new(BuiltinKind::Normal));
    registry.register_function(target::MaxAlignment::new(BuiltinKind::Normal));
    registry.register_function(target::TargetCPU::new(BuiltinKind::Normal));
    registry.register_function(target::TargetCpuFeatures::new(BuiltinKind::Normal));
    registry.register_function(target::HasFeature::new(BuiltinKind::Normal));

    registry.register_function(host::HostOsName::new(BuiltinKind::Normal));
    registry.register_function(host::HostArch::new(BuiltinKind::Normal));
    registry.register_function(host::HostEndian::new(BuiltinKind::Normal));
    registry.register_function(host::CurrentTimestamp::new(BuiltinKind::Normal));
    registry.register_function(host::ProcessorCount::new(BuiltinKind::Normal));
    registry.register_function(host::HostName::new(BuiltinKind::Normal));

    registry.register_type(BuiltinTypeInfo::new(
        "CString",
        Type::Array {
            base_type: Type::Char {
                span: Span::nothing(),
            }
            .into(),
            infered_type: None,
            metadata: ArrayTypeMetadata::new(None, None),
            span: Span::nothing(),
        },
    ));
}
