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
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeCodeLocation, TypePointerExtensions};

use crate::builtins::location::cstring_type;
use crate::context::BuiltinContext;
use crate::traits::BuiltinFunctionSignature;
use crate::traits::BuiltinKind;
use crate::traits::BuiltinParameter;
use crate::traits::CompileTimeBuiltinFunction;

use thrustc_compile_time::{BuiltinArgument, BuiltinValue};
use thrustc_typesystem::type_layout::TargetInfo;

#[derive(Debug)]
pub struct FixedArraySize {
    kind: BuiltinKind,
}

impl FixedArraySize {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for FixedArraySize {
    #[inline]
    fn name(&self) -> &'static str {
        "fixedArraySize"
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
            vec![BuiltinParameter::Type],
        )
    }

    fn evaluate(
        &self,
        args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let ty: &Type = match &args[0] {
            BuiltinArgument::Type { ty, .. } => ty,
            BuiltinArgument::Value { span, .. } => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'fixedArraySize' compiler builtin expects a type argument.".into(),
                    "You should pass a fixed array type, like fixedArraySize(array[u8; 4]).".into(),
                    None,
                    *span,
                ));
            }
        };

        let stripped: Type = ty.remove_all_constant_type();

        match stripped {
            Type::FixedArray { size, .. } => Ok(BuiltinValue::Integer(size as u64)),
            _ => Err(CompilationIssue::Error(
                CompilationIssueCode::E0019,
                "The 'fixedArraySize' compiler builtin expects a fixed array type.".into(),
                "You should pass a fixed array type, like fixedArraySize(array[u8; 4]).".into(),
                None,
                stripped.get_code_location(),
            )),
        }
    }
}

#[derive(Debug)]
pub struct IsSameType {
    kind: BuiltinKind,
}

impl IsSameType {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsSameType {
    #[inline]
    fn name(&self) -> &'static str {
        "isSameType"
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
            vec![BuiltinParameter::Type, BuiltinParameter::Type],
        )
    }

    fn evaluate(
        &self,
        args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let left: &Type = match &args[0] {
            BuiltinArgument::Type { ty, .. } => ty,
            BuiltinArgument::Value { span, .. } => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'isSameType' compiler builtin expects type arguments.".into(),
                    "You should pass two types, like isSameType(u32, s32).".into(),
                    None,
                    *span,
                ));
            }
        };

        let right: &Type = match &args[1] {
            BuiltinArgument::Type { ty, .. } => ty,
            BuiltinArgument::Value { span, .. } => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'isSameType' compiler builtin expects type arguments.".into(),
                    "You should pass two types, like isSameType(u32, s32).".into(),
                    None,
                    *span,
                ));
            }
        };

        Ok(BuiltinValue::Bool(
            left.remove_all_constant_type() == right.remove_all_constant_type(),
        ))
    }
}

#[derive(Debug)]
pub struct IsPtrLike {
    kind: BuiltinKind,
}

impl IsPtrLike {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsPtrLike {
    #[inline]
    fn name(&self) -> &'static str {
        "isPtrLike"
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
            vec![BuiltinParameter::Type],
        )
    }

    fn evaluate(
        &self,
        args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let ty: &Type = match &args[0] {
            BuiltinArgument::Type { ty, .. } => ty,
            BuiltinArgument::Value { span, .. } => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'isPtrLike' compiler builtin expects a type argument.".into(),
                    "You should pass a type, like isPtrLike(ptr[u32]).".into(),
                    None,
                    *span,
                ));
            }
        };

        Ok(BuiltinValue::Bool(
            ty.remove_all_constant_type().is_ptr_like_type(),
        ))
    }
}

#[derive(Debug)]
pub struct IsFixedArrayOfSize {
    kind: BuiltinKind,
}

impl IsFixedArrayOfSize {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl CompileTimeBuiltinFunction for IsFixedArrayOfSize {
    #[inline]
    fn name(&self) -> &'static str {
        "isFixedArrayOfSize"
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
            vec![
                BuiltinParameter::Type,
                BuiltinParameter::Value(Type::USize {
                    span: Span::nothing(),
                }),
            ],
        )
    }

    fn evaluate(
        &self,
        args: &[BuiltinArgument],
        _context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let ty: &Type = match &args[0] {
            BuiltinArgument::Type { ty, .. } => ty,
            BuiltinArgument::Value { span, .. } => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'isFixedArrayOfSize' compiler builtin expects a type argument.".into(),
                    "You should pass a type, like isFixedArrayOfSize(array[u8; 4], 4).".into(),
                    None,
                    *span,
                ));
            }
        };

        let size: u64 = match &args[1] {
            BuiltinArgument::Value {
                value: BuiltinValue::Integer(size),
                ..
            } => *size,
            _ => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'isFixedArrayOfSize' compiler builtin expects a constant size value."
                        .into(),
                    "You should pass a constant integer size, like isFixedArrayOfSize(array[u8; 4], 4)."
                        .into(),
                    None,
                    Span::nothing(),
                ));
            }
        };

        match ty.remove_all_constant_type() {
            Type::FixedArray { size: fixed, .. } => Ok(BuiltinValue::Bool(fixed as u64 == size)),
            _ => Ok(BuiltinValue::Bool(false)),
        }
    }
}

#[derive(Debug)]
pub struct TypeInfo {
    kind: BuiltinKind,
}

impl TypeInfo {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }
}

impl TypeInfo {
    fn write_std_collection_info(
        ty: &Type,
        context: &mut BuiltinContext<'_>,
        pretty: bool,
    ) -> Result<Option<String>, CompilationIssue> {
        let stripped: Type = ty.remove_all_constant_type();

        let Type::Struct {
            metadata, fields, ..
        } = &stripped
        else {
            return Ok(None);
        };

        let module_path: &str = metadata.get_origin().get_module_path();

        if module_path != "std::collections::tarray" && module_path != "std::collections::vector" {
            return Ok(None);
        }

        let Some(Type::Ptr {
            subtype: Some(element_type),
            ..
        }) = fields.first()
        else {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0019,
                "The standard collection must store its elements through a pointer.".into(),
                "The first field must be a pointer to the element type.".into(),
                None,
                stripped.get_code_location(),
            ));
        };

        let i8_width: u32 = context.get_target_info().i8_width();

        let structure_layout: either::Either<
            thrustc_typesystem::type_layout::TypeLayout,
            thrustc_typesystem::type_layout::StructTypeLayout,
        > = context.get_mut_target_info().get_type_layout(&stripped);

        let field_offsets: Vec<u32> = match structure_layout {
            either::Either::Right(layout) => layout.field_offsets.clone(),
            either::Either::Left(_) => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The standard collection does not have a structure layout.".into(),
                    "The standard collection must be a concrete struct.".into(),
                    None,
                    stripped.get_code_location(),
                ));
            }
        };

        let element_layout: either::Either<
            thrustc_typesystem::type_layout::TypeLayout,
            thrustc_typesystem::type_layout::StructTypeLayout,
        > = context.get_mut_target_info().get_type_layout(element_type);

        let (element_width, _) = match element_layout {
            either::Either::Left(layout) => (layout.width, layout.align),
            either::Either::Right(layout) => (layout.width, layout.align),
        };

        let data_offset: u32 = field_offsets.first().copied().unwrap_or(0) / i8_width;
        let length_offset: u32 = field_offsets.get(1).copied().unwrap_or(0) / i8_width;
        let element_size: u32 = element_width / i8_width;

        let mut element_script: String = String::new();

        self::write_type_info(
            element_type,
            context.get_mut_target_info(),
            0,
            0,
            pretty,
            &mut element_script,
        );

        Ok(Some(format!(
            "C|{}|{}|{}|{}|{}|{}",
            data_offset,
            length_offset,
            element_size,
            if pretty { 1 } else { 0 },
            element_script.len(),
            element_script
        )))
    }
}

impl CompileTimeBuiltinFunction for TypeInfo {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "typeInfo"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(
            cstring_type(),
            vec![
                BuiltinParameter::Type,
                BuiltinParameter::Value(Type::Bool {
                    span: Span::nothing(),
                }),
            ],
        )
    }

    fn evaluate(
        &self,
        args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let mut output: String = String::new();

        let ty: &Type = match &args[0] {
            BuiltinArgument::Type { ty, .. } => ty,
            BuiltinArgument::Value { span, .. } => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'typeInfo' compiler builtin expects a type argument.".into(),
                    "You should pass a type, like typeInfo(MyStruct, false).".into(),
                    None,
                    *span,
                ));
            }
        };

        let pretty: bool = match &args[1] {
            BuiltinArgument::Value {
                value: BuiltinValue::Bool(value),
                ..
            } => *value,
            _ => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'typeInfo' compiler builtin expects a constant boolean argument.".into(),
                    "You should pass true or false, like typeInfo(MyStruct, false).".into(),
                    None,
                    Span::nothing(),
                ));
            }
        };

        if let Some(collection_output) = Self::write_std_collection_info(ty, context, pretty)? {
            return Ok(BuiltinValue::CString(collection_output.into_bytes()));
        }

        self::write_type_info(ty, context.get_mut_target_info(), 0, 0, pretty, &mut output);

        Ok(BuiltinValue::CString(output.into_bytes()))
    }
}

#[derive(Debug)]
pub struct IsStructTypeFromModule {
    kind: BuiltinKind,
}

impl IsStructTypeFromModule {
    pub const fn new(kind: BuiltinKind) -> Self {
        Self { kind }
    }

    fn normalize_path(path: &str) -> String {
        let mut parts: Vec<&str> = Vec::new();
        let normalized_path: String = path.replace('\\', "/");

        for part in normalized_path.split('/') {
            if part.is_empty() || part == "." {
                continue;
            }

            if part == ".." {
                parts.pop();
                continue;
            }

            parts.push(part);
        }

        parts.join("/")
    }
}

impl CompileTimeBuiltinFunction for IsStructTypeFromModule {
    #[inline]
    fn kind(&self) -> BuiltinKind {
        self.kind
    }

    #[inline]
    fn name(&self) -> &'static str {
        "isStructTypeFromModule"
    }

    #[inline]
    fn signature(&self) -> BuiltinFunctionSignature {
        BuiltinFunctionSignature::new(
            Type::Bool {
                span: Span::nothing(),
            },
            vec![
                BuiltinParameter::Type,
                BuiltinParameter::Value(cstring_type()),
            ],
        )
    }

    fn evaluate(
        &self,
        args: &[BuiltinArgument],
        context: &mut BuiltinContext<'_>,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let ty: &Type = match &args[0] {
            BuiltinArgument::Type { ty, .. } => ty,
            BuiltinArgument::Value { span, .. } => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'isStructTypeFromModule' compiler builtin expects a type argument."
                        .into(),
                    "You should pass a struct type, like isStructTypeFromModule(MyStruct, \"std::collections::tarray\")."
                        .into(),
                    None,
                    *span,
                ));
            }
        };

        let path_bytes: &[u8] = match &args[1] {
            BuiltinArgument::Value {
                value: BuiltinValue::CString(bytes),
                ..
            } => bytes,
            _ => {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The 'isStructTypeFromModule' compiler builtin expects a constant path.".into(),
                    "You should pass a constant string path, like \"std::collections::tarray\"."
                        .into(),
                    None,
                    Span::nothing(),
                ));
            }
        };

        let stripped: Type = ty.remove_all_constant_type();

        let Type::Struct { metadata, .. } = stripped else {
            return Ok(BuiltinValue::Bool(false));
        };

        let origin: &thrustc_typesystem::type_metadata::StructTypeOrigin = metadata.get_origin();
        let requested_path: String = String::from_utf8_lossy(path_bytes).trim().to_string();

        if requested_path.contains("::") {
            return Ok(BuiltinValue::Bool(
                !origin.get_module_path().is_empty() && origin.get_module_path() == requested_path,
            ));
        }

        let normalized_requested_path: String = requested_path.replace('\\', "/");

        if normalized_requested_path.starts_with("std/") {
            return Ok(BuiltinValue::Bool(
                !origin.get_source_path().is_empty()
                    && origin.get_source_path() == Self::normalize_path(&normalized_requested_path),
            ));
        }

        let current_file: &std::path::Path = context.get_file().get_path();

        let current_dir: &std::path::Path = current_file
            .parent()
            .unwrap_or_else(|| std::path::Path::new(""));

        let candidate_path: std::path::PathBuf = current_dir.join(&normalized_requested_path);

        let resolved_path: std::path::PathBuf =
            candidate_path.canonicalize().unwrap_or(candidate_path);

        let resolved_source_path: String = resolved_path.to_string_lossy().replace('\\', "/");

        Ok(BuiltinValue::Bool(
            !origin.get_source_path().is_empty()
                && origin.get_source_path() == resolved_source_path,
        ))
    }
}

fn write_type_info(
    ty: &Type,
    target_info: &mut TargetInfo,
    base_offset: usize,
    indent: usize,
    pretty: bool,
    output: &mut String,
) {
    let ty: Type = ty.remove_all_constant_type();
    let i8_width: u32 = target_info.i8_width();
    let ptr_size: usize = (target_info.ptr_width() / i8_width) as usize;

    match &ty {
        Type::Bool { .. } => self::write_value(output, 'b', 1, base_offset),
        Type::Char { .. } => self::write_value(output, 'c', 1, base_offset),
        Type::S8 { .. } => self::write_value(output, 'i', 1, base_offset),
        Type::S16 { .. } => self::write_value(output, 'i', 2, base_offset),
        Type::S32 { .. } => self::write_value(output, 'i', 4, base_offset),
        Type::S64 { .. } => self::write_value(output, 'i', 8, base_offset),
        Type::SSize { .. } => self::write_value(output, 'i', ptr_size, base_offset),
        Type::U8 { .. } => self::write_value(output, 'u', 1, base_offset),
        Type::U16 { .. } => self::write_value(output, 'u', 2, base_offset),
        Type::U32 { .. } => self::write_value(output, 'u', 4, base_offset),
        Type::U64 { .. } => self::write_value(output, 'u', 8, base_offset),
        Type::U128 { .. } => self::write_value(output, 'u', 16, base_offset),
        Type::USize { .. } => self::write_value(output, 'u', ptr_size, base_offset),
        Type::F32 { .. } => self::write_value(output, 'f', 4, base_offset),
        Type::F64 { .. } => self::write_value(output, 'f', 8, base_offset),
        Type::Ptr { .. } => self::write_value(output, 'p', ptr_size, base_offset),
        Type::Array { base_type, .. } => {
            if matches!(base_type.as_ref(), Type::Char { .. }) {
                self::write_value(output, 's', ptr_size, base_offset);
            } else {
                self::write_value(output, 'p', ptr_size, base_offset);
            }
        }
        Type::FixedArray {
            base_type, size, ..
        } => {
            let element_layout: either::Either<
                thrustc_typesystem::type_layout::TypeLayout,
                thrustc_typesystem::type_layout::StructTypeLayout,
            > = target_info.get_type_layout(base_type);

            let (element_width, _) = match element_layout {
                either::Either::Left(layout) => (layout.width, layout.align),
                either::Either::Right(layout) => (layout.width, layout.align),
            };

            let element_size: usize = (element_width / i8_width) as usize;

            if pretty {
                self::write_literal(output, "[\n");
            } else {
                self::write_literal(output, "[");
            }

            let mut index: usize = 0;

            while index < *size as usize {
                if pretty {
                    self::write_indent(output, indent + 4);
                }

                self::write_type_info(
                    base_type,
                    target_info,
                    base_offset + element_size * index,
                    indent + 4,
                    pretty,
                    output,
                );

                if index + 1 < *size as usize {
                    self::write_literal(output, ",");
                }

                if pretty {
                    self::write_literal(output, "\n");
                } else if index + 1 < *size as usize {
                    self::write_literal(output, " ");
                }

                index += 1;
            }

            if pretty {
                self::write_indent(output, indent);
            }

            self::write_literal(output, "]");
        }
        Type::Struct {
            name,
            fields,
            field_names,
            ..
        } => {
            if name == "TString" {
                self::write_value(output, 't', 0, base_offset);
                return;
            }

            let layout: either::Either<
                thrustc_typesystem::type_layout::TypeLayout,
                thrustc_typesystem::type_layout::StructTypeLayout,
            > = target_info.get_type_layout(&ty);

            let field_offsets: Vec<u32> = match &layout {
                either::Either::Left(_) => Vec::new(),
                either::Either::Right(struct_layout) => struct_layout.field_offsets.clone(),
            };

            self::write_literal(output, name);

            if pretty {
                self::write_literal(output, " {\n");
            } else {
                self::write_literal(output, " { ");
            }

            let mut index: usize = 0;

            while index < fields.len() {
                let field_name: &str = field_names
                    .get(index)
                    .map_or("field", |value| value.as_str());

                let offset_bits: u32 = field_offsets.get(index).copied().unwrap_or(0);
                let offset_bytes: usize = (offset_bits / i8_width) as usize;

                if pretty {
                    self::write_indent(output, indent + 4);
                }

                self::write_literal(output, field_name);
                self::write_literal(output, ": ");

                self::write_type_info(
                    &fields[index],
                    target_info,
                    base_offset + offset_bytes,
                    indent + 4,
                    pretty,
                    output,
                );

                if index + 1 < fields.len() {
                    self::write_literal(output, ",");
                }

                if pretty {
                    self::write_literal(output, "\n");
                } else if index + 1 < fields.len() {
                    self::write_literal(output, " ");
                }

                index += 1;
            }

            if pretty {
                self::write_indent(output, indent);
                self::write_literal(output, "}");
            } else {
                self::write_literal(output, " }");
            }
        }
        Type::NativeVector { .. } => {
            self::write_literal(output, "<NativeVector>");
        }
        Type::F128 { .. } | Type::FX8680 { .. } | Type::FPPC128 { .. } => {
            self::write_literal(output, "<extended-float>");
        }
        Type::Fn { .. } => self::write_literal(output, "<fn>"),
        Type::Void { .. } => self::write_literal(output, "void"),
        Type::Unresolved { hint, .. } => self::write_literal(output, hint),
        Type::Const(..) => self::write_literal(output, "<const>"),
    }
}

fn write_indent(output: &mut String, indent: usize) {
    output.push_str("l|");

    let mut index: usize = 0;

    while index < indent {
        output.push(' ');
        index += 1;
    }

    output.push('|');
}

fn write_value(output: &mut String, kind: char, size: usize, offset: usize) {
    output.push_str("v|");
    output.push(kind);
    output.push('|');
    output.push_str(&size.to_string());
    output.push('|');
    output.push_str(&offset.to_string());
    output.push('|');
}

fn write_literal(output: &mut String, text: &str) {
    output.push_str("l|");
    output.push_str(text);
    output.push('|');
}
