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

#![allow(clippy::explicit_counter_loop)]
#![allow(clippy::too_many_arguments)]

use thrustc_ast::{
    Ast, NodeId,
    ast_metadata::{ConstantMetadata, FunctionParameterMetadata, StaticMetadata},
};
use thrustc_ast_modificators::{Modificators, traits::ModificatorsExtensions};
use thrustc_atomic_ordering::ThrustAtomicOrdering;
use thrustc_attributes::{ThrustAttribute, ThrustAttributes, traits::ThrustAttributesExtensions};
use thrustc_code_location::Span;
use thrustc_entities::parser_entities::{FunctionParameterNames, FunctionParametersTypes};
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_parser_external_table::ExternalParserSymbolTable;
use thrustc_parser_table::{GenericCustomType, GenericFunction, GenericStruct};
use thrustc_preprocessor::module::Module;
use thrustc_preprocessor::signatures::{Signature, Variant};
use thrustc_thread_mode::ThrustThreadMode;

use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{TypeCodeLocation, TypePointerExtensions, VoidTypeExtensions};
use thrustc_typesystem::type_metadata::StructTypeMetadata;

use crate::context::ImportContext;

// import "int.thrust" only { sum };
//                     ^^^^ this
pub fn synthesize_only_import<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    names: &[String],
    span: Span,
) -> Result<(), CompilationIssue> {
    let table: ExternalParserSymbolTable<'parser> =
        ExternalParserSymbolTable::new(ctx.get_modules());

    let Some(module) = table.resolve(access) else {
        return Ok(());
    };

    let origin_path: std::path::PathBuf = module.get_path().to_path_buf();

    for symbol in module.get_symbols() {
        if !names.contains(&symbol.get_name().to_string()) || !symbol.is_public() {
            continue;
        }

        match symbol.get_signature() {
            Signature::Function {
                kind,
                demangling_name,
                parameters,
                attributes,
                type_params,
                ..
            } => {
                if ctx.get_symbols().has_generic_function(symbol.get_name())
                    || ctx.get_symbols().has_function(symbol.get_name())
                {
                    self::check_only_import_collision(
                        ctx,
                        symbol.get_name(),
                        access,
                        &origin_path,
                        span,
                    )?;

                    continue;
                }

                if let Some(type_params) = type_params {
                    let return_type: Type = kind.clone();
                    let parameter_types: Vec<Type> =
                        parameters.iter().map(|(_, ty, _)| ty.clone()).collect();
                    let parameter_names: Vec<String> =
                        parameters.iter().map(|(name, ..)| name.clone()).collect();
                    let has_ignore: bool = attributes.has_ignore_attribute();

                    ctx.get_mut_symbols().new_generic_function(
                        symbol.get_name().to_string(),
                        GenericFunction::new(
                            symbol.get_name().to_string(),
                            type_params.clone(),
                            (parameter_types, parameter_names, return_type),
                            attributes.clone(),
                            false,
                            has_ignore,
                            span,
                        ),
                    );

                    ctx.get_mut_symbols().add_import_symbol_origin(
                        symbol.get_name().to_string(),
                        origin_path.clone(),
                    );

                    continue;
                }

                let return_type: Type = kind.clone();
                let parameter_types: Vec<Type> =
                    parameters.iter().map(|(_, ty, _)| ty.clone()).collect();
                let parameter_names: Vec<String> =
                    parameters.iter().map(|(name, ..)| name.clone()).collect();
                let has_ignore: bool = attributes.has_ignore_attribute();

                let _ = ctx.get_mut_symbols().new_function(
                    symbol.get_name().to_string(),
                    (
                        return_type.clone(),
                        FunctionParametersTypes(parameter_types.clone()),
                        FunctionParameterNames(parameter_names.clone()),
                        has_ignore,
                    ),
                );

                ctx.get_mut_symbols()
                    .add_import_symbol_origin(symbol.get_name().to_string(), origin_path.clone());

                self::add_function(
                    ctx,
                    symbol.get_name(),
                    symbol.get_name(),
                    return_type,
                    parameter_types,
                    parameter_names,
                    attributes.clone(),
                    demangling_name.clone(),
                    span,
                );
            }

            Signature::CompilerIntrinsic {
                kind,
                external_name,
                parameters,
                attributes,
                ..
            } => {
                if ctx.get_symbols().has_compiler_intrinsic(symbol.get_name())
                    || ctx.get_symbols().has_function(symbol.get_name())
                {
                    self::check_only_import_collision(
                        ctx,
                        symbol.get_name(),
                        access,
                        &origin_path,
                        span,
                    )?;
                    continue;
                }

                let parameter_types: Vec<Type> =
                    parameters.iter().map(|(_, ty, _)| ty.clone()).collect();

                let _ = ctx.get_mut_symbols().new_compiler_intrinsic(
                    symbol.get_name().to_string(),
                    (
                        kind.clone(),
                        thrustc_entities::parser_entities::IntrinsicParametersTypes(
                            parameter_types.clone(),
                        ),
                        attributes.has_ignore_attribute(),
                    ),
                );

                ctx.get_mut_symbols()
                    .add_import_symbol_origin(symbol.get_name().to_string(), origin_path.clone());

                self::add_compiler_intrinsic(
                    ctx,
                    symbol.get_name(),
                    external_name,
                    kind.clone(),
                    parameter_types,
                    attributes.clone(),
                    span,
                );
            }

            Signature::Constant {
                kind,
                attributes,
                modificators,
                value,
                ..
            } => {
                if ctx.get_symbols().has_global_constant(symbol.get_name()) {
                    self::check_only_import_collision(
                        ctx,
                        symbol.get_name(),
                        access,
                        &origin_path,
                        span,
                    )?;
                    continue;
                }

                let folded_value: Option<Ast> =
                    value.as_ref().map(|v| v.to_ast(kind.clone(), span));

                let _ = ctx.get_mut_symbols().new_global_constant(
                    symbol.get_name().to_string(),
                    (kind.clone(), attributes.clone(), folded_value.clone()),
                );

                ctx.get_mut_symbols()
                    .add_import_symbol_origin(symbol.get_name().to_string(), origin_path.clone());

                let Some(value_ast) = folded_value else {
                    return Err(CompilationIssue::Error(
                        CompilationIssueCode::E0028,
                        format!(
                            "'{}::{}' cannot be resolved to a compile-time value.",
                            access.join("::"),
                            symbol.get_name()
                        ),
                        "The referenced constant cannot be resolved to a compile-time value; it must be resolvable to a literal."
                            .into(),
                        None,
                        span,
                    ));
                };

                self::add_constant(
                    ctx,
                    symbol.get_name(),
                    kind.clone(),
                    &value_ast,
                    attributes,
                    modificators,
                    span,
                );
            }

            Signature::Static {
                kind,
                is_mutable,
                attributes,
                modificators,
                ..
            } => {
                if ctx.get_symbols().has_global_static(symbol.get_name()) {
                    self::check_only_import_collision(
                        ctx,
                        symbol.get_name(),
                        access,
                        &origin_path,
                        span,
                    )?;
                    continue;
                }

                let metadata: StaticMetadata =
                    self::build_static_metadata(*is_mutable, attributes, modificators);

                let _ = ctx.get_mut_symbols().new_global_static(
                    symbol.get_name().to_string(),
                    (kind.clone(), metadata, attributes.clone()),
                );

                ctx.get_mut_symbols()
                    .add_import_symbol_origin(symbol.get_name().to_string(), origin_path.clone());

                self::add_global(
                    ctx,
                    symbol.get_name(),
                    kind.clone(),
                    attributes,
                    *is_mutable,
                    modificators,
                    span,
                );
            }

            Signature::CustomType {
                kind,
                attributes,
                type_params,
                ..
            } => {
                if ctx.get_symbols().has_generic_custom_type(symbol.get_name())
                    || ctx.get_symbols().has_global_custom_type(symbol.get_name())
                {
                    self::check_only_import_collision(
                        ctx,
                        symbol.get_name(),
                        access,
                        &origin_path,
                        span,
                    )?;
                    continue;
                }

                if let Some(type_params) = type_params {
                    ctx.get_mut_symbols().new_generic_custom_type(
                        symbol.get_name().to_string(),
                        GenericCustomType::new(type_params.clone(), kind.clone()),
                    );

                    ctx.get_mut_symbols().add_import_symbol_origin(
                        symbol.get_name().to_string(),
                        origin_path.clone(),
                    );

                    continue;
                }

                let _ = ctx.get_mut_symbols().new_global_custom_type(
                    symbol.get_name().to_string(),
                    (kind.clone(), attributes.clone()),
                );

                ctx.get_mut_symbols()
                    .add_import_symbol_origin(symbol.get_name().to_string(), origin_path.clone());

                ctx.add_ast_node(Ast::CustomType {
                    name: symbol.get_name().to_string(),
                    kind: kind.clone(),
                    span,
                    id: NodeId::new(),
                });
            }

            Signature::Struct {
                kind,
                fields,
                type_params,
                attributes,
                ..
            } => {
                if ctx.get_symbols().has_generic_struct(symbol.get_name())
                    || ctx.get_symbols().has_global_struct(symbol.get_name())
                {
                    self::check_only_import_collision(
                        ctx,
                        symbol.get_name(),
                        access,
                        &origin_path,
                        span,
                    )?;
                    continue;
                }

                let metadata: StructTypeMetadata = match &kind {
                    Type::Struct { metadata, .. } => metadata.clone(),
                    _ => continue,
                };

                if let Some(type_params) = type_params {
                    let field_names: Vec<String> =
                        fields.iter().map(|(name, ..)| name.clone()).collect();
                    let field_types: Vec<Type> =
                        fields.iter().map(|(_, ty, ..)| ty.clone()).collect();

                    ctx.get_mut_symbols().new_generic_struct(
                        symbol.get_name().to_string(),
                        GenericStruct::new(
                            type_params.clone(),
                            field_names,
                            field_types,
                            metadata,
                            kind.get_code_location(),
                        ),
                    );

                    ctx.get_mut_symbols().add_import_symbol_origin(
                        symbol.get_name().to_string(),
                        origin_path.clone(),
                    );

                    continue;
                }

                let mut data: Vec<(String, Type, u32, Span)> = Vec::with_capacity(fields.len());
                let mut position: u32 = 0;

                for (field_name, field_type, ..) in fields.iter() {
                    data.push((field_name.clone(), field_type.clone(), position, span));

                    position = position.saturating_add(1);
                }

                let _ = ctx.get_mut_symbols().new_global_struct(
                    symbol.get_name().to_string(),
                    (
                        symbol.get_name().to_string(),
                        data.clone(),
                        attributes.clone(),
                        metadata.clone(),
                        span,
                    ),
                );

                ctx.get_mut_symbols()
                    .add_import_symbol_origin(symbol.get_name().to_string(), origin_path.clone());

                ctx.add_ast_node(Ast::Struct {
                    name: symbol.get_name().to_string(),
                    data: (symbol.get_name().to_string(), data, metadata, span),
                    kind: kind.clone(),
                    attributes: attributes.clone(),
                    span,
                    id: NodeId::new(),
                });
            }

            Signature::Enum {
                fields, attributes, ..
            } => {
                if ctx.get_symbols().has_global_enum(symbol.get_name()) {
                    self::check_only_import_collision(
                        ctx,
                        symbol.get_name(),
                        access,
                        &origin_path,
                        span,
                    )?;
                    continue;
                }

                let enum_name: String = symbol.get_name().to_string();

                let mut data: thrustc_ast::ast_logic_data::EnumData<'parser> =
                    Vec::with_capacity(fields.len());

                for (field_name, field_type, value, _field_span) in fields.iter() {
                    let Some(value) = value else {
                        return Err(CompilationIssue::Error(
                            CompilationIssueCode::E0028,
                            format!(
                                "Enum field '{}' cannot be resolved to a compile-time value.",
                                field_name
                            ),
                            "Enum fields imported from modules must be resolvable to literals."
                                .into(),
                            None,
                            span,
                        ));
                    };

                    data.push((
                        field_name.clone(),
                        field_type.clone(),
                        value.to_ast(field_type.clone(), span),
                    ));
                }

                let _ = ctx
                    .get_mut_symbols()
                    .new_global_enum(enum_name.clone(), (data.clone(), attributes.clone()));

                ctx.get_mut_symbols()
                    .add_import_symbol_origin(enum_name.clone(), origin_path.clone());

                ctx.add_ast_node(Ast::Enum {
                    name: enum_name,
                    data,
                    attributes: attributes.clone(),
                    kind: Type::Void { span },
                    span,
                    id: NodeId::new(),
                });
            }
        }
    }

    Ok(())
}

pub fn build_qualified_function<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    let Some(Signature::Function {
        kind,
        demangling_name,
        parameters,
        attributes,
        type_params,
        ..
    }) = self::resolve_signature(ctx, access, symbol, Variant::Function)
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a function with that name.".into(),
            None,
            span,
        ));
    };

    let return_type: Type = kind.clone();
    let parameter_types: Vec<Type> = parameters.iter().map(|(_, ty, _)| ty.clone()).collect();
    let parameter_names: Vec<String> = parameters.iter().map(|(name, ..)| name.clone()).collect();

    if type_params.is_some() {
        return Ok(qualified_symbol);
    }

    if self::has_any_existing_function(ctx, &qualified_symbol) {
        return Ok(qualified_symbol);
    }

    self::add_function(
        ctx,
        &qualified_symbol,
        symbol,
        return_type,
        parameter_types,
        parameter_names,
        attributes.clone(),
        demangling_name.clone(),
        span,
    );

    Ok(qualified_symbol)
}

pub fn build_qualified_compiler_intrinsic<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_compiler_intrinsic(&qualified_symbol) {
        return Ok(qualified_symbol);
    }

    let Some(signature) =
        self::resolve_signature(ctx, access, symbol, Variant::CompilerIntrinsic).cloned()
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a compiler intrinsic with that name.".into(),
            None,
            span,
        ));
    };

    let Signature::CompilerIntrinsic {
        kind,
        external_name,
        parameters,
        attributes,
        ..
    } = signature
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!(
                "'{}::{}' is not a compiler intrinsic.",
                access.join("::"),
                symbol
            ),
            "A compiler intrinsic was expected.".into(),
            None,
            span,
        ));
    };

    let parameter_types: Vec<Type> = parameters.iter().map(|(_, ty, _)| ty.clone()).collect();
    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    let _ = ctx.get_mut_symbols().new_compiler_intrinsic(
        qualified_symbol.clone(),
        (
            kind.clone(),
            thrustc_entities::parser_entities::IntrinsicParametersTypes(parameter_types.clone()),
            attributes.has_ignore_attribute(),
        ),
    );

    if let Some(path) = origin {
        ctx.get_mut_symbols()
            .add_import_symbol_origin(qualified_symbol.clone(), path);
    }

    self::add_compiler_intrinsic(
        ctx,
        &qualified_symbol,
        &external_name,
        kind,
        parameter_types,
        attributes,
        span,
    );

    Ok(qualified_symbol)
}

pub fn build_qualified_constant<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_global_constant(&qualified_symbol) {
        return Ok(qualified_symbol);
    }

    let Some(signature) = self::resolve_signature(ctx, access, symbol, Variant::Constant).cloned()
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a constant with that name.".into(),
            None,
            span,
        ));
    };

    let Signature::Constant {
        kind,
        attributes,
        modificators,
        value,
        ..
    } = signature
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' is not a constant.", access.join("::"), symbol),
            "A constant was expected.".into(),
            None,
            span,
        ));
    };

    let folded_value: Option<Ast> = value.as_ref().map(|value| value.to_ast(kind.clone(), span));

    let Some(value_ast) = folded_value.clone() else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!(
                "'{}::{}' cannot be resolved to a compile-time value.",
                access.join("::"),
                symbol
            ),
            "The referenced constant cannot be resolved to a compile-time value; it must be resolvable to a literal."
                .into(),
            None,
            span,
        ));
    };

    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    let _ = ctx.get_mut_symbols().new_global_constant(
        qualified_symbol.clone(),
        (kind.clone(), attributes.clone(), folded_value),
    );

    if let Some(path) = origin {
        ctx.get_mut_symbols()
            .add_import_symbol_origin(qualified_symbol.clone(), path);
    }

    self::add_constant(
        ctx,
        &qualified_symbol,
        kind,
        &value_ast,
        &attributes,
        &modificators,
        span,
    );

    Ok(qualified_symbol)
}

pub fn build_qualified_static<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_global_static(&qualified_symbol) {
        return Ok(qualified_symbol);
    }

    let Some(signature) = self::resolve_signature(ctx, access, symbol, Variant::Static).cloned()
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a static with that name.".into(),
            None,
            span,
        ));
    };

    let Signature::Static {
        kind,
        is_mutable,
        attributes,
        modificators,
        ..
    } = signature
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' is not a static.", access.join("::"), symbol),
            "A static was expected.".into(),
            None,
            span,
        ));
    };

    let metadata: StaticMetadata =
        self::build_static_metadata(is_mutable, &attributes, &modificators);
    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    let _ = ctx.get_mut_symbols().new_global_static(
        qualified_symbol.clone(),
        (kind.clone(), metadata, attributes.clone()),
    );

    if let Some(path) = origin {
        ctx.get_mut_symbols()
            .add_import_symbol_origin(qualified_symbol.clone(), path);
    }

    self::add_global(
        ctx,
        &qualified_symbol,
        kind,
        &attributes,
        is_mutable,
        &modificators,
        span,
    );

    Ok(qualified_symbol)
}

pub fn build_qualified_struct<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_global_struct(&qualified_symbol)
        || ctx.get_symbols().has_generic_struct(&qualified_symbol)
    {
        return Ok(qualified_symbol);
    }

    let Some(signature) = self::resolve_signature(ctx, access, symbol, Variant::Struct).cloned()
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a structure with that name.".into(),
            None,
            span,
        ));
    };

    let Signature::Struct {
        kind,
        fields,
        type_params,
        attributes,
        ..
    } = signature
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' is not a structure.", access.join("::"), symbol),
            "A structure was expected.".into(),
            None,
            span,
        ));
    };

    let metadata: StructTypeMetadata = match &kind {
        Type::Struct { metadata, .. } => metadata.clone(),
        _ => {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0028,
                format!("'{}::{}' is not a structure.", access.join("::"), symbol),
                "A structure was expected.".into(),
                None,
                span,
            ));
        }
    };

    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    if let Some(type_params) = type_params {
        ctx.get_mut_symbols().new_generic_struct(
            qualified_symbol.clone(),
            GenericStruct::new(
                type_params,
                fields.iter().map(|(name, ..)| name.clone()).collect(),
                fields.iter().map(|(_, ty, _)| ty.clone()).collect(),
                metadata.clone(),
                span,
            ),
        );

        if let Some(path) = origin {
            ctx.get_mut_symbols()
                .add_import_symbol_origin(qualified_symbol.clone(), path);
        }

        return Ok(qualified_symbol);
    }

    let mut data: Vec<(String, Type, u32, Span)> = Vec::with_capacity(fields.len());
    let mut position: u32 = 0;

    for (field_name, field_type, _field_span) in fields.iter() {
        data.push((field_name.clone(), field_type.clone(), position, span));

        position = position.saturating_add(1);
    }

    let _ = ctx.get_mut_symbols().new_global_struct(
        qualified_symbol.clone(),
        (
            qualified_symbol.clone(),
            data.clone(),
            attributes.clone(),
            metadata.clone(),
            span,
        ),
    );

    if let Some(path) = origin {
        ctx.get_mut_symbols()
            .add_import_symbol_origin(qualified_symbol.clone(), path);
    }

    ctx.add_ast_node(Ast::Struct {
        name: qualified_symbol.clone(),
        data: (qualified_symbol.clone(), data, metadata, span),
        kind,
        attributes: attributes.clone(),
        span,
        id: NodeId::new(),
    });

    Ok(qualified_symbol)
}

pub fn build_qualified_enum<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_global_enum(&qualified_symbol) {
        return Ok(qualified_symbol);
    }

    let Some(signature) = self::resolve_signature(ctx, access, symbol, Variant::Enum).cloned()
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export an enum with that name.".into(),
            None,
            span,
        ));
    };

    let Signature::Enum {
        fields, attributes, ..
    } = signature
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' is not an enum.", access.join("::"), symbol),
            "An enum was expected.".into(),
            None,
            span,
        ));
    };

    let mut data: thrustc_ast::ast_logic_data::EnumData<'parser> = Vec::with_capacity(fields.len());

    for (field_name, field_type, value, _field_span) in fields.iter() {
        let Some(value) = value else {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0028,
                format!(
                    "Enum field '{}' cannot be resolved to a compile-time value.",
                    field_name
                ),
                "Enum fields imported from modules must be resolvable to literals.".into(),
                None,
                span,
            ));
        };

        data.push((
            field_name.clone(),
            field_type.clone(),
            value.to_ast(field_type.clone(), span),
        ));
    }

    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    let _ = ctx
        .get_mut_symbols()
        .new_global_enum(qualified_symbol.clone(), (data.clone(), attributes.clone()));

    if let Some(path) = origin {
        ctx.get_mut_symbols()
            .add_import_symbol_origin(qualified_symbol.clone(), path);
    }

    ctx.add_ast_node(Ast::Enum {
        name: qualified_symbol.clone(),
        data,
        attributes,
        kind: Type::Void { span },
        span,
        id: NodeId::new(),
    });

    Ok(qualified_symbol)
}

pub fn build_qualified_custom_type<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_global_custom_type(&qualified_symbol)
        || ctx.get_symbols().has_generic_custom_type(&qualified_symbol)
    {
        return Ok(qualified_symbol);
    }

    let Some(signature) =
        self::resolve_signature(ctx, access, symbol, Variant::CustomType).cloned()
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a type with that name.".into(),
            None,
            span,
        ));
    };

    let Signature::CustomType {
        kind,
        attributes,
        type_params,
        ..
    } = signature
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' is not a type.", access.join("::"), symbol),
            "A type was expected.".into(),
            None,
            span,
        ));
    };

    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    if let Some(type_params) = type_params {
        ctx.get_mut_symbols().new_generic_custom_type(
            qualified_symbol.clone(),
            GenericCustomType::new(type_params, kind),
        );

        if let Some(path) = origin {
            ctx.get_mut_symbols()
                .add_import_symbol_origin(qualified_symbol.clone(), path);
        }

        return Ok(qualified_symbol);
    }

    let _ = ctx
        .get_mut_symbols()
        .new_global_custom_type(qualified_symbol.clone(), (kind.clone(), attributes.clone()));

    if let Some(path) = origin {
        ctx.get_mut_symbols()
            .add_import_symbol_origin(qualified_symbol.clone(), path);
    }

    ctx.add_ast_node(Ast::CustomType {
        name: qualified_symbol.clone(),
        kind,
        span,
        id: NodeId::new(),
    });

    Ok(qualified_symbol)
}

pub fn search_and_build_deallocator_for_type<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    kind: &Type,
    span: Span,
) -> Result<Option<(String, Vec<Type>)>, CompilationIssue> {
    let found: Option<(Vec<String>, &'parser str, Vec<Type>)> = {
        let mut found: Option<(Vec<String>, &'parser str, Vec<Type>)> = None;

        for module in ctx.get_modules() {
            let access: Vec<String> = if let Some(alias) = module.get_alias() {
                if alias.is_empty() {
                    vec![module.get_name().to_string()]
                } else {
                    alias.to_vec()
                }
            } else {
                vec![module.get_name().to_string()]
            };

            if let Some(candidate) = self::find_deallocator_function_in_module(module, access, kind)
            {
                found = Some(candidate);
                break;
            }
        }

        found
    };

    let Some((access, symbol, generic_args)) = found else {
        return Ok(None);
    };

    if generic_args
        .iter()
        .any(|argument| argument.contains_an_unresolved_type())
    {
        let deallocator_name: String = self::synthetize_generic_qualified_function_for_deallocator(
            ctx, &access, symbol, span,
        )?;

        return Ok(Some((deallocator_name, generic_args)));
    }

    let deallocator_name: String = if generic_args.is_empty() {
        self::build_qualified_function(ctx, &access, symbol, span)?
    } else {
        self::synthetize_specific_qualified_function_for_deallocator(
            ctx,
            &access,
            symbol,
            &generic_args,
            span,
        )?
    };

    Ok(Some((deallocator_name, Vec::new())))
}

fn synthetize_generic_qualified_function_for_deallocator<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = self::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_generic_function(&qualified_symbol) {
        return Ok(qualified_symbol);
    }

    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    let Some(Signature::Function {
        kind,
        parameters,
        attributes,
        type_params: Some(type_params),
        ..
    }) = self::resolve_signature(ctx, access, symbol, Variant::Function)
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a generic function with that name.".into(),
            None,
            span,
        ));
    };

    let parameter_types: Vec<Type> = parameters.iter().map(|(_, ty, _)| ty.clone()).collect();
    let parameter_names: Vec<String> = parameters.iter().map(|(name, ..)| name.clone()).collect();
    let has_ignore: bool = attributes.has_ignore_attribute();
    let generic_function: GenericFunction = GenericFunction::new(
        symbol.to_string(),
        type_params.clone(),
        (parameter_types, parameter_names, kind.clone()),
        attributes.clone(),
        false,
        has_ignore,
        span,
    );

    ctx.get_mut_symbols()
        .new_generic_function(qualified_symbol.clone(), generic_function);

    if let Some(origin) = origin {
        ctx.get_mut_symbols()
            .add_import_symbol_origin(qualified_symbol.clone(), origin);
    }

    Ok(qualified_symbol)
}

fn synthetize_specific_qualified_function_for_deallocator<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    access: &[String],
    symbol: &'parser str,
    generic_args: &[Type],
    span: Span,
) -> Result<String, CompilationIssue> {
    let origin: Option<std::path::PathBuf> = ExternalParserSymbolTable::new(ctx.get_modules())
        .resolve(access)
        .map(|module| module.get_path().to_path_buf());

    let Some(Signature::Function {
        kind,
        parameters,
        attributes,
        type_params: Some(type_params),
        ..
    }) = self::resolve_signature(ctx, access, symbol, Variant::Function)
    else {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0028,
            format!("'{}::{}' not found.", access.join("::"), symbol),
            "The module does not export a function with that name.".into(),
            None,
            span,
        ));
    };

    let mut env: thrustc_generics::TypeEnv =
        thrustc_generics::TypeEnv::with_capacity(type_params.len());

    for (parameter, argument) in type_params.iter().zip(generic_args.iter()) {
        env.insert(parameter.clone(), argument.clone());
    }

    let origin_key: Option<String> = origin
        .as_ref()
        .map(|path| path.to_string_lossy().to_string());
    let key: String = thrustc_generics::get_key(origin_key.as_deref(), symbol, &env);

    if !self::has_any_existing_function(ctx, &key) {
        let parameter_types: Vec<Type> = parameters
            .iter()
            .map(|(_, ty, _)| thrustc_generics::substitute(ty, &env))
            .collect();

        let parameter_names: Vec<String> =
            parameters.iter().map(|(name, ..)| name.clone()).collect();

        let return_type: Type = thrustc_generics::substitute(kind, &env);

        let concrete_demangling_name: String = origin
            .as_ref()
            .and_then(|path| path.file_stem())
            .map_or_else(
                || format!("{}.{key}", access.join("_")),
                |module| format!("{}.{}", module.to_string_lossy(), key),
            );

        self::add_function(
            ctx,
            &key,
            symbol,
            return_type,
            parameter_types,
            parameter_names,
            attributes.clone(),
            concrete_demangling_name,
            span,
        );
    }

    if let Some(origin) = origin {
        thrustc_generics::record_pending(origin, symbol.to_string(), env);
    }

    Ok(key)
}

fn find_deallocator_function_in_module<'parser>(
    module: &'parser Module,
    access: Vec<String>,
    kind: &Type,
) -> Option<(Vec<String>, &'parser str, Vec<Type>)> {
    fn deallocator_type_matches(declared: &Type, provided: &Type) -> bool {
        match (declared, provided) {
            (Type::Struct { name: left, .. }, Type::Struct { name: right, .. }) => left == right,
            (Type::Const(left, _), Type::Const(right, _)) => deallocator_type_matches(left, right),
            (
                Type::Ptr {
                    subtype: Some(left),
                    ..
                },
                Type::Ptr {
                    subtype: Some(right),
                    ..
                },
            ) => deallocator_type_matches(left, right),
            _ => true,
        }
    }

    for symbol in module.get_symbols() {
        if *symbol.get_variant() != Variant::Function {
            continue;
        }

        let Signature::Function {
            parameters,
            attributes,
            type_params,
            ..
        } = symbol.get_signature()
        else {
            continue;
        };

        if !attributes.has_deallocator_attribute() {
            continue;
        }

        if parameters.len() != 1 {
            continue;
        }

        let expected_arg: Type = Type::Ptr {
            subtype: Some(std::boxed::Box::new(kind.clone())),
            address_space: None,
            span: kind.get_code_location(),
        };

        if let Some(type_params) = type_params {
            let Type::Ptr {
                subtype: Some(subtype),
                ..
            } = &parameters[0].1
            else {
                continue;
            };

            if !deallocator_type_matches(subtype, kind) {
                continue;
            }

            let parameter_types: Vec<Type> =
                parameters.iter().map(|(_, ty, _)| ty.clone()).collect();
            let argument_types: Vec<Type> = vec![expected_arg];

            if let Ok(result) = thrustc_generics::solve_generic_call(
                type_params,
                &[],
                &parameter_types,
                &argument_types,
                &Type::Void {
                    span: kind.get_code_location(),
                },
                false,
                kind.get_code_location(),
            ) {
                let generic_args: Vec<Type> = type_params
                    .iter()
                    .filter_map(|parameter| result.get_env().get(parameter).cloned())
                    .collect();

                if generic_args.len() == type_params.len() {
                    return Some((access, symbol.get_name(), generic_args));
                }
            }

            continue;
        }

        let Type::Ptr {
            subtype: Some(subtype),
            ..
        } = &parameters[0].1
        else {
            continue;
        };

        if subtype.as_ref() == kind {
            return Some((access, symbol.get_name(), Vec::new()));
        }
    }

    for submodule in module.get_submodules() {
        let mut submodule_access: Vec<String> = access.clone();

        submodule_access.push(submodule.get_name().to_string());

        if let Some(candidate) =
            self::find_deallocator_function_in_module(submodule, submodule_access, kind)
        {
            return Some(candidate);
        }
    }

    None
}

pub fn resolve_qualified_generic<'parser>(
    ctx: &ImportContext<'parser, '_>,
    access: &[String],
    symbol: &str,
) -> Option<(thrustc_typesystem::Type, Option<Vec<String>>)> {
    if let Some(Signature::Struct {
        kind, type_params, ..
    }) = self::resolve_signature(ctx, access, symbol, Variant::Struct)
    {
        return Some((kind.clone(), type_params.clone()));
    }

    if let Some(Signature::CustomType {
        kind, type_params, ..
    }) = self::resolve_signature(ctx, access, symbol, Variant::CustomType)
    {
        return Some((kind.clone(), type_params.clone()));
    }

    None
}

pub fn add_function<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    symbol: &str,
    original_name: &str,
    return_type: thrustc_typesystem::Type,
    parameter_types: Vec<thrustc_typesystem::Type>,
    parameter_names: Vec<String>,
    mut attributes: ThrustAttributes,
    demangling_name: String,
    span: Span,
) {
    let mut parameters: Vec<Ast> = Vec::with_capacity(parameter_types.len());
    let mut position: u32 = 0;

    for (kind, name) in parameter_types.iter().zip(parameter_names.iter()) {
        parameters.push(Ast::FunctionParameter {
            name: name.clone(),
            ascii_name: name.clone(),
            kind: kind.clone(),
            position,
            metadata: FunctionParameterMetadata::new(kind.is_ptr_like_type()),
            span,
            id: NodeId::new(),
        });

        position += 1;
    }

    if !attributes.has_extern_attribute() {
        attributes.push(ThrustAttribute::Extern(demangling_name.clone(), span));
    }

    let declaration: Ast = Ast::Function {
        name: symbol.to_string(),
        ascii_name: symbol.to_string(),
        demangling_name,
        original_name: Some(original_name.to_string()),
        parameters,
        parameter_types,
        body: None,
        return_type,
        attributes,
        span,
        id: NodeId::new(),
    };

    ctx.add_ast_node(declaration);
}

pub fn add_compiler_intrinsic<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    symbol: &str,
    external_name: &str,
    return_type: thrustc_typesystem::Type,
    parameter_types: Vec<thrustc_typesystem::Type>,
    attributes: ThrustAttributes,
    span: Span,
) {
    let parameters: Vec<Ast> = parameter_types
        .iter()
        .map(|kind| Ast::CompilerIntrinsicParameter {
            kind: kind.clone(),
            span,
            id: NodeId::new(),
        })
        .collect();

    let declaration: Ast = Ast::CompilerIntrinsic {
        name: symbol.to_string(),
        external_name: external_name.to_string(),
        parameters,
        parameters_types: parameter_types,
        return_type,
        attributes,
        span,
        id: NodeId::new(),
    };

    ctx.add_ast_node(declaration);
}

pub fn add_global<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    symbol: &str,
    kind: thrustc_typesystem::Type,
    attributes: &ThrustAttributes,
    is_mutable: bool,
    modificators: &Modificators,
    span: Span,
) {
    let metadata: StaticMetadata =
        self::build_static_metadata(is_mutable, attributes, modificators);

    let declaration: Ast = Ast::Static {
        name: symbol.to_string(),
        ascii_name: symbol.to_string(),
        kind,
        value: None,
        attributes: attributes.clone(),
        modificators: modificators.clone(),
        metadata,
        span,
        id: NodeId::new(),
    };

    ctx.add_ast_node(declaration);
}

pub fn add_constant<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    symbol: &str,
    kind: thrustc_typesystem::Type,
    value: &Ast<'parser>,
    attributes: &ThrustAttributes,
    modificators: &Modificators,
    span: Span,
) {
    let thread_local: bool = modificators.has_lazythread_modificator();
    let is_volatile: bool = modificators.has_volatile_modificator();
    let atomic_ord: Option<ThrustAtomicOrdering> = modificators.get_atomic_ordering_modificator();

    let metadata: ConstantMetadata =
        ConstantMetadata::new(true, thread_local, is_volatile, atomic_ord);

    let private_attributes: ThrustAttributes = attributes
        .iter()
        .filter(|attribute| !attribute.is_public_attribute() && !attribute.is_extern_attribute())
        .cloned()
        .collect();

    let declaration: Ast = Ast::Const {
        name: symbol.to_string(),
        ascii_name: symbol.to_string(),
        kind,
        value: Box::new(value.clone()),
        attributes: private_attributes,
        modificators: modificators.clone(),
        metadata,
        span,
        id: NodeId::new(),
    };

    ctx.add_ast_node(declaration);
}

pub fn build_static_metadata(
    is_mutable: bool,
    attributes: &ThrustAttributes,
    modificators: &Modificators,
) -> StaticMetadata {
    let thread_local: bool = modificators.has_lazythread_modificator();
    let volatile: bool = modificators.has_volatile_modificator();
    let atomic_ord: Option<ThrustAtomicOrdering> = modificators.get_atomic_ordering_modificator();
    let thread_mode: Option<ThrustThreadMode> = modificators.get_thread_mode_modificator();
    let external: bool = attributes.has_extern_attribute();

    StaticMetadata::new(
        true,
        is_mutable,
        true,
        thread_local,
        volatile,
        external,
        atomic_ord,
        thread_mode,
    )
}

pub fn check_qualified_collision<'parser>(
    ctx: &ImportContext<'parser, '_>,
    symbol: &'parser str,
    access: &[String],
    origin: Option<&std::path::PathBuf>,
    span: Span,
) -> Result<(), CompilationIssue> {
    if let (Some(path), Some(imported)) = (origin, ctx.get_symbols().get_import_origin(symbol)) {
        if path != imported {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0043,
                format!(
                    "The symbol '{}' is exported by more than one imported module (e.g. '{}').",
                    symbol,
                    access.join("::")
                ),
                "Rename or disambiguate one of the imports to avoid an ambiguous name.".into(),
                None,
                span,
            ));
        }
    }

    Ok(())
}

pub fn check_only_import_collision<'parser>(
    ctx: &ImportContext<'parser, '_>,
    symbol: &'parser str,
    access: &[String],
    origin: &std::path::PathBuf,
    span: Span,
) -> Result<(), CompilationIssue> {
    match ctx.get_symbols().get_import_origin(symbol) {
        Some(imported) if imported == origin => Ok(()),
        _ => Err(CompilationIssue::Error(
            CompilationIssueCode::E0043,
            format!(
                "The symbol '{}' is exported by more than one imported module (e.g. '{}').",
                symbol,
                access.join("::")
            ),
            "Rename or disambiguate one of the imports to avoid an ambiguous name.".into(),
            None,
            span,
        )),
    }
}

pub fn generate_qualified_symbol_name(access: &[String], symbol: &str) -> String {
    let mut name: String = String::with_capacity(symbol.len() + 32);

    name.push_str("__qualified_");

    for part in access {
        for ch in part.chars() {
            if ch == '_' || ch.is_ascii_alphanumeric() {
                name.push(ch);
            } else {
                name.push('_');
            }
        }

        name.push('_');
    }

    name.push_str(symbol);

    name
}

#[inline]
pub fn has_any_existing_function<'parser>(ctx: &ImportContext<'parser, '_>, name: &str) -> bool {
    for node in ctx.get_ast() {
        let Ast::Function {
            name: function_name,
            ..
        } = node
        else {
            continue;
        };

        if function_name == name {
            return true;
        }
    }

    false
}

pub fn resolve_signature<'parser>(
    ctx: &ImportContext<'parser, '_>,
    access: &[String],
    symbol: &str,
    variant: Variant,
) -> Option<&'parser Signature> {
    let table: ExternalParserSymbolTable<'parser> =
        ExternalParserSymbolTable::new(ctx.get_modules());

    table.search_signature(access, symbol, variant)
}
