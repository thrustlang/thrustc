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

use thrustc_ast::Ast;
use thrustc_attributes::{ThrustAttributes, traits::ThrustAttributesExtensions};
use thrustc_code_location::Span;
use thrustc_compile_time::BuiltinValue;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};

use thrustc_token::{Token, traits::TokenExtensions};
use thrustc_token_type::TokenType;
use thrustc_token_type::traits::TokenTypeExtensions;
use thrustc_typesystem::{
    Type,
    traits::ConstantTypeExtensions,
    type_metadata::{ArrayTypeMetadata, FixedArrayTypeMetadata},
    type_modificators::{
        FunctionReferenceTypeModificator, GCCFunctionReferenceTypeModificator,
        LLVMFunctionReferenceTypeModificator,
    },
};

use crate::{
    module::Module,
    registry,
    shared::type_context::TypeParseContext,
    signatures::{Signature, Variant},
};

pub fn build_type(ctx: &mut dyn TypeParseContext) -> Result<Type, ()> {
    ctx.enter_type()?;

    let ty: Result<Type, ()> = self::build_type_inner(ctx);

    ctx.leave_type();

    ty
}

fn build_type_inner(ctx: &mut dyn TypeParseContext) -> Result<Type, ()> {
    match ctx.peek().kind {
        tk_kind if tk_kind.is_type() => {
            let tk: &Token = ctx.advance()?;
            let span: Span = tk.get_code_location();

            match tk_kind {
                _ if tk_kind.is_array() => self::parse_array_type(ctx, span),
                _ if tk_kind.is_native_vector() => self::parse_native_vector_type(ctx, span),
                _ if tk_kind.is_const() => self::parse_constant_type(ctx, span),
                _ if tk_kind.is_fn_ref() => self::parse_anonymous_function_type(ctx, span),

                _ => match tk_kind {
                    ty if ty.is_ptr() && ctx.check(TokenType::LBracket) => {
                        let ptr_type: Type = Type::Ptr {
                            subtype: None,
                            address_space: None,
                            span,
                        };

                        self::parse_pointer_type(ctx, ptr_type, span)
                    }

                    TokenType::Char => Ok(Type::Char { span }),
                    TokenType::S8 => Ok(Type::S8 { span }),
                    TokenType::S16 => Ok(Type::S16 { span }),
                    TokenType::S32 => Ok(Type::S32 { span }),
                    TokenType::S64 => Ok(Type::S64 { span }),
                    TokenType::Ssize => Ok(Type::SSize { span }),

                    TokenType::U8 => Ok(Type::U8 { span }),
                    TokenType::U16 => Ok(Type::U16 { span }),
                    TokenType::U32 => Ok(Type::U32 { span }),
                    TokenType::U64 => Ok(Type::U64 { span }),
                    TokenType::U128 => Ok(Type::U128 { span }),
                    TokenType::Usize => Ok(Type::USize { span }),

                    TokenType::Bool => Ok(Type::Bool { span }),

                    TokenType::F32 => Ok(Type::F32 { span }),
                    TokenType::F64 => Ok(Type::F64 { span }),
                    TokenType::F128 => Ok(Type::F128 { span }),

                    TokenType::FX8680 => Ok(Type::FX8680 { span }),
                    TokenType::FPPC128 => Ok(Type::FPPC128 { span }),

                    TokenType::Ptr => Ok(Type::Ptr {
                        subtype: None,
                        address_space: None,
                        span,
                    }),
                    TokenType::Void => Ok(Type::Void { span }),

                    _ => Err(()),
                },
            }
        }

        TokenType::Identifier => {
            let identifier_tk: &Token = ctx.advance()?;

            let name: String = identifier_tk.get_lexeme().to_string();
            let span: Span = identifier_tk.get_code_location();

            if ctx.check(TokenType::ColonColon) {
                let mut access: Vec<String> = vec![name];
                let mut symbol_span: Span;

                loop {
                    ctx.consume(TokenType::ColonColon)?;

                    let part_tk: &Token = ctx.consume(TokenType::Identifier)?;
                    let part: String = part_tk.get_lexeme().to_string();

                    symbol_span = part_tk.get_code_location();

                    access.push(part);

                    if !ctx.check(TokenType::ColonColon) {
                        break;
                    }
                }

                return self::resolve_qualified_type(ctx, &access, symbol_span);
            }

            if let Some(parameter_span) = ctx.resolve_type_parameter(&name) {
                return Ok(Type::Unresolved {
                    hint: name,
                    span: parameter_span,
                });
            }

            if ctx.check(TokenType::LBracket) {
                if let Some((type_params, base)) = ctx.resolve_named_generic(&name) {
                    return self::parse_generic_type_instantiation(ctx, &type_params, base, span);
                }
            }

            if let Some(ty) = ctx.resolve_named_type(&name) {
                return Ok(ty);
            }

            Err(())
        }

        _ => Err(()),
    }
}

fn resolve_qualified_type(
    ctx: &mut dyn TypeParseContext,
    access: &[String],
    span: Span,
) -> Result<Type, ()> {
    let type_name: &String = access.last().ok_or(())?;
    let module_access: &[String] = &access[..access.len().saturating_sub(1)];

    if let Some(module) = ctx.resolve_module(module_access).cloned() {
        if let Ok(resolved) = self::resolve_type_from_module(ctx, &module, type_name, span) {
            return Ok(resolved);
        }
    }

    let registry: std::sync::Arc<std::sync::RwLock<registry::ModuleRegistry>> = ctx.get_registry();
    let registry: std::sync::RwLockReadGuard<'_, registry::ModuleRegistry> = registry.read().unwrap();

    let module: std::sync::Arc<Module> = registry.resolve(module_access).ok_or(())?;

    self::resolve_type_from_module(ctx, &module, type_name, span)
}

fn resolve_type_from_module(
    ctx: &mut dyn TypeParseContext,
    module: &Module,
    type_name: &str,
    span: Span,
) -> Result<Type, ()> {
    if let Some(symbol) = module.search_symbol(type_name.to_string(), Variant::CustomType) {
        if let Signature::CustomType {
            kind, type_params, ..
        } = symbol.get_signature()
        {
            let kind: Type = kind.clone();
            let type_params: Option<Vec<String>> = type_params.clone();

            return self::finish_resolved_type(ctx, type_params.as_deref(), kind, span);
        }
    }

    if let Some(symbol) = module.search_symbol(type_name.to_string(), Variant::Struct) {
        if let Signature::Struct {
            kind, type_params, ..
        } = symbol.get_signature()
        {
            let kind: Type = kind.clone();
            let type_params: Option<Vec<String>> = type_params.clone();

            return self::finish_resolved_type(ctx, type_params.as_deref(), kind, span);
        }
    }

    Err(())
}

fn finish_resolved_type(
    ctx: &mut dyn TypeParseContext,
    type_params: Option<&[String]>,
    base: Type,
    span: Span,
) -> Result<Type, ()> {
    if let Some(type_params) = type_params {
        if ctx.check(TokenType::LBracket) {
            return self::parse_generic_type_instantiation(ctx, type_params, base, span);
        }
    }

    Ok(base)
}

fn parse_generic_type_instantiation(
    ctx: &mut dyn TypeParseContext,
    type_params: &[String],
    base: Type,
    span: Span,
) -> Result<Type, ()> {
    ctx.consume(TokenType::LBracket)?;

    let mut type_args: Vec<Type> = Vec::with_capacity(type_params.len());

    loop {
        if ctx.check(TokenType::RBracket) {
            break;
        }

        let argument_type: Type = self::build_type(ctx)?;

        type_args.push(argument_type);

        if ctx.check(TokenType::RBracket) {
            break;
        }

        ctx.consume(TokenType::Comma)?;
    }

    ctx.consume(TokenType::RBracket)?;

    if type_args.len() != type_params.len() {
        ctx.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0001,
            "The generic type does not receive that many type arguments.".into(),
            "You should provide one type per generic parameter.".into(),
            None,
            span,
        ));

        return Err(());
    }

    let env: thrustc_generics::TypeEnv = type_params
        .iter()
        .zip(type_args)
        .map(|(parameter, argument)| (parameter.clone(), argument))
        .collect();

    Ok(thrustc_generics::substitute(&base, &env))
}

fn parse_anonymous_function_type(ctx: &mut dyn TypeParseContext, span: Span) -> Result<Type, ()> {
    ctx.consume(TokenType::LBracket)?;

    let mut parameter_types: Vec<Type> = Vec::with_capacity(10);

    loop {
        if ctx.check(TokenType::RBracket) {
            break;
        }

        let param_type: Type = self::build_type(ctx)?;

        parameter_types.push(param_type);

        if ctx.check(TokenType::RBracket) {
            break;
        }

        ctx.consume(TokenType::Comma)?;
    }

    ctx.consume(TokenType::RBracket)?;

    let attributes: ThrustAttributes = ctx.parse_attributes(&[TokenType::Arrow])?;
    let has_ignore: bool = attributes.has_ignore_attribute();

    ctx.consume(TokenType::Arrow)?;

    let return_type: Type = self::build_type(ctx)?;

    let function_ty: Type = Type::Fn {
        return_type: return_type.into(),
        parameter_types,
        modificator: FunctionReferenceTypeModificator::new(
            LLVMFunctionReferenceTypeModificator::new(has_ignore),
            GCCFunctionReferenceTypeModificator::default(),
        ),
        span,
    };

    Ok(function_ty)
}

fn parse_constant_type(ctx: &mut dyn TypeParseContext, span: Span) -> Result<Type, ()> {
    let inner_type: Type = self::build_type(ctx)?;

    Ok(Type::Const(inner_type.into(), span))
}

fn parse_array_type(ctx: &mut dyn TypeParseContext, span: Span) -> Result<Type, ()> {
    ctx.consume(TokenType::LBracket)?;

    let array_type: Type = self::build_type(ctx)?;

    let mut address_space: Option<u16> = None;

    if ctx.check(TokenType::SemiColon) {
        ctx.consume(TokenType::SemiColon)?;

        let size: Ast = ctx.parse_constant_expr()?;

        let size: u64 = match thrustc_compile_time::fold(&size) {
            Some(BuiltinValue::Integer(value)) => value,
            _ => {
                ctx.add_error(CompilationIssue::Error(
                    CompilationIssueCode::E0001,
                    "Expected constant integer value as a size indicator.".into(),
                    "You should pass a constant integer expression.".into(),
                    None,
                    span,
                ));

                0
            }
        };

        let array_size: Result<u32, std::num::TryFromIntError> = u32::try_from(size);

        if array_size.is_err() {
            return Err(());
        }

        if ctx.check(TokenType::Comma) {
            ctx.consume(TokenType::Comma)?;

            address_space = self::parse_memory_address(ctx, span)?;
        }

        ctx.consume(TokenType::RBracket)?;

        return Ok(Type::FixedArray {
            base_type: array_type.into(),
            size: array_size.unwrap_or_default(),
            metadata: FixedArrayTypeMetadata::new(address_space),
            span,
        });
    }

    if ctx.check(TokenType::Comma) {
        ctx.consume(TokenType::Comma)?;

        address_space = self::parse_memory_address(ctx, span)?;
    }

    ctx.consume(TokenType::RBracket)?;

    let array_ty: Type = Type::Array {
        base_type: array_type.into(),
        infered_type: None,
        metadata: ArrayTypeMetadata::new(None, address_space),
        span,
    };

    Ok(array_ty)
}

fn parse_native_vector_type(ctx: &mut dyn TypeParseContext, span: Span) -> Result<Type, ()> {
    ctx.consume(TokenType::LBracket)?;

    let element_type: Type = self::build_type(ctx)?;

    let non_constant_element_type: Type = element_type.remove_all_constant_type();

    if matches!(non_constant_element_type, Type::NativeVector { .. }) {
        ctx.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0019,
            "Nested native vectors are not supported.".into(),
            "You should use an array/fixed array of NativeVector values, or a NativeVector of pointers.".into(),
            None,
            span,
        ));

        return Err(());
    }

    ctx.consume(TokenType::SemiColon)?;

    let element_count_expr: Ast = ctx.parse_constant_expr()?;

    let element_count: u64 = match thrustc_compile_time::fold(&element_count_expr) {
        Some(BuiltinValue::Integer(value)) => value,
        _ => {
            ctx.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                "Expected constant integer value as native vector element count.".into(),
                "You should pass a constant integer expression.".into(),
                None,
                span,
            ));

            0
        }
    };

    ctx.consume(TokenType::RBracket)?;

    if element_count == 0 {
        ctx.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0001,
            "Native vector element count must be greater than zero.".into(),
            "You should pass a positive integer value.".into(),
            None,
            span,
        ));

        return Err(());
    }

    let element_count: u32 = u32::try_from(element_count).map_err(|_| ())?;

    Ok(Type::NativeVector {
        element_type: element_type.into(),
        element_count,
        span,
    })
}

fn parse_pointer_type(
    ctx: &mut dyn TypeParseContext,
    mut before_type: Type,
    span: Span,
) -> Result<Type, ()> {
    ctx.consume(TokenType::LBracket)?;

    if let Type::Ptr { .. } = &mut before_type {
        let mut inner_type: Type = self::build_type(ctx)?;

        while ctx.check(TokenType::LBracket) {
            inner_type = self::parse_pointer_type(ctx, inner_type, span)?;
        }

        let mut address_space: Option<u16> = None;

        if ctx.check(TokenType::Comma) {
            ctx.consume(TokenType::Comma)?;

            address_space = self::parse_memory_address(ctx, span)?;
        }

        ctx.consume(TokenType::RBracket)?;

        let ptr_type: Type = Type::Ptr {
            subtype: Some(inner_type.into()),
            address_space,
            span,
        };

        Ok(ptr_type)
    } else {
        Err(())
    }
}

fn parse_memory_address(ctx: &mut dyn TypeParseContext, span: Span) -> Result<Option<u16>, ()> {
    let memory_address_expr: Ast<'_> = ctx.parse_constant_expr()?;

    let unprocessed: u64 = match thrustc_compile_time::fold(&memory_address_expr) {
        Some(BuiltinValue::Integer(value)) => value,
        _ => {
            ctx.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                "Expected constant integer value as a memory address.".into(),
                "You should pass a constant integer expression.".into(),
                None,
                span,
            ));

            0
        }
    };

    let value: Result<u16, std::num::TryFromIntError> = u16::try_from(unprocessed);

    if value.is_err() {
        ctx.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0001,
            "Expected constant integer value as a memory address.".into(),
            "You should pass a constant integer expression.".into(),
            None,
            span,
        ));
    }

    Ok(Some(value.unwrap_or_default()))
}
