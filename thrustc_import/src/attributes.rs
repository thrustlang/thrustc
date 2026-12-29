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

use thrustc_attributes::traits::ThrustAttributesExtensions;
use thrustc_code_location::Span;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_options::CompilerOptions;
use thrustc_parser_external_table::ExternalParserSymbolTable;
use thrustc_parser_table::GenericFunction;
use thrustc_preprocessor::module::Module;
use thrustc_preprocessor::signatures::{Signature, Variant};
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{
    ConstantTypeExtensions, TypeCodeLocation, TypeStructExtensions, VoidTypeExtensions,
};

use crate::context::ImportContext;
use crate::synthesis;

pub fn search_and_build_deallocator_for_type<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    kind: &Type,
    span: Span,
    options: &CompilerOptions,
) -> Result<Option<(String, Vec<Type>)>, CompilationIssue> {
    let found: Option<(Vec<String>, String, Vec<Type>, Module)> = {
        let mut found: Option<(Vec<String>, String, Vec<Type>, Module)> = None;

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

            if let Some((candidate_access, candidate_symbol, candidate_args)) =
                self::find_deallocator_function_in_module(module, access, kind)
            {
                found = Some((
                    candidate_access,
                    candidate_symbol,
                    candidate_args,
                    module.clone(),
                ));
                break;
            }
        }

        if found.is_none() && options.is_arc_memory_safety_enabled() {
            let stripped: Type = kind.remove_all_constant_type();

            if let Some(origin) = stripped.get_struct_origin() {
                let module_path: &str = origin.get_module_path();

                if module_path.starts_with("std::") {
                    let access: Vec<String> = module_path
                        .split("::")
                        .map(|part| part.to_string())
                        .collect();

                    let module: Module = match thrustc_preprocessor::std_library::find_std_module(
                        &access, options,
                    ) {
                        Ok(module) => module,
                        Err(_) => {
                            return Err(CompilationIssue::Error(
                                CompilationIssueCode::E0028,
                                format!(
                                    "The standard library module '{}' for type '{}' could not be resolved.",
                                    module_path, kind
                                ),
                                "Ensure the standard library module for that type is available."
                                    .into(),
                                None,
                                span,
                            ));
                        }
                    };

                    let candidate_access: Vec<String> = if let Some(alias) = module.get_alias() {
                        if alias.is_empty() {
                            vec![module.get_name().to_string()]
                        } else {
                            alias.to_vec()
                        }
                    } else {
                        vec![module.get_name().to_string()]
                    };

                    if let Some((found_access, found_symbol, found_args)) =
                        self::find_deallocator_function_in_module(&module, candidate_access, kind)
                    {
                        found = Some((found_access, found_symbol, found_args, module));
                    }
                }
            }
        }

        found
    };

    let Some((access, symbol, generic_args, module)) = found else {
        return Ok(None);
    };

    if generic_args
        .iter()
        .any(|argument| argument.contains_an_unresolved_type())
    {
        let deallocator_name: String = self::synthetize_generic_qualified_function_for_deallocator(
            ctx, &module, &access, &symbol, span,
        )?;

        return Ok(Some((deallocator_name, generic_args)));
    }

    let deallocator_name: String = if generic_args.is_empty() {
        synthesis::build_qualified_function_from_module(ctx, &module, &access, &symbol, span)?
    } else {
        self::synthetize_specific_qualified_function_for_deallocator(
            ctx,
            &module,
            &access,
            &symbol,
            &generic_args,
            span,
        )?
    };

    Ok(Some((deallocator_name, Vec::new())))
}

fn find_deallocator_function_in_module(
    module: &Module,
    access: Vec<String>,
    kind: &Type,
) -> Option<(Vec<String>, String, Vec<Type>)> {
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
                    return Some((access, symbol.get_name().to_string(), generic_args));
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
            return Some((access, symbol.get_name().to_string(), Vec::new()));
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

fn synthetize_specific_qualified_function_for_deallocator<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    module: &Module,
    access: &[String],
    symbol: &str,
    generic_args: &[Type],
    span: Span,
) -> Result<String, CompilationIssue> {
    let table: ExternalParserSymbolTable<'_> =
        ExternalParserSymbolTable::new(std::slice::from_ref(module));

    let origin: std::path::PathBuf = table
        .resolve(access)
        .map(|found| found.get_path().to_path_buf())
        .unwrap_or_else(|| module.get_path().to_path_buf());

    let Some(Signature::Function {
        kind,
        parameters,
        attributes,
        type_params: Some(type_params),
        ..
    }) = table
        .search_signature(access, symbol, Variant::Function)
        .cloned()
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

    let origin_key: String = origin.to_string_lossy().to_string();
    let key: String = thrustc_generics::get_key(Some(origin_key.as_str()), symbol, &env);

    if !synthesis::has_any_existing_function(ctx, &key) {
        let parameter_types: Vec<Type> = parameters
            .iter()
            .map(|(_, ty, _)| thrustc_generics::substitute(ty, &env))
            .collect();

        let parameter_names: Vec<String> =
            parameters.iter().map(|(name, ..)| name.clone()).collect();

        let return_type: Type = thrustc_generics::substitute(&kind, &env);

        let concrete_demangling_name: String = origin.file_stem().map_or_else(
            || format!("{}.{}", access.join("_"), key),
            |module| format!("{}.{}", module.to_string_lossy(), key),
        );

        synthesis::add_function(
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

    thrustc_generics::record_pending_module(origin, symbol.to_string(), env);

    Ok(key)
}

fn synthetize_generic_qualified_function_for_deallocator<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    module: &Module,
    access: &[String],
    symbol: &str,
    span: Span,
) -> Result<String, CompilationIssue> {
    let qualified_symbol: String = synthesis::generate_qualified_symbol_name(access, symbol);

    if ctx.get_symbols().has_generic_function(&qualified_symbol) {
        return Ok(qualified_symbol);
    }

    let table = ExternalParserSymbolTable::new(std::slice::from_ref(module));

    let origin: std::path::PathBuf = table
        .resolve(access)
        .map(|found| found.get_path().to_path_buf())
        .unwrap_or_else(|| module.get_path().to_path_buf());

    let Some(Signature::Function {
        kind,
        parameters,
        attributes,
        type_params: Some(type_params),
        ..
    }) = table
        .search_signature(access, symbol, Variant::Function)
        .cloned()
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

    ctx.get_mut_symbols()
        .add_import_symbol_origin(qualified_symbol.clone(), origin);

    Ok(qualified_symbol)
}

pub fn search_and_build_copy_constructor_for_type<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    kind: &Type,
    span: Span,
    options: &CompilerOptions,
) -> Result<Option<(String, Vec<Type>)>, CompilationIssue> {
    let found: Option<(Vec<String>, String, Vec<Type>, Module)> = {
        let mut found: Option<(Vec<String>, String, Vec<Type>, Module)> = None;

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

            if let Some((candidate_access, candidate_symbol, candidate_args)) =
                self::find_copy_constructor_function_in_module(module, access, kind)
            {
                found = Some((
                    candidate_access,
                    candidate_symbol,
                    candidate_args,
                    module.clone(),
                ));
                break;
            }
        }

        if found.is_none() && options.is_arc_memory_safety_enabled() {
            let stripped: Type = kind.remove_all_constant_type();

            if let Some(origin) = stripped.get_struct_origin() {
                let module_path: &str = origin.get_module_path();

                if module_path.starts_with("std::") {
                    let access: Vec<String> = module_path
                        .split("::")
                        .map(|part| part.to_string())
                        .collect();

                    let module: Module = match thrustc_preprocessor::std_library::find_std_module(
                        &access, options,
                    ) {
                        Ok(module) => module,
                        Err(_) => {
                            return Err(CompilationIssue::Error(
                                CompilationIssueCode::E0028,
                                format!(
                                    "The standard library module '{}' for type '{}' could not be resolved.",
                                    module_path, kind
                                ),
                                "Ensure the standard library module for that type is available."
                                    .into(),
                                None,
                                span,
                            ));
                        }
                    };

                    let candidate_access: Vec<String> = if let Some(alias) = module.get_alias() {
                        if alias.is_empty() {
                            vec![module.get_name().to_string()]
                        } else {
                            alias.to_vec()
                        }
                    } else {
                        vec![module.get_name().to_string()]
                    };

                    if let Some((found_access, found_symbol, found_args)) =
                        self::find_copy_constructor_function_in_module(
                            &module,
                            candidate_access,
                            kind,
                        )
                    {
                        found = Some((found_access, found_symbol, found_args, module));
                    }
                }
            }
        }

        found
    };

    let Some((access, symbol, generic_args, module)) = found else {
        return Ok(None);
    };

    if generic_args
        .iter()
        .any(|argument| argument.contains_an_unresolved_type())
    {
        let name: String = self::synthetize_generic_qualified_function_for_deallocator(
            ctx, &module, &access, &symbol, span,
        )?;

        return Ok(Some((name, generic_args)));
    }

    let name: String = if generic_args.is_empty() {
        synthesis::build_qualified_function_from_module(ctx, &module, &access, &symbol, span)?
    } else {
        self::synthetize_specific_qualified_function_for_deallocator(
            ctx,
            &module,
            &access,
            &symbol,
            &generic_args,
            span,
        )?
    };

    Ok(Some((name, Vec::new())))
}

fn find_copy_constructor_function_in_module(
    module: &Module,
    access: Vec<String>,
    kind: &Type,
) -> Option<(Vec<String>, String, Vec<Type>)> {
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

        let is_copy_constructor: bool = attributes.has_copy_constructor_attribute()
            || self::copy_constructor_name_matches(kind, symbol.get_name());

        if !is_copy_constructor || parameters.len() != 1 {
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

            if !self::copy_type_matches(subtype, kind) {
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
                kind,
                false,
                kind.get_code_location(),
            ) {
                let substituted_parameter: Type =
                    thrustc_generics::substitute(&parameters[0].1, result.get_env());

                let parameter_matches: bool = match &substituted_parameter {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => self::copy_type_matches(subtype.as_ref(), kind),
                    _ => false,
                };

                let generic_args: Vec<Type> = type_params
                    .iter()
                    .filter_map(|parameter| result.get_env().get(parameter).cloned())
                    .collect();

                if parameter_matches && generic_args.len() == type_params.len() {
                    return Some((access, symbol.get_name().to_string(), generic_args));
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

        if self::copy_type_matches(subtype, kind) {
            return Some((access, symbol.get_name().to_string(), Vec::new()));
        }
    }

    for submodule in module.get_submodules() {
        let mut submodule_access: Vec<String> = access.clone();

        submodule_access.push(submodule.get_name().to_string());

        if let Some(candidate) =
            self::find_copy_constructor_function_in_module(submodule, submodule_access, kind)
        {
            return Some(candidate);
        }
    }

    None
}

fn copy_type_matches(declared: &Type, provided: &Type) -> bool {
    match (declared, provided) {
        (Type::Unresolved { .. }, _) | (_, Type::Unresolved { .. }) => true,
        (Type::Const(left, _), Type::Const(right, _)) => self::copy_type_matches(left, right),
        (Type::Const(left, _), right) => self::copy_type_matches(left, right),
        (left, Type::Const(right, _)) => self::copy_type_matches(left, right),
        (Type::Struct { name: left, .. }, Type::Struct { name: right, .. }) => left == right,
        (
            Type::Ptr {
                subtype: Some(left),
                ..
            },
            Type::Ptr {
                subtype: Some(right),
                ..
            },
        ) => self::copy_type_matches(left, right),
        (Type::Ptr { subtype: None, .. }, Type::Ptr { subtype: None, .. }) => true,
        (Type::Ptr { .. }, _) | (_, Type::Ptr { .. }) => false,
        (
            Type::FixedArray {
                base_type: left,
                size: left_size,
                ..
            },
            Type::FixedArray {
                base_type: right,
                size: right_size,
                ..
            },
        ) => left_size == right_size && self::copy_type_matches(left, right),
        (
            Type::Array {
                base_type: left, ..
            },
            Type::Array {
                base_type: right, ..
            },
        ) => self::copy_type_matches(left, right),
        (
            Type::NativeVector {
                element_type: left,
                element_count: left_count,
                ..
            },
            Type::NativeVector {
                element_type: right,
                element_count: right_count,
                ..
            },
        ) => left_count == right_count && self::copy_type_matches(left, right),
        (
            Type::Fn {
                return_type: left_return,
                parameter_types: left_parameters,
                ..
            },
            Type::Fn {
                return_type: right_return,
                parameter_types: right_parameters,
                ..
            },
        ) => {
            left_parameters.len() == right_parameters.len()
                && left_parameters
                    .iter()
                    .zip(right_parameters.iter())
                    .all(|(left, right)| self::copy_type_matches(left, right))
                && self::copy_type_matches(left_return, right_return)
        }
        _ => std::mem::discriminant(declared) == std::mem::discriminant(provided),
    }
}

#[inline]
fn copy_constructor_name_matches(kind: &Type, function_name: &str) -> bool {
    match kind {
        Type::Const(inner, _) => self::copy_constructor_name_matches(inner, function_name),
        Type::Struct { name, .. } => function_name == format!("copy{}", name),
        _ => false,
    }
}
