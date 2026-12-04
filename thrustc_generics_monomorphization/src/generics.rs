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

use std::collections::{HashMap, HashSet};

use thrustc_ast::{Ast, NodeId, ast_metadata::FunctionParameterMetadata};
use thrustc_attributes::{ThrustAttribute, ThrustAttributes};
use thrustc_code_location::Span;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_parser_table::{GenericFunction, SymbolTable};
use thrustc_token::{Token, traits::TokenExtensions};
use thrustc_token_type::TokenType;
use thrustc_typesystem::{
    Type,
    traits::{TypeCodeLocation, TypePointerExtensions, VoidTypeExtensions},
};

use crate::context::GenericsContext;
use crate::resolve::resolve_ast;

pub fn parse_type_parameters<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
) -> Result<Vec<String>, CompilationIssue> {
    if !ctx.check(TokenType::LBracket) {
        return Ok(Vec::new());
    }

    ctx.consume(
        TokenType::LBracket,
        CompilationIssueCode::E0001,
        "Expected '['.".into(),
    )?;

    let mut parameters: Vec<String> = Vec::with_capacity(4);

    loop {
        if ctx.check(TokenType::RBracket) {
            break;
        }

        let parameter_tk: &Token = ctx.consume(
            TokenType::Identifier,
            CompilationIssueCode::E0001,
            "Expected identifier.".into(),
        )?;

        let name: String = parameter_tk.get_lexeme().to_string();
        let span: Span = parameter_tk.get_code_location();

        if parameters.contains(&name) {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0055,
                format!("Type parameter '{}' is already declared.", name),
                "Use a distinct name for each generic parameter.".into(),
                None,
                span,
            ));
        }

        ctx.get_mut_symbols()
            .push_type_parameter(name.clone(), span);

        parameters.push(name);

        if ctx.check(TokenType::RBracket) {
            break;
        }

        ctx.consume(
            TokenType::Comma,
            CompilationIssueCode::E0001,
            "Expected ','.".into(),
        )?;
    }

    ctx.consume(
        TokenType::RBracket,
        CompilationIssueCode::E0001,
        "Expected ']'.".into(),
    )?;

    Ok(parameters)
}

pub fn resolve_generics<'parser>(ctx: &mut GenericsContext<'parser, '_>, force_deferred: bool) {
    if !ctx.get_symbols().has_any_generic() && !force_deferred {
        return;
    }

    let existing: Vec<Ast<'parser>> = std::mem::take(ctx.get_mut_ast());

    let templates: HashMap<String, Ast<'parser>> =
        self::collect_local_generic_type_templates(ctx.get_symbols(), &existing);

    let mut memo: HashSet<String> = existing
        .iter()
        .filter_map(|node| match node {
            Ast::Function { name, .. } => Some(name.clone()),
            _ => None,
        })
        .collect();

    let mut output: Vec<Ast<'parser>> = Vec::with_capacity(existing.len() + 8);

    ctx.set_local_functions(existing.clone());

    for node in existing {
        let is_generic_template: bool = match &node {
            Ast::Function { name, .. } => ctx
                .get_symbols()
                .get_generic_function(name)
                .is_some_and(GenericFunction::has_local_template),
            Ast::Struct { name, .. } => ctx.get_symbols().has_generic_struct(name),
            Ast::CustomType { name, .. } => ctx.get_symbols().has_generic_custom_type(name),
            _ => false,
        };

        if is_generic_template {
            continue;
        }

        let resolved: Ast<'parser> =
            self::resolve_ast(ctx, node, &templates, &mut memo, &mut output);

        output.push(resolved);
    }

    let file_path: std::path::PathBuf = ctx.get_file().get_path().to_path_buf();

    let mut pending_iterations: usize = 0;

    while thrustc_generics::has_pending_for(&file_path) && pending_iterations < 1024 {
        pending_iterations = pending_iterations.saturating_add(1);

        let pending: Vec<thrustc_generics::PendingInstantiation> =
            thrustc_generics::take_pending(&file_path);

        if pending.is_empty() {
            break;
        }

        for pending in pending {
            let Some(entry) = ctx
                .get_symbols()
                .get_generic_function(pending.get_function())
                .cloned()
            else {
                continue;
            };

            if !entry.has_local_template() {
                continue;
            }

            let module_str: String = pending.get_module().to_string_lossy().to_string();

            let key: String =
                thrustc_generics::get_key(Some(&module_str), entry.get_name(), pending.get_env());

            if !memo.insert(key.clone()) {
                continue;
            }

            let Some(template) = templates.get(entry.get_name()) else {
                continue;
            };

            let mut concrete: Ast<'parser> =
                thrustc_generics::substitute_ast(template.clone(), pending.get_env());

            if let Ast::Function {
                name,
                ascii_name,
                demangling_name,
                ..
            } = &mut concrete
            {
                *name = key.clone();
                *ascii_name = key.clone();
                *demangling_name = format!("{}.{}", ctx.get_file().get_base_name(), key);
            }

            if let Ast::Function { original_name, .. } = &mut concrete {
                *original_name = Some(entry.get_name().clone());
            }

            let resolved: Ast<'parser> =
                self::resolve_ast(ctx, concrete, &templates, &mut memo, &mut output);

            output.push(resolved);
        }
    }

    self::create_and_emit_unused_type_parameter_warnings(ctx, &templates);

    *ctx.get_mut_ast() = output;
}

pub fn add_and_check_generic_function_instantiation<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    symbol_key: &str,
    entry: &GenericFunction,
    env: &thrustc_generics::TypeEnv,
    key: &str,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) {
    if !memo.insert(key.to_string()) {
        return;
    }

    if entry.has_local_template() {
        let Some(template) = templates.get(entry.get_name()) else {
            return;
        };

        let mut concrete: Ast<'parser> = thrustc_generics::substitute_ast(template.clone(), env);

        if let Ast::Function {
            name,
            ascii_name,
            demangling_name,
            ..
        } = &mut concrete
        {
            *name = key.to_string();
            *ascii_name = key.to_string();
            *demangling_name = format!("{}.{}", ctx.get_file().get_base_name(), key);
        }

        if let Ast::Function { original_name, .. } = &mut concrete {
            *original_name = Some(entry.get_name().clone());
        }

        let resolved: Ast<'parser> = self::resolve_ast(ctx, concrete, templates, memo, output);

        output.push(resolved);

        return;
    }

    let return_type: Type = thrustc_generics::substitute(entry.get_return_type(), env);

    let parameter_types: Vec<Type> = entry
        .get_parameter_types()
        .iter()
        .map(|parameter| thrustc_generics::substitute(parameter, env))
        .collect();

    if return_type.contains_an_unresolved_type()
        || parameter_types
            .iter()
            .any(|parameter| parameter.contains_an_unresolved_type())
    {
        return;
    }

    let parameters: Vec<Ast<'parser>> = entry
        .get_parameter_names()
        .iter()
        .zip(parameter_types.iter())
        .enumerate()
        .map(
            |(position, (parameter_name, parameter_type))| Ast::FunctionParameter {
                name: parameter_name.clone(),
                ascii_name: parameter_name.clone(),
                kind: parameter_type.clone(),
                position: position as u32,
                metadata: FunctionParameterMetadata::new(parameter_type.is_ptr_like_type()),
                span: entry.get_code_location(),
                id: NodeId::new(),
            },
        )
        .collect();

    let mut attributes: ThrustAttributes = entry
        .get_attributes()
        .iter()
        .filter(|attribute| {
            !matches!(
                attribute,
                ThrustAttribute::Public(_) | ThrustAttribute::Extern(..)
            )
        })
        .cloned()
        .collect();

    let demangling_name: String = ctx
        .get_symbols()
        .get_import_origin(symbol_key)
        .and_then(|path| path.file_stem())
        .map_or_else(
            || format!("{}.{}", ctx.get_file().get_base_name(), key),
            |module| format!("{}.{}", module.to_string_lossy(), key),
        );

    attributes.push(ThrustAttribute::Public(entry.get_code_location()));

    attributes.push(ThrustAttribute::Extern(
        demangling_name.clone(),
        entry.get_code_location(),
    ));

    let function: Ast<'_> = Ast::Function {
        name: key.to_string(),
        ascii_name: key.to_string(),
        demangling_name,
        original_name: Some(entry.get_name().clone()),
        parameters,
        parameter_types,
        body: None,
        return_type,
        attributes,
        span: entry.get_code_location(),
        id: NodeId::new(),
    };

    output.push(function);

    if let Some(origin) = ctx
        .get_symbols()
        .get_import_origin(symbol_key)
        .map(|path| path.to_path_buf())
    {
        thrustc_generics::record_pending(origin, entry.get_name().clone(), env.clone());
    }
}

fn create_and_emit_unused_type_parameter_warnings<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    templates: &HashMap<String, Ast<'parser>>,
) {
    let mut warnings: Vec<CompilationIssue> = Vec::new();
    let mut hints: std::collections::HashSet<String> = std::collections::HashSet::new();

    for (_id, entry) in ctx.get_symbols().iter_generic_functions() {
        hints.clear();

        for ty in entry.get_parameter_types().iter() {
            thrustc_generics::collect_unresolved_type_hints(ty, &mut hints);
        }

        thrustc_generics::collect_unresolved_type_hints(entry.get_return_type(), &mut hints);

        if let Some(template) = templates.get(entry.get_name()) {
            thrustc_generics::collect_unresolved_hints(template, &mut hints);
        }

        for parameter in entry.get_type_params().iter() {
            if !hints.contains(parameter) {
                warnings.push(CompilationIssue::Warning(
                    CompilationIssueCode::W0032,
                    format!("Type parameter '{}' is never used.", parameter),
                    entry.get_code_location(),
                ));
            }
        }
    }

    for (_id, entry) in ctx.get_symbols().iter_generic_structs() {
        hints.clear();

        for ty in entry.get_field_types().iter() {
            thrustc_generics::collect_unresolved_type_hints(ty, &mut hints);
        }

        for parameter in entry.get_type_params().iter() {
            if !hints.contains(parameter) {
                warnings.push(CompilationIssue::Warning(
                    CompilationIssueCode::W0032,
                    format!("Type parameter '{}' is never used.", parameter),
                    entry.get_code_location(),
                ));
            }
        }
    }

    for (_id, entry) in ctx.get_symbols().iter_generic_custom_types() {
        hints.clear();

        thrustc_generics::collect_unresolved_type_hints(entry.get_kind(), &mut hints);

        for parameter in entry.get_type_params().iter() {
            if !hints.contains(parameter) {
                warnings.push(CompilationIssue::Warning(
                    CompilationIssueCode::W0032,
                    format!("Type parameter '{}' is never used.", parameter),
                    entry.get_kind().get_code_location(),
                ));
            }
        }
    }

    for warning in warnings {
        ctx.add_warning_report(warning);
    }
}

fn collect_local_generic_type_templates<'parser>(
    symbols: &SymbolTable<'parser>,
    ast: &[Ast<'parser>],
) -> HashMap<String, Ast<'parser>> {
    let mut templates: HashMap<String, Ast<'parser>> = HashMap::new();

    for node in ast.iter() {
        if let Ast::Function {
            name,
            body: Some(_),
            ..
        } = node
        {
            if symbols
                .get_generic_function(name)
                .is_some_and(GenericFunction::has_local_template)
            {
                templates.insert(name.clone(), node.clone());
            }
        }
    }

    templates
}
