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

#![allow(clippy::if_same_then_else)]

use std::collections::HashSet;

use serde_json::Value;
use thrustc_attributes::traits::ThrustAttributesExtensions;
use thrustc_options::CompilerOptions;
use thrustc_preprocessor::signatures::{Signature, Variant};

use crate::analysis::{
    Analysis, CompletionKind, DocumentAnalysis, Function, ImportedModule, Symbol,
};
use crate::documents::Documents;
use crate::lexing::LSPLexing;

fn try_import_completion(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    uri: &str,
    document_analysis: Option<&DocumentAnalysis>,
    compiler_options: &CompilerOptions,
    prefix: &str,
) -> bool {
    let line: &str = prefix.trim_start();

    let Some(source) = line.strip_prefix("import") else {
        return false;
    };

    if source.chars().next().is_some_and(|ch| !ch.is_whitespace()) {
        return false;
    }

    let mut source: &str = source.trim_start();

    if let Some(only_index) = source.find(" only ") {
        let only_source: &str = &source[only_index + " only ".len()..];
        let Some(open_index) = only_source.rfind('{') else {
            return true;
        };

        let after_open: &str = &only_source[open_index.saturating_add(1)..];

        if after_open.contains('}') {
            return true;
        }

        let module_source: &str = source[..only_index].trim();

        if module_source.starts_with('"') {
            self::push_local_import_only_symbols(
                items,
                seen,
                uri,
                document_analysis,
                compiler_options,
                module_source,
                after_open,
            );

            return true;
        }

        if !module_source.starts_with("std") {
            return true;
        }

        let access: Vec<String> = module_source
            .split("::")
            .filter(|part| !part.is_empty())
            .map(str::to_string)
            .collect();

        if access.first().map(String::as_str) != Some("std") {
            return true;
        }

        let Ok(module) =
            thrustc_preprocessor::std_library::find_std_module(&access, compiler_options)
        else {
            return true;
        };

        let mut used: HashSet<String> = HashSet::with_capacity(8);
        let mut partial: &str = after_open.trim();

        if let Some(comma_index) = partial.rfind(',') {
            for name in partial[..comma_index].split(',') {
                let name: &str = name.trim();

                if !name.is_empty() {
                    used.insert(name.to_string());
                }
            }

            partial = partial[comma_index.saturating_add(1)..].trim();
        }

        for symbol in module.get_symbols() {
            if used.contains(symbol.get_name()) {
                continue;
            }

            if !partial.is_empty() && !symbol.get_name().starts_with(partial) {
                continue;
            }

            let Some(symbol) = self::convert_import_to_symbol(symbol) else {
                continue;
            };

            self::push_item(
                items,
                seen,
                symbol.get_name(),
                symbol.get_kind(),
                symbol.get_detail(),
                None,
            );
        }

        return true;
    }

    if source.starts_with('"') {
        self::push_local_import_path_completion(items, seen, uri, source);

        return true;
    }

    for marker in [" only ", " as ", ";"] {
        if let Some(index) = source.find(marker) {
            source = &source[..index];
        }
    }

    let source: &str = source.trim();

    if source.is_empty() || "std".starts_with(source) {
        self::push_item(items, seen, "std", CompletionKind::Module, "module", None);

        return true;
    }

    if !source.starts_with("std") {
        return true;
    }

    let ends_with_separator: bool = source.ends_with("::");
    let mut parts: Vec<&str> = source.split("::").filter(|part| !part.is_empty()).collect();

    let partial: &str = if ends_with_separator {
        ""
    } else {
        parts.pop().unwrap_or_default()
    };

    if parts.is_empty() {
        if "std".starts_with(partial) {
            self::push_item(items, seen, "std", CompletionKind::Module, "module", None);
        }

        return true;
    }

    if parts.first().copied() != Some("std") {
        return true;
    }

    let access: Vec<String> = parts.iter().map(|part| (*part).to_string()).collect();

    let Ok(module) = thrustc_preprocessor::std_library::find_std_module(&access, compiler_options)
    else {
        return true;
    };

    for submodule in module.get_submodules() {
        if !partial.is_empty() && !submodule.get_name().starts_with(partial) {
            continue;
        }

        self::push_item(
            items,
            seen,
            submodule.get_name(),
            CompletionKind::Module,
            "module",
            None,
        );
    }

    true
}

fn push_local_import_path_completion(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    uri: &str,
    source: &str,
) {
    let Some(path_start) = source.find('"') else {
        return;
    };

    let partial_path: &str = &source[path_start.saturating_add(1)..];

    if partial_path.contains('"') {
        return;
    }

    let document_path: std::path::PathBuf = url::Url::parse(uri)
        .ok()
        .and_then(|uri| uri.to_file_path().ok())
        .unwrap_or_else(|| std::path::PathBuf::from(uri));

    let base_dir: std::path::PathBuf = document_path.parent().map_or_else(
        || std::path::PathBuf::from("."),
        std::path::Path::to_path_buf,
    );

    let partial: std::path::PathBuf = std::path::PathBuf::from(partial_path);
    let relative_dir: std::path::PathBuf = partial
        .parent()
        .map_or_else(std::path::PathBuf::new, std::path::Path::to_path_buf);
    let file_prefix: String = partial
        .file_name()
        .map_or_else(String::new, |name| name.to_string_lossy().to_string());
    let search_dir: std::path::PathBuf = base_dir.join(&relative_dir);

    let Ok(entries) = std::fs::read_dir(search_dir) else {
        return;
    };

    for entry in entries.flatten() {
        let path: std::path::PathBuf = entry.path();
        let Some(name) = path
            .file_name()
            .map(|name| name.to_string_lossy().to_string())
        else {
            continue;
        };

        if !file_prefix.is_empty() && !name.starts_with(&file_prefix) {
            continue;
        }

        if path.is_dir() {
            let label: String = if relative_dir.as_os_str().is_empty() {
                format!("{}/", name)
            } else {
                format!("{}/{}", relative_dir.to_string_lossy(), name)
            };

            self::push_item(
                items,
                seen,
                &label,
                CompletionKind::Module,
                "directory",
                None,
            );
            continue;
        }

        if !path.extension().is_some_and(|extension| {
            thrustc_constants::COMPILER_OWN_FILE_EXTENSIONS
                .contains(&extension.to_str().unwrap_or_default())
        }) {
            continue;
        }

        let label: String = if relative_dir.as_os_str().is_empty() {
            name
        } else {
            format!("{}/{}", relative_dir.to_string_lossy(), name)
        };

        self::push_item(items, seen, &label, CompletionKind::Module, "file", None);
    }
}

fn push_local_import_only_symbols(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    uri: &str,
    document_analysis: Option<&DocumentAnalysis>,
    compiler_options: &CompilerOptions,
    module_source: &str,
    after_open: &str,
) {
    let mut used: HashSet<String> = HashSet::with_capacity(8);
    let mut partial: &str = after_open.trim();

    if let Some(comma_index) = partial.rfind(',') {
        for name in partial[..comma_index].split(',') {
            let name: &str = name.trim();

            if !name.is_empty() {
                used.insert(name.to_string());
            }
        }

        partial = partial[comma_index.saturating_add(1)..].trim();
    }

    let import_path: &str = module_source.trim().trim_matches('"');
    let module_name: String = std::path::Path::new(import_path)
        .file_stem()
        .map_or_else(String::new, |name| name.to_string_lossy().to_string());

    let mut symbols: Vec<Symbol> = Vec::with_capacity(16);

    if let Some(document_analysis) = document_analysis {
        for module in document_analysis.get_modules() {
            if module.get_name() != module_name {
                continue;
            }

            for symbol in module.get_symbols() {
                symbols.push(symbol.clone());
            }

            break;
        }
    }

    if symbols.is_empty() {
        symbols = self::local_import_symbols_from_file(uri, import_path, compiler_options);
    }

    for symbol in symbols {
        if used.contains(symbol.get_name()) {
            continue;
        }

        if !partial.is_empty() && !symbol.get_name().starts_with(partial) {
            continue;
        }

        self::push_symbol(items, seen, &symbol);
    }
}

fn local_import_symbols_from_file(
    uri: &str,
    import_path: &str,
    options: &CompilerOptions,
) -> Vec<Symbol> {
    let mut symbols: Vec<Symbol> = Vec::with_capacity(16);
    let document_path: std::path::PathBuf = url::Url::parse(uri)
        .ok()
        .and_then(|uri| uri.to_file_path().ok())
        .unwrap_or_else(|| std::path::PathBuf::from(uri));
    let name: String = document_path.file_name().map_or_else(
        || "memory.thrust".to_string(),
        |name| name.to_string_lossy().to_string(),
    );
    let base_name: String = document_path.file_stem().map_or_else(
        || "memory".to_string(),
        |name| name.to_string_lossy().to_string(),
    );

    let content: String = format!("import \"{}\";", import_path);

    let mut target_info: thrustc_typesystem::type_layout::TargetInfo =
        thrustc_typesystem::type_layout::TargetInfo::new(
            options
                .get_llvm_backend()
                .get_target()
                .get_normalized_target_triple()
                .clone(),
        );

    target_info.set_arc_memory_safety_enabled(options.is_arc_memory_safety_enabled());

    let builtins: thrustc_builtins::BuiltinRegistry =
        thrustc_builtins::default_registry(target_info);

    let file: thrustc_options::CompilationUnit =
        thrustc_options::CompilationUnit::new(name, document_path, content, base_name);

    let Ok(tokens) = thrustc_lexer::Lexer::lex_for_preprocessor(&file, options) else {
        return symbols;
    };

    let Ok(directives) =
        thrustc_directive::apply_file_directives(&tokens, options.get_compiler_features())
    else {
        return symbols;
    };

    let file_options: thrustc_directive::FileOptions =
        thrustc_directive::FileOptions::new(options, &directives);

    let mut preprocessor: thrustc_preprocessor::Preprocessor =
        thrustc_preprocessor::Preprocessor::new();

    let Ok(modules) = preprocessor.generate_modules(&tokens, &file_options, &file, &builtins)
    else {
        return symbols;
    };

    for module in modules {
        for symbol in module.get_symbols() {
            let Some(symbol) = self::convert_import_to_symbol(symbol) else {
                continue;
            };

            symbols.push(symbol);
        }
    }

    symbols
}

pub fn complete(documents: &Documents, analysis: &Analysis, payload: &Value) -> Vec<Value> {
    let compiler_options: &CompilerOptions = analysis.get_options();
    let unstable: bool = compiler_options.get_compiler_features().is_unstable_mode();
    let mut items: Vec<Value> = Vec::with_capacity(u8::MAX as usize);
    let mut seen: HashSet<String> = HashSet::with_capacity(u8::MAX as usize);
    let mut uri: Option<&str> = None;
    let mut line: Option<u64> = None;
    let mut character: Option<u64> = None;

    if let Some(params) = payload.get("params") {
        if let Some(document) = params.get("textDocument") {
            let uri_value: Option<&Value> = document.get("uri");

            uri = uri_value.and_then(Value::as_str);
        }

        if let Some(position) = params.get("position") {
            let line_value: Option<&Value> = position.get("line");
            let character_value: Option<&Value> = position.get("character");

            line = line_value.and_then(Value::as_u64);
            character = character_value.and_then(Value::as_u64);
        }
    }

    let Some(uri) = uri else {
        crate::completion_default::push_keywords(&mut items, &mut seen, unstable);
        crate::completion_default::push_types(&mut items, &mut seen, unstable);
        crate::completion_default::push_builtins(&mut items, &mut seen);
        crate::completion_default::push_top_level_templates(&mut items, &mut seen);
        crate::completion_default::push_statement_templates(&mut items, &mut seen);

        return items;
    };

    let Some(line) = line else {
        crate::completion_default::push_keywords(&mut items, &mut seen, unstable);
        crate::completion_default::push_types(&mut items, &mut seen, unstable);
        crate::completion_default::push_builtins(&mut items, &mut seen);
        crate::completion_default::push_top_level_templates(&mut items, &mut seen);
        crate::completion_default::push_statement_templates(&mut items, &mut seen);

        return items;
    };

    let Some(character) = character else {
        crate::completion_default::push_keywords(&mut items, &mut seen, unstable);
        crate::completion_default::push_types(&mut items, &mut seen, unstable);
        crate::completion_default::push_builtins(&mut items, &mut seen);
        crate::completion_default::push_top_level_templates(&mut items, &mut seen);
        crate::completion_default::push_statement_templates(&mut items, &mut seen);

        return items;
    };

    let Some(document) = documents.get(uri) else {
        crate::completion_default::push_keywords(&mut items, &mut seen, unstable);
        crate::completion_default::push_types(&mut items, &mut seen, unstable);
        crate::completion_default::push_builtins(&mut items, &mut seen);
        crate::completion_default::push_top_level_templates(&mut items, &mut seen);
        crate::completion_default::push_statement_templates(&mut items, &mut seen);

        return items;
    };

    let text: &str = document.get_text();
    let line_index: usize = line.try_into().unwrap_or(usize::MAX);
    let character_index: usize = character.try_into().unwrap_or(usize::MAX);
    let prefix: String = if let Some(source_line) = text.lines().nth(line_index) {
        source_line.chars().take(character_index).collect()
    } else {
        String::new()
    };

    let document_analysis: Option<&DocumentAnalysis> = analysis.get_document(uri);

    let trimmed: &str = prefix.trim_end();
    let last_word: Option<&str> = trimmed.rsplit(char::is_whitespace).next();

    if self::try_import_completion(
        &mut items,
        &mut seen,
        uri,
        document_analysis,
        compiler_options,
        &prefix,
    ) {
        return items;
    }

    if trimmed.ends_with('@') || last_word.is_some_and(|last_word| last_word.starts_with('@')) {
        crate::completion_default::push_attributes(&mut items, &mut seen, unstable);

        return items;
    }

    let is_type_context: bool = LSPLexing::is_type_context(&prefix, trimmed);

    if is_type_context {
        if let Some(document_analysis) = document_analysis {
            if self::try_module_type_completion(&mut items, &mut seen, document_analysis, &prefix) {
                return items;
            }
        }

        crate::completion_default::push_types(&mut items, &mut seen, unstable);

        if let Some(document_analysis) = document_analysis {
            self::push_type_symbols(&mut items, &mut seen, document_analysis);
        }

        return items;
    }

    if let Some(document_analysis) = document_analysis {
        if self::try_call_argument_completion(&mut items, &mut seen, document_analysis, &prefix) {
            return items;
        }

        if self::try_module_completion(&mut items, &mut seen, document_analysis, &prefix) {
            return items;
        }

        if self::try_member_completion(&mut items, &mut seen, document_analysis, &prefix, line) {
            return items;
        }

        if self::try_enum_completion(&mut items, &mut seen, document_analysis, &prefix) {
            return items;
        }
    }

    if let Some(document_analysis) = document_analysis {
        let depth: u64 = document_analysis.get_line_depth(line);

        if depth == 0 {
            crate::completion_default::push_top_level_keywords(&mut items, &mut seen);
            self::push_type_symbols(&mut items, &mut seen, document_analysis);
            self::push_global_symbols(&mut items, &mut seen, document_analysis);
            self::push_only_imported_symbols(&mut items, &mut seen, document_analysis);
            crate::completion_default::push_top_level_templates(&mut items, &mut seen);

            return items;
        }

        self::push_visible_symbols(&mut items, &mut seen, document_analysis, line);
        self::push_only_imported_symbols(&mut items, &mut seen, document_analysis);
        crate::completion_default::push_statement_keywords(&mut items, &mut seen);
        crate::completion_default::push_expression_keywords(&mut items, &mut seen, unstable);
        crate::completion_default::push_builtins(&mut items, &mut seen);
        crate::completion_default::push_statement_templates(&mut items, &mut seen);

        return items;
    }

    crate::completion_default::push_keywords(&mut items, &mut seen, unstable);
    crate::completion_default::push_types(&mut items, &mut seen, unstable);
    crate::completion_default::push_builtins(&mut items, &mut seen);
    crate::completion_default::push_top_level_templates(&mut items, &mut seen);
    crate::completion_default::push_statement_templates(&mut items, &mut seen);

    items
}

fn convert_import_to_symbol(symbol: &thrustc_preprocessor::signatures::Symbol) -> Option<Symbol> {
    let kind: CompletionKind = match symbol.get_variant() {
        Variant::Function | Variant::CompilerIntrinsic => CompletionKind::Function,
        Variant::Constant => CompletionKind::Constant,
        Variant::Static => CompletionKind::Variable,
        Variant::Struct => CompletionKind::Struct,
        Variant::Enum => CompletionKind::Enum,
        Variant::CustomType => CompletionKind::TypeParameter,
    };

    let mut detail: String = String::with_capacity(64);
    let mut insert_text: Option<String> = None;

    match symbol.get_signature() {
        Signature::Function {
            kind,
            parameters,
            attributes,
            ..
        } => {
            if !attributes.has_public_attribute() {
                return None;
            }

            detail.push_str("fn ");
            detail.push_str(symbol.get_name());
            detail.push('(');

            for (index, (name, ty, _)) in parameters.iter().enumerate() {
                if index > 0 {
                    detail.push_str(", ");
                }

                detail.push_str(name);
                detail.push_str(": ");
                detail.push_str(&ty.to_string());
            }

            detail.push(')');

            if !kind.to_string().is_empty() {
                detail.push(' ');
                detail.push_str(&kind.to_string());
            }

            insert_text = Some(format!("{}($0)", symbol.get_name()));
        }
        Signature::CompilerIntrinsic {
            kind,
            parameters,
            attributes,
            ..
        } => {
            if !attributes.has_public_attribute() {
                return None;
            }

            detail.push_str("intrinsic ");
            detail.push_str(symbol.get_name());
            detail.push('(');

            for (index, (name, ty, _)) in parameters.iter().enumerate() {
                if index > 0 {
                    detail.push_str(", ");
                }

                detail.push_str(name);
                detail.push_str(": ");
                detail.push_str(&ty.to_string());
            }

            detail.push(')');

            if !kind.to_string().is_empty() {
                detail.push(' ');
                detail.push_str(&kind.to_string());
            }

            insert_text = Some(format!("{}($0)", symbol.get_name()));
        }
        Signature::Constant {
            kind, attributes, ..
        } => {
            if !attributes.has_public_attribute() {
                return None;
            }

            detail.push_str("const: ");
            detail.push_str(&kind.to_string());
        }
        Signature::Static {
            kind, attributes, ..
        } => {
            if !attributes.has_public_attribute() {
                return None;
            }

            detail.push_str("static: ");
            detail.push_str(&kind.to_string());
        }
        Signature::Struct { kind, .. } => {
            detail.push_str("struct: ");
            detail.push_str(&kind.to_string());
        }
        Signature::Enum { fields, .. } => {
            detail.push_str("enum ");
            detail.push_str(symbol.get_name());
            detail.push_str(" fields: ");
            detail.push_str(&fields.len().to_string());
        }
        Signature::CustomType {
            kind, attributes, ..
        } => {
            if !attributes.has_public_attribute() {
                return None;
            }

            detail.push_str("type: ");
            detail.push_str(&kind.to_string());
        }
    }

    Some(Symbol::new(
        symbol.get_name().to_string(),
        kind,
        detail,
        insert_text,
        None,
        0,
        u64::MAX,
        0,
    ))
}

fn try_call_argument_completion(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
    prefix: &str,
) -> bool {
    let Some(open_index) = LSPLexing::find_active_call_open_paren(prefix) else {
        return false;
    };

    let mut source: &str = prefix[..open_index].trim_end();

    source = LSPLexing::strip_trailing_generic_args(source).trim_end();

    let Some(function_path) = LSPLexing::get_previous_qualified_module_path(source) else {
        return false;
    };

    let arguments: &str = &prefix[open_index.saturating_add(1)..];

    let split_arguments: Vec<&str> = LSPLexing::split_top_level_call_arguments(arguments);

    let current_argument_index: usize = split_arguments.len().saturating_sub(1);

    let mut used_named_arguments: HashSet<String> = HashSet::with_capacity(8);

    for argument in &split_arguments {
        let Some(eq_index) = argument.find('=') else {
            continue;
        };

        let mut chars: Vec<char> = Vec::with_capacity(32);

        for ch in argument[..eq_index].trim().chars().rev() {
            if ch == '_' || ch.is_ascii_alphanumeric() {
                chars.push(ch);

                continue;
            }

            if !chars.is_empty() {
                break;
            }
        }

        chars.reverse();

        let name: String = chars.into_iter().collect();

        if !name.is_empty() {
            used_named_arguments.insert(name);
        }
    }

    if let Some((module_path, function_name)) = function_path.rsplit_once("::") {
        for module in document_analysis.get_modules() {
            let Some(module) = self::find_imported_module(module, module_path) else {
                continue;
            };

            for function in module.get_functions() {
                if function.get_name() != function_name {
                    continue;
                }

                return self::push_call_argument_completions(
                    items,
                    seen,
                    function,
                    current_argument_index,
                    &used_named_arguments,
                );
            }
        }

        return false;
    }

    for function in document_analysis.get_functions() {
        if function.get_name() != function_path {
            continue;
        }

        return self::push_call_argument_completions(
            items,
            seen,
            function,
            current_argument_index,
            &used_named_arguments,
        );
    }

    false
}

fn try_module_completion(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
    prefix: &str,
) -> bool {
    let prefix: &str = prefix.trim_end();
    let Some(index) = prefix.rfind("::") else {
        return false;
    };
    let tail: &str = &prefix[index.saturating_add(2)..];

    if tail
        .chars()
        .any(|ch| !(ch == '_' || ch.is_ascii_alphanumeric() || ch == ':'))
    {
        return false;
    }

    let source: &str = &prefix[..index];
    let mut chars: Vec<char> = Vec::with_capacity(32);

    for ch in source.chars().rev() {
        if ch == '_' || ch.is_ascii_alphanumeric() || ch == ':' {
            chars.push(ch);

            continue;
        }

        if !chars.is_empty() {
            break;
        }
    }

    if chars.is_empty() {
        return false;
    }

    chars.reverse();

    let receiver: String = chars.into_iter().collect();

    for module in document_analysis.get_modules() {
        let Some(module) = self::find_imported_module(module, &receiver) else {
            continue;
        };

        if module.is_only_restricted() {
            return true;
        }

        for submodule in module.get_submodules() {
            self::push_item(
                items,
                seen,
                submodule.get_name(),
                CompletionKind::Module,
                "module",
                None,
            );
        }

        for symbol in module.get_symbols() {
            self::push_symbol(items, seen, symbol);
        }

        return true;
    }

    false
}

fn try_module_type_completion(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
    prefix: &str,
) -> bool {
    let prefix: &str = prefix.trim_end();
    let Some(index) = prefix.rfind("::") else {
        return false;
    };
    let tail: &str = &prefix[index.saturating_add(2)..];

    if tail
        .chars()
        .any(|ch| !(ch == '_' || ch.is_ascii_alphanumeric() || ch == ':'))
    {
        return false;
    }

    let source: &str = &prefix[..index];
    let mut chars: Vec<char> = Vec::with_capacity(32);

    for ch in source.chars().rev() {
        if ch == '_' || ch.is_ascii_alphanumeric() || ch == ':' {
            chars.push(ch);

            continue;
        }

        if !chars.is_empty() {
            break;
        }
    }

    if chars.is_empty() {
        return false;
    }

    chars.reverse();

    let receiver: String = chars.into_iter().collect();

    for module in document_analysis.get_modules() {
        let Some(module) = self::find_imported_module(module, &receiver) else {
            continue;
        };

        if module.is_only_restricted() {
            return true;
        }

        for symbol in module.get_symbols() {
            let kind: CompletionKind = symbol.get_kind();

            if !matches!(
                kind,
                CompletionKind::Enum | CompletionKind::Struct | CompletionKind::TypeParameter
            ) {
                continue;
            }

            self::push_symbol(items, seen, symbol);
        }

        return true;
    }

    false
}

fn try_member_completion(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
    prefix: &str,
    line: u64,
) -> bool {
    let prefix: &str = prefix.trim_end();
    let receiver: Option<String> = if prefix.ends_with("->") {
        let source: &str = prefix.trim_end_matches("->").trim_end();

        LSPLexing::get_previous_identifier_before_cursor(source)
    } else if prefix.ends_with('.') {
        let source: &str = prefix.trim_end_matches('.').trim_end();

        LSPLexing::get_previous_identifier_before_cursor(source)
    } else {
        None
    };

    let Some(receiver) = receiver else {
        return false;
    };

    // Finds the receiver's declared type, checking visible symbols from newest to oldest.
    let type_name: Option<String> = {
        let mut found_type: Option<String> = None;

        for symbol in document_analysis.get_symbols().iter().rev() {
            if symbol.get_name() != receiver {
                continue;
            }

            if !symbol.is_visible_at(line) {
                continue;
            }

            if let Some(type_name) = symbol.get_type_name() {
                found_type = Some(type_name.to_string());

                break;
            }
        }

        found_type
    };

    let Some(type_name) = type_name else {
        return false;
    };

    let mut base_type: &str = type_name.trim();

    if base_type.starts_with("ptr[") && base_type.ends_with(']') {
        base_type = &base_type[4..base_type.len().saturating_sub(1)];
    }

    if let Some(index) = base_type.find('[') {
        base_type = &base_type[..index];
    }

    let base_type: String = base_type.trim().to_string();

    for structure in document_analysis.get_structures() {
        if structure.get_name() != base_type {
            continue;
        }

        for field in structure.get_fields() {
            self::push_symbol(items, seen, field);
        }

        return true;
    }

    false
}

fn push_call_argument_completions(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    function: &Function,
    current_argument_index: usize,
    used_named_arguments: &HashSet<String>,
) -> bool {
    let parameters: &[Symbol] = function.get_parameters();

    if function.is_variadic()
        && (current_argument_index >= parameters.len()
            || parameters
                .iter()
                .all(|parameter| used_named_arguments.contains(parameter.get_name())))
    {
        return false;
    }

    if !function.is_variadic() && current_argument_index >= parameters.len() {
        return true;
    }

    for (index, parameter) in parameters.iter().enumerate() {
        if index < current_argument_index {
            continue;
        }

        let label: &str = parameter.get_name();

        if used_named_arguments.contains(label) {
            continue;
        }

        let insert_text: String = format!("{}= ", label);

        self::push_item(
            items,
            seen,
            label,
            CompletionKind::Variable,
            parameter.get_detail(),
            Some(&insert_text),
        );
    }

    true
}

fn try_enum_completion(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
    prefix: &str,
) -> bool {
    let prefix: &str = prefix.trim_end();

    if !prefix.ends_with("=>") {
        return false;
    }

    let source: &str = prefix.trim_end_matches("=>").trim_end();

    let Some(enum_name) = LSPLexing::get_previous_identifier_before_cursor(source) else {
        return false;
    };

    for enumeration in document_analysis.get_enumerations() {
        if enumeration.get_name() != enum_name {
            continue;
        }

        for value in enumeration.get_values() {
            self::push_symbol(items, seen, value);
        }

        return true;
    }

    false
}

fn find_imported_module<'a>(
    module: &'a ImportedModule,
    receiver: &str,
) -> Option<&'a ImportedModule> {
    fn find_imported_module_parts<'a>(
        module: &'a ImportedModule,
        parts: &[&str],
    ) -> Option<&'a ImportedModule> {
        if parts.is_empty() {
            return Some(module);
        }

        if module.get_name() != parts[0] {
            return None;
        }

        if parts.len() == 1 {
            return Some(module);
        }

        for submodule in module.get_submodules() {
            if let Some(module) = find_imported_module_parts(submodule, &parts[1..]) {
                return Some(module);
            }
        }

        None
    }

    if module.get_name() == receiver {
        return Some(module);
    }

    let parts: Vec<&str> = receiver
        .split("::")
        .filter(|part| !part.is_empty())
        .collect();

    let module: Option<&ImportedModule> = find_imported_module_parts(module, &parts);

    module
}

fn push_item(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    label: &str,
    kind: CompletionKind,
    detail: &str,
    insert_text: Option<&str>,
) {
    if !seen.insert(label.to_string()) {
        return;
    }

    let group: &str = match kind {
        CompletionKind::Snippet => "13",
        _ if detail == "attribute" => "12",
        _ if detail.contains("builtin") => "10",
        CompletionKind::Field => "01",
        CompletionKind::Function => "02",
        CompletionKind::Variable => "03",
        CompletionKind::Constant => "04",
        CompletionKind::Struct => "05",
        CompletionKind::Enum | CompletionKind::EnumMember => "06",
        CompletionKind::TypeParameter if detail == "type" => "08",
        CompletionKind::TypeParameter => "07",
        CompletionKind::Module => "09",
        CompletionKind::Keyword => "11",
    };

    let normalized_label: String = label.to_ascii_lowercase();
    let sort_text: String = format!("{}_{}", group, normalized_label);

    let mut item: Value = serde_json::json!({
        "label": label,
        "kind": kind.as_lsp_value(),
        "detail": detail,
        "sortText": sort_text
    });

    if let Some(insert_text) = insert_text {
        item["insertText"] = Value::String(insert_text.to_string());
        item["insertTextFormat"] = Value::Number(2.into());
    }

    items.push(item);
}

fn push_type_symbols(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
) {
    for symbol in document_analysis.get_symbols() {
        let kind: CompletionKind = symbol.get_kind();

        if !matches!(
            kind,
            CompletionKind::Enum | CompletionKind::Struct | CompletionKind::TypeParameter
        ) {
            continue;
        }

        self::push_symbol(items, seen, symbol);
    }
}

fn push_visible_symbols(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
    line: u64,
) {
    for symbol in document_analysis.get_symbols() {
        if !symbol.is_visible_at(line) {
            continue;
        }

        self::push_symbol(items, seen, symbol);
    }
}

fn push_global_symbols(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
) {
    for symbol in document_analysis.get_symbols() {
        if !symbol.is_global() {
            continue;
        }

        self::push_symbol(items, seen, symbol);
    }
}

fn push_only_imported_symbols(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    document_analysis: &DocumentAnalysis,
) {
    for module in document_analysis.get_modules() {
        if !module.is_only_restricted() {
            continue;
        }

        for symbol in module.get_symbols() {
            self::push_symbol(items, seen, symbol);
        }
    }
}

fn push_symbol(items: &mut Vec<Value>, seen: &mut HashSet<String>, symbol: &Symbol) {
    self::push_item(
        items,
        seen,
        symbol.get_name(),
        symbol.get_kind(),
        symbol.get_detail(),
        symbol.get_insert_text(),
    );
}
