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

use serde_json::Value;

use crate::analysis::Analysis;
use crate::documents::Documents;
use crate::lexing::LSPLexing;

pub fn hover(documents: &Documents, analysis: &Analysis, payload: &Value) -> Value {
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
        return Value::Null;
    };

    let Some(line) = line else {
        return Value::Null;
    };

    let Some(character) = character else {
        return Value::Null;
    };

    let Some(document) = documents.get(uri) else {
        return Value::Null;
    };

    let Some(document_analysis) = analysis.get_document(uri) else {
        return Value::Null;
    };

    let line_index: usize = line.try_into().unwrap_or(usize::MAX);
    let character_index: usize = character.try_into().unwrap_or(usize::MAX);

    let Some(source_line) = document.get_text().lines().nth(line_index) else {
        return Value::Null;
    };

    let chars: Vec<char> = source_line.chars().collect();

    if chars.is_empty() {
        return Value::Null;
    }

    let Some((start, end)) = LSPLexing::select_hover_reference_range(&chars, character_index) else {
        return Value::Null;
    };

    let reference: String = chars[start..end].iter().collect();

    match reference.as_str() {
        "@simd" => {
            return serde_json::json!({
                "contents": {
                    "kind": "markdown",
                    "value": "```thrust\n@simd\nMarks a function or compiler intrinsic as SIMD code. Requires unstable mode and explicit CPU features on x86 and x86_64.\n```"
                }
            });
        }

        "NativeVector" => {
            return serde_json::json!({
                "contents": {
                    "kind": "markdown",
                    "value": "```thrust\nNativeVector[T; N]\nA fixed LLVM IR vector with N elements of type T. Requires unstable mode.\n```"
                }
            });
        }

        "native" => {
            return serde_json::json!({
                "contents": {
                    "kind": "markdown",
                    "value": "```thrust\nnative[...]\nBuilds a NativeVector value. Requires unstable mode.\n```"
                }
            });
        }

        _ => {}
    }

    let mut detail: Option<String> = None;

    if let Some((module_name, symbol_name)) = reference.rsplit_once("::") {
        for module in document_analysis.get_modules() {
            if module.get_name() != module_name {
                continue;
            }

            for symbol in module.get_symbols() {
                if symbol.get_name() != symbol_name {
                    continue;
                }

                detail = Some(symbol.get_detail().to_string());

                break;
            }
        }
    } else {
        for symbol in document_analysis.get_symbols().iter().rev() {
            if symbol.get_name() != reference {
                continue;
            }

            if !symbol.is_visible_at(line) {
                continue;
            }

            detail = Some(symbol.get_detail().to_string());

            break;
        }
    }

    if detail.is_none() {
        // Falls back to matching struct fields.
        detail = {
            let mut found: Option<String> = None;

            for structure in document_analysis.get_structures() {
                let Some(field) = structure
                    .get_fields()
                    .iter()
                    .find(|field| field.get_name() == reference)
                else {
                    continue;
                };

                found = Some(field.get_detail().to_string());

                break;
            }

            found
        };
    }

    if detail.is_none() {
        // Falls back to matching enum values.
        detail = {
            let mut found: Option<String> = None;

            for enumeration in document_analysis.get_enumerations() {
                let Some(value) = enumeration
                    .get_values()
                    .iter()
                    .find(|value| value.get_name() == reference)
                else {
                    continue;
                };

                found = Some(value.get_detail().to_string());

                break;
            }

            found
        };
    }

    let Some(detail) = detail else {
        return Value::Null;
    };

    serde_json::json!({
        "contents": {
            "kind": "markdown",
            "value": format!("```thrust\n{}\n```", detail)
        }
    })
}
