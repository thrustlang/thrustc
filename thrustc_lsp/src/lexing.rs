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

use crate::analysis::{CompletionKind, Symbol};

#[derive(Debug)]
pub struct LSPLexing;

impl LSPLexing {
    pub fn is_type_context(prefix: &str, trimmed: &str) -> bool {
        if (trimmed.ends_with(':') && !trimmed.ends_with("::"))
            || trimmed.ends_with(" as")
            || trimmed.ends_with(" as ")
        {
            return true;
        }

        let line: &str = prefix.trim_start();
        let words: Vec<&str> = trimmed.split_whitespace().collect();

        if let Some(last) = words.last() {
            if matches!(*last, "ptr" | "array" | "fixed" | "Fn" | "const") {
                return true;
            }
        }

        if line.starts_with("type ") {
            if let Some(eq_index) = line.rfind('=') {
                let after_eq: &str = line[eq_index.saturating_add(1)..].trim();

                if !after_eq.contains(';') && !after_eq.contains('{') {
                    return true;
                }
            }
        }

        if line.starts_with("fn ") {
            if let Some(close_index) = line.rfind(')') {
                let after_close: &str = line[close_index.saturating_add(1)..].trim();

                if !after_close.contains('{')
                    && !after_close.contains(';')
                    && !after_close.contains('@')
                {
                    return true;
                }
            }
        }

        if let Some(as_index) = line.rfind(" as ") {
            let after_as: &str = line[as_index.saturating_add(" as ".len())..].trim();

            if !after_as.contains(';') && !after_as.contains('{') && !after_as.contains(')') {
                return true;
            }
        }

        if let Some(colon_index) = line.rfind(':') {
            let before_colon: &str = &line[..colon_index];
            let after_colon: &str = line[colon_index.saturating_add(1)..].trim();
            let previous_is_colon: bool = before_colon.ends_with(':');
            let next_is_colon: bool = line[colon_index.saturating_add(1)..].starts_with(':');

            if !previous_is_colon
                && !next_is_colon
                && !after_colon.contains('=')
                && !after_colon.contains(';')
                && !after_colon.contains('{')
                && !after_colon.contains(')')
            {
                return true;
            }
        }

        if let Some(open_index) = line.rfind('[') {
            if line[open_index.saturating_add(1)..].contains(']') {
                return false;
            }

            let before_open: &str = line[..open_index].trim_end();
            let type_constructor: &str = before_open
                .rsplit(|ch: char| !(ch == '_' || ch.is_ascii_alphanumeric()))
                .next()
                .unwrap_or_default();

            if matches!(type_constructor, "ptr" | "array" | "Fn") {
                return true;
            }
        }

        false
    }
}

impl LSPLexing {
    pub fn parse_function_parameters(
        line: &str,
        declaration_line: u64,
        scope_end: u64,
    ) -> Vec<Symbol> {
        let mut parameters: Vec<Symbol> = Vec::with_capacity(16);

        let Some(open) = line.find('(') else {
            return parameters;
        };
        let Some(close) = line[open.saturating_add(1)..].find(')') else {
            return parameters;
        };

        let close: usize = open.saturating_add(1).saturating_add(close);
        let text: &str = &line[open.saturating_add(1)..close];

        for parameter in text.split(',') {
            let parameter: &str = parameter.trim();

            if parameter.is_empty() {
                continue;
            }

            let Some((name, ty)) = parameter.split_once(':') else {
                continue;
            };

            let name: String = Self::clean_identifier(name);
            let type_name: String = Self::clean_type(ty);

            if name.is_empty() {
                continue;
            }

            let mut symbol: Symbol = Symbol::new(
                name,
                CompletionKind::Variable,
                type_name.clone(),
                None,
                Some(type_name),
                declaration_line,
                scope_end,
                declaration_line,
            );
            let declaration_start: u64 = line
                .find(symbol.get_name())
                .unwrap_or(0)
                .try_into()
                .unwrap_or(u64::MAX);
            let declaration_end: u64 = declaration_start
                .saturating_add(symbol.get_name().len().try_into().unwrap_or(u64::MAX));

            symbol.set_declaration_start(declaration_start);
            symbol.set_declaration_end(declaration_end);
            parameters.push(symbol);
        }

        parameters
    }

    pub fn parse_struct_fields(lines: &[&str], start: usize, end: u64) -> Vec<Symbol> {
        let mut fields: Vec<Symbol> = Vec::with_capacity(u8::MAX as usize);
        let mut line_index: usize = start.saturating_add(1);

        let end: usize = end.try_into().unwrap_or(usize::MAX);

        let mut block_comment: bool = false;

        while line_index <= end && line_index < lines.len() {
            let raw_line: &str = lines[line_index];
            let line: String = Self::clean_line_comments(raw_line, &mut block_comment);
            let trimmed: &str = line.trim();
            let line_number: u64 = line_index.try_into().unwrap_or(u64::MAX);

            if !trimmed.contains(':') || trimmed.starts_with("fn ") {
                line_index = line_index.saturating_add(1);

                continue;
            }

            let Some((name, ty)) = trimmed.split_once(':') else {
                line_index = line_index.saturating_add(1);

                continue;
            };

            let name: String = Self::clean_identifier(name);
            let type_name: String = Self::clean_type(ty);

            if !name.is_empty() {
                let mut symbol: Symbol = Symbol::new(
                    name.clone(),
                    CompletionKind::Field,
                    type_name.clone(),
                    None,
                    Some(type_name),
                    0,
                    u64::MAX,
                    line_number,
                );
                let declaration_start: u64 = raw_line
                    .find(&name)
                    .unwrap_or(0)
                    .try_into()
                    .unwrap_or(u64::MAX);
                let declaration_end: u64 =
                    declaration_start.saturating_add(name.len().try_into().unwrap_or(u64::MAX));

                symbol.set_declaration_start(declaration_start);
                symbol.set_declaration_end(declaration_end);
                fields.push(symbol);
            }

            line_index = line_index.saturating_add(1);
        }

        fields
    }

    pub fn parse_enum_values(lines: &[&str], start: usize, end: u64) -> Vec<Symbol> {
        let mut values: Vec<Symbol> = Vec::with_capacity(u8::MAX as usize);
        let mut line_index: usize = start.saturating_add(1);

        let end: usize = end.try_into().unwrap_or(usize::MAX);

        let mut block_comment: bool = false;

        while line_index <= end && line_index < lines.len() {
            let raw_line: &str = lines[line_index];
            let line: String = Self::clean_line_comments(raw_line, &mut block_comment);
            let trimmed: &str = line.trim();
            let line_number: u64 = line_index.try_into().unwrap_or(u64::MAX);

            if trimmed.is_empty() || trimmed.starts_with('}') {
                line_index = line_index.saturating_add(1);

                continue;
            }

            let left: &str = trimmed.split(':').next().unwrap_or(trimmed);
            let left: &str = left.split('=').next().unwrap_or(left);
            let left: &str = left.split(';').next().unwrap_or(left);
            let name: String = Self::clean_identifier(left);

            if !name.is_empty() {
                let mut symbol: Symbol = Symbol::new(
                    name.clone(),
                    CompletionKind::EnumMember,
                    "enum value".into(),
                    None,
                    None,
                    0,
                    u64::MAX,
                    line_number,
                );
                let declaration_start: u64 = raw_line
                    .find(&name)
                    .unwrap_or(0)
                    .try_into()
                    .unwrap_or(u64::MAX);
                let declaration_end: u64 =
                    declaration_start.saturating_add(name.len().try_into().unwrap_or(u64::MAX));

                symbol.set_declaration_start(declaration_start);
                symbol.set_declaration_end(declaration_end);
                values.push(symbol);
            }

            line_index = line_index.saturating_add(1);
        }

        values
    }

    pub fn parse_declaration_name(line: &str, keyword: &str) -> String {
        let mut source: &str = line.trim();

        if let Some(rest) = source.strip_prefix(keyword) {
            source = rest.trim_start();
        }

        let mut name: String = String::with_capacity(32);

        for ch in source.chars() {
            if ch == '_' || ch.is_ascii_alphanumeric() {
                name.push(ch);

                continue;
            }

            break;
        }

        name
    }
}

impl LSPLexing {
    pub fn split_top_level_call_arguments(arguments: &str) -> Vec<&str> {
        let mut result: Vec<&str> = Vec::with_capacity(8);
        let mut start: usize = 0;
        let mut paren_depth: usize = 0;
        let mut bracket_depth: usize = 0;
        let mut brace_depth: usize = 0;
        let mut in_string: bool = false;
        let mut in_char: bool = false;
        let mut escaped: bool = false;

        for (index, ch) in arguments.char_indices() {
            if escaped {
                escaped = false;

                continue;
            }

            if (in_string || in_char) && ch == '\\' {
                escaped = true;

                continue;
            }

            if ch == '"' && !in_char {
                in_string = !in_string;

                continue;
            }

            if ch == '\'' && !in_string {
                in_char = !in_char;

                continue;
            }

            if in_string || in_char {
                continue;
            }

            match ch {
                '(' => paren_depth = paren_depth.saturating_add(1),
                ')' => paren_depth = paren_depth.saturating_sub(1),
                '[' => bracket_depth = bracket_depth.saturating_add(1),
                ']' => bracket_depth = bracket_depth.saturating_sub(1),
                '{' => brace_depth = brace_depth.saturating_add(1),
                '}' => brace_depth = brace_depth.saturating_sub(1),
                ',' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                    result.push(arguments[start..index].trim());
                    start = index.saturating_add(1);
                }
                _ => {}
            }
        }

        result.push(arguments[start..].trim());

        result
    }
}

impl LSPLexing {
    pub fn clean_line_comments(line: &str, block_comment: &mut bool) -> String {
        let mut result: String = String::with_capacity(line.len());

        let chars: Vec<char> = line.chars().collect();

        let mut index: usize = 0;
        let mut in_string: bool = false;
        let mut in_char: bool = false;

        while index < chars.len() {
            let ch: char = chars[index];
            let next: char = chars.get(index.saturating_add(1)).copied().unwrap_or('\0');

            if *block_comment {
                if ch == '*' && next == '/' {
                    *block_comment = false;
                    index = index.saturating_add(2);

                    continue;
                }

                index = index.saturating_add(1);

                continue;
            }

            if !in_string && !in_char && ch == '/' && next == '/' {
                break;
            }

            if !in_string && !in_char && ch == '/' && next == '*' {
                *block_comment = true;
                index = index.saturating_add(2);

                continue;
            }

            if ch == '"' && !in_char {
                in_string = !in_string;
            }

            if ch == '\'' && !in_string {
                in_char = !in_char;
            }

            result.push(ch);
            index = index.saturating_add(1);
        }

        result
    }

    #[inline]
    pub fn clean_identifier(value: &str) -> String {
        let mut result: String = String::with_capacity(value.len());

        for ch in value.trim().chars() {
            if ch == '_' || ch.is_ascii_alphanumeric() {
                result.push(ch);

                continue;
            }

            break;
        }

        result
    }

    #[inline]
    pub fn clean_type(value: &str) -> String {
        let mut result: String = String::with_capacity(value.len());

        for ch in value.trim().chars() {
            if ch == '=' || ch == ',' || ch == ';' || ch == '{' || ch == '@' {
                break;
            }

            result.push(ch);
        }

        result.trim().to_string()
    }
}

impl LSPLexing {
    pub fn scan_declaration_fallback(
        lines: &[&str],
        line_index: usize,
        reference: &str,
        uri: &str,
    ) -> Option<Value> {
        for (candidate_line_index, candidate_line) in
            lines.iter().enumerate().take(line_index + 1).rev()
        {
            let trimmed: &str = candidate_line.trim_start();
            let is_declaration: bool = trimmed.starts_with("var ")
                || trimmed.starts_with("const ")
                || trimmed.starts_with("static ")
                || trimmed.starts_with("fn ")
                || trimmed.starts_with("struct ")
                || trimmed.starts_with("enum ")
                || trimmed.starts_with("type ")
                || trimmed.starts_with("import ");

            if !is_declaration {
                continue;
            }

            let Some(start) = candidate_line.find(reference) else {
                continue;
            };

            let end: usize = start.saturating_add(reference.len());
            let candidate_line: u64 = candidate_line_index.try_into().unwrap_or(u64::MAX);

            return Some(serde_json::json!({
                "uri": uri,
                "range": {
                    "start": {
                        "line": candidate_line,
                        "character": start
                    },
                    "end": {
                        "line": candidate_line,
                        "character": end
                    }
                }
            }));
        }

        None
    }
}

impl LSPLexing {
    pub fn find_active_call_open_paren(prefix: &str) -> Option<usize> {
        let mut stack: Vec<usize> = Vec::with_capacity(8);
        let mut in_string: bool = false;
        let mut in_char: bool = false;
        let mut escaped: bool = false;

        for (index, ch) in prefix.char_indices() {
            if escaped {
                escaped = false;

                continue;
            }

            if (in_string || in_char) && ch == '\\' {
                escaped = true;

                continue;
            }

            if ch == '"' && !in_char {
                in_string = !in_string;

                continue;
            }

            if ch == '\'' && !in_string {
                in_char = !in_char;

                continue;
            }

            if in_string || in_char {
                continue;
            }

            if ch == '(' {
                stack.push(index);
            } else if ch == ')' {
                stack.pop();
            }
        }

        stack.pop()
    }

    pub fn find_block_end(lines: &[&str], start: usize) -> u64 {
        let mut depth: u64 = 0;
        let mut saw_open: bool = false;
        let mut line_index: usize = start;
        let mut block_comment: bool = false;

        while line_index < lines.len() {
            let line: String = Self::clean_line_comments(lines[line_index], &mut block_comment);

            for ch in line.chars() {
                if ch == '{' {
                    saw_open = true;
                    depth = depth.saturating_add(1);
                }

                if ch == '}' {
                    depth = depth.saturating_sub(1);

                    if saw_open && depth == 0 {
                        return line_index.try_into().unwrap_or(u64::MAX);
                    }
                }
            }

            if saw_open {
                line_index = line_index.saturating_add(1);

                continue;
            }

            if line.contains(';') {
                return line_index.try_into().unwrap_or(u64::MAX);
            }

            line_index = line_index.saturating_add(1);
        }

        lines.len().try_into().unwrap_or(u64::MAX)
    }

    #[inline]
    pub fn find_scope_end(line_depths: &[u64], start: usize, depth: u64) -> u64 {
        let mut line_index: usize = start.saturating_add(1);

        while line_index < line_depths.len() {
            let line_depth: u64 = line_depths[line_index];

            if line_depth < depth {
                return line_index.try_into().unwrap_or(u64::MAX);
            }

            line_index = line_index.saturating_add(1);
        }

        line_depths.len().try_into().unwrap_or(u64::MAX)
    }
}

impl LSPLexing {
    pub fn get_previous_qualified_module_path(source: &str) -> Option<String> {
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
            return None;
        }

        chars.reverse();

        let path: String = chars.into_iter().collect();
        let path: &str = path.trim_matches(':');

        if path.is_empty() {
            None
        } else {
            Some(path.to_string())
        }
    }

    pub fn get_previous_identifier_before_cursor(source: &str) -> Option<String> {
        let mut chars: Vec<char> = Vec::with_capacity(32);

        for ch in source.chars().rev() {
            if ch == '_' || ch.is_ascii_alphanumeric() {
                chars.push(ch);

                continue;
            }

            if !chars.is_empty() {
                break;
            }
        }

        if chars.is_empty() {
            return None;
        }

        chars.reverse();

        Some(chars.into_iter().collect())
    }
}

impl LSPLexing {
    pub fn get_symbol_selection(symbol: &Symbol, lines: &[&str]) -> (u64, u64, u64) {
        let line: u64 = symbol.get_declaration_line();
        let line_index: usize = line.try_into().unwrap_or(usize::MAX);
        let source_line: &str = lines.get(line_index).copied().unwrap_or_default();
        let fallback_start: u64 = source_line
            .find(symbol.get_name())
            .unwrap_or(0)
            .try_into()
            .unwrap_or(u64::MAX);

        let start: u64 = if symbol.get_declaration_start() == 0 && fallback_start != 0 {
            fallback_start
        } else {
            symbol.get_declaration_start()
        };

        let end: u64 = if symbol.get_declaration_end() == 0 {
            start.saturating_add(symbol.get_name().len().try_into().unwrap_or(u64::MAX))
        } else {
            symbol.get_declaration_end()
        };

        (line, start, end)
    }

    pub fn get_symbol_location_text(uri: &str, symbol: &Symbol, lines: &[&str]) -> Value {
        let (line, start, end): (u64, u64, u64) = Self::get_symbol_selection(symbol, lines);

        serde_json::json!({
            "uri": uri,
            "range": {
                "start": {
                    "line": line,
                    "character": start
                },
                "end": {
                    "line": line,
                    "character": end
                }
            }
        })
    }
}

impl LSPLexing {
    pub fn strip_trailing_generic_args(source: &str) -> &str {
        let source: &str = source.trim_end();

        if !source.ends_with(']') {
            return source;
        }

        let mut depth: usize = 0;

        for (index, ch) in source.char_indices().rev() {
            if ch == ']' {
                depth = depth.saturating_add(1);

                continue;
            }

            if ch == '[' {
                depth = depth.saturating_sub(1);

                if depth == 0 {
                    return &source[..index];
                }
            }
        }

        source
    }
}

impl LSPLexing {
    pub fn select_hover_reference_range(
        chars: &[char],
        character_index: usize,
    ) -> Option<(usize, usize)> {
        let mut start: usize = character_index.min(chars.len().saturating_sub(1));
        let mut end: usize = character_index.min(chars.len());

        if start < chars.len() && !Self::is_hover_reference_char(chars[start]) {
            if start > 0 && Self::is_hover_reference_char(chars[start - 1]) {
                start = start.saturating_sub(1);
                end = start.saturating_add(1);
            } else {
                return None;
            }
        }

        while start > 0 && Self::is_hover_reference_char(chars[start - 1]) {
            start = start.saturating_sub(1);
        }

        while end < chars.len() && Self::is_hover_reference_char(chars[end]) {
            end = end.saturating_add(1);
        }

        Some((start, end))
    }
}

impl LSPLexing {
    pub fn get_document_line_depth(lines: &[&str]) -> Vec<u64> {
        let mut line_depths: Vec<u64> = Vec::with_capacity(lines.len());
        let mut depth: u64 = 0;
        let mut block_comment: bool = false;

        for line in lines {
            let line: String = Self::clean_line_comments(line, &mut block_comment);

            line_depths.push(depth);

            for ch in line.chars() {
                if ch == '{' {
                    depth = depth.saturating_add(1);
                }

                if ch == '}' {
                    depth = depth.saturating_sub(1);
                }
            }
        }

        line_depths
    }
}

impl LSPLexing {
    #[inline]
    pub fn is_hover_reference_char(ch: char) -> bool {
        ch == '_' || ch.is_ascii_alphanumeric() || ch == ':' || ch == '@'
    }
}
