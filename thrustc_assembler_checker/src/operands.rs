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

use crate::arch::x86_64::registers::RegisterInfo;

#[derive(Debug, Clone)]
pub struct RegisterReference {
    name: String,
    has_percent: bool,
}

impl RegisterReference {
    pub fn new(name: String, has_percent: bool) -> Self {
        Self { name, has_percent }
    }
}

impl RegisterReference {
    #[inline]
    pub fn get_name(&self) -> &str {
        &self.name
    }

    #[inline]
    pub const fn has_percent(&self) -> bool {
        self.has_percent
    }
}

impl RegisterReference {
    #[inline]
    pub fn set_name(&mut self, name: String) {
        self.name = name;
    }

    #[inline]
    pub fn set_has_percent(&mut self, has_percent: bool) {
        self.has_percent = has_percent;
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AssemblerSyntax {
    Intel,
    ATT,
}

impl AssemblerSyntax {
    #[inline]
    pub const fn is_att_syntax(&self) -> bool {
        matches!(self, Self::ATT)
    }
}

impl AssemblerSyntax {
    #[inline]
    pub fn from_attribute_value(value: &str) -> Self {
        if value.eq_ignore_ascii_case("AT&T") {
            Self::ATT
        } else {
            Self::Intel
        }
    }
}

pub fn collect_register_shapes(assembler: &str, syntax: AssemblerSyntax) -> Vec<RegisterReference> {
    let mut tokens: Vec<RegisterReference> = Vec::new();

    for raw_line in assembler.lines() {
        let line: &str = raw_line.split(';').next().unwrap_or(raw_line);
        let line: &str = line.split('#').next().unwrap_or(line);
        let trimmed: &str = line.trim();

        if trimmed.is_empty() || trimmed.starts_with('.') {
            continue;
        }

        let bytes: &[u8] = trimmed.as_bytes();
        let mut index: usize = 0;

        while index < bytes.len() {
            let current: u8 = bytes[index];

            if current == b'%' {
                if bytes.get(index.saturating_add(1)) == Some(&b'%') {
                    index = index.saturating_add(2);
                    continue;
                }

                let start: usize = index.saturating_add(1);
                let mut end: usize = start;

                while end < bytes.len()
                    && (bytes[end].is_ascii_alphanumeric() || bytes[end] == b'_')
                {
                    end = end.saturating_add(1);
                }

                if end > start {
                    let token: String =
                        String::from_utf8_lossy(&bytes[start..end]).to_ascii_lowercase();

                    if !tokens.iter().any(|reference| reference.get_name() == token) {
                        tokens.push(RegisterReference::new(token, true));
                    }
                }

                index = end.max(index.saturating_add(1));
                continue;
            }

            if current.is_ascii_alphabetic() || current == b'_' {
                let start: usize = index;
                let mut end: usize = index;

                while end < bytes.len()
                    && (bytes[end].is_ascii_alphanumeric() || bytes[end] == b'_')
                {
                    end = end.saturating_add(1);
                }

                let mut look: usize = end;

                while look < bytes.len() && bytes[look].is_ascii_whitespace() {
                    look = look.saturating_add(1);
                }

                if look < bytes.len() && bytes[look] == b':' {
                    index = end;
                    continue;
                }

                let token: String =
                    String::from_utf8_lossy(&bytes[start..end]).to_ascii_lowercase();

                let is_candidate: bool = if syntax.is_att_syntax() {
                    RegisterInfo::find(&token).is_some()
                } else {
                    RegisterInfo::looks_like_register(&token)
                };

                if is_candidate && !tokens.iter().any(|reference| reference.get_name() == token) {
                    tokens.push(RegisterReference::new(token, false));
                }

                index = end;
                continue;
            }

            index = index.saturating_add(1);
        }
    }

    tokens
}
