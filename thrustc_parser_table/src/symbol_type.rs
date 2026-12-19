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
use thrustc_typesystem::{
    Type, type_metadata::StructTypeMetadata, type_modificators::StructureTypeModificator,
};

#[derive(Debug)]
pub enum SymbolType<'ty> {
    Borrowed(&'ty Type),
    Struct {
        name: &'ty str,
        fields: &'ty [(String, Type, u32, Span)],
        metadata: &'ty StructTypeMetadata,
    },
    Function {
        return_type: &'ty Type,
        parameter_types: &'ty [Type],
        has_ignore: bool,
    },
    Unresolved {
        hint: &'ty str,
    },
}

impl std::fmt::Display for SymbolType<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SymbolType::Borrowed(kind) => write!(f, "{}", kind),
            SymbolType::Unresolved { hint } => write!(f, "unresolved[{}]", hint),
            SymbolType::Function {
                return_type,
                parameter_types,
                has_ignore,
            } => {
                let has_llvm_ignore: &str = if *has_ignore { "<ignore>" } else { "" };

                let mut parameters: std::iter::Peekable<std::slice::Iter<'_, Type>> =
                    parameter_types.iter().peekable();

                write!(f, "Fn{}[", has_llvm_ignore)?;

                while let Some(parameter) = parameters.next() {
                    write!(f, "{}", parameter)?;

                    if parameters.peek().is_some() {
                        write!(f, ", ")?;
                    }
                }

                write!(f, "] -> {}", return_type)
            }
            SymbolType::Struct {
                name,
                fields,
                metadata,
            } => {
                let modifications: &StructureTypeModificator =
                    metadata.get_struct_type_modificator();

                let has_llvm_packed_attribute: &str = if modifications.llvm().is_packed() {
                    "<packed>"
                } else {
                    ""
                };

                let llvm_alignment_attribute: String =
                    if let Some(align) = modifications.llvm().align() {
                        format!("<align({align})>")
                    } else {
                        String::new()
                    };

                write!(
                    f,
                    "struct {}{}{} {{ ",
                    name, has_llvm_packed_attribute, llvm_alignment_attribute
                )?;

                for field in fields.iter() {
                    write!(f, "{} ", field.1)?;
                }

                write!(f, "}}")
            }
        }
    }
}
