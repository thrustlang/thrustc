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
use thrustc_ast::ast_builtins::AstBuiltin;
use thrustc_ast::traits::AstGetType;
use thrustc_typesystem::Type;
use thrustc_typesystem::std_type;
use thrustc_typesystem::traits::ConstantTypeExtensions;

use crate::error::ArcCopyIssue;

#[derive(Debug)]
pub struct ArcCopyRule;

impl ArcCopyRule {
    #[inline]
    pub const fn new() -> Self {
        Self
    }
}

impl ArcCopyRule {
    fn raw_copy_type(&self, node: &Ast) -> Option<Type> {
        match node {
            Ast::Group { node, .. } => self.raw_copy_type(node),
            Ast::As { from, .. } => {
                let kind: Type = from.get_any_type().remove_all_constant_type();

                match kind {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => Some(subtype.as_ref().remove_all_constant_type()),
                    _ => Some(kind),
                }
            }
            Ast::Property { kind, .. } | Ast::Index { kind, .. } => {
                let stripped: Type = kind.remove_all_constant_type();

                match stripped {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => Some(subtype.as_ref().remove_all_constant_type()),
                    _ => Some(stripped),
                }
            }
            _ => {
                let kind: Type = node.get_any_type().remove_all_constant_type();

                match kind {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => Some(subtype.as_ref().remove_all_constant_type()),
                    _ => Some(kind),
                }
            }
        }
    }

    pub fn examine_raw_copy(&self, node: &Ast) -> Option<ArcCopyIssue> {
        match node {
            Ast::Builtin {
                builtin: AstBuiltin::MemCpy { src, dst, span, .. },
                ..
            }
            | Ast::Builtin {
                builtin: AstBuiltin::MemMove { src, dst, span, .. },
                ..
            } => {
                let source_type: Option<Type> = self.raw_copy_type(src);
                let destination_type: Option<Type> = self.raw_copy_type(dst);
                let needs_copy: bool = source_type
                    .as_ref()
                    .is_some_and(std_type::type_needs_deep_copy)
                    || destination_type
                        .as_ref()
                        .is_some_and(std_type::type_needs_deep_copy);

                if !needs_copy {
                    return None;
                }

                Some(ArcCopyIssue::new(
                    "Raw memory copying duplicates managed handles.".to_string(),
                    "Copy the value with its copy constructor instead.".to_string(),
                    *span,
                ))
            }
            Ast::Call {
                name,
                args,
                span,
                ..
            } => {
                let raw_copy: bool = name.ends_with("copyMemory")
                    || name.ends_with("moveMemory")
                    || name.ends_with("cMemcpy")
                    || name.ends_with("cMemmove")
                    || name == "memcpy"
                    || name == "memmove";

                if !raw_copy {
                    return None;
                }

                for argument in args.iter() {
                    let argument_type: Option<Type> = self.raw_copy_type(argument);

                    if argument_type.as_ref().is_some_and(std_type::type_needs_deep_copy) {
                        return Some(ArcCopyIssue::new(
                            "Raw memory copying duplicates managed handles.".to_string(),
                            "Copy the value with its copy constructor instead.".to_string(),
                            *span,
                        ));
                    }
                }

                None
            }
            _ => None,
        }
    }
}
