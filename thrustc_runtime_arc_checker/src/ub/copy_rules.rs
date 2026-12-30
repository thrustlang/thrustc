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

use crate::context::ArcMemoryContext;
use crate::error::ArcCopyIssue;
use crate::table::{ArcCopyTaint, NodeKey};

#[derive(Debug)]
pub struct ArcCopyRule;

impl ArcCopyRule {
    #[inline]
    pub const fn new() -> Self {
        Self
    }
}

impl ArcCopyRule {
    pub fn classify_copy_type(&self, kind: &Type) -> ArcCopyTaint {
        let stripped: Type = kind.remove_all_constant_type();

        match &stripped {
            Type::Ptr {
                subtype: Some(subtype),
                ..
            } => {
                if std_type::type_needs_deep_copy(subtype) {
                    ArcCopyTaint::ManagedCopy(subtype.as_ref().remove_all_constant_type())
                } else {
                    ArcCopyTaint::Safe
                }
            }
            Type::Ptr { subtype: None, .. } => ArcCopyTaint::Unknown,
            _ if std_type::type_needs_deep_copy(&stripped) => ArcCopyTaint::ManagedCopy(stripped),
            _ => ArcCopyTaint::Safe,
        }
    }
}

impl ArcCopyRule {
    pub fn classify_copy_expression(&self, node: &Ast, context: &ArcMemoryContext) -> ArcCopyTaint {
        match node {
            Ast::Group { node, .. } => self.classify_copy_expression(node, context),
            Ast::As { from, .. } => {
                let source_taint: ArcCopyTaint = self.classify_copy_expression(from, context);

                if matches!(source_taint, ArcCopyTaint::Safe) {
                    self.classify_copy_type(node.get_any_type())
                } else {
                    source_taint
                }
            }

            Ast::Reference { name, kind, .. } => context
                .find_local(name)
                .and_then(|key: &NodeKey| context.get_copy_taint(key))
                .cloned()
                .unwrap_or_else(|| self.classify_copy_type(kind)),

            Ast::Property { source, .. }
            | Ast::Index { source, .. }
            | Ast::Deref { value: source, .. }
            | Ast::Load { source, .. }
            | Ast::Address { source, .. }
            | Ast::GetLocation { expr: source, .. } => {
                let source_taint: ArcCopyTaint = self.classify_copy_expression(source, context);

                if matches!(source_taint, ArcCopyTaint::Safe) {
                    self.classify_copy_type(node.get_any_type())
                } else {
                    source_taint
                }
            }
            _ => self.classify_copy_type(node.get_any_type()),
        }
    }
}

impl ArcCopyRule {
    #[inline]
    fn has_managed_copy_taint(&self, node: &Ast, context: &ArcMemoryContext) -> bool {
        !matches!(
            self.classify_copy_expression(node, context),
            ArcCopyTaint::Safe
        )
    }
}

impl ArcCopyRule {
    pub fn examine_raw_copy(&self, node: &Ast, context: &ArcMemoryContext) -> Option<ArcCopyIssue> {
        match node {
            Ast::Builtin {
                builtin: AstBuiltin::MemCpy { src, dst, span, .. },
                ..
            }
            | Ast::Builtin {
                builtin: AstBuiltin::MemMove { src, dst, span, .. },
                ..
            } => {
                if !self.has_managed_copy_taint(src, context)
                    && !self.has_managed_copy_taint(dst, context)
                {
                    return None;
                }

                Some(ArcCopyIssue::new(
                    "Raw memory copying duplicates managed handles.".to_string(),
                    "Copy the value with its copy constructor instead.".to_string(),
                    *span,
                ))
            }
            Ast::Call {
                name, args, span, ..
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
                    if self.has_managed_copy_taint(argument, context) {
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
