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

use std::collections::HashSet;

use thrustc_ast::Ast;
use thrustc_ast::ast_builtins::AstBuiltin;
use thrustc_code_location::Span;
use thrustc_errors::CompilationIssueCode;
use thrustc_token_type::TokenType;

use crate::context::ArcMemoryContext;
use crate::table::{ArcAliasStatus, ArcAliasTarget, NodeKey};
use crate::ub::context::UndefinedBehaviorContext;
use crate::ub::rule::UndefinedBehaviorRule;
use crate::ub::warning::UBFound;

#[derive(Debug)]
pub struct PointerAliasUseRule;

impl PointerAliasUseRule {
    pub const fn new() -> Self {
        Self
    }
}

impl UndefinedBehaviorRule for PointerAliasUseRule {
    fn get_issue_code(&self) -> CompilationIssueCode {
        CompilationIssueCode::W0041
    }

    fn examine(&mut self, context: &UndefinedBehaviorContext<'_>, node: &Ast) -> Option<UBFound> {
        let memory: &ArcMemoryContext = context.get_memory();
        let query: ArcAliasContext<'_> = ArcAliasContext::new(memory);

        match node {
            Ast::Deref { value, span, .. }
            | Ast::Load {
                source: value,
                span,
                ..
            } => query.dangling_pointer_found(value, *span),
            Ast::Write { source, span, .. } => query.dangling_pointer_found(source, *span),
            Ast::Mutation { source, span, .. } => match source.as_ref() {
                Ast::Property { .. } | Ast::Index { .. } | Ast::Deref { .. } => {
                    query.dangling_pointer_found(source, *span)
                }
                _ => None,
            },
            Ast::BinaryOp {
                left,
                operator: TokenType::Plus | TokenType::Minus,
                right,
                span,
                ..
            } => {
                let pointer_targets: Option<&HashSet<ArcAliasTarget>> = query
                    .resolve_pointer_key(left)
                    .and_then(|pointer| memory.get_aliases().get_targets(&pointer))
                    .or_else(|| {
                        query
                            .resolve_pointer_key(right)
                            .and_then(|pointer| memory.get_aliases().get_targets(&pointer))
                    });

                let pointer_targets = pointer_targets?;

                if pointer_targets.is_empty() {
                    return None;
                }

                Some(UBFound::new_warning(
                    "The raw alias points to a managed value, so pointer arithmetic can bypass ARC tracking.".to_string(),
                    "Use an index or offset with the container API instead of moving the raw pointer.".to_string(),
                    *span,
                ))
            }
            Ast::Builtin { builtin, .. } => match builtin {
                AstBuiltin::MemCpy { src, dst, span, .. }
                | AstBuiltin::MemMove { src, dst, span, .. } => query
                    .dangling_pointer_found(dst, *span)
                    .or_else(|| query.dangling_pointer_found(src, *span)),
                AstBuiltin::MemSet { dst, span, .. } => query.dangling_pointer_found(dst, *span),
                _ => None,
            },
            _ => None,
        }
    }
}

#[derive(Debug)]
pub struct PointerEscapeRule;

impl PointerEscapeRule {
    pub const fn new() -> Self {
        Self
    }
}

impl UndefinedBehaviorRule for PointerEscapeRule {
    fn get_issue_code(&self) -> CompilationIssueCode {
        CompilationIssueCode::W0041
    }

    fn examine(&mut self, context: &UndefinedBehaviorContext<'_>, node: &Ast) -> Option<UBFound> {
        let Ast::Return {
            expression: Some(expression),
            span,
            ..
        } = node
        else {
            return None;
        };

        let memory: &ArcMemoryContext = context.get_memory();
        let query: ArcAliasContext<'_> = ArcAliasContext::new(memory);

        let pointer_targets: Option<&HashSet<ArcAliasTarget>> = query
            .resolve_pointer_key(expression)
            .and_then(|pointer| memory.get_aliases().get_targets(&pointer));

        if pointer_targets.is_some_and(|targets| !targets.is_empty()) {
            return Some(UBFound::new_warning(
                "Returning this raw pointer alias lets the caller reach a managed value outside ARC tracking.".to_string(),
                "Return the managed value itself, or copy it explicitly with its copy constructor.".to_string(),
                *span,
            ));
        }

        if query.resolve_address_slot(expression).is_some() {
            return Some(UBFound::new_warning(
                "Returning the address of this local managed value leaves a dangling pointer when the function returns.".to_string(),
                "Return the managed value itself, or copy it explicitly before returning.".to_string(),
                *span,
            ));
        }

        None
    }
}

#[derive(Debug)]
pub struct ArcAliasContext<'query> {
    context: &'query ArcMemoryContext,
}

impl<'query> ArcAliasContext<'query> {
    #[inline]
    pub fn new(context: &'query ArcMemoryContext) -> Self {
        Self { context }
    }
}

impl<'query> ArcAliasContext<'query> {
    pub fn resolve_pointer_key(&self, node: &Ast) -> Option<NodeKey> {
        match node {
            Ast::Group { node, .. } => self.resolve_pointer_key(node),
            Ast::As { from, .. } => self.resolve_pointer_key(from),
            Ast::Load { source, .. } => self.resolve_pointer_key(source),
            Ast::Deref { value, .. } => self.resolve_pointer_key(value),
            Ast::Property { source, .. } => self.resolve_pointer_key(source),
            Ast::Index { source, .. } => self.resolve_pointer_key(source),
            Ast::Reference { name, .. } => self.context.find_local(name).cloned(),
            _ => None,
        }
    }

    pub fn resolve_address_slot(&self, node: &Ast) -> Option<NodeKey> {
        match node {
            Ast::Group { node, .. } => self.resolve_address_slot(node),
            Ast::As { from, .. } => self.resolve_address_slot(from),
            Ast::GetLocation { expr, .. } => self.resolve_address_slot(expr),
            Ast::Address { source, .. } => self.resolve_address_slot(source),
            Ast::Reference { name, .. } => self.context.find_local(name).cloned(),
            _ => None,
        }
    }
}

impl<'query> ArcAliasContext<'query> {
    pub fn dangling_pointer_found(&self, node: &Ast, span: Span) -> Option<UBFound> {
        let pointer: NodeKey = self.resolve_pointer_key(node)?;

        if self.context.get_aliases().get_status(&pointer) != Some(ArcAliasStatus::Dangling) {
            return None;
        }

        Some(UBFound::new_warning(
            "The raw pointer points to a managed value that was already moved or released."
                .to_string(),
            "Use the managed value directly, or make an explicit copy with its copy constructor."
                .to_string(),
            span,
        ))
    }
}
