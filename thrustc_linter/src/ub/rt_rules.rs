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
use thrustc_ast::ast_metadata::ReferenceType;
use thrustc_errors::CompilationIssueCode;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeStructExtensions};

use super::rule::UndefinedBehaviorRule;
use super::warning::UBFound;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RuntimeHandler {
    Rc,
    Arc,
}

impl RuntimeHandler {
    pub fn identify_type_as_std_rt(ty: &Type) -> Option<RuntimeHandler> {
        let stripped: Type = ty.remove_all_constant_type();

        let name: &str = stripped.get_struct_name()?;

        let origin: &thrustc_typesystem::type_metadata::StructTypeOrigin =
            stripped.get_struct_origin()?;

        let module_path: &str = origin.get_module_path();

        if module_path == "std::rt::rc" && name == "Rc" {
            return Some(RuntimeHandler::Rc);
        }

        if module_path == "std::rt::arc" && name == "Arc" {
            return Some(RuntimeHandler::Arc);
        }

        None
    }
}

impl RuntimeHandler {
    #[inline]
    pub fn get_clone_hint(&self) -> &'static str {
        match self {
            RuntimeHandler::Rc => "rc::clone",
            RuntimeHandler::Arc => "arc::clone",
        }
    }
}

#[derive(Debug)]
pub struct RuntimeHandlerCopyRule;

impl RuntimeHandlerCopyRule {
    pub const fn new() -> Self {
        Self
    }
}

impl UndefinedBehaviorRule for RuntimeHandlerCopyRule {
    fn get_issue_code(&self) -> CompilationIssueCode {
        CompilationIssueCode::W0034
    }

    fn examine(&mut self, node: &Ast) -> Option<UBFound> {
        let Ast::Var {
            kind,
            value: Some(value),
            span,
            ..
        } = node
        else {
            return None;
        };

        RuntimeHandler::identify_type_as_std_rt(kind)?;

        let mut source: &Ast = value;

        while let Ast::Group { node, .. } = source {
            source = node;
        }

        let Ast::Reference {
            kind: source_kind, ..
        } = source
        else {
            return None;
        };

        let source_handle: RuntimeHandler = RuntimeHandler::identify_type_as_std_rt(source_kind)?;

        Some(UBFound::new(
            "Copying a runtime handle does not retain it. Both copies release the same box, so the second release operates on freed memory.".to_string(),
            format!(
                "Use '{}' to share the handle, or avoid copying it.",
                source_handle.get_clone_hint()
            ),
            *span,
        ))
    }
}

#[derive(Debug)]
pub struct RuntimeHandlerReturnRule;

impl RuntimeHandlerReturnRule {
    pub const fn new() -> Self {
        Self
    }
}

impl UndefinedBehaviorRule for RuntimeHandlerReturnRule {
    fn get_issue_code(&self) -> CompilationIssueCode {
        CompilationIssueCode::W0035
    }

    fn examine(&mut self, node: &Ast) -> Option<UBFound> {
        let Ast::Return {
            expression: Some(expression),
            ..
        } = node
        else {
            return None;
        };

        let mut source: &Ast = expression;

        while let Ast::Group { node, .. } = source {
            source = node;
        }

        let Ast::Reference {
            kind,
            metadata,
            span,
            ..
        } = source
        else {
            return None;
        };

        let handle: RuntimeHandler = RuntimeHandler::identify_type_as_std_rt(kind)?;

        let (message, help): (String, String) = match metadata.get_type() {
            ReferenceType::Local => (
                "Returning a runtime handle local does not move it: the release pass frees the box before the function returns, leaving the returned handle dangling.".to_string(),
                format!("Return '{}' of the local instead.", handle.get_clone_hint()),
            ),

            ReferenceType::Parameter => (
                "Returning a borrowed runtime handle parameter gives the caller a second owner of the same box.".to_string(),
                format!("Return '{}' of the parameter instead.", handle.get_clone_hint()),
            ),

            _ => return None,
        };

        Some(UBFound::new(message, help, *span))
    }
}

#[derive(Debug)]
pub struct RuntimeHandlerAssignmentRule;

impl RuntimeHandlerAssignmentRule {
    pub const fn new() -> Self {
        Self
    }
}

impl UndefinedBehaviorRule for RuntimeHandlerAssignmentRule {
    fn get_issue_code(&self) -> CompilationIssueCode {
        CompilationIssueCode::W0036
    }

    fn examine(&mut self, node: &Ast) -> Option<UBFound> {
        let Ast::Mutation {
            source,
            value,
            span,
            ..
        } = node
        else {
            return None;
        };

        let mut target: &Ast = source;

        while let Ast::Group { node, .. } = target {
            target = node;
        }

        let Ast::Reference { kind, .. } = target else {
            return None;
        };

        RuntimeHandler::identify_type_as_std_rt(kind)?;

        let mut assigned: &Ast = value;

        while let Ast::Group { node, .. } = assigned {
            assigned = node;
        }

        let Ast::Reference {
            kind: assigned_kind,
            ..
        } = assigned
        else {
            return None;
        };

        let assigned_handle: RuntimeHandler =
            RuntimeHandler::identify_type_as_std_rt(assigned_kind)?;

        Some(UBFound::new(
            "Assigning a runtime handle does not retain it. The destination and the source release the same box, so one of the releases operates on freed memory.".to_string(),
            format!(
                "Use '{}' to share the handle.",
                assigned_handle.get_clone_hint()
            ),
            *span,
        ))
    }
}
