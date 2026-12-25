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
use thrustc_errors::CompilationIssueCode;

use super::rule::UndefinedBehaviorRule;
use super::warning::UBFound;

#[derive(Debug)]
pub struct UninitializedMemoryRule;

impl UninitializedMemoryRule {
    pub const fn new() -> Self {
        Self
    }
}

impl UndefinedBehaviorRule for UninitializedMemoryRule {
    fn get_issue_code(&self) -> CompilationIssueCode {
        CompilationIssueCode::W0038
    }

    fn examine(&mut self, node: &Ast) -> Option<UBFound> {
        let Ast::Var {
            name,
            value: None,
            metadata,
            span,
            ..
        } = node
        else {
            return None;
        };

        if !metadata.is_unitialized() {
            return None;
        }

        Some(UBFound::new(
            format!(
                "Uninitialized memory is not allowed: '{}' has no initial value.",
                name
            ),
            format!(
                "Initialize '{}' in its declaration or assign a value before reading it.",
                name
            ),
            *span,
        ))
    }
}
