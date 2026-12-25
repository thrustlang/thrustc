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

use crate::ub::rule::UndefinedBehaviorRule;

pub mod memory_rules;
pub mod rt_rules;
pub mod rule;
pub mod warning;

#[derive(Debug)]
pub struct UndefinedBehaviorAnalyzer {
    rules: Vec<Box<dyn UndefinedBehaviorRule>>,
}

impl UndefinedBehaviorAnalyzer {
    pub fn new() -> Self {
        Self {
            rules: vec![
                Box::new(rt_rules::RuntimeHandlerCopyRule::new()),
                Box::new(rt_rules::RuntimeHandlerReturnRule::new()),
                Box::new(rt_rules::RuntimeHandlerAssignmentRule::new()),
                Box::new(memory_rules::UninitializedMemoryRule::new()),
            ],
        }
    }
}

impl UndefinedBehaviorAnalyzer {
    pub fn analyze(&mut self, node: &Ast) -> Vec<(CompilationIssueCode, warning::UBFound)> {
        let mut found: Vec<(CompilationIssueCode, warning::UBFound)> =
            Vec::with_capacity(self.rules.len());

        for rule in self.rules.iter_mut() {
            if let Some(result) = rule.examine(node) {
                found.push((rule.get_issue_code(), result));
            }
        }

        found
    }
}
