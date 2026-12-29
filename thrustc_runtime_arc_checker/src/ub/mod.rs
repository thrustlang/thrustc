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

use crate::context::ArcMemoryContext;
use crate::error::UBFound;
use crate::ub::alias_rules::{PointerAliasUseRule, PointerEscapeRule};
use crate::ub::rule::UndefinedBehaviorRule;

pub mod alias_rules;
pub mod copy_analyzer;
pub mod copy_rules;
pub mod rule;

#[derive(Debug)]
pub struct UndefinedBehaviorAnalyzer {
    rules: Vec<Box<dyn UndefinedBehaviorRule>>,
}

impl UndefinedBehaviorAnalyzer {
    pub fn new() -> Self {
        Self {
            rules: vec![
                Box::new(PointerAliasUseRule::new()),
                Box::new(PointerEscapeRule::new()),
            ],
        }
    }
}

impl UndefinedBehaviorAnalyzer {
    pub fn analyze(
        &mut self,
        context: &ArcMemoryContext,
        node: &Ast,
    ) -> Vec<(CompilationIssueCode, UBFound)> {
        let mut found: Vec<(CompilationIssueCode, UBFound)> = Vec::with_capacity(self.rules.len());

        for rule in self.rules.iter_mut() {
            if let Some(result) = rule.examine(context, node) {
                found.push((rule.get_issue_code(), result));
            }
        }

        found
    }
}
