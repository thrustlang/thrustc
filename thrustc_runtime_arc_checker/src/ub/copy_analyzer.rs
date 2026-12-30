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

use std::collections::{HashMap, HashSet};

use thrustc_ast::Ast;
use thrustc_ast::ast_builtins::AstBuiltin;
use thrustc_ast::traits::{AstCodeLocation, AstGetType};
use thrustc_code_location::Span;
use thrustc_typesystem::Type;
use thrustc_typesystem::std_type;
use thrustc_typesystem::traits::ConstantTypeExtensions;

use crate::error::ArcCopyIssue;

#[derive(Debug)]
pub struct ArcCopyAnalyzer {
    copy_constructor_types: HashSet<String>,
    variables: HashMap<String, bool>,
    issue: Option<ArcCopyIssue>,
}

impl ArcCopyAnalyzer {
    fn new(copy_constructor_types: &HashSet<String>) -> Self {
        Self {
            copy_constructor_types: copy_constructor_types.clone(),
            variables: HashMap::new(),
            issue: None,
        }
    }
}

impl ArcCopyAnalyzer {
    pub fn analyze_copy_constructor_function(
        function: &Ast,
        copy_constructor_types: &HashSet<String>,
    ) -> Option<ArcCopyIssue> {
        let mut analyzer: ArcCopyAnalyzer = Self::new(copy_constructor_types);

        analyzer.analyze_function(function);
        analyzer.issue.take()
    }
}

impl ArcCopyAnalyzer {
    fn report_violation(&mut self, kind: &Type, span: Span) {
        if self.issue.is_some() {
            return;
        }

        let stripped: Type = kind.remove_all_constant_type();

        if !std_type::type_needs_deep_copy(&stripped) {
            return;
        }

        let _ = &self.copy_constructor_types;

        self.issue = Some(ArcCopyIssue::new(
            "This copy constructor duplicates managed fields without invoking their copy constructors."
                .to_string(),
            "Call each managed field's copy constructor or explicit copy function.".to_string(),
            span,
        ));
    }
}

impl ArcCopyAnalyzer {
    #[inline]
    fn merge_branch_states(
        &mut self,
        merged: &mut Option<HashMap<String, bool>>,
        branch: HashMap<String, bool>,
    ) {
        match merged {
            None => {
                *merged = Some(branch);
            }
            Some(existing) => {
                for (name, tainted) in branch.iter() {
                    existing
                        .entry(name.clone())
                        .and_modify(|current| *current = *current || *tainted)
                        .or_insert(*tainted);
                }
            }
        }
    }
}

impl ArcCopyAnalyzer {
    fn analyze_function(&mut self, node: &Ast) {
        let Ast::Function {
            parameters, body, ..
        } = node
        else {
            return;
        };

        for parameter in parameters.iter() {
            if let Ast::FunctionParameter { name, kind, .. } = parameter {
                let tainted: bool = std_type::type_needs_deep_copy(kind);

                self.variables.insert(name.clone(), tainted);
            }
        }

        if let Some(body) = body {
            self.analyze_stmt(body);
        }
    }

    fn root_variable_name<'node>(&self, node: &'node Ast) -> Option<&'node str> {
        match node {
            Ast::Reference { name, .. } => Some(name.as_str()),
            Ast::Property { source, .. }
            | Ast::Index { source, .. }
            | Ast::Deref { value: source, .. }
            | Ast::Load { source, .. }
            | Ast::As { from: source, .. }
            | Ast::Group { node: source, .. } => self.root_variable_name(source),
            _ => None,
        }
    }

    fn analyze_stmt(&mut self, node: &Ast) {
        if self.issue.is_some() {
            return;
        }

        match node {
            Ast::Function { .. } => self.analyze_function(node),
            Ast::Block { nodes, post, .. } => {
                for statement in nodes.iter() {
                    self.analyze_stmt(statement);
                }

                for statement in post.iter() {
                    self.analyze_stmt(statement);
                }
            }
            Ast::Var {
                name, kind, value, ..
            } => {
                let tainted: bool = match value {
                    Some(value) => self.analyze_expr(value),
                    None => false,
                };

                let _ = kind;

                self.variables.insert((*name).to_string(), tainted);
            }
            Ast::Mutation {
                source,
                value,
                span,
                ..
            } => {
                self.analyze_expr(source);

                let value_tainted: bool = self.analyze_expr(value);

                if let Ast::Reference { name, .. } = source.as_ref() {
                    self.variables.insert(name.clone(), value_tainted);

                    return;
                }

                let target_kind: Type = source.get_any_type().clone();
                let stripped_target: Type = target_kind.remove_all_constant_type();
                let target_type: Type = match stripped_target {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => subtype.as_ref().remove_all_constant_type(),
                    other => other,
                };

                if value_tainted && std_type::type_needs_deep_copy(&target_type) {
                    self.report_violation(&target_type, *span);

                    return;
                }

                if value_tainted {
                    if let Some(root_name) = self.root_variable_name(source) {
                        self.variables.insert(root_name.to_string(), true);
                    }
                }
            }
            Ast::Write {
                source,
                write_value,
                write_type,
                span,
                ..
            } => {
                self.analyze_expr(source);

                let value_tainted: bool = self.analyze_expr(write_value);
                let stripped_target: Type = write_type.remove_all_constant_type();
                let target_type: Type = match stripped_target {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => subtype.as_ref().remove_all_constant_type(),
                    other => other,
                };

                if value_tainted && std_type::type_needs_deep_copy(&target_type) {
                    self.report_violation(&target_type, *span);
                }
            }
            Ast::If {
                condition,
                then_branch,
                else_if_branch,
                else_branch,
                ..
            } => {
                self.analyze_expr(condition);

                let entry: HashMap<String, bool> = self.variables.clone();

                let mut merged: Option<HashMap<String, bool>> = None;

                self.analyze_stmt(then_branch);

                let then_state: HashMap<String, bool> = self.variables.clone();

                self.merge_branch_states(&mut merged, then_state);

                for branch in else_if_branch.iter() {
                    self.variables = entry.clone();
                    self.analyze_stmt(branch);

                    let branch_state: HashMap<String, bool> = self.variables.clone();

                    self.merge_branch_states(&mut merged, branch_state);
                }

                if let Some(else_branch) = else_branch {
                    self.variables = entry.clone();
                    self.analyze_stmt(else_branch);

                    let else_state: HashMap<String, bool> = self.variables.clone();

                    self.merge_branch_states(&mut merged, else_state);
                } else {
                    self.merge_branch_states(&mut merged, entry);
                }

                self.variables = merged.unwrap_or_default();
            }
            Ast::Elif {
                condition, block, ..
            } => {
                self.analyze_expr(condition);
                self.analyze_stmt(block);
            }
            Ast::Else { block, .. } => self.analyze_stmt(block),
            Ast::For {
                local,
                condition,
                actions,
                block,
                ..
            } => {
                self.analyze_stmt(local);
                self.analyze_expr(condition);
                self.analyze_stmt(actions);
                self.analyze_loop_block(block);
            }
            Ast::While {
                variable,
                condition,
                block,
                ..
            } => {
                if let Some(variable) = variable {
                    self.analyze_stmt(variable);
                }

                self.analyze_expr(condition);
                self.analyze_loop_block(block);
            }
            Ast::Loop { block, .. } => self.analyze_loop_block(block),
            Ast::Defer { node, .. } => self.analyze_stmt(node),
            Ast::Return {
                expression, kind, ..
            } => {
                let Some(expression) = expression else {
                    return;
                };

                let tainted: bool = self.analyze_expr(expression);
                let stripped_return: Type = kind.remove_all_constant_type();

                let return_type: Type = match stripped_return {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => subtype.as_ref().remove_all_constant_type(),
                    other => other,
                };

                let stripped_expression: Type =
                    expression.get_any_type().remove_all_constant_type();

                let expression_type: Type = match stripped_expression {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => subtype.as_ref().remove_all_constant_type(),
                    other => other,
                };

                if tainted
                    && (std_type::type_needs_deep_copy(&return_type)
                        || std_type::type_needs_deep_copy(&expression_type))
                {
                    let target_type: Type = if std_type::type_needs_deep_copy(&expression_type) {
                        expression_type
                    } else {
                        return_type
                    };

                    self.report_violation(&target_type, expression.get_code_location());
                }
            }
            Ast::Continue { .. }
            | Ast::ContinueAll { .. }
            | Ast::Break { .. }
            | Ast::BreakAll { .. }
            | Ast::Unreachable { .. }
            | Ast::Struct { .. }
            | Ast::Import { .. }
            | Ast::ImportC { .. }
            | Ast::CustomType { .. }
            | Ast::Enum { .. }
            | Ast::Static { .. }
            | Ast::Const { .. }
            | Ast::CompilerIntrinsic { .. }
            | Ast::AssemblerFunction { .. } => {}
            _ => {
                self.analyze_expr(node);
            }
        }
    }

    fn analyze_loop_block(&mut self, block: &Ast) {
        let entry: HashMap<String, bool> = self.variables.clone();

        let mut merged: Option<HashMap<String, bool>> = None;

        self.merge_branch_states(&mut merged, entry);
        self.analyze_stmt(block);

        let body_state: HashMap<String, bool> = self.variables.clone();

        self.merge_branch_states(&mut merged, body_state);

        self.variables = merged.unwrap_or_default();
    }

    fn analyze_expr(&mut self, node: &Ast) -> bool {
        if self.issue.is_some() {
            return false;
        }

        match node {
            Ast::Group { node, .. } => self.analyze_expr(node),
            Ast::As { from, .. } => self.analyze_expr(from),
            Ast::Reference { name, kind, .. } => self
                .variables
                .get(name)
                .copied()
                .unwrap_or_else(|| std_type::type_needs_deep_copy(kind)),
            Ast::Property { source, kind, .. }
            | Ast::Index { source, kind, .. }
            | Ast::Deref {
                value: source,
                kind,
                ..
            }
            | Ast::Load { source, kind, .. } => {
                let source_tainted: bool = self.analyze_expr(source);
                let stripped_target: Type = kind.remove_all_constant_type();
                let target_type: Type = match stripped_target {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => subtype.as_ref().remove_all_constant_type(),
                    other => other,
                };

                source_tainted || std_type::type_needs_deep_copy(&target_type)
            }
            Ast::Address {
                source, indexes, ..
            } => {
                self.analyze_expr(source);

                for index in indexes.iter() {
                    self.analyze_expr(index);
                }

                false
            }
            Ast::GetLocation { expr, .. } => {
                self.analyze_expr(expr);

                false
            }
            Ast::Constructor { data, kind, .. } => {
                let mut tainted: bool = false;

                for (_, expression, ..) in data.iter() {
                    tainted |= self.analyze_expr(expression);
                }

                let stripped_constructor: Type = kind.remove_all_constant_type();
                let constructor_type: Type = match stripped_constructor {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => subtype.as_ref().remove_all_constant_type(),
                    other => other,
                };

                tainted && std_type::type_needs_deep_copy(&constructor_type)
            }
            Ast::Call {
                name,
                args,
                kind,
                span,
                ..
            } => {
                let raw_memory_copy: bool = name.ends_with("copyMemory")
                    || name.ends_with("moveMemory")
                    || name.ends_with("cMemcpy")
                    || name.ends_with("cMemmove")
                    || name == "memcpy"
                    || name == "memmove";

                if raw_memory_copy {
                    for argument in args.iter() {
                        let mut source_argument: &Ast = argument;

                        match source_argument {
                            Ast::As { from, .. } | Ast::Group { node: from, .. } => {
                                source_argument = from;
                            }

                            _ => break,
                        }

                        let stripped_argument: Type =
                            source_argument.get_any_type().remove_all_constant_type();

                        let argument_type: Type = match stripped_argument {
                            Type::Ptr {
                                subtype: Some(subtype),
                                ..
                            } => subtype.as_ref().remove_all_constant_type(),
                            other => other,
                        };

                        if std_type::type_needs_deep_copy(&argument_type) {
                            self.report_violation(&argument_type, *span);

                            break;
                        }
                    }

                    for argument in args.iter() {
                        self.analyze_expr(argument);
                    }

                    return false;
                }

                if name.to_ascii_lowercase().contains("copy") {
                    for argument in args.iter() {
                        self.analyze_expr(argument);
                    }

                    return false;
                }

                let mut args_tainted: bool = false;

                for argument in args.iter() {
                    args_tainted |= self.analyze_expr(argument);
                }

                let stripped_result: Type = kind.remove_all_constant_type();

                let result_type: Type = match stripped_result {
                    Type::Ptr {
                        subtype: Some(subtype),
                        ..
                    } => subtype.as_ref().remove_all_constant_type(),
                    other => other,
                };

                let result_needs_copy: bool = std_type::type_needs_deep_copy(&result_type);

                result_needs_copy || args_tainted
            }
            Ast::IndirectCall { function, args, .. } => {
                self.analyze_expr(function);

                for argument in args.iter() {
                    self.analyze_expr(argument);
                }

                false
            }
            Ast::Builtin { builtin, .. } => match builtin {
                AstBuiltin::MemCpy { src, dst, span, .. }
                | AstBuiltin::MemMove { src, dst, span, .. } => {
                    let stripped_source: Type = src.get_any_type().remove_all_constant_type();

                    let source_type: Type = match stripped_source {
                        Type::Ptr {
                            subtype: Some(subtype),
                            ..
                        } => subtype.as_ref().remove_all_constant_type(),
                        other => other,
                    };

                    let stripped_destination: Type = dst.get_any_type().remove_all_constant_type();

                    let destination_type: Type = match stripped_destination {
                        Type::Ptr {
                            subtype: Some(subtype),
                            ..
                        } => subtype.as_ref().remove_all_constant_type(),
                        other => other,
                    };

                    if std_type::type_needs_deep_copy(&source_type) {
                        self.report_violation(&source_type, *span);
                    } else if std_type::type_needs_deep_copy(&destination_type) {
                        self.report_violation(&destination_type, *span);
                    }

                    self.analyze_expr(src);
                    self.analyze_expr(dst);

                    false
                }
                AstBuiltin::MemSet { dst, .. } => {
                    self.analyze_expr(dst);

                    false
                }
                AstBuiltin::CopyConstructorOf { .. } | AstBuiltin::HasCopyConstructor { .. } => {
                    false
                }
                _ => false,
            },
            Ast::Mutation { .. }
            | Ast::Write { .. }
            | Ast::Var { .. }
            | Ast::Block { .. }
            | Ast::If { .. }
            | Ast::Elif { .. }
            | Ast::Else { .. }
            | Ast::For { .. }
            | Ast::While { .. }
            | Ast::Loop { .. }
            | Ast::Defer { .. }
            | Ast::Return { .. } => {
                self.analyze_stmt(node);

                false
            }
            Ast::BinaryOp { left, right, .. } => {
                let left_tainted: bool = self.analyze_expr(left);
                let right_tainted: bool = self.analyze_expr(right);

                left_tainted || right_tainted
            }
            Ast::UnaryOp { node, .. } => self.analyze_expr(node),
            Ast::FixedArray { items, .. }
            | Ast::NativeVector { items, .. }
            | Ast::Array { items, .. } => {
                let mut tainted: bool = false;

                for item in items.iter() {
                    tainted |= self.analyze_expr(item);
                }

                tainted
            }
            _ => false,
        }
    }
}
