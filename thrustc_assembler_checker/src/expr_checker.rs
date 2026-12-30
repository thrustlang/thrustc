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
use thrustc_attributes::ThrustAttribute;
use thrustc_attributes::ThrustAttributeComparator;
use thrustc_attributes::ThrustAttributes;
use thrustc_attributes::traits::ThrustAttributesExtensions;
use thrustc_code_location::Span;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeIsExtensions};

use crate::abis::abi::ABIInfo;
use crate::arch::x86_64::registers::RegisterInfo;
use crate::context::AssemblerCheckerContext;
use crate::operands;
use crate::operands::AssemblerSyntax;
use crate::operands::RegisterReference;

#[derive(Debug)]
pub struct AssemblerExpressionChecker<'checker> {
    context: &'checker AssemblerCheckerContext,
    errors: Vec<CompilationIssue>,
}

impl<'checker> AssemblerExpressionChecker<'checker> {
    pub fn new(context: &'checker AssemblerCheckerContext) -> Self {
        Self {
            context,
            errors: Vec::new(),
        }
    }
}

impl<'checker> AssemblerExpressionChecker<'checker> {
    pub fn start(&mut self, ast: &[Ast]) -> Vec<CompilationIssue> {
        for node in ast.iter() {
            self.analyze_decl(node);
        }

        std::mem::take(&mut self.errors)
    }
}

impl<'checker> AssemblerExpressionChecker<'checker> {
    fn analyze_decl(&mut self, node: &Ast) {
        match node {
            Ast::Function {
                body: Some(body), ..
            } => self.analyze_stmt(body),
            Ast::Static {
                value: Some(value), ..
            } => self.analyze_expr(value),
            Ast::Const { value, .. } => self.analyze_expr(value),
            Ast::Enum { data, .. } => {
                for (_, _, expression) in data.iter() {
                    self.analyze_expr(expression);
                }
            }
            _ => (),
        }
    }
}

impl<'checker> AssemblerExpressionChecker<'checker> {
    fn analyze_stmt(&mut self, node: &Ast) {
        match node {
            Ast::Block { nodes, post, .. } => {
                for statement in nodes.iter() {
                    self.analyze_stmt(statement);
                }

                for statement in post.iter() {
                    self.analyze_stmt(statement);
                }
            }
            Ast::Var {
                value: Some(value), ..
            } => self.analyze_expr(value),
            Ast::Const { value, .. } => self.analyze_expr(value),
            Ast::Static {
                value: Some(value), ..
            } => self.analyze_expr(value),
            Ast::Mutation { source, value, .. } => {
                self.analyze_expr(source);
                self.analyze_expr(value);
            }
            Ast::Return {
                expression: Some(expression),
                ..
            } => self.analyze_expr(expression),
            Ast::Defer { node, .. } => self.analyze_stmt(node),
            Ast::If {
                condition,
                then_branch,
                else_if_branch,
                else_branch,
                ..
            } => {
                self.analyze_expr(condition);

                for branch in else_if_branch.iter() {
                    self.analyze_stmt(branch);
                }

                if let Some(branch) = else_branch {
                    self.analyze_stmt(branch);
                }

                self.analyze_stmt(then_branch);
            }
            Ast::Elif {
                condition, block, ..
            } => {
                self.analyze_expr(condition);
                self.analyze_stmt(block);
            }
            Ast::Else { block, .. } => self.analyze_stmt(block),
            Ast::CompileTimeIf {
                condition,
                then_branch,
                else_if_branch,
                else_branch,
                ..
            } => {
                self.analyze_expr(condition);

                for branch in else_if_branch.iter() {
                    self.analyze_stmt(branch);
                }

                if let Some(branch) = else_branch {
                    self.analyze_stmt(branch);
                }

                self.analyze_stmt(then_branch);
            }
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
                self.analyze_stmt(block);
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
                self.analyze_stmt(block);
            }
            Ast::Loop { block, .. } => self.analyze_stmt(block),
            Ast::Unreachable { .. }
            | Ast::Continue { .. }
            | Ast::ContinueAll { .. }
            | Ast::Break { .. }
            | Ast::BreakAll { .. } => (),
            statement => self.analyze_expr(statement),
        }
    }
}

impl<'checker> AssemblerExpressionChecker<'checker> {
    fn analyze_expr(&mut self, node: &Ast) {
        match node {
            Ast::AsmValue {
                assembler,
                args,
                kind,
                attributes,
                span,
                ..
            } => {
                self.analyze_asm_value(assembler, args, kind, attributes, *span);
            }
            Ast::BinaryOp { left, right, .. } => {
                self.analyze_expr(left);
                self.analyze_expr(right);
            }
            Ast::UnaryOp { node, .. } => self.analyze_expr(node),
            Ast::Group { node, .. } => self.analyze_expr(node),
            Ast::As { from, .. } => self.analyze_expr(from),
            Ast::Call { args, .. } => {
                for argument in args.iter() {
                    self.analyze_expr(argument);
                }
            }
            Ast::IndirectCall { function, args, .. } => {
                self.analyze_expr(function);

                for argument in args.iter() {
                    self.analyze_expr(argument);
                }
            }
            Ast::Constructor { data, .. } => {
                for (_, expression, ..) in data.iter() {
                    self.analyze_expr(expression);
                }
            }
            Ast::Property { source, .. } => self.analyze_expr(source),
            Ast::Index { source, index, .. } => {
                self.analyze_expr(source);
                self.analyze_expr(index);
            }
            Ast::Deref { value, .. } => self.analyze_expr(value),
            Ast::Address {
                source, indexes, ..
            } => {
                self.analyze_expr(source);

                for index in indexes.iter() {
                    self.analyze_expr(index);
                }
            }
            Ast::Write {
                source,
                write_value,
                ..
            } => {
                self.analyze_expr(source);
                self.analyze_expr(write_value);
            }
            Ast::Load { source, .. } => self.analyze_expr(source),
            Ast::FixedArray { items, .. }
            | Ast::Array { items, .. }
            | Ast::NativeVector { items, .. } => {
                for item in items.iter() {
                    self.analyze_expr(item);
                }
            }
            Ast::GetLocation { expr, .. } => self.analyze_expr(expr),
            Ast::EnumValue { value, .. } => self.analyze_expr(value),
            Ast::Return {
                expression: Some(expression),
                ..
            } => self.analyze_expr(expression),
            Ast::Mutation { source, value, .. } => {
                self.analyze_expr(source);
                self.analyze_expr(value);
            }
            _ => (),
        }
    }
}

impl<'checker> AssemblerExpressionChecker<'checker> {
    fn analyze_asm_value(
        &mut self,
        assembler: &str,
        args: &[Ast],
        return_type: &Type,
        attributes: &ThrustAttributes,
        span: Span,
    ) {
        let return_type: Type = return_type.remove_all_constant_type();
        let is_aggregate_return: bool = return_type.is_struct_type()
            || return_type.is_array_type()
            || return_type.is_fixed_array_type()
            || return_type.is_native_vector_type();

        if is_aggregate_return {
            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0073,
                format!(
                    "Assembler values cannot return '{}' by value.",
                    return_type
                ),
                "Write the result through a pointer parameter and return 'void', or return one scalar or pointer value.".into(),
                None,
                span,
            ));
        }

        let syntax: AssemblerSyntax =
            match attributes.get_attr(ThrustAttributeComparator::AsmSyntax) {
                Some(ThrustAttribute::AsmSyntax(value, _)) => {
                    AssemblerSyntax::from_attribute_value(value.as_str())
                }
                _ => AssemblerSyntax::Intel,
            };

        let register_references: Vec<RegisterReference> =
            operands::collect_register_shapes(assembler, syntax);

        if !register_references.is_empty() {
            let abi_info: Option<ABIInfo> = self.context.get_abi_info();

            if abi_info.is_none() {
                self.add_error(CompilationIssue::Error(
                    CompilationIssueCode::E0065,
                    "Direct register names are not allowed when no ABI is active.".into(),
                    "Enable ABI detection, remove '--disable-abi', or use operand placeholders such as '$0' and '$1'.".into(),
                    None,
                    span,
                ));
            } else {
                if let Some(reference) = register_references
                    .iter()
                    .find(|reference| RegisterInfo::find(reference.get_name()).is_none())
                {
                    self.add_error(CompilationIssue::Error(
                        CompilationIssueCode::E0066,
                        format!("Unknown x86_64 register '{}'.", reference.get_name()),
                        "Use a valid register for the target architecture.".into(),
                        None,
                        span,
                    ));
                }

                if let Some(reference) = register_references.iter().find(|reference| {
                    if syntax.is_att_syntax() {
                        !reference.has_percent()
                    } else {
                        reference.has_percent()
                    }
                }) {
                    let message: String = if syntax.is_att_syntax() {
                        format!(
                            "AT&T register '{}' must use the '%' prefix.",
                            reference.get_name()
                        )
                    } else {
                        format!(
                            "Intel register '{}' must not use the '%' prefix.",
                            reference.get_name()
                        )
                    };

                    let help: String = if syntax.is_att_syntax() {
                        "Write the register with its '%' prefix.".into()
                    } else {
                        "Remove the '%' prefix from the register.".into()
                    };

                    self.add_error(CompilationIssue::Error(
                        CompilationIssueCode::E0068,
                        message,
                        help,
                        None,
                        span,
                    ));
                }
            }
        }

        for argument in args.iter() {
            self.analyze_expr(argument);
        }
    }
}

impl<'checker> AssemblerExpressionChecker<'checker> {
    #[inline]
    fn add_error(&mut self, error: CompilationIssue) {
        self.errors.push(error);
    }
}
