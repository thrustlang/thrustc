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
use thrustc_attributes::traits::ThrustAttributesExtensions;
use thrustc_diagnostician::Diagnostician;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_options::{CompilationUnit, CompilerOptions};
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeIsExtensions};

use crate::abis::abi::ABIInfo;
use crate::abis::selection;
use crate::arch::x86_64::registers::RegisterInfo;
use crate::context::AssemblerCheckerContext;
use crate::expr_checker::AssemblerExpressionChecker;
use crate::operands;
use crate::operands::AssemblerSyntax;
use crate::operands::RegisterReference;

#[derive(Debug)]
pub struct AssemblerFunctionChecker<'checker> {
    ast: &'checker [Ast<'checker>],

    errors: Vec<CompilationIssue>,

    diagnostician: Diagnostician,
    context: AssemblerCheckerContext,
}

impl<'checker> AssemblerFunctionChecker<'checker> {
    #[inline]
    pub fn new(
        ast: &'checker [Ast<'checker>],
        file: &'checker CompilationUnit,
        options: &'checker CompilerOptions,
    ) -> Self {
        Self {
            ast,

            errors: Vec::with_capacity(u8::MAX as usize),

            diagnostician: Diagnostician::new(file, options),
            context: AssemblerCheckerContext::new(selection::select_abi(options)),
        }
    }
}

impl<'checker> AssemblerFunctionChecker<'checker> {
    pub fn start(&mut self) -> bool {
        for node in self.ast.iter() {
            self.analyze_node(node);
        }

        let mut expression_checker: AssemblerExpressionChecker<'_> =
            AssemblerExpressionChecker::new(&self.context);
        let expression_errors: Vec<CompilationIssue> = expression_checker.start(self.ast);

        self.errors.extend(expression_errors);

        self.check()
    }
}

impl AssemblerFunctionChecker<'_> {
    fn check(&mut self) -> bool {
        if !self.errors.is_empty() {
            for error in self.errors.iter() {
                self.diagnostician
                    .dispatch_diagnostic(error, thrustc_logging::LoggingType::Error);
            }

            return true;
        }

        false
    }
}

impl AssemblerFunctionChecker<'_> {
    fn analyze_node(&mut self, node: &Ast) {
        let Ast::AssemblerFunction {
            assembler,
            attributes,
            return_type,
            span,
            ..
        } = node
        else {
            return;
        };

        let return_type: Type = return_type.remove_all_constant_type();

        let is_aggregate_return: bool = return_type.is_struct_type()
            || return_type.is_array_type()
            || return_type.is_fixed_array_type()
            || return_type.is_native_vector_type();

        if is_aggregate_return {
            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0073,
                format!(
                    "Assembler functions cannot return '{}' by value.",
                    return_type
                ),
                "Write the result through a pointer parameter and return 'void', or return one scalar or pointer value.".into(),
                None,
                *span,
            ));

            return;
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

        if register_references.is_empty() {
            return;
        }

        let abi_info: Option<ABIInfo> = self.context.get_abi_info();

        if abi_info.is_none() {
            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0065,
                "Direct register names are not allowed when no ABI is active.".into(),
                "Enable ABI detection, remove '--disable-abi', or use operand placeholders such as '$0' and '$1'.".into(),
                None,
                *span,
            ));

            return;
        }

        if let Some(reference) = register_references
            .iter()
            .find(|reference| RegisterInfo::find(reference.get_name()).is_none())
        {
            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0066,
                format!("Unknown x86_64 register '{}'.", reference.get_name()),
                "Use a valid register for the target architecture.".into(),
                None,
                *span,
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
                *span,
            ));
        }
    }
}

impl AssemblerFunctionChecker<'_> {
    #[inline]
    fn add_error(&mut self, error: CompilationIssue) {
        self.errors.push(error);
    }
}
