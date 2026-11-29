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

#![allow(clippy::borrowed_box)]

use ahash::AHashMap as HashMap;

use thrustc_ast::Ast;
use thrustc_code_location::Span;
use thrustc_compile_time::{BuiltinArgument, BuiltinValue};
use thrustc_errors::CompilationIssue;
use thrustc_errors::CompilationIssueCode;
use thrustc_options::CompilationUnit;
use thrustc_options::CompilerOptions;
use thrustc_typesystem::type_layout::TargetInfo;
use thrustc_typesystem::Type;

use crate::builtin_type::BuiltinTypeInfo;
use crate::context::BuiltinContext;
use crate::traits::BuiltinFunctionSignature;
use crate::traits::CompileTimeBuiltinFunction;

#[derive(Debug)]
pub struct BuiltinRegistry {
    functions: HashMap<&'static str, Box<dyn CompileTimeBuiltinFunction>>,
    types: HashMap<&'static str, BuiltinTypeInfo>,
    target_info: TargetInfo,
}

impl BuiltinRegistry {
    pub fn new(target_info: TargetInfo) -> Self {
        Self {
            functions: HashMap::new(),
            types: HashMap::new(),
            target_info,
        }
    }
}

impl BuiltinRegistry {
    #[inline]
    pub fn get_function(&self, name: &str) -> Option<&dyn CompileTimeBuiltinFunction> {
        self.functions.get(name).map(|function| function.as_ref())
    }

    #[inline]
    pub fn get_type(&self, name: &str) -> Option<&Type> {
        self.types.get(name).map(BuiltinTypeInfo::get_ty)
    }
}

impl BuiltinRegistry {
    #[inline]
    pub fn register_function(&mut self, function: impl CompileTimeBuiltinFunction + 'static) {
        self.functions.insert(function.name(), Box::new(function));
    }

    #[inline]
    pub fn register_type(&mut self, info: BuiltinTypeInfo) {
        let info_name: &'static str = info.get_name();

        self.types.insert(info_name, info);
    }
}

impl BuiltinRegistry {
    pub fn evaluate_function_to_ast_node<'builtin>(
        &mut self,
        name: &str,
        args: &[BuiltinArgument],
        call_span: Span,
        current_function: Option<&'builtin str>,
        options: &'builtin CompilerOptions,
        file: &'builtin CompilationUnit,
    ) -> Result<(Ast<'builtin>, Vec<CompilationIssue>), CompilationIssue> {
        let signature: BuiltinFunctionSignature = {
            let function: &Box<dyn CompileTimeBuiltinFunction> =
                self.functions.get(name).ok_or_else(|| {
                    CompilationIssue::Error(
                        CompilationIssueCode::E0003,
                        format!("Unknown compiler builtin '{}'.", name),
                        "Compiler builtin doesn't exist on the compiler.".into(),
                        None,
                        call_span,
                    )
                })?;

            function.signature()
        };

        let (value, warnings): (BuiltinValue, Vec<CompilationIssue>) = {
            let function: &Box<dyn CompileTimeBuiltinFunction> =
                self.functions.get(name).expect("function must exist");

            let mut warnings: Vec<CompilationIssue> = Vec::new();

            let mut context: BuiltinContext = BuiltinContext::new(
                &mut self.target_info,
                options,
                file,
                call_span,
                current_function,
                &mut warnings,
            );

            let value: BuiltinValue = function.evaluate(args, &mut context)?;

            (value, warnings)
        };

        Ok((
            value.to_ast(signature.get_return_type().clone(), call_span),
            warnings,
        ))
    }

    pub fn evaluate_function_to_builtin_value(
        &self,
        name: &str,
        args: &[BuiltinArgument],
        call_span: Span,
        current_function: Option<&str>,
        options: &CompilerOptions,
        file: &CompilationUnit,
    ) -> Result<BuiltinValue, CompilationIssue> {
        let function: &Box<dyn CompileTimeBuiltinFunction> =
            self.functions.get(name).ok_or_else(|| {
                CompilationIssue::Error(
                    CompilationIssueCode::E0003,
                    format!("Unknown compiler builtin '{}'.", name),
                    "Compiler builtin doesn't exist on the compiler.".into(),
                    None,
                    call_span,
                )
            })?;

        let signature: BuiltinFunctionSignature = function.signature();

        if signature.get_parameter_count() != args.len() {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                format!(
                    "The '{}' builtin expects {} arguments.",
                    name,
                    signature.get_parameter_count()
                ),
                format!("You passed {} arguments.", args.len()),
                None,
                call_span,
            ));
        }

        let mut target_info: TargetInfo = self.target_info.clone();

        let mut warnings: Vec<CompilationIssue> = Vec::new();

        let mut context: BuiltinContext = BuiltinContext::new(
            &mut target_info,
            options,
            file,
            call_span,
            current_function,
            &mut warnings,
        );

        function.evaluate(args, &mut context)
    }
}
