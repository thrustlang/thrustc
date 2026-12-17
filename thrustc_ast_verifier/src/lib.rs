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

#![allow(clippy::collapsible_match)]

use thrustc_ast::{
    Ast,
    ast_builtins::AstBuiltin,
    ast_metadata::ReferenceType,
    traits::{
        AstCodeLocation, AstConstantExtensions, AstExpressionExtensions, AstGetType,
        AstStandardExtensions, AstStatementExtensions,
    },
};
use thrustc_attributes::{ThrustAttribute, traits::ThrustAttributesExtensions};
use thrustc_code_location::Span;
use thrustc_diagnostician::Diagnostician;
use thrustc_errors::CompilationIssue;
use thrustc_options::{CompilationUnit, CompilerOptions};
use thrustc_typesystem::{
    Type,
    traits::{ConstantTypeExtensions, TypeIsExtensions, TypePointerExtensions},
};

#[derive(Debug)]
pub struct AstVerifier<'ast_verifier> {
    ast: &'ast_verifier [Ast<'ast_verifier>],
    errors: Vec<CompilationIssue>,
    diagnostician: Diagnostician,
}

impl<'ast_verifier> AstVerifier<'ast_verifier> {
    #[inline]
    pub fn new(
        ast: &'ast_verifier [Ast<'ast_verifier>],
        file: &CompilationUnit,
        options: &CompilerOptions,
    ) -> Self {
        Self {
            ast,
            errors: Vec::with_capacity(u8::MAX as usize),
            diagnostician: Diagnostician::new(file, options),
        }
    }
}

impl<'ast_verifier> AstVerifier<'ast_verifier> {
    pub fn analyze(&mut self) -> bool {
        self.analyze_top_ast();

        let it_failed: bool = self.it_failed();

        it_failed
    }
}

impl<'ast_verifier> AstVerifier<'ast_verifier> {
    pub fn analyze_top_ast(&mut self) {
        self.check_top_level_ast();

        for node in self.ast.iter() {
            match node {
                Ast::Function {
                    parameters, body, ..
                } => {
                    for parameter in parameters.iter() {
                        if !parameter.is_function_parameter() {
                            self.add_error(CompilationIssue::Error(
                                thrustc_errors::CompilationIssueCode::E0001,
                                "Expected a parameter.".into(),
                                "You should remove it.".into(),
                                None,
                                node.get_code_location(),
                            ));
                        }

                        self.check_metadata_parameter(parameter);
                    }

                    if let Some(body) = body {
                        self.expected_statement(body);
                        self.analyze_stmt(body);
                    }
                }

                Ast::CompilerIntrinsic { parameters, .. } => {
                    for parameter in parameters.iter() {
                        if !parameter.is_function_parameter() {
                            self.add_error(CompilationIssue::Error(
                                thrustc_errors::CompilationIssueCode::E0001,
                                "Expected a parameter.".into(),
                                "You should remove it.".into(),
                                None,
                                node.get_code_location(),
                            ));
                        }

                        self.check_metadata_parameter(parameter);
                    }
                }

                Ast::AssemblerFunction { parameters, .. } => {
                    for parameter in parameters.iter() {
                        if !parameter.is_function_parameter() {
                            self.add_error(CompilationIssue::Error(
                                thrustc_errors::CompilationIssueCode::E0001,
                                "Expected a parameter.".into(),
                                "You should remove it.".into(),
                                None,
                                node.get_code_location(),
                            ));
                        }

                        self.check_metadata_parameter(parameter);
                    }
                }

                Ast::Const { value, .. } => {
                    self.analyze_expression(value);
                }

                Ast::Static { value, .. } => {
                    if let Some(value) = value {
                        self.analyze_expression(value);
                    }
                }

                Ast::Enum { data, .. } => {
                    for (_, _, node, ..) in data.iter() {
                        self.expected_expression(node);
                        self.analyze_expression(node);
                    }
                }

                Ast::GlobalAssembler { .. }
                | Ast::CustomType { .. }
                | Ast::Import { .. }
                | Ast::ImportC { .. }
                | Ast::Embedded { .. }
                | Ast::Struct { .. } => {}

                Ast::Invalid { .. } => {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a valid AST node, not an invalid one.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }

                _ => {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a top entity, not a statement, and never an expression.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }
        }
    }

    pub fn analyze_stmt(&mut self, node: &Ast<'_>) {
        match node {
            Ast::Block { nodes, post, .. } => {
                for node in nodes.iter() {
                    self.expected_statement_or_loose_expression(node);
                    self.analyze_stmt(node);
                }

                for node in post.iter() {
                    self.expected_statement_or_loose_expression(node);
                    self.analyze_stmt(node);
                }
            }

            Ast::Var {
                value, metadata, ..
            } => {
                let is_unitialized: bool = metadata.is_unitialized();
                let has_value: bool = value.is_some();

                if is_unitialized == has_value {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Invalid local variable metadata: uninitialized flag does not match its value."
                            .into(),
                        "An initialized variable must not be flagged as uninitialized.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }

                if let Some(node) = value {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }
            }

            Ast::Const { value, .. } => {
                self.analyze_expression(value);
            }

            Ast::Static { value, .. } => {
                if let Some(value) = value {
                    self.analyze_expression(value);
                }
            }

            Ast::If {
                condition,
                then_branch,
                else_if_branch,
                else_branch,
                ..
            } => {
                self.expected_expression(condition);
                self.analyze_expression(condition);

                self.expected_statement(then_branch);
                self.analyze_stmt(then_branch);

                for node in else_if_branch.iter() {
                    self.expected_statement_or_loose_expression(node);
                    self.analyze_stmt(node);
                }

                if let Some(node) = else_branch {
                    self.expected_statement_or_loose_expression(node);
                    self.analyze_stmt(node);
                }
            }

            Ast::Elif {
                condition, block, ..
            } => {
                self.expected_expression(condition);
                self.analyze_expression(condition);

                self.expected_statement_or_loose_expression(block);
                self.analyze_stmt(block);
            }

            Ast::Else { block, .. } => {
                self.expected_statement_or_loose_expression(block);
                self.analyze_stmt(block);
            }

            Ast::While {
                variable,
                condition,
                block,
                ..
            } => {
                if let Some(node) = variable {
                    self.expected_statement(node);
                    self.analyze_stmt(node);
                }

                self.expected_expression(condition);
                self.analyze_expression(condition);

                self.expected_statement_or_loose_expression(block);
                self.analyze_stmt(block);
            }
            Ast::Loop { block, .. } => {
                self.expected_statement_or_loose_expression(block);
                self.analyze_stmt(block);
            }
            Ast::For {
                local,
                condition,
                actions,
                block,
                ..
            } => {
                self.expected_statement(local);
                self.analyze_stmt(local);

                self.expected_expression(condition);
                self.analyze_expression(condition);

                self.expected_statement_or_loose_expression(actions);
                self.analyze_stmt(actions);

                self.expected_statement_or_loose_expression(block);
                self.analyze_stmt(block);
            }

            Ast::Continue { .. }
            | Ast::ContinueAll { .. }
            | Ast::Break { .. }
            | Ast::BreakAll { .. }
            | Ast::Struct { .. } => {}

            Ast::Mutation { source, value, .. } => {
                self.expected_expression(source);
                self.analyze_expression(source);

                self.expected_expression(value);
                self.analyze_expression(value);
            }

            Ast::Return { expression, .. } => {
                if let Some(node) = expression {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }
            }

            Ast::Defer { node, .. } => {
                self.expected_statement_or_loose_expression(node);
                self.analyze_stmt(node);
            }

            node => self.analyze_expression(node),
        }
    }

    pub fn analyze_expression(&mut self, node: &Ast<'_>) {
        match node {
            Ast::BinaryOp { left, right, .. } => {
                self.expected_expression(left);
                self.analyze_expression(left);

                self.expected_expression(right);
                self.analyze_expression(right);
            }

            Ast::UnaryOp { node, .. } => {
                self.expected_expression(node);
                self.analyze_expression(node);
            }

            Ast::Group { node, kind: ty, .. } => {
                let node_type: &thrustc_typesystem::Type = node.get_any_type();

                if node_type != ty {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a group expression with an inherited type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }

                self.expected_expression(node);
                self.analyze_expression(node);
            }

            Ast::FixedArray {
                kind: ty, items, ..
            } => {
                for node in items.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }

                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_fixed_array_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal fixed array value with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }

            Ast::Array {
                kind: ty, items, ..
            } => {
                for node in items.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }

                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_array_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal array value with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }

            Ast::NativeVector {
                kind: ty, items, ..
            } => {
                for node in items.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }

                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if let thrustc_typesystem::Type::NativeVector { element_type, .. } = &ty {
                    let non_constant_element_type: thrustc_typesystem::Type =
                        element_type.remove_all_constant_type();

                    if matches!(
                        non_constant_element_type,
                        thrustc_typesystem::Type::NativeVector { .. }
                    ) {
                        self.add_error(CompilationIssue::Error(
                            thrustc_errors::CompilationIssueCode::E0019,
                            "Nested native vectors are not supported.".into(),
                            "You should use an array/fixed array of NativeVector values, or a NativeVector of pointers.".into(),
                            None,
                            node.get_code_location(),
                        ));
                    }
                } else {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal native vector value with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }

            Ast::Index { source, index, .. } => {
                self.expected_expression(source);
                self.analyze_expression(source);

                self.expected_expression(index);
                self.analyze_expression(index);
            }

            Ast::Property { source, .. } => {
                self.expected_expression(source);
                self.analyze_expression(source);
            }

            Ast::Constructor { kind: ty, data, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                for (_, node, _, _) in data.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }

                if !ty.is_struct_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal string with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }

            Ast::Call { args, .. } => {
                for node in args.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }
            }

            Ast::IndirectCall { args, .. } => {
                for node in args.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }
            }

            Ast::Defer { node, .. } => {
                self.expected_expression(node);
                self.analyze_expression(node);
            }

            Ast::As {
                from: node,
                metadata,
                ..
            } => {
                let is_constant: bool = metadata.is_constant();

                if is_constant != node.is_constant_value() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Invalid cast metadata: constant flag does not match its source.".into(),
                        "The constant flag must reflect whether the source is constant.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }

                self.expected_expression(node);
                self.analyze_expression(node);
            }

            Ast::AsmValue { args, .. } => {
                for node in args.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }
            }

            Ast::EnumValue { value: node, .. } => {
                self.expected_expression(node);
                self.analyze_expression(node);
            }

            Ast::GetLocation { expr: node, .. } => {
                self.expected_expression(node);
                self.analyze_expression(node);
            }

            Ast::Address {
                source, indexes, ..
            } => {
                self.expected_expression(source);
                self.analyze_expression(source);

                for node in indexes.iter() {
                    self.expected_expression(node);
                    self.analyze_expression(node);
                }
            }

            Ast::Write {
                source,
                write_value,
                ..
            } => {
                self.expected_expression(source);
                self.analyze_expression(source);

                self.expected_expression(write_value);
                self.analyze_expression(write_value);
            }

            Ast::Load { source, .. } => {
                self.expected_expression(source);
                self.analyze_expression(source);
            }

            Ast::Deref { value, .. } => {
                self.expected_expression(value);
                self.analyze_expression(value);
            }

            Ast::ModuleExpression { values, .. } => {
                if let thrustc_ast::ModuleExpressionValues::Call { arguments, .. } = values {
                    for node in arguments.iter() {
                        self.expected_expression(node);
                        self.analyze_expression(node);
                    }
                }
            }

            Ast::Invalid { .. } => {
                self.add_error(CompilationIssue::Error(
                    thrustc_errors::CompilationIssueCode::E0001,
                    "Expected a valid AST node, not an invalid one.".into(),
                    "You should remove it.".into(),
                    None,
                    node.get_code_location(),
                ));
            }

            Ast::ImportC { .. } => {
                self.add_error(CompilationIssue::Error(
                    thrustc_errors::CompilationIssueCode::E0001,
                    "Expected an expression, not a C import.".into(),
                    "You should remove it.".into(),
                    None,
                    node.get_code_location(),
                ));
            }

            /* literals */
            Ast::CString { kind: ty, .. } | Ast::CNString { kind: ty, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_array_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal string with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }
            Ast::Char { kind: ty, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_char_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal character with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }
            Ast::Boolean { kind: ty, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_bool_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal boolean value with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }
            Ast::Integer { kind: ty, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_integer_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal integer value with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }
            Ast::Float { kind: ty, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_float_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal float value with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }
            Ast::NullPtr { kind: ty, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_ptr_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a literal null pointer value with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }
            Ast::Struct { kind: ty, .. } => {
                let ty: thrustc_typesystem::Type = ty.remove_all_constant_type();

                if !ty.is_struct_type() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Expected a struct type with a valid type.".into(),
                        "You should remove it.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }
            }

            Ast::Builtin { builtin, .. } => match builtin {
                AstBuiltin::MemMove { src, dst, size, .. } => {
                    self.expected_expression(src);
                    self.analyze_expression(src);

                    self.expected_expression(dst);
                    self.analyze_expression(dst);

                    self.expected_expression(size);
                    self.analyze_expression(size);
                }
                AstBuiltin::MemSet {
                    dst,
                    new_size,
                    size,
                    ..
                } => {
                    self.expected_expression(dst);
                    self.analyze_expression(dst);

                    self.expected_expression(new_size);
                    self.analyze_expression(new_size);

                    self.expected_expression(size);
                    self.analyze_expression(size);
                }
                AstBuiltin::MemCpy { dst, src, size, .. } => {
                    self.expected_expression(src);
                    self.analyze_expression(src);

                    self.expected_expression(dst);
                    self.analyze_expression(dst);

                    self.expected_expression(size);
                    self.analyze_expression(size);
                }

                AstBuiltin::ARCRTWeakDowngrade { value, .. }
                | AstBuiltin::ARCRTWeakUpgrade { value, .. }
                | AstBuiltin::ARCRTWeakIsNull { value, .. } => {
                    self.expected_expression(value);
                    self.analyze_expression(value);
                }

                _ => (),
            },

            Ast::Reference {
                generic_args,
                kind,
                metadata,
                ..
            } => {
                if !generic_args.is_empty() {
                    self.add_error(CompilationIssue::Error(
                        thrustc_errors::CompilationIssueCode::E0001,
                        "Generic function reference was not resolved.".into(),
                        "This is an internal generic monomorphization compiler error.".into(),
                        None,
                        node.get_code_location(),
                    ));
                }

                let is_allocated: bool = metadata.is_allocated();

                match metadata.get_type() {
                    ReferenceType::Local | ReferenceType::Static | ReferenceType::Constant => {
                        if !is_allocated {
                            self.add_error(CompilationIssue::Error(
                                thrustc_errors::CompilationIssueCode::E0001,
                                "Invalid reference metadata: expected an allocated reference."
                                    .into(),
                                "Local, static and constant references are always allocated."
                                    .into(),
                                None,
                                node.get_code_location(),
                            ));
                        }
                    }

                    ReferenceType::Parameter => {
                        if is_allocated != kind.is_ptr_like_type() {
                            self.add_error(CompilationIssue::Error(
                                thrustc_errors::CompilationIssueCode::E0001,
                                "Invalid reference metadata: allocation does not match a parameter kind."
                                    .into(),
                                "A parameter reference is allocated only when it is pointer-like."
                                    .into(),
                                None,
                                node.get_code_location(),
                            ));
                        }
                    }

                    ReferenceType::None => {}
                }
            }

            _ => (),
        }
    }
}

impl<'ast_verifier> AstVerifier<'ast_verifier> {
    fn check_metadata_parameter(&mut self, node: &Ast<'_>) {
        if let Ast::FunctionParameter { kind, metadata, .. } = node {
            let is_mutable: bool = metadata.is_mutable();

            if is_mutable != kind.is_ptr_like_type() {
                self.add_error(CompilationIssue::Error(
                    thrustc_errors::CompilationIssueCode::E0001,
                    "Invalid function parameter metadata: mutability does not match its kind."
                        .into(),
                    "Parameters are mutable only when they are pointer-like.".into(),
                    None,
                    node.get_code_location(),
                ));
            }
        }
    }

    pub fn expected_statement(&mut self, node: &Ast<'_>) {
        if !node.is_statement_keyword() {
            self.add_error(CompilationIssue::Error(
                thrustc_errors::CompilationIssueCode::E0001,
                "Expected a statement, not an expression, and never a top entity.".into(),
                "You should remove it.".into(),
                None,
                node.get_code_location(),
            ));
        }
    }

    pub fn expected_statement_or_loose_expression(&mut self, node: &Ast<'_>) {
        if !node.is_statement_keyword() && !node.is_expression() {
            self.add_error(CompilationIssue::Error(
                thrustc_errors::CompilationIssueCode::E0001,
                "Expected a statement or a expression, and never a top entity.".into(),
                "You should remove it.".into(),
                None,
                node.get_code_location(),
            ));
        }
    }

    pub fn expected_expression(&mut self, node: &Ast<'_>) {
        if !node.is_expression() {
            self.add_error(CompilationIssue::Error(
                thrustc_errors::CompilationIssueCode::E0001,
                "Expected a expression, not a statement, and never a top entity.".into(),
                "You should remove it.".into(),
                None,
                node.get_code_location(),
            ));
        }
    }
}

impl<'ast_verifier> AstVerifier<'ast_verifier> {
    fn check_top_level_ast(&mut self) {
        // check top level function collitions with the same name, diferrent signature.
        {
            type ExternalFunctionDeclaration =
                (String, Type, Vec<Type>, bool, Option<String>, Span);

            let mut previous_declarations: Vec<ExternalFunctionDeclaration> =
                Vec::with_capacity(self.ast.len());

            for node in self.ast.iter() {
                let Ast::Function {
                    attributes,
                    parameter_types,
                    return_type,
                    span,
                    ..
                } = node
                else {
                    continue;
                };

                let Some(external_name) = attributes.iter().find_map(|attribute| match attribute {
                    ThrustAttribute::Extern(name, ..) => Some(name.clone()),
                    _ => None,
                }) else {
                    continue;
                };

                let convention: Option<String> =
                    attributes.iter().find_map(|attribute| match attribute {
                        ThrustAttribute::Convention(name, ..) => Some(name.clone()),
                        _ => None,
                    });

                let has_varargs: bool = attributes.has_ignore_attribute();

                if let Some(previous) = previous_declarations
                    .iter()
                    .find(|declaration| declaration.0 == external_name)
                {
                    if previous.1 != *return_type
                        || previous.2 != *parameter_types
                        || previous.3 != has_varargs
                        || previous.4 != convention
                    {
                        let first_span: Span = previous.5;

                        self.add_error(CompilationIssue::Error(
                            thrustc_errors::CompilationIssueCode::E0062,
                            format!(
                                "External symbol '{}' has incompatible declarations.",
                                external_name
                            ),
                            format!(
                                "Declare '{}' with the same return type, parameters, varargs marker and convention in both places.",
                                external_name
                            ),
                            Some(format!(
                                "The first declaration is at line {}, column {}.",
                                first_span.get_line(),
                                first_span.get_span_start()
                            )),
                            *span,
                        ));
                    }

                    continue;
                }

                previous_declarations.push((
                    external_name,
                    return_type.clone(),
                    parameter_types.clone(),
                    has_varargs,
                    convention,
                    *span,
                ));
            }
        }
    }
}

impl<'ast_verifier> AstVerifier<'ast_verifier> {
    fn it_failed(&mut self) -> bool {
        if !self.errors.is_empty() {
            self.errors.iter().for_each(|error| {
                self.diagnostician
                    .dispatch_diagnostic(error, thrustc_logging::LoggingType::Error);
            });

            return true;
        }

        false
    }
}

impl<'ast_verifier> AstVerifier<'ast_verifier> {
    #[inline]
    pub fn add_error(&mut self, error: CompilationIssue) {
        self.errors.push(error);
    }
}
