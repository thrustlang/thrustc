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

#![allow(clippy::too_many_arguments)]

use crate::context::GenericsContext;
use crate::metadata::{CopyConstructorMetadata, DeallocatorMetadata};
use crate::{builtins, generics};

use std::collections::{HashMap, HashSet};

use thrustc_ast::{
    Ast, ModuleExpressionValues,
    ast_builtins::{AstBuiltin, DeferredBuiltinArgument},
    ast_logic_data::{ConstructorData, EnumData},
    ast_metadata::{FunctionParameterMetadata, ReferenceMetadata, ReferenceType},
    traits::AstGetType,
};
use thrustc_compile_time::{BuiltinArgument, BuiltinValue};
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_typesystem::{Type, traits::TypePointerExtensions};

pub fn resolve_children<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    node: Ast<'parser>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) -> Ast<'parser> {
    match node {
        Ast::Call {
            name,
            args,
            generic_args,
            kind,
            span,
            id,
        } => Ast::Call {
            name,
            args: self::resolve_node_ast_list(ctx, args, templates, memo, output),
            generic_args,
            kind,
            span,
            id,
        },
        Ast::CString {
            bytes,
            kind,
            span,
            id,
        } => Ast::CString {
            bytes,
            kind,
            span,
            id,
        },
        Ast::CNString {
            bytes,
            kind,
            span,
            id,
        } => Ast::CNString {
            bytes,
            kind,
            span,
            id,
        },
        Ast::Char {
            kind,
            byte,
            span,
            id,
        } => Ast::Char {
            kind,
            byte,
            span,
            id,
        },
        Ast::Boolean {
            kind,
            value,
            span,
            id,
        } => Ast::Boolean {
            kind,
            value,
            span,
            id,
        },
        Ast::Integer {
            kind,
            value,
            span,
            id,
        } => Ast::Integer {
            kind,
            value,
            span,
            id,
        },
        Ast::Float {
            kind,
            value,
            span,
            id,
        } => Ast::Float {
            kind,
            value,
            span,
            id,
        },
        Ast::NullPtr { span, kind } => Ast::NullPtr { span, kind },
        Ast::GlobalAssembler {
            asm,
            span,
            kind,
            id,
        } => Ast::GlobalAssembler {
            asm,
            span,
            kind,
            id,
        },
        Ast::FixedArray {
            items,
            kind,
            span,
            id,
        } => Ast::FixedArray {
            items: self::resolve_node_ast_list(ctx, items, templates, memo, output),
            kind,
            span,
            id,
        },
        Ast::NativeVector {
            items,
            kind,
            span,
            id,
        } => Ast::NativeVector {
            items: self::resolve_node_ast_list(ctx, items, templates, memo, output),
            kind,
            span,
            id,
        },
        Ast::Array {
            items,
            kind,
            span,
            id,
        } => Ast::Array {
            items: self::resolve_node_ast_list(ctx, items, templates, memo, output),
            kind,
            span,
            id,
        },
        Ast::Index {
            source,
            index,
            metadata,
            kind,
            span,
        } => Ast::Index {
            source: std::boxed::Box::new(self::resolve_ast(ctx, *source, templates, memo, output)),
            index: std::boxed::Box::new(self::resolve_ast(ctx, *index, templates, memo, output)),
            metadata,
            kind,
            span,
        },
        Ast::Embedded {
            name,
            path,
            literal,
            kind,
            span,
            id,
        } => Ast::Embedded {
            name,
            path,
            literal,
            kind,
            span,
            id,
        },
        Ast::Struct {
            name,
            data,
            kind,
            span,
            attributes,
            id,
        } => Ast::Struct {
            name,
            data,
            kind,
            span,
            attributes,
            id,
        },
        Ast::Constructor {
            name,
            data,
            kind,
            span,
            id,
        } => Ast::Constructor {
            name,
            data: self::resolve_constructor_data(ctx, data, templates, memo, output),
            kind,
            span,
            id,
        },
        Ast::Property {
            source,
            data,
            metadata,
            kind,
            span,
            id,
        } => Ast::Property {
            source: std::boxed::Box::new(self::resolve_ast(ctx, *source, templates, memo, output)),
            data,
            metadata,
            kind,
            span,
            id,
        },
        Ast::If {
            condition,
            then_branch,
            else_if_branch,
            else_branch,
            kind,
            span,
            id,
        } => Ast::If {
            condition: std::boxed::Box::new(self::resolve_ast(
                ctx, *condition, templates, memo, output,
            )),
            then_branch: std::boxed::Box::new(self::resolve_ast(
                ctx,
                *then_branch,
                templates,
                memo,
                output,
            )),
            else_if_branch: self::resolve_node_ast_list(
                ctx,
                else_if_branch,
                templates,
                memo,
                output,
            ),
            else_branch: else_branch.map(|branch| {
                std::boxed::Box::new(self::resolve_ast(ctx, *branch, templates, memo, output))
            }),
            kind,
            span,
            id,
        },
        Ast::CompileTimeIf {
            condition,
            then_branch,
            else_if_branch,
            else_branch,
            span,
            ..
        } => {
            let condition: Ast<'parser> =
                self::resolve_ast(ctx, *condition, templates, memo, output);

            match thrustc_compile_time::fold(&condition) {
                Some(BuiltinValue::Bool(true)) => {
                    return self::resolve_ast(ctx, *then_branch, templates, memo, output);
                }
                Some(BuiltinValue::Bool(false)) => {}
                _ => {
                    ctx.add_error_report(CompilationIssue::Error(
                        CompilationIssueCode::E0019,
                        "The compile-time condition must resolve to a constant boolean.".into(),
                        "Generic '@if' conditions must become constant after type substitution."
                            .into(),
                        None,
                        span,
                    ));

                    return Ast::invalid_ast(span);
                }
            }

            for elif in else_if_branch {
                let Ast::Elif {
                    condition,
                    block,
                    span,
                    ..
                } = elif
                else {
                    continue;
                };

                let condition: Ast<'parser> =
                    self::resolve_ast(ctx, *condition, templates, memo, output);

                match thrustc_compile_time::fold(&condition) {
                    Some(BuiltinValue::Bool(true)) => {
                        return self::resolve_ast(ctx, *block, templates, memo, output);
                    }
                    Some(BuiltinValue::Bool(false)) => {}
                    _ => {
                        ctx.add_error_report(CompilationIssue::Error(
                            CompilationIssueCode::E0019,
                            "The compile-time condition must resolve to a constant boolean."
                                .into(),
                            "Generic '@if' conditions must become constant after type substitution."
                                .into(),
                            None,
                            span,
                        ));

                        return Ast::invalid_ast(span);
                    }
                }
            }

            if let Some(otherwise) = else_branch {
                if let Ast::Else { block, .. } = *otherwise {
                    return self::resolve_ast(ctx, *block, templates, memo, output);
                }
            }

            ctx.add_error_report(CompilationIssue::Error(
                CompilationIssueCode::E0019,
                "The '@if' compile-time conditional has no active branch.".into(),
                "Every '@if'/'@elif' condition was false and there is no '@else' branch. Make a condition true or add an '@else' branch.".into(),
                None,
                span,
            ));

            Ast::invalid_ast(span)
        }
        Ast::Elif {
            condition,
            block,
            kind,
            span,
            id,
        } => Ast::Elif {
            condition: std::boxed::Box::new(self::resolve_ast(
                ctx, *condition, templates, memo, output,
            )),
            block: std::boxed::Box::new(self::resolve_ast(ctx, *block, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::Else {
            block,
            kind,
            span,
            id,
        } => Ast::Else {
            block: std::boxed::Box::new(self::resolve_ast(ctx, *block, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::For {
            local,
            condition,
            actions,
            block,
            kind,
            span,
            id,
        } => Ast::For {
            local: std::boxed::Box::new(self::resolve_ast(ctx, *local, templates, memo, output)),
            condition: std::boxed::Box::new(self::resolve_ast(
                ctx, *condition, templates, memo, output,
            )),
            actions: std::boxed::Box::new(self::resolve_ast(
                ctx, *actions, templates, memo, output,
            )),
            block: std::boxed::Box::new(self::resolve_ast(ctx, *block, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::While {
            variable,
            condition,
            block,
            kind,
            span,
            id,
        } => Ast::While {
            variable: variable.map(|local| {
                std::boxed::Box::new(self::resolve_ast(ctx, *local, templates, memo, output))
            }),
            condition: std::boxed::Box::new(self::resolve_ast(
                ctx, *condition, templates, memo, output,
            )),
            block: std::boxed::Box::new(self::resolve_ast(ctx, *block, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::Loop {
            block,
            kind,
            span,
            id,
        } => Ast::Loop {
            block: std::boxed::Box::new(self::resolve_ast(ctx, *block, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::Continue { kind, span, id } => Ast::Continue { kind, span, id },
        Ast::Break { kind, span, id } => Ast::Break { kind, span, id },
        Ast::ContinueAll { kind, span, id } => Ast::ContinueAll { kind, span, id },
        Ast::BreakAll { kind, span, id } => Ast::BreakAll { kind, span, id },
        Ast::Block {
            nodes,
            post,
            post_positions,
            kind,
            span,
            id,
        } => Ast::Block {
            nodes: self::resolve_node_ast_list(ctx, nodes, templates, memo, output),
            post: self::resolve_node_ast_list(ctx, post, templates, memo, output),
            post_positions: post_positions.clone(),
            kind,
            span,
            id,
        },
        Ast::Defer {
            node,
            kind,
            span,
            id,
        } => Ast::Defer {
            node: std::boxed::Box::new(self::resolve_ast(ctx, *node, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::CustomType {
            name,
            kind,
            span,
            id,
        } => Ast::CustomType {
            name,
            kind,
            span,
            id,
        },
        Ast::Enum {
            name,
            data,
            attributes,
            kind,
            span,
            id,
        } => Ast::Enum {
            name,
            data: self::resolve_enum_data(ctx, data, templates, memo, output),
            attributes,
            kind,
            span,
            id,
        },
        Ast::EnumValue {
            name,
            value,
            kind,
            span,
            id,
        } => Ast::EnumValue {
            name,
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::CompilerIntrinsic {
            name,
            external_name,
            parameters,
            parameters_types,
            return_type,
            attributes,
            span,
            id,
        } => Ast::CompilerIntrinsic {
            name,
            external_name,
            parameters: self::resolve_node_ast_list(ctx, parameters, templates, memo, output),
            parameters_types,
            return_type,
            attributes,
            span,
            id,
        },
        Ast::CompilerIntrinsicParameter { kind, span, id } => {
            Ast::CompilerIntrinsicParameter { kind, span, id }
        }
        Ast::AssemblerFunction {
            name,
            ascii_name,
            parameters,
            parameters_types,
            assembler,
            return_type,
            attributes,
            span,
            id,
        } => Ast::AssemblerFunction {
            name,
            ascii_name,
            parameters: self::resolve_node_ast_list(ctx, parameters, templates, memo, output),
            parameters_types,
            assembler,
            return_type,
            attributes,
            span,
            id,
        },
        Ast::AssemblerFunctionParameter {
            name,
            kind,
            position,
            span,
            id,
        } => Ast::AssemblerFunctionParameter {
            name,
            kind,
            position,
            span,
            id,
        },
        Ast::Function {
            name,
            ascii_name,
            demangling_name,
            original_name,
            parameters,
            parameter_types,
            body,
            return_type,
            attributes,
            span,
            id,
        } => Ast::Function {
            name,
            ascii_name,
            demangling_name,
            original_name,
            parameters: self::resolve_node_ast_list(ctx, parameters, templates, memo, output),
            parameter_types,
            body: body.map(|block| {
                std::boxed::Box::new(self::resolve_ast(ctx, *block, templates, memo, output))
            }),
            return_type,
            attributes,
            span,
            id,
        },
        Ast::FunctionParameter {
            name,
            ascii_name,
            kind,
            position,
            metadata,
            span,
            id,
        } => {
            let metadata: FunctionParameterMetadata =
                if metadata.is_mutable() != kind.is_ptr_like_type() {
                    FunctionParameterMetadata::new(kind.is_ptr_like_type())
                } else {
                    metadata
                };

            Ast::FunctionParameter {
                name,
                ascii_name,
                kind,
                position,
                metadata,
                span,
                id,
            }
        }
        Ast::Return {
            expression,
            kind,
            span,
            id,
        } => {
            let expression: Option<std::boxed::Box<Ast<'parser>>> = expression.map(|value| {
                std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output))
            });
            let kind: Type = expression
                .as_ref()
                .map_or(kind, |value| value.get_any_type().clone());

            Ast::Return {
                expression,
                kind,
                span,
                id,
            }
        }
        Ast::Static {
            name,
            ascii_name,
            kind,
            value,
            attributes,
            modificators,
            metadata,
            span,
            id,
        } => Ast::Static {
            name,
            ascii_name,
            kind,
            value: value.map(|initializer| {
                std::boxed::Box::new(self::resolve_ast(
                    ctx,
                    *initializer,
                    templates,
                    memo,
                    output,
                ))
            }),
            attributes,
            modificators,
            metadata,
            span,
            id,
        },
        Ast::Const {
            name,
            ascii_name,
            kind,
            value,
            attributes,
            modificators,
            metadata,
            span,
            id,
        } => Ast::Const {
            name,
            ascii_name,
            kind,
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            attributes,
            modificators,
            metadata,
            span,
            id,
        },
        Ast::Var {
            name,
            ascii_name,
            kind,
            value,
            attributes,
            modificators,
            metadata,
            span,
            id,
        } => Ast::Var {
            name,
            ascii_name,
            kind,
            value: value.map(|initializer| {
                std::boxed::Box::new(self::resolve_ast(
                    ctx,
                    *initializer,
                    templates,
                    memo,
                    output,
                ))
            }),
            attributes,
            modificators,
            metadata,
            span,
            id,
        },
        Ast::Reference {
            name,
            generic_args,
            kind,
            metadata,
            span,
            id,
        } => {
            let metadata: ReferenceMetadata =
                if matches!(metadata.get_type(), ReferenceType::Parameter)
                    && metadata.is_allocated() != kind.is_ptr_like_type()
                {
                    ReferenceMetadata::new(
                        kind.is_ptr_like_type(),
                        metadata.is_mutable(),
                        ReferenceType::Parameter,
                        metadata.is_unitialized(),
                        metadata.get_atomic_ord(),
                    )
                } else {
                    metadata
                };

            Ast::Reference {
                name,
                generic_args,
                kind,
                metadata,
                span,
                id,
            }
        }
        Ast::Mutation {
            source,
            value,
            kind,
            span,
            id,
        } => Ast::Mutation {
            source: std::boxed::Box::new(self::resolve_ast(ctx, *source, templates, memo, output)),
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::Address {
            source,
            indexes,
            kind,
            span,
            id,
        } => Ast::Address {
            source: std::boxed::Box::new(self::resolve_ast(ctx, *source, templates, memo, output)),
            indexes: self::resolve_node_ast_list(ctx, indexes, templates, memo, output),
            kind,
            span,
            id,
        },
        Ast::Write {
            source,
            write_value,
            write_type,
            span,
            id,
        } => Ast::Write {
            source: std::boxed::Box::new(self::resolve_ast(ctx, *source, templates, memo, output)),
            write_value: std::boxed::Box::new(self::resolve_ast(
                ctx,
                *write_value,
                templates,
                memo,
                output,
            )),
            write_type,
            span,
            id,
        },
        Ast::Load {
            source,
            kind,
            modificators,
            metadata,
            span,
            id,
        } => Ast::Load {
            source: std::boxed::Box::new(self::resolve_ast(ctx, *source, templates, memo, output)),
            kind,
            modificators,
            metadata,
            span,
            id,
        },
        Ast::Deref {
            value,
            kind,
            modificators,
            metadata,
            span,
            id,
        } => Ast::Deref {
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            kind,
            modificators,
            metadata,
            span,
            id,
        },
        Ast::As {
            from,
            cast,
            metadata,
            span,
            id,
        } => Ast::As {
            from: std::boxed::Box::new(self::resolve_ast(ctx, *from, templates, memo, output)),
            cast,
            metadata,
            span,
            id,
        },
        Ast::GetLocation {
            expr,
            kind,
            span,
            id,
        } => Ast::GetLocation {
            expr: std::boxed::Box::new(self::resolve_ast(ctx, *expr, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::ModuleExpression {
            data,
            values,
            span,
            id,
        } => Ast::ModuleExpression {
            data,
            values: self::resolve_module_expression_values(ctx, values, templates, memo, output),
            span,
            id,
        },
        Ast::IndirectCall {
            function,
            function_type,
            args,
            kind,
            span,
            id,
        } => Ast::IndirectCall {
            function: std::boxed::Box::new(self::resolve_ast(
                ctx, *function, templates, memo, output,
            )),
            function_type,
            args: self::resolve_node_ast_list(ctx, args, templates, memo, output),
            kind,
            span,
            id,
        },
        Ast::AsmValue {
            assembler,
            parameters_types,
            args,
            kind,
            attributes,
            span,
            id,
        } => Ast::AsmValue {
            assembler,
            parameters_types,
            args: self::resolve_node_ast_list(ctx, args, templates, memo, output),
            kind,
            attributes,
            span,
            id,
        },
        Ast::BinaryOp {
            left,
            operator,
            right,
            kind,
            span,
            id,
        } => Ast::BinaryOp {
            left: std::boxed::Box::new(self::resolve_ast(ctx, *left, templates, memo, output)),
            operator,
            right: std::boxed::Box::new(self::resolve_ast(ctx, *right, templates, memo, output)),
            kind,
            span,
            id,
        },
        Ast::UnaryOp {
            operator,
            kind,
            node,
            before,
            span,
            id,
        } => Ast::UnaryOp {
            operator,
            kind,
            node: std::boxed::Box::new(self::resolve_ast(ctx, *node, templates, memo, output)),
            before,
            span,
            id,
        },
        Ast::Group {
            node,
            kind,
            span,
            id,
        } => Ast::Group {
            node: std::boxed::Box::new(self::resolve_ast(ctx, *node, templates, memo, output)),
            kind,
            span,
            id,
        },

        Ast::Builtin {
            builtin: AstBuiltin::HasDeallocator { ty, span },
            ..
        } => {
            let mut report: Option<CompilationIssue> = None;
            let options = ctx.get_options();

            let deallocator_metadata: Vec<DeallocatorMetadata> = ctx.take_deallocator_metadata();

            let found: bool = {
                let mut import_context: thrustc_import::context::ImportContext<'parser, '_> =
                    ctx.import_context();

                let imported: bool =
                    match thrustc_import::attributes::search_and_build_deallocator_for_type(
                        &mut import_context,
                        &ty,
                        span,
                        options,
                    ) {
                        Ok(found) => found.is_some(),
                        Err(error) => {
                            report = Some(error);

                            false
                        }
                    };

                let synthesized: Vec<Ast<'parser>> = std::mem::take(import_context.get_mut_ast());

                for node in synthesized {
                    output.push(node);
                }

                imported
                    || crate::builtins::deallocator::find_local_deallocator_candidate(
                        &import_context,
                        &deallocator_metadata,
                        &ty,
                        span,
                    )
                    .is_some()
                    || crate::builtins::deallocator::supports_arc_derived_drop(&ty, options)
            };

            ctx.set_deallocator_metadata(deallocator_metadata);

            if let Some(error) = report {
                ctx.add_error_report(error);
            }

            Ast::new_boolean(Type::Bool { span }, found as u64, span)
        }

        Ast::Builtin {
            builtin: AstBuiltin::DeallocatorOf { ty, span },
            ..
        } => {
            let mut report: Option<CompilationIssue> = None;
            let options = ctx.get_options();

            let deallocator_metadata: Vec<DeallocatorMetadata> = ctx.take_deallocator_metadata();

            let built: Option<(Ast<'parser>, Ast<'parser>)> = {
                let mut import_context: thrustc_import::context::ImportContext<'parser, '_> =
                    ctx.import_context();

                let built: Option<(Ast<'parser>, Ast<'parser>)> =
                    match crate::builtins::deallocator::build_deallocator_value(
                        &mut import_context,
                        &deallocator_metadata,
                        ty,
                        span,
                        options,
                    ) {
                        Ok(built) => built,
                        Err(error) => {
                            report = Some(error);

                            None
                        }
                    };

                let synthesized: Vec<Ast<'parser>> = std::mem::take(import_context.get_mut_ast());

                for node in synthesized {
                    output.push(node);
                }

                built
            };

            ctx.set_deallocator_metadata(deallocator_metadata);

            if let Some(error) = report {
                ctx.add_error_report(error);
            }

            let Some((wrapper, reference)) = built else {
                ctx.add_error_report(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The type has no deallocator.".into(),
                    "Mark a function that receives ptr[T] with '@deallocator', or pass a manual dropper to newRcWithDrop/newArcWithDrop.".into(),
                    None,
                    span,
                ));

                return Ast::invalid_ast(span);
            };

            let wrapper_name: &str = match &wrapper {
                Ast::Function { name, .. } => name.as_str(),
                _ => "",
            };

            let already_synthesized: bool = output.iter().any(
                |node| matches!(node, Ast::Function { name, .. } if name.as_str() == wrapper_name),
            );

            if !already_synthesized {
                let resolved: Ast<'parser> =
                    self::resolve_ast(ctx, wrapper, templates, memo, output);

                output.push(resolved);
            }

            reference
        }
        Ast::Builtin {
            builtin: AstBuiltin::HasCopyConstructor { ty, span },
            ..
        } => {
            let mut report: Option<CompilationIssue> = None;
            let options = ctx.get_options();

            let copy_constructor_metadata: Vec<CopyConstructorMetadata> =
                ctx.take_copy_constructor_metadata();

            let found: bool = {
                let mut import_context: thrustc_import::context::ImportContext<'parser, '_> =
                    ctx.import_context();

                let imported: bool =
                    match thrustc_import::attributes::search_and_build_copy_constructor_for_type(
                        &mut import_context,
                        &ty,
                        span,
                        options,
                    ) {
                        Ok(found) => found.is_some(),
                        Err(error) => {
                            report = Some(error);

                            false
                        }
                    };

                let synthesized: Vec<Ast<'parser>> = std::mem::take(import_context.get_mut_ast());

                for node in synthesized {
                    output.push(node);
                }

                imported
                    || crate::builtins::copy_constructor::find_local_copy_constructor_candidate(
                        &import_context,
                        &copy_constructor_metadata,
                        &ty,
                        span,
                    )
                    .is_some()
            };

            ctx.set_copy_constructor_metadata(copy_constructor_metadata);

            if let Some(error) = report {
                ctx.add_error_report(error);
            }

            Ast::new_boolean(Type::Bool { span }, found as u64, span)
        }

        Ast::Builtin {
            builtin: AstBuiltin::CopyConstructorOf { ty, span },
            ..
        } => {
            let mut report: Option<CompilationIssue> = None;
            let options = ctx.get_options();

            let copy_constructor_metadata: Vec<CopyConstructorMetadata> =
                ctx.take_copy_constructor_metadata();

            let built: Option<(Ast<'parser>, Ast<'parser>)> = {
                let mut import_context: thrustc_import::context::ImportContext<'parser, '_> =
                    ctx.import_context();

                let built: Option<(Ast<'parser>, Ast<'parser>)> =
                    match builtins::copy_constructor::build_copy_constructor_value(
                        &mut import_context,
                        &copy_constructor_metadata,
                        ty.clone(),
                        span,
                        options,
                    ) {
                        Ok(built) => built,
                        Err(error) => {
                            report = Some(error);

                            None
                        }
                    };

                let synthesized: Vec<Ast<'parser>> = std::mem::take(import_context.get_mut_ast());

                for node in synthesized {
                    output.push(node);
                }

                built
            };

            ctx.set_copy_constructor_metadata(copy_constructor_metadata);

            if let Some(error) = report {
                ctx.add_error_report(error);
            }

            let Some((wrapper, reference)) = built else {
                ctx.add_error_report(CompilationIssue::Error(
                    CompilationIssueCode::E0019,
                    "The type has no copy constructor.".into(),
                    "Mark a function that receives ptr[T] and returns T with '@copyConstructor', or name it copy<T>.".into(),
                    None,
                    span,
                ));

                return Ast::invalid_ast(span);
            };

            let wrapper_name: &str = match &wrapper {
                Ast::Function { name, .. } => name.as_str(),
                _ => "",
            };

            let already_synthesized: bool = output.iter().any(
                |node| matches!(node, Ast::Function { name, .. } if name.as_str() == wrapper_name),
            );

            if !already_synthesized {
                let resolved: Ast<'parser> =
                    self::resolve_ast(ctx, wrapper, templates, memo, output);

                output.push(resolved);
            }

            reference
        }
        Ast::Builtin {
            builtin,
            kind,
            span,
            id,
        } => Ast::Builtin {
            builtin: self::resolve_builtin(ctx, builtin, templates, memo, output),
            kind,
            span,
            id,
        },
        Ast::Import { span, kind, id } => Ast::Import { span, kind, id },
        Ast::ImportC {
            path,
            alias,
            span,
            path_span,
            kind,
            id,
        } => Ast::ImportC {
            path,
            alias,
            span,
            path_span,
            kind,
            id,
        },
        Ast::Unreachable { span, kind, id } => Ast::Unreachable { span, kind, id },
        Ast::Invalid { kind, span, id } => Ast::Invalid { kind, span, id },
    }
}

pub fn resolve_ast<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    node: Ast<'parser>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) -> Ast<'parser> {
    match node {
        Ast::Call {
            name,
            args,
            generic_args,
            kind,
            span,
            id,
        } if !generic_args.is_empty() || ctx.get_symbols().has_generic_function(&name) => {
            let argument_types: Vec<Type> = args
                .iter()
                .map(|argument| match argument.get_value_type() {
                    Ok(ty) => ty.clone(),
                    Err(_) => Type::Void { span },
                })
                .collect();

            let result: Option<Result<(thrustc_generics::SolveResult, String), CompilationIssue>> =
                ctx.get_symbols().get_generic_function(&name).map(|entry| {
                    thrustc_generics::solve_generic_call(
                        entry.get_type_params(),
                        &generic_args,
                        entry.get_parameter_types(),
                        &argument_types,
                        entry.get_return_type(),
                        entry.has_varargs(),
                        span,
                    )
                    .map(|result| (result, entry.get_name().clone()))
                });

            let result: Result<(thrustc_generics::SolveResult, String), CompilationIssue> =
                match result {
                    Some(result) => result,
                    None => {
                        return Ast::Call {
                            name,
                            args: self::resolve_node_ast_list(ctx, args, templates, memo, output),
                            generic_args,
                            kind,
                            span,
                            id,
                        };
                    }
                };

            match result {
                Ok((result, entry_name)) => {
                    let (env, return_type): (thrustc_generics::TypeEnv, Type) = result.into_parts();

                    let origin: Option<std::borrow::Cow<'_, str>> = ctx
                        .get_symbols()
                        .get_import_origin(&name)
                        .map(|path| path.to_string_lossy());

                    let key: String =
                        thrustc_generics::get_key(origin.as_deref(), &entry_name, &env);

                    let Some(entry) = ctx.get_symbols().get_generic_function(&name).cloned() else {
                        return Ast::Call {
                            name,
                            args: self::resolve_node_ast_list(ctx, args, templates, memo, output),
                            generic_args: Vec::with_capacity(0),
                            kind,
                            span,
                            id,
                        };
                    };

                    generics::add_and_check_generic_function_instantiation(
                        ctx, &name, &entry, env, &key, templates, memo, output,
                    );

                    Ast::Call {
                        name: key,
                        args: self::resolve_node_ast_list(ctx, args, templates, memo, output),
                        generic_args: Vec::with_capacity(0),
                        kind: return_type,
                        span,
                        id,
                    }
                }
                Err(_) => Ast::Call {
                    name,
                    args: self::resolve_node_ast_list(ctx, args, templates, memo, output),
                    generic_args: Vec::with_capacity(0),
                    kind,
                    span,
                    id,
                },
            }
        }

        Ast::Reference {
            name,
            generic_args,
            kind,
            metadata,
            span,
            id,
        } if !generic_args.is_empty() => {
            let env: Result<(thrustc_generics::TypeEnv, String), CompilationIssue> =
                match ctx.get_symbols().get_generic_function(&name) {
                    Some(entry) => thrustc_generics::solve_explicit_generic_arguments_only(
                        entry.get_type_params(),
                        &generic_args,
                        span,
                    )
                    .map(|env| (env, entry.get_name().clone())),
                    None => Err(CompilationIssue::Error(
                        CompilationIssueCode::E0028,
                        format!("'{}' not found.", name),
                        "You should make sure that it exists at this scope.".into(),
                        None,
                        span,
                    )),
                };

            let (env, entry_name): (thrustc_generics::TypeEnv, String) = match env {
                Ok(env) => env,
                Err(error) => {
                    ctx.add_error_report(error);

                    return Ast::invalid_ast(span);
                }
            };

            let origin: Option<std::borrow::Cow<'_, str>> = ctx
                .get_symbols()
                .get_import_origin(&name)
                .map(|path| path.to_string_lossy());

            let key: String = thrustc_generics::get_key(origin.as_deref(), &entry_name, &env);

            let Some(entry) = ctx.get_symbols().get_generic_function(&name).cloned() else {
                ctx.add_error_report(CompilationIssue::Error(
                    CompilationIssueCode::E0028,
                    format!("'{}' not found.", name),
                    "You should make sure that it exists at this scope.".into(),
                    None,
                    span,
                ));

                return Ast::invalid_ast(span);
            };

            let resolved_kind: Type = thrustc_generics::substitute(&kind, &env);

            generics::add_and_check_generic_function_instantiation(
                ctx, &name, &entry, env, &key, templates, memo, output,
            );

            Ast::Reference {
                name: key,
                generic_args: Vec::with_capacity(0),
                kind: resolved_kind,
                metadata,
                span,
                id,
            }
        }

        Ast::Builtin {
            builtin:
                AstBuiltin::DeferredCompileTime {
                    name,
                    arguments,
                    span,
                },
            ..
        } => {
            let mut builtin_arguments: Vec<BuiltinArgument> = Vec::with_capacity(arguments.len());

            for argument in arguments {
                match argument {
                    DeferredBuiltinArgument::Type { ty, span } => {
                        builtin_arguments.push(BuiltinArgument::Type { ty, span });
                    }
                    DeferredBuiltinArgument::Value { expression, span } => {
                        let resolved: Ast<'parser> =
                            self::resolve_ast(ctx, *expression, templates, memo, output);

                        let Some(value) = thrustc_compile_time::fold(&resolved) else {
                            ctx.add_error_report(CompilationIssue::Error(
                                CompilationIssueCode::E0006,
                                "The compiler builtin expects a constant argument.".into(),
                                "You should pass a constant value.".into(),
                                None,
                                span,
                            ));

                            return Ast::invalid_ast(span);
                        };

                        builtin_arguments.push(BuiltinArgument::Value { value, span });
                    }
                }
            }

            match ctx.evaluate_builtin(name, &builtin_arguments, span) {
                Ok(ast) => ast,
                Err(error) => {
                    ctx.add_error_report(error);

                    Ast::invalid_ast(span)
                }
            }
        }

        other => self::resolve_children(ctx, other, templates, memo, output),
    }
}

pub fn resolve_builtin<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    builtin: AstBuiltin<'parser>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) -> AstBuiltin<'parser> {
    match builtin {
        AstBuiltin::Halloc { of, span } => AstBuiltin::Halloc { of, span },
        AstBuiltin::MemCpy {
            src,
            dst,
            size,
            span,
        } => AstBuiltin::MemCpy {
            src: std::boxed::Box::new(self::resolve_ast(ctx, *src, templates, memo, output)),
            dst: std::boxed::Box::new(self::resolve_ast(ctx, *dst, templates, memo, output)),
            size: std::boxed::Box::new(self::resolve_ast(ctx, *size, templates, memo, output)),
            span,
        },
        AstBuiltin::MemMove {
            src,
            dst,
            size,
            span,
        } => AstBuiltin::MemMove {
            src: std::boxed::Box::new(self::resolve_ast(ctx, *src, templates, memo, output)),
            dst: std::boxed::Box::new(self::resolve_ast(ctx, *dst, templates, memo, output)),
            size: std::boxed::Box::new(self::resolve_ast(ctx, *size, templates, memo, output)),
            span,
        },
        AstBuiltin::MemSet {
            dst,
            new_size,
            size,
            span,
        } => AstBuiltin::MemSet {
            dst: std::boxed::Box::new(self::resolve_ast(ctx, *dst, templates, memo, output)),
            new_size: std::boxed::Box::new(self::resolve_ast(
                ctx, *new_size, templates, memo, output,
            )),
            size: std::boxed::Box::new(self::resolve_ast(ctx, *size, templates, memo, output)),
            span,
        },
        AstBuiltin::BitSizeOf { ty, span } => AstBuiltin::BitSizeOf { ty, span },
        AstBuiltin::AbiSizeOf { ty, span } => AstBuiltin::AbiSizeOf { ty, span },
        AstBuiltin::AbiAlignOf { ty, span } => AstBuiltin::AbiAlignOf { ty, span },
        AstBuiltin::ArbitraryArg { ty, span } => AstBuiltin::ArbitraryArg { ty, span },
        AstBuiltin::ArbitraryArgs { span } => AstBuiltin::ArbitraryArgs { span },
        AstBuiltin::AtomicRMW {
            operation,
            destination,
            value,
            span,
        } => AstBuiltin::AtomicRMW {
            operation,
            destination: std::boxed::Box::new(self::resolve_ast(
                ctx,
                *destination,
                templates,
                memo,
                output,
            )),
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            span,
        },
        AstBuiltin::AtomicCompareAndSwap {
            destination,
            expected,
            new_value,
            success,
            failure,
            span,
        } => AstBuiltin::AtomicCompareAndSwap {
            destination: std::boxed::Box::new(self::resolve_ast(
                ctx,
                *destination,
                templates,
                memo,
                output,
            )),
            expected: std::boxed::Box::new(self::resolve_ast(
                ctx, *expected, templates, memo, output,
            )),
            new_value: std::boxed::Box::new(self::resolve_ast(
                ctx, *new_value, templates, memo, output,
            )),
            success,
            failure,
            span,
        },
        AstBuiltin::AtomicFence { ordering, span } => AstBuiltin::AtomicFence { ordering, span },
        AstBuiltin::HasDeallocator { ty, span } => AstBuiltin::HasDeallocator { ty, span },
        AstBuiltin::DeallocatorOf { ty, span } => AstBuiltin::DeallocatorOf { ty, span },
        AstBuiltin::HasCopyConstructor { ty, span } => AstBuiltin::HasCopyConstructor { ty, span },
        AstBuiltin::CopyConstructorOf { ty, span } => AstBuiltin::CopyConstructorOf { ty, span },
        AstBuiltin::ARCRTWeakDowngrade { value, ty, span } => AstBuiltin::ARCRTWeakDowngrade {
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            ty,
            span,
        },
        AstBuiltin::ARCRTWeakUpgrade { value, ty, span } => AstBuiltin::ARCRTWeakUpgrade {
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            ty,
            span,
        },
        AstBuiltin::ARCRTWeakIsNull { value, span } => AstBuiltin::ARCRTWeakIsNull {
            value: std::boxed::Box::new(self::resolve_ast(ctx, *value, templates, memo, output)),
            span,
        },
        AstBuiltin::ArbitraryArgsStart { span } => AstBuiltin::ArbitraryArgsStart { span },
        AstBuiltin::ArbitraryArgsCopy { source, span } => AstBuiltin::ArbitraryArgsCopy {
            source: std::boxed::Box::new(self::resolve_ast(ctx, *source, templates, memo, output)),
            span,
        },
        AstBuiltin::ArbitraryArgsEnd { list, span } => AstBuiltin::ArbitraryArgsEnd {
            list: std::boxed::Box::new(self::resolve_ast(ctx, *list, templates, memo, output)),
            span,
        },
        AstBuiltin::ArbitraryArgFrom { list, ty, span } => AstBuiltin::ArbitraryArgFrom {
            list: std::boxed::Box::new(self::resolve_ast(ctx, *list, templates, memo, output)),
            ty,
            span,
        },
        AstBuiltin::ArbitraryArgsCount { span } => AstBuiltin::ArbitraryArgsCount { span },
        AstBuiltin::DeferredCompileTime {
            name,
            arguments,
            span,
        } => AstBuiltin::DeferredCompileTime {
            name,
            arguments,
            span,
        },
    }
}

pub fn resolve_constructor_data<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    data: ConstructorData<'parser>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) -> ConstructorData<'parser> {
    data.into_iter()
        .map(|(field_name, expression, target_type, position)| {
            (
                field_name,
                self::resolve_ast(ctx, expression, templates, memo, output),
                target_type,
                position,
            )
        })
        .collect()
}

pub fn resolve_enum_data<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    data: EnumData<'parser>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) -> EnumData<'parser> {
    data.into_iter()
        .map(|(name, ty, expression)| {
            (
                name,
                ty,
                self::resolve_ast(ctx, expression, templates, memo, output),
            )
        })
        .collect()
}

pub fn resolve_module_expression_values<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    values: ModuleExpressionValues<'parser>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) -> ModuleExpressionValues<'parser> {
    match values {
        ModuleExpressionValues::Call { arguments, span } => ModuleExpressionValues::Call {
            arguments: self::resolve_node_ast_list(ctx, arguments, templates, memo, output),
            span,
        },
        ModuleExpressionValues::Reference { name, span } => {
            ModuleExpressionValues::Reference { name, span }
        }
    }
}

pub fn resolve_node_ast_list<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    nodes: Vec<Ast<'parser>>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) -> Vec<Ast<'parser>> {
    nodes
        .into_iter()
        .map(|node| self::resolve_ast(ctx, node, templates, memo, output))
        .collect()
}
