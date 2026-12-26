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

use thrustc_ast::{Ast, ModuleExpressionValues};
use thrustc_code_location::Span;
use thrustc_errors::CompilationIssue;
use thrustc_options::CompilerOptions;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{
    ConstantTypeExtensions, TypeCodeLocation, TypeIsExtensions, TypeStructExtensions,
};

use crate::builtins;
use crate::context::GenericsContext;
use crate::metadata::DeallocatorMetadata;
use crate::resolve;

pub fn resolve_arc_generic_autodrop_deallocators<'parser>(
    ctx: &mut GenericsContext<'parser, '_>,
    templates: &HashMap<String, Ast<'parser>>,
    memo: &mut HashSet<String>,
    output: &mut Vec<Ast<'parser>>,
) {
    if !ctx.get_options().is_arc_memory_safety_enabled() {
        return;
    }

    let mut processed: Vec<Type> = Vec::with_capacity(8);
    let mut iterations: usize = 0;

    while iterations < 64 {
        iterations = iterations.saturating_add(1);

        let mut discovered: Vec<Type> = Vec::with_capacity(8);

        for node in output.iter() {
            self::collect_types_from_ast(node, &mut discovered);
        }

        let mut pending: Vec<Type> = Vec::with_capacity(discovered.len());

        for ty in discovered {
            if processed.iter().any(|other| other == &ty) {
                continue;
            }

            let stripped: Type = ty.remove_all_constant_type();

            if !stripped.is_struct_type()
                || !stripped
                    .get_struct_origin()
                    .is_some_and(|origin| origin.get_module_path().starts_with("std::"))
            {
                continue;
            }

            processed.push(ty.clone());
            pending.push(ty);
        }

        if pending.is_empty() {
            break;
        }

        for ty in pending {
            let span: Span = ty.get_code_location();

            let options: &CompilerOptions = ctx.get_options();
            let deallocator_metadata: Vec<DeallocatorMetadata> = ctx.take_deallocator_metadata();

            let mut report: Option<CompilationIssue> = None;

            let built: Option<(Ast<'parser>, Ast<'parser>)> = {
                let mut import_context = ctx.import_context();

                let result: Result<Option<(Ast<'_>, Ast<'_>)>, CompilationIssue> =
                    builtins::deallocator::build_deallocator_value(
                        &mut import_context,
                        &deallocator_metadata,
                        ty.clone(),
                        span,
                        options,
                    );

                let synthesized: Vec<Ast<'parser>> = std::mem::take(import_context.get_mut_ast());

                for node in synthesized {
                    output.push(node);
                }

                match result {
                    Ok(built) => built,
                    Err(error) => {
                        report = Some(error);
                        None
                    }
                }
            };

            ctx.set_deallocator_metadata(deallocator_metadata);

            if let Some(error) = report {
                ctx.add_error_report(error);
                continue;
            }

            let Some((wrapper, _reference)) = built else {
                continue;
            };

            let _: Ast<'parser> = resolve::resolve_ast(ctx, wrapper, templates, memo, output);
        }
    }
}

fn collect_types_from_ast(node: &Ast<'_>, out: &mut Vec<Type>) {
    match node {
        Ast::Constructor { kind, data, .. } => {
            if !out.iter().any(|other| other == kind) {
                out.push(kind.clone());
            }

            for (_, expression, _, _) in data.iter() {
                self::collect_types_from_ast(expression, out);
            }
        }
        Ast::Call { args, .. } => {
            for arg in args.iter() {
                self::collect_types_from_ast(arg, out);
            }
        }
        Ast::Reference { .. } => (),
        Ast::FixedArray { items, .. }
        | Ast::NativeVector { items, .. }
        | Ast::Array { items, .. } => {
            for item in items.iter() {
                self::collect_types_from_ast(item, out);
            }
        }
        Ast::Index { source, index, .. } => {
            self::collect_types_from_ast(source, out);
            self::collect_types_from_ast(index, out);
        }
        Ast::Struct { .. } => (),
        Ast::Property { source, .. } => self::collect_types_from_ast(source, out),
        Ast::If {
            condition,
            then_branch,
            else_if_branch,
            else_branch,
            ..
        }
        | Ast::CompileTimeIf {
            condition,
            then_branch,
            else_if_branch,
            else_branch,
            ..
        } => {
            self::collect_types_from_ast(condition, out);
            self::collect_types_from_ast(then_branch, out);

            for branch in else_if_branch.iter() {
                self::collect_types_from_ast(branch, out);
            }

            if let Some(else_branch) = else_branch {
                self::collect_types_from_ast(else_branch, out);
            }
        }
        Ast::Elif {
            condition, block, ..
        } => {
            self::collect_types_from_ast(condition, out);
            self::collect_types_from_ast(block, out);
        }
        Ast::Else { block, .. } => self::collect_types_from_ast(block, out),
        Ast::For {
            local,
            condition,
            actions,
            block,
            ..
        } => {
            self::collect_types_from_ast(local, out);
            self::collect_types_from_ast(condition, out);
            self::collect_types_from_ast(actions, out);
            self::collect_types_from_ast(block, out);
        }
        Ast::While {
            variable,
            condition,
            block,
            ..
        } => {
            if let Some(variable) = variable {
                self::collect_types_from_ast(variable, out);
            }

            self::collect_types_from_ast(condition, out);
            self::collect_types_from_ast(block, out);
        }
        Ast::Loop { block, .. } => self::collect_types_from_ast(block, out),
        Ast::Block { nodes, post, .. } => {
            for node in nodes.iter() {
                self::collect_types_from_ast(node, out);
            }
            for node in post.iter() {
                self::collect_types_from_ast(node, out);
            }
        }
        Ast::Defer { node, .. } => self::collect_types_from_ast(node, out),
        Ast::Enum { data, .. } => {
            for (_, _, expression) in data.iter() {
                self::collect_types_from_ast(expression, out);
            }
        }
        Ast::EnumValue { value, .. } => self::collect_types_from_ast(value, out),
        Ast::Function {
            parameters, body, ..
        } => {
            for parameter in parameters.iter() {
                self::collect_types_from_ast(parameter, out);
            }

            if let Some(body) = body {
                self::collect_types_from_ast(body, out);
            }
        }
        Ast::Return { expression, .. } => {
            if let Some(expression) = expression {
                self::collect_types_from_ast(expression, out);
            }
        }
        Ast::Static { value, .. } => {
            if let Some(value) = value {
                self::collect_types_from_ast(value, out);
            }
        }
        Ast::Const { value, .. } => self::collect_types_from_ast(value, out),
        Ast::Var { value, .. } => {
            if let Some(value) = value {
                self::collect_types_from_ast(value, out);
            }
        }
        Ast::Mutation { source, value, .. } => {
            self::collect_types_from_ast(source, out);
            self::collect_types_from_ast(value, out);
        }
        Ast::Address {
            source, indexes, ..
        } => {
            self::collect_types_from_ast(source, out);

            for index in indexes.iter() {
                self::collect_types_from_ast(index, out);
            }
        }
        Ast::Write {
            source,
            write_value,
            ..
        } => {
            self::collect_types_from_ast(source, out);
            self::collect_types_from_ast(write_value, out);
        }
        Ast::Load { source, .. } => self::collect_types_from_ast(source, out),
        Ast::Deref { value, .. } => self::collect_types_from_ast(value, out),
        Ast::As { from, .. } => self::collect_types_from_ast(from, out),
        Ast::GetLocation { expr, .. } => self::collect_types_from_ast(expr, out),
        Ast::ModuleExpression { values, .. } => match values {
            ModuleExpressionValues::Call { arguments, .. } => {
                for argument in arguments.iter() {
                    self::collect_types_from_ast(argument, out);
                }
            }
            ModuleExpressionValues::Reference { .. } => (),
        },
        Ast::IndirectCall { function, args, .. } => {
            self::collect_types_from_ast(function, out);

            for arg in args.iter() {
                self::collect_types_from_ast(arg, out);
            }
        }
        Ast::AsmValue { args, .. } => {
            for arg in args.iter() {
                self::collect_types_from_ast(arg, out);
            }
        }
        Ast::BinaryOp { left, right, .. } => {
            self::collect_types_from_ast(left, out);
            self::collect_types_from_ast(right, out);
        }
        Ast::UnaryOp { node, .. } => self::collect_types_from_ast(node, out),
        Ast::Group { node, .. } => self::collect_types_from_ast(node, out),
        Ast::Builtin { .. }
        | Ast::Import { .. }
        | Ast::ImportC { .. }
        | Ast::Unreachable { .. }
        | Ast::Invalid { .. }
        | Ast::CString { .. }
        | Ast::CNString { .. }
        | Ast::Char { .. }
        | Ast::Boolean { .. }
        | Ast::Integer { .. }
        | Ast::Float { .. }
        | Ast::NullPtr { .. }
        | Ast::GlobalAssembler { .. }
        | Ast::Embedded { .. }
        | Ast::Continue { .. }
        | Ast::Break { .. }
        | Ast::ContinueAll { .. }
        | Ast::BreakAll { .. }
        | Ast::CustomType { .. }
        | Ast::CompilerIntrinsic { .. }
        | Ast::CompilerIntrinsicParameter { .. }
        | Ast::AssemblerFunction { .. }
        | Ast::AssemblerFunctionParameter { .. }
        | Ast::FunctionParameter { .. } => (),
    }
}
