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
use thrustc_ast::ast_builtins::AstBuiltin;
use thrustc_ast::traits::AstCodeLocation;
use thrustc_code_location::Span;
use thrustc_errors::{CompilationIssue, CompilationPosition};
use thrustc_typesystem::traits::TypePointerExtensions;

use crate::ArcMemoryChecker;

pub fn validate_node<'arc_analyzer>(
    checker: &mut ArcMemoryChecker<'arc_analyzer>,
    node: &'arc_analyzer Ast,
) -> Result<(), CompilationIssue> {
    match node {
        Ast::Group { node, .. } => checker.analyze_expr(node),

        Ast::BinaryOp { left, right, .. } => {
            checker.analyze_expr(left)?;
            checker.analyze_expr(right)
        }

        Ast::UnaryOp { node, .. } => checker.analyze_expr(node),

        Ast::FixedArray { items, .. }
        | Ast::NativeVector { items, .. }
        | Ast::Array { items, .. } => {
            for item in items.iter() {
                checker.analyze_expr(item)?;
            }

            Ok(())
        }

        Ast::Index { source, index, .. } => {
            checker.analyze_expr(source)?;
            checker.analyze_expr(index)
        }

        Ast::Load { source, .. } => checker.analyze_expr(source),
        Ast::Property { source, .. } => checker.analyze_expr(source),

        Ast::Constructor {
            data, kind, span, ..
        } => {
            checker.report_warn_std_type_not_managed(kind, *span);

            for (_, expression, ..) in data.iter() {
                checker.analyze_expr(expression)?;
            }

            Ok(())
        }

        Ast::Call {
            name,
            args,
            kind,
            span,
            ..
        } => {
            checker.check_copy_call(name, *span);

            if checker
                .get_table()
                .get_deallocator_functions()
                .contains(name)
            {
                checker.report_arc_manual_drop_error(
                    "Calling a manual deallocator is not allowed in ARC memory safety mode.",
                    *span,
                );
            } else if name.contains("freeMemory") {
                checker.report_warn_arc_escape(
                    "Manual freeing with 'freeMemory' bypasses ARC memory tracking in safe mode.",
                    *span,
                );
            }

            checker.report_warn_std_type_not_managed(kind, *span);

            for argument in args.iter() {
                checker.analyze_expr(argument)?;
            }

            Ok(())
        }

        Ast::IndirectCall { function, args, .. } => {
            checker.analyze_expr(function)?;

            for argument in args.iter() {
                checker.analyze_expr(argument)?;
            }

            Ok(())
        }

        Ast::GetLocation { expr, .. } => checker.analyze_expr(expr),
        Ast::Deref { value, .. } => checker.analyze_expr(value),
        Ast::As {
            from, cast, span, ..
        } => {
            if cast.is_just_ptr_type() {
                checker.report_warn_arc_escape(
                    "Casting to a raw pointer bypasses ARC memory tracking in safe mode.",
                    *span,
                );
            }

            checker.report_warn_std_type_not_managed(cast, *span);
            checker.analyze_expr(from)
        }

        Ast::Builtin { builtin, .. } => match builtin {
            AstBuiltin::MemCpy { src, dst, size, .. } => {
                checker.analyze_expr(src)?;
                checker.analyze_expr(dst)?;
                checker.analyze_expr(size)?;

                Ok(())
            }

            AstBuiltin::MemMove { src, dst, size, .. } => {
                checker.analyze_expr(src)?;
                checker.analyze_expr(dst)?;
                checker.analyze_expr(size)?;

                Ok(())
            }

            AstBuiltin::MemSet {
                dst,
                new_size,
                size,
                ..
            } => {
                checker.analyze_expr(dst)?;
                checker.analyze_expr(new_size)?;
                checker.analyze_expr(size)?;

                Ok(())
            }

            AstBuiltin::AtomicRMW {
                destination, value, ..
            } => {
                checker.analyze_expr(destination)?;
                checker.analyze_expr(value)?;

                Ok(())
            }

            AstBuiltin::AtomicCompareAndSwap {
                destination,
                expected,
                new_value,
                ..
            } => {
                checker.analyze_expr(destination)?;
                checker.analyze_expr(expected)?;
                checker.analyze_expr(new_value)?;

                Ok(())
            }

            AstBuiltin::ArbitraryArgsCopy { source, .. } => checker.analyze_expr(source),
            AstBuiltin::ArbitraryArgsEnd { list, .. } => checker.analyze_expr(list),
            AstBuiltin::ArbitraryArgFrom { list, .. } => checker.analyze_expr(list),

            AstBuiltin::ARCRTWeakDowngrade { value, .. }
            | AstBuiltin::ARCRTWeakUpgrade { value, .. }
            | AstBuiltin::ARCRTWeakIsNull { value, .. } => checker.analyze_expr(value),

            AstBuiltin::Halloc { span, .. } => {
                checker.report_warn_arc_escape(
                    "'halloc' allocates memory outside ARC tracking in safe mode.",
                    *span,
                );

                Ok(())
            }

            AstBuiltin::DeallocatorOf { span, .. } => {
                checker.report_arc_manual_drop_error(
                    "'deallocatorOf' is not allowed in ARC memory safety mode.",
                    *span,
                );

                Ok(())
            }

            AstBuiltin::AtomicFence { .. }
            | AstBuiltin::HasDeallocator { .. }
            | AstBuiltin::HasCopyConstructor { .. }
            | AstBuiltin::CopyConstructorOf { .. }
            | AstBuiltin::ArbitraryArgsStart { .. }
            | AstBuiltin::ArbitraryArgsCount { .. }
            | AstBuiltin::AbiSizeOf { .. }
            | AstBuiltin::BitSizeOf { .. }
            | AstBuiltin::AbiAlignOf { .. }
            | AstBuiltin::ArbitraryArg { .. }
            | AstBuiltin::ArbitraryArgs { .. }
            | AstBuiltin::DeferredCompileTime { .. } => Ok(()),
        },

        Ast::Mutation { source, value, .. } => {
            checker.analyze_expr(source)?;
            checker.analyze_expr(value)?;

            Ok(())
        }

        Ast::Reference {
            name, kind, span, ..
        } => {
            checker.report_warn_std_type_not_managed(kind, *span);

            if checker.is_arc_managed_type(kind) {
                if let Some(node) = checker.get_context().find_local(name) {
                    if checker
                        .get_context()
                        .get_state(node)
                        .is_some_and(|states| states.has_moved_or_released())
                    {
                        checker.report_arc_invalid_use_error(
                            "This managed value was already moved or released.",
                            *span,
                        );
                    }
                }
            }

            Ok(())
        }

        Ast::AsmValue { .. }
        | Ast::Unreachable { .. }
        | Ast::EnumValue { .. }
        | Ast::Integer { .. }
        | Ast::Boolean { .. }
        | Ast::CString { .. }
        | Ast::CNString { .. }
        | Ast::Float { .. }
        | Ast::NullPtr { .. }
        | Ast::Char { .. } => Ok(()),

        _ => {
            let span: Span = node.get_code_location();

            checker.add_bug(CompilationIssue::FrontendBug(
                String::from("Expression not caught"),
                String::from("Expression could not be caught for processing."),
                span,
                CompilationPosition::ArcChecker,
                std::path::PathBuf::from(file!()),
                line!(),
            ));

            Ok(())
        }
    }
}
