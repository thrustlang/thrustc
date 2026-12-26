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

use std::collections::HashSet;
use std::path::PathBuf;

use thrustc_ast::traits::AstCodeLocation;
use thrustc_ast::{Ast, NodeId};
use thrustc_attributes::{ThrustAttributeComparator, traits::ThrustAttributesExtensions};
use thrustc_code_location::Span;
use thrustc_diagnostician::Diagnostician;
use thrustc_directive::FileOptions;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_options::{CompilationUnit, CompilerOptions};
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{
    ConstantTypeExtensions, TypeIsExtensions, TypePointerExtensions, TypeStructExtensions,
};

use crate::context::ArcMemoryContext;
use crate::table::{
    ArcDropEvent, ArcFunctionSignature, ArcMemoryTable, ArcOwnershipAction, ArcOwnershipState,
    ArcParameterMode, ArcReturnMode, ArcStructInfo, ArcStructRole, BranchPath, DropArcTypeInfo,
    FunctionKey, NodeKey, NodeRoot, StructKey, TypeKey,
};

pub mod context;
pub mod expr;
pub mod table;

#[derive(Debug)]
pub struct ArcMemoryChecker<'arc_analyzer> {
    ast: &'arc_analyzer [Ast<'arc_analyzer>],

    bugs: Vec<CompilationIssue>,
    errors: Vec<CompilationIssue>,
    warnings: Vec<CompilationIssue>,

    file: &'arc_analyzer CompilationUnit,
    options: &'arc_analyzer CompilerOptions,
    file_options: &'arc_analyzer FileOptions<'arc_analyzer, 'arc_analyzer>,

    diagnostician: Diagnostician,
    context: ArcMemoryContext,
    table: ArcMemoryTable,
    warned_std_types: HashSet<String>,
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    #[inline]
    pub fn new(
        ast: &'arc_analyzer [Ast<'arc_analyzer>],
        file: &'arc_analyzer CompilationUnit,
        options: &'arc_analyzer CompilerOptions,
        file_options: &'arc_analyzer FileOptions<'arc_analyzer, 'arc_analyzer>,
    ) -> Self {
        Self {
            ast,

            bugs: Vec::new(),
            errors: Vec::with_capacity(u8::MAX as usize),
            warnings: Vec::new(),

            file,
            options,
            file_options,

            diagnostician: Diagnostician::new(file, options),
            context: ArcMemoryContext::new(),
            table: ArcMemoryTable::new(),
            warned_std_types: HashSet::new(),
        }
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    pub fn start(&mut self) -> bool {
        self.get_mut_context().reset_node_depth();

        for node in self.ast.iter() {
            if let Err(error) = self.analyze_decl(node) {
                self.add_error(error);
            }
        }

        self.check()
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn check(&mut self) -> bool {
        let warnings_to_disable: std::borrow::Cow<'_, [CompilationIssueCode]> =
            thrustc_directive::combine_warnings_to_disable(self.file_options);

        thrustc_errors::filter_warnings(&warnings_to_disable, &mut self.warnings);

        self.warnings.iter().for_each(|warning| {
            self.diagnostician
                .dispatch_diagnostic(warning, thrustc_logging::LoggingType::Warning);
        });

        if !self.errors.is_empty() || !self.bugs.is_empty() {
            self.bugs.iter().for_each(|bug| {
                self.diagnostician
                    .dispatch_diagnostic(bug, thrustc_logging::LoggingType::Bug);
            });

            self.errors.iter().for_each(|error| {
                self.diagnostician
                    .dispatch_diagnostic(error, thrustc_logging::LoggingType::Error);
            });

            return true;
        }

        false
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn analyze_decl(&mut self, node: &'arc_analyzer Ast) -> Result<(), CompilationIssue> {
        self.get_mut_context().enter_node();

        if self.get_context().get_node_depth()
            > thrustc_constants::COMPILER_TOO_MANY_EXPRESSION_DEPTH
        {
            self.get_mut_context().leave_node();

            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many depth for a node.".into(),
                "You should remove the code nesting".into(),
                None,
                node.get_code_location(),
            ));

            return Ok(());
        }

        let result: Result<(), CompilationIssue> = self.analyze_decl_inner(node);

        self.get_mut_context().leave_node();

        result
    }

    fn analyze_decl_inner(&mut self, node: &'arc_analyzer Ast) -> Result<(), CompilationIssue> {
        match node {
            Ast::ImportC { span, .. } => {
                self.report_warn_arc_escape(
                    "The 'importC' import bypasses ARC memory tracking in safe mode.",
                    *span,
                );

                Ok(())
            }

            Ast::Struct {
                name,
                data,
                kind,
                attributes,
                span,
                ..
            } => {
                let is_imported_std_struct: bool = kind
                    .get_struct_origin()
                    .is_some_and(|origin| origin.get_module_path().starts_with("std::"));

                if !self.is_std_compilation_unit() && !is_imported_std_struct {
                    if attributes.has_deallocator_attribute()
                        || attributes
                            .iter()
                            .any(|attribute| attribute.is_runtime_dealloc_attribute())
                    {
                        let attribute_span: Span = if attributes.has_deallocator_attribute() {
                            attributes
                                .match_attr(ThrustAttributeComparator::Deallocator)
                                .unwrap_or(*span)
                        } else {
                            attributes
                                .match_attr(ThrustAttributeComparator::RuntimeDealloc)
                                .unwrap_or(*span)
                        };

                        self.report_arc_manual_drop_error(
                            "Manual destructors are not allowed for managed structs in ARC memory safety mode.",
                            attribute_span,
                        );
                    }

                    let mut managed_fields: Vec<String> = Vec::new();
                    let field_types: &[Type] = kind.get_struct_fields().unwrap_or(&[]);

                    for (index, field_type) in field_types.iter().enumerate() {
                        let Some((field_name, _, _, field_span)) = data.1.get(index) else {
                            continue;
                        };

                        if field_type.is_just_ptr_type() {
                            self.report_warn_arc_escape(
                                "A raw pointer field bypasses ARC memory tracking in safe mode.",
                                *field_span,
                            );
                        }

                        self.report_warn_std_type_not_managed(field_type, *field_span);

                        if self.is_arc_managed_type(field_type) {
                            managed_fields.push(field_name.clone());
                        }
                    }

                    let module_path: String = kind
                        .get_struct_origin()
                        .map(|origin| origin.get_module_path().to_string())
                        .unwrap_or_default();

                    let struct_name: &str = kind.get_struct_name().unwrap_or(name.as_str());

                    let role: ArcStructRole =
                        if module_path == "std::rt::weak" && struct_name == "Weak" {
                            ArcStructRole::Weak
                        } else if module_path.starts_with("std::") {
                            ArcStructRole::Legacy
                        } else {
                            ArcStructRole::Strong
                        };

                    let drop_symbol: String = format!("__arc_drop_{}", struct_name);

                    self.get_mut_table().get_mut_structs().insert(
                        StructKey::new(module_path, struct_name.to_string(), String::new()),
                        ArcStructInfo::new(role, managed_fields.clone(), drop_symbol.clone()),
                    );

                    let target_triple = self
                        .options
                        .get_llvm_backend()
                        .get_target()
                        .get_normalized_target_triple()
                        .clone();

                    let mut target_info: thrustc_typesystem::type_layout::TargetInfo =
                        thrustc_typesystem::type_layout::TargetInfo::new(target_triple);

                    let structure_layout: either::Either<
                        thrustc_typesystem::type_layout::TypeLayout,
                        thrustc_typesystem::type_layout::StructTypeLayout,
                    > = target_info.get_type_layout(kind);

                    let (structure_size, structure_align): (usize, usize) = match structure_layout {
                        either::Either::Left(layout) => {
                            (layout.abi_size as usize, layout.abi_align as usize)
                        }
                        either::Either::Right(layout) => {
                            (layout.abi_size as usize, layout.abi_align as usize)
                        }
                    };

                    self.get_mut_table().get_mut_drop_type_info().insert(
                        TypeKey::new(format!("{}", kind)),
                        DropArcTypeInfo::new(
                            drop_symbol,
                            managed_fields.clone(),
                            !managed_fields.is_empty(),
                            structure_size,
                            structure_align,
                        ),
                    );
                }

                Ok(())
            }

            Ast::Function {
                name,
                parameters,
                parameter_types,
                body,
                return_type,
                attributes,
                span,
                id,
                ..
            } => {
                if !self.is_std_compilation_unit() {
                    if attributes.has_deallocator_attribute() {
                        let attribute_span: Span = attributes
                            .match_attr(ThrustAttributeComparator::Deallocator)
                            .unwrap_or(*span);

                        self.get_mut_table()
                            .get_mut_deallocator_functions()
                            .insert(name.clone());

                        self.report_arc_manual_drop_error(
                            "Manual deallocator functions are not allowed in ARC memory safety mode.",
                            attribute_span,
                        );
                    }

                    for parameter in parameters.iter() {
                        if let Ast::FunctionParameter { kind, span, .. } = parameter {
                            if kind.is_just_ptr_type() && !self.is_arc_managed_reference_type(kind)
                            {
                                self.report_warn_arc_escape(
                                    "A raw pointer parameter bypasses ARC memory tracking in safe mode.",
                                    *span,
                                );
                            }

                            self.report_warn_std_type_not_managed(kind, *span);
                        }
                    }

                    if return_type.is_just_ptr_type() {
                        self.report_warn_arc_escape(
                            "A raw pointer return type bypasses ARC memory tracking in safe mode.",
                            *span,
                        );
                    }

                    self.report_warn_std_type_not_managed(return_type, *span);

                    let parameter_modes: Vec<ArcParameterMode> = parameter_types
                        .iter()
                        .map(|parameter_type| {
                            if self.is_arc_managed_type(parameter_type)
                                || self.is_arc_managed_reference_type(parameter_type)
                            {
                                ArcParameterMode::Borrowed
                            } else {
                                ArcParameterMode::Owned
                            }
                        })
                        .collect();

                    let return_mode: ArcReturnMode = if return_type.is_void_type() {
                        ArcReturnMode::Void
                    } else if self.is_arc_managed_type(return_type) {
                        ArcReturnMode::Owned
                    } else {
                        ArcReturnMode::Borrowed
                    };

                    self.get_mut_table().get_mut_function_signatures().insert(
                        FunctionKey::new(String::new(), name.clone(), String::new()),
                        ArcFunctionSignature::new(
                            parameter_modes,
                            return_mode,
                            attributes.has_extern_attribute(),
                            false,
                            false,
                            false,
                        ),
                    );
                }

                let previous_function: Option<NodeId> = self.get_context().get_current_function();

                self.get_mut_context().set_current_function(Some(*id));
                self.get_mut_context().begin_scope();

                for parameter in parameters.iter() {
                    if let Ast::FunctionParameter { name, kind, id, .. } = parameter {
                        if self.is_arc_managed_type(kind) {
                            self.get_mut_context().declare_local(
                                name.clone(),
                                NodeKey::new(*id, NodeRoot::Parameter(*id), Vec::new()),
                            );
                        }
                    }
                }

                let result: Result<(), CompilationIssue> = if let Some(body) = body {
                    self.analyze_stmt(body)
                } else {
                    Ok(())
                };

                self.get_mut_context().end_scope();

                self.get_mut_context()
                    .set_current_function(previous_function);

                result
            }

            Ast::AssemblerFunction {
                parameters, span, ..
            } => {
                if !self.is_std_compilation_unit() {
                    for parameter in parameters.iter() {
                        if let Ast::AssemblerFunctionParameter { kind, span, .. } = parameter {
                            if kind.is_just_ptr_type() {
                                self.report_warn_arc_escape(
                                    "A raw pointer parameter bypasses ARC memory tracking in safe mode.",
                                    *span,
                                );
                            }
                        }
                    }

                    let _ = span;
                }

                Ok(())
            }

            Ast::Enum { data, .. } => {
                for (_, _, expression) in data.iter() {
                    self.analyze_expr(expression)?;
                }

                Ok(())
            }

            Ast::Static { value, .. } => {
                if let Some(value) = value {
                    self.analyze_expr(value)?;
                }

                Ok(())
            }

            Ast::Const { value, .. } => {
                self.analyze_expr(value)?;

                Ok(())
            }

            _ => Ok(()),
        }
    }

    fn analyze_stmt(&mut self, node: &'arc_analyzer Ast) -> Result<(), CompilationIssue> {
        self.get_mut_context().enter_node();

        if self.get_context().get_node_depth()
            > thrustc_constants::COMPILER_TOO_MANY_EXPRESSION_DEPTH
        {
            self.get_mut_context().leave_node();

            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many depth for a node.".into(),
                "You should remove the code nesting".into(),
                None,
                node.get_code_location(),
            ));

            return Ok(());
        }

        let result: Result<(), CompilationIssue> = self.analyze_stmt_inner(node);

        self.get_mut_context().leave_node();

        result
    }

    fn analyze_stmt_inner(&mut self, node: &'arc_analyzer Ast) -> Result<(), CompilationIssue> {
        match node {
            Ast::Enum { data, .. } => {
                for (_, _, expression) in data.iter() {
                    self.analyze_expr(expression)?;
                }

                Ok(())
            }

            Ast::Static { value, .. } => {
                if let Some(value) = value {
                    self.analyze_expr(value)?;
                }

                Ok(())
            }

            Ast::Const { value, .. } => {
                self.analyze_expr(value)?;

                Ok(())
            }

            Ast::Var {
                name,
                kind,
                value,
                attributes,
                span,
                id,
                ..
            } => {
                if kind.is_just_ptr_type() {
                    self.report_warn_arc_escape(
                        "A raw pointer variable bypasses ARC memory tracking in safe mode.",
                        *span,
                    );
                }

                self.report_warn_std_type_not_managed(kind, *span);

                if attributes.has_dealloc_attribute() {
                    let attribute_span: Span = attributes
                        .match_attr(ThrustAttributeComparator::Dealloc)
                        .unwrap_or(*span);

                    self.report_arc_manual_drop_error(
                        "Manual deallocation is not allowed in ARC memory safety mode.",
                        attribute_span,
                    );
                }

                if self.is_arc_managed_type(kind) {
                    let function: NodeId = self.get_context().get_current_function().unwrap_or(*id);
                    let node: NodeKey = NodeKey::new(function, NodeRoot::Local(*id), Vec::new());

                    if let Some(value) = value {
                        if let Ast::Reference { name, .. } = value.as_ref() {
                            if let Some(source_node) = self.get_context().find_local(name) {
                                let source_node: NodeKey = source_node.clone();

                                self.push_ownership_action(
                                    *id,
                                    source_node.clone(),
                                    ArcOwnershipAction::Retain { node: source_node },
                                    *span,
                                );
                            }
                        }
                    }

                    self.push_ownership_action(
                        *id,
                        node.clone(),
                        ArcOwnershipAction::Initialize { node: node.clone() },
                        *span,
                    );

                    self.get_mut_context()
                        .declare_local((*name).to_string(), node);
                }

                if let Some(value) = value {
                    self.analyze_expr(value)?;
                }

                Ok(())
            }

            Ast::If {
                condition,
                then_branch,
                else_if_branch,
                else_branch,
                ..
            } => {
                self.analyze_expr(condition)?;

                for node in else_if_branch.iter() {
                    self.analyze_stmt(node)?;
                }

                if let Some(node) = else_branch {
                    self.analyze_stmt(node)?;
                }

                self.analyze_stmt(then_branch)?;

                Ok(())
            }

            Ast::Elif {
                condition, block, ..
            } => {
                self.analyze_expr(condition)?;
                self.analyze_stmt(block)?;

                Ok(())
            }

            Ast::Else { block, .. } => {
                self.analyze_stmt(block)?;

                Ok(())
            }

            Ast::For {
                local,
                condition,
                actions,
                block,
                ..
            } => {
                self.analyze_stmt(local)?;
                self.analyze_expr(condition)?;
                self.analyze_stmt(actions)?;
                self.analyze_stmt(block)?;

                Ok(())
            }

            Ast::While {
                variable,
                condition,
                block,
                ..
            } => {
                if let Some(node) = variable {
                    self.analyze_stmt(node)?;
                }

                self.analyze_expr(condition)?;
                self.analyze_stmt(block)?;

                Ok(())
            }

            Ast::Loop { block, .. } => {
                self.analyze_stmt(block)?;

                Ok(())
            }

            Ast::Continue { .. }
            | Ast::ContinueAll { .. }
            | Ast::Break { .. }
            | Ast::BreakAll { .. } => Ok(()),

            Ast::Mutation {
                source,
                value,
                id,
                span,
                ..
            } => {
                if let Ast::Reference { name, kind, .. } = source.as_ref() {
                    if self.is_arc_managed_type(kind) {
                        if let Some(target_node) = self.get_context().find_local(name) {
                            let target_node: NodeKey = target_node.clone();

                            if let Ast::Reference {
                                name: value_name, ..
                            } = value.as_ref()
                            {
                                if let Some(value_node) = self.get_context().find_local(value_name)
                                {
                                    let value_node: NodeKey = value_node.clone();

                                    self.push_ownership_action(
                                        *id,
                                        value_node.clone(),
                                        ArcOwnershipAction::Retain { node: value_node },
                                        *span,
                                    );
                                }
                            }

                            self.push_ownership_action(
                                *id,
                                target_node.clone(),
                                ArcOwnershipAction::Release {
                                    node: target_node.clone(),
                                },
                                *span,
                            );

                            self.push_ownership_action(
                                *id,
                                target_node.clone(),
                                ArcOwnershipAction::Initialize { node: target_node },
                                *span,
                            );
                        }
                    }
                }

                self.analyze_expr(source)?;
                self.analyze_expr(value)?;

                Ok(())
            }

            Ast::Block {
                nodes,
                post,
                id,
                span,
                ..
            } => {
                self.get_mut_context().begin_scope();

                let result: Result<(), CompilationIssue> =
                    nodes.iter().try_for_each(|node| self.analyze_stmt(node));

                if result.is_ok() {
                    let post_result: Result<(), CompilationIssue> =
                        post.iter().try_for_each(|node| self.analyze_stmt(node));

                    if post_result.is_err() {
                        self.get_mut_context().end_scope();

                        return post_result;
                    }
                }

                let scope_keys: Vec<NodeKey> = self.get_context().get_current_scope_keys();

                for node in scope_keys.iter() {
                    let is_local: bool = matches!(node.get_root(), NodeRoot::Local(_));
                    let should_release: bool = matches!(
                        self.get_context().get_state(node),
                        Some(ArcOwnershipState::Owned)
                    );

                    if is_local && should_release {
                        self.push_ownership_action(
                            *id,
                            node.clone(),
                            ArcOwnershipAction::Release { node: node.clone() },
                            *span,
                        );
                    }
                }

                self.get_mut_context().end_scope();

                result
            }

            Ast::Defer { node, .. } => {
                self.analyze_stmt(node)?;

                Ok(())
            }

            Ast::Return {
                expression,
                id,
                span,
                ..
            } => {
                if let Some(expression) = expression {
                    self.analyze_expr(expression)?;

                    if let Ast::Reference { name, kind, .. } = expression.as_ref() {
                        if self.is_arc_managed_type(kind) {
                            if let Some(node) = self.get_context().find_local(name) {
                                let node: NodeKey = node.clone();
                                let action: ArcOwnershipAction = match node.get_root() {
                                    NodeRoot::Parameter(_) => {
                                        ArcOwnershipAction::Retain { node: node.clone() }
                                    }
                                    _ => ArcOwnershipAction::Move { node: node.clone() },
                                };

                                self.push_ownership_action(*id, node, action, *span);
                            }
                        }
                    }
                }

                Ok(())
            }

            Ast::Unreachable { .. } => Ok(()),

            node => self.analyze_expr(node),
        }
    }

    fn analyze_expr(&mut self, node: &'arc_analyzer Ast) -> Result<(), CompilationIssue> {
        self.get_mut_context().enter_node();

        if self.get_context().get_node_depth()
            > thrustc_constants::COMPILER_TOO_MANY_EXPRESSION_DEPTH
        {
            self.get_mut_context().leave_node();

            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many depth for a node.".into(),
                "You should remove the code nesting".into(),
                None,
                node.get_code_location(),
            ));

            return Ok(());
        }

        let result: Result<(), CompilationIssue> = expr::validate_node(self, node);

        self.get_mut_context().leave_node();

        result
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn is_std_compilation_unit(&self) -> bool {
        let root: PathBuf = self
            .options
            .get_std_root_path()
            .map_or_else(thrustc_std::util::get_default_std_root, PathBuf::from);

        self.file.get_path().starts_with(root)
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn is_arc_managed_type(&self, kind: &Type) -> bool {
        let stripped: Type = kind.remove_all_constant_type();

        if !stripped.is_struct_type() {
            return false;
        }

        let Some(name) = stripped.get_struct_name() else {
            return false;
        };

        let Some(origin) = stripped.get_struct_origin() else {
            return false;
        };

        let module_path: &str = origin.get_module_path();

        if module_path == "std::rt::weak" && name == "Weak" {
            return false;
        }

        !module_path.starts_with("std::")
    }

    fn is_arc_managed_reference_type(&self, kind: &Type) -> bool {
        let stripped: Type = kind.remove_all_constant_type();

        let Type::Ptr {
            subtype: Some(subtype),
            ..
        } = stripped
        else {
            return false;
        };

        self.is_arc_managed_type(subtype.as_ref())
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn push_ownership_action(
        &mut self,
        node_id: NodeId,
        node: NodeKey,
        action: ArcOwnershipAction,
        span: Span,
    ) {
        let state: Option<ArcOwnershipState> = match &action {
            ArcOwnershipAction::Initialize { .. } => Some(ArcOwnershipState::Owned),
            ArcOwnershipAction::Retain { .. } => Some(ArcOwnershipState::Owned),
            ArcOwnershipAction::Move { .. } => Some(ArcOwnershipState::Moved),
            ArcOwnershipAction::Release { .. } => Some(ArcOwnershipState::Released),
            ArcOwnershipAction::Borrow { .. } => Some(ArcOwnershipState::Borrowed),
            ArcOwnershipAction::DropTemp { .. } => Some(ArcOwnershipState::Released),
            ArcOwnershipAction::WarnUnsafe { .. } => None,
        };

        if let Some(state) = state {
            self.get_mut_context().set_state(node.clone(), state);
        }

        self.get_mut_table()
            .get_mut_ownership_strategy_table()
            .push_action(node_id, action.clone());

        let event: ArcDropEvent = ArcDropEvent::new(
            node_id,
            node.clone(),
            action,
            span,
            BranchPath::new(Vec::new()),
        );

        self.get_mut_table()
            .get_mut_ownership_type_history()
            .entry(node)
            .or_default()
            .push(event);
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn report_warn_std_type_not_managed(&mut self, kind: &Type, span: Span) {
        if self.is_std_compilation_unit() {
            return;
        }

        let mut pending: Vec<Type> = vec![kind.clone()];
        let mut visited: HashSet<String> = HashSet::new();
        let mut target: Option<String> = None;

        while let Some(current) = pending.pop() {
            let stripped: Type = current.remove_all_constant_type();

            if !visited.insert(format!("{}", stripped)) {
                continue;
            }

            if thrustc_std::arc::is_arc_std_moved_listed_module_or_type(&stripped) {
                let module_path: &str = stripped
                    .get_struct_origin()
                    .map(|origin| origin.get_module_path())
                    .unwrap_or("");

                let name: &str = stripped.get_struct_name().unwrap_or("unknown");

                target = Some(format!("{}::{}", module_path, name));

                break;
            }

            match &stripped {
                Type::Ptr {
                    subtype: Some(subtype),
                    ..
                } => pending.push(subtype.as_ref().clone()),
                Type::FixedArray { base_type, .. } | Type::Array { base_type, .. } => {
                    pending.push(base_type.as_ref().clone());
                }
                Type::NativeVector { element_type, .. } => {
                    pending.push(element_type.as_ref().clone());
                }
                Type::Struct { fields, .. }
                    if stripped
                        .get_struct_origin()
                        .is_some_and(|origin| origin.get_module_path().starts_with("std::")) =>
                {
                    pending.extend(fields.iter().cloned());
                }
                _ => {}
            }
        }

        let Some(target) = target else {
            return;
        };

        if !self.warned_std_types.insert(target.clone()) {
            return;
        }

        self.add_warning(CompilationIssue::Warning(
            CompilationIssueCode::W0039,
            format!(
                "The standard type '{}' is not managed by ARC. ARC will not retain or release it automatically.",
                target
            ),
            span,
        ));
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn report_warn_arc_escape(&mut self, message: &str, span: Span) {
        if self.is_std_compilation_unit() {
            return;
        }

        self.add_warning(CompilationIssue::Warning(
            CompilationIssueCode::W0037,
            message.to_string(),
            span,
        ));
    }

    fn report_arc_invalid_use_error(&mut self, message: &str, span: Span) {
        if self.is_std_compilation_unit() {
            return;
        }

        self.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0064,
            message.to_string(),
            "A moved or released value cannot be used again.".to_string(),
            None,
            span,
        ));
    }

    fn report_arc_manual_drop_error(&mut self, message: &str, span: Span) {
        if self.is_std_compilation_unit() {
            return;
        }

        self.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0063,
            message.to_string(),
            "Remove the manual destruction; managed values are released automatically by ARC."
                .to_string(),
            None,
            span,
        ));
    }
}

impl ArcMemoryChecker<'_> {
    #[inline]
    fn add_warning(&mut self, warning: CompilationIssue) {
        self.warnings.push(warning);
    }

    #[inline]
    fn add_error(&mut self, error: CompilationIssue) {
        self.errors.push(error);
    }

    #[inline]
    fn add_bug(&mut self, bug: CompilationIssue) {
        self.bugs.push(bug);
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    #[inline]
    pub fn get_mut_context(&mut self) -> &mut ArcMemoryContext {
        &mut self.context
    }

    #[inline]
    pub fn get_mut_table(&mut self) -> &mut ArcMemoryTable {
        &mut self.table
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    #[inline]
    pub fn get_context(&self) -> &ArcMemoryContext {
        &self.context
    }

    #[inline]
    pub fn get_table(&self) -> &ArcMemoryTable {
        &self.table
    }
}


