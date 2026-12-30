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

use std::collections::HashSet;
use std::path::PathBuf;

use thrustc_ast::traits::{AstCodeLocation, AstGetType};
use thrustc_ast::{Ast, NodeId};
use thrustc_attributes::{ThrustAttributeComparator, traits::ThrustAttributesExtensions};
use thrustc_code_location::Span;
use thrustc_diagnostician::Diagnostician;
use thrustc_directive::FileOptions;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_options::{CompilationUnit, CompilerOptions};
use thrustc_typesystem::Type;
use thrustc_typesystem::std_type;
use thrustc_typesystem::traits::{
    ConstantTypeExtensions, TypeIsExtensions, TypePointerExtensions, TypeStructExtensions,
};

use crate::context::ArcMemoryContext;
use crate::flow::{ArcFlowSnapshot, ArcIfElseFlowOutcome};
use crate::table::{ArcAliasStatus, ArcAliasTarget, ArcCopyTaint};
use crate::table::{
    ArcDropEvent, ArcFunctionSignature, ArcManagedType, ArcMemoryTable, ArcOwnershipAction,
    ArcOwnershipState, ArcParameterMode, ArcReturnMode, ArcStructInfo, ArcStructRole, BranchPath,
    DropArcTypeInfo, FunctionKey, NodeKey, NodeRoot, StructKey, TypeKey,
};
use crate::ub::UndefinedBehaviorAnalyzer;
use crate::ub::copy_analyzer::ArcCopyAnalyzer;
use crate::ub::copy_rules::ArcCopyRule;

pub mod context;
pub mod error;
pub mod expr;
pub mod flow;
pub mod table;
pub mod ub;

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
    ub_analyzer: UndefinedBehaviorAnalyzer,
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

            ub_analyzer: UndefinedBehaviorAnalyzer::new(),

            warned_std_types: HashSet::new(),
        }
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    pub fn start(&mut self) -> bool {
        self.get_mut_context().reset_node_depth();

        for node in self.ast.iter() {
            self.collect_decl(node);
        }

        self.check_copy_constructor_functions();

        for node in self.ast.iter() {
            if let Err(error) = self.analyze_decl(node) {
                self.add_error(error);
            }
        }

        self.check()
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn collect_decl(&mut self, node: &'arc_analyzer Ast) {
        match node {
            Ast::Struct {
                kind, data, name, ..
            } => {
                let field_types: &[Type] = kind.get_struct_fields().unwrap_or(&[]);

                let managed_fields: Vec<String> = field_types
                    .iter()
                    .enumerate()
                    .filter_map(|(index, field_type)| {
                        if !self.is_arc_managed_type(field_type) {
                            return None;
                        }

                        data.1.get(index).map(|entry| entry.0.clone())
                    })
                    .collect();

                let module_path: String = kind
                    .get_struct_origin()
                    .map(|origin| origin.get_module_path().to_string())
                    .unwrap_or_default();

                let struct_name: &str = kind.get_struct_name().unwrap_or(name.as_str());

                let role: ArcStructRole = match self.classify_arc_type(kind) {
                    ArcManagedType::Weak => ArcStructRole::Weak,
                    ArcManagedType::Strong if module_path.starts_with("std::") => {
                        ArcStructRole::Legacy
                    }
                    ArcManagedType::Strong => ArcStructRole::Strong,
                    ArcManagedType::StdUnmanaged | ArcManagedType::NotManaged => {
                        ArcStructRole::Foreign
                    }
                };

                let drop_symbol: String = format!("__arc_drop_{}", struct_name);

                self.get_mut_table().get_mut_structs().insert(
                    StructKey::new(module_path, struct_name.to_string(), format!("{}", kind)),
                    ArcStructInfo::new(role, managed_fields, drop_symbol),
                );
            }
            Ast::Function {
                name,
                parameter_types,
                return_type,
                attributes,
                ..
            } => {
                if attributes.has_copy_constructor_attribute() {
                    let copied_type: Type = return_type.remove_all_constant_type();

                    self.get_mut_table()
                        .get_mut_copy_constructor_types()
                        .insert(format!("{}", copied_type));
                    self.get_mut_table()
                        .get_mut_copy_constructor_functions()
                        .insert(name.clone(), copied_type);
                }

                if !self.is_std_compilation_unit() {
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
            }
            _ => {}
        }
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

                let is_unsafe: bool = kind
                    .get_struct_metadata()
                    .is_some_and(|metadata| metadata.is_unsafe());

                if !self.is_std_compilation_unit() && !is_imported_std_struct && !is_unsafe {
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

                    target_info
                        .set_arc_memory_safety_enabled(self.options.is_arc_memory_safety_enabled());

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
                    if let Ast::FunctionParameter { name, id, kind, .. } = parameter {
                        let node: NodeKey =
                            NodeKey::new(*id, NodeRoot::Parameter(*id), Vec::new());

                        self.get_mut_context().declare_local(name.clone(), node.clone());

                        if kind.is_just_ptr_type() {
                            let copy_taint: ArcCopyTaint =
                                ArcCopyRule::new().classify_copy_type(kind);

                            self.get_mut_context()
                                .set_copy_taint(node, copy_taint);
                        }
                    }
                }

                let result: Result<(), CompilationIssue> = if let Some(body) = body {
                    self.analyze_stmt(body).map(|_| ())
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

    fn analyze_stmt(
        &mut self,
        node: &'arc_analyzer Ast,
    ) -> Result<ArcIfElseFlowOutcome, CompilationIssue> {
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

            return Ok(ArcIfElseFlowOutcome::Reachable);
        }

        let result: Result<ArcIfElseFlowOutcome, CompilationIssue> = self.analyze_stmt_inner(node);

        if !self.is_std_compilation_unit() {
            let found = self.ub_analyzer.analyze(&self.context, node);

            for (code, result) in found {
                self.add_warning(CompilationIssue::Warning(
                    code,
                    result.get_message().to_string(),
                    result.get_span(),
                ));
            }
        }

        self.get_mut_context().leave_node();

        result
    }

    fn analyze_stmt_inner(
        &mut self,
        node: &'arc_analyzer Ast,
    ) -> Result<ArcIfElseFlowOutcome, CompilationIssue> {
        match node {
            Ast::Enum { data, .. } => {
                for (_, _, expression) in data.iter() {
                    self.analyze_expr(expression)?;
                }

                Ok(ArcIfElseFlowOutcome::Reachable)
            }

            Ast::Static { value, .. } => {
                if let Some(value) = value {
                    self.analyze_expr(value)?;
                }

                Ok(ArcIfElseFlowOutcome::Reachable)
            }

            Ast::Const { value, .. } => {
                self.analyze_expr(value)?;

                Ok(ArcIfElseFlowOutcome::Reachable)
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

                if let Some(value) = value {
                    self.analyze_expr(value)?;
                }

                let function: NodeId = self.get_context().get_current_function().unwrap_or(*id);
                let local_node: NodeKey = NodeKey::new(function, NodeRoot::Local(*id), Vec::new());

                if kind.is_just_ptr_type() {
                    let copy_taint: ArcCopyTaint = match value {
                        Some(value) => ArcCopyRule::new()
                            .classify_copy_expression(value, self.get_context()),
                        None => ArcCopyRule::new().classify_copy_type(kind),
                    };

                    self.get_mut_context()
                        .set_copy_taint(local_node.clone(), copy_taint);
                }

                if self.is_arc_managed_type(kind) {
                    if let Some(value) = value {
                        if let Ast::Reference {
                            name: source_name, ..
                        } = value.as_ref()
                        {
                            if let Some(source_node) = self.get_context().find_local(source_name) {
                                let source_node: NodeKey = source_node.clone();

                                if self
                                    .get_context()
                                    .get_state(&source_node)
                                    .is_some_and(|states| states.has_moved_or_released())
                                {
                                    self.report_arc_invalid_use_error(
                                        "This managed value was already moved or released.",
                                        *span,
                                    );
                                } else {
                                    self.push_ownership_action(
                                        *id,
                                        source_node.clone(),
                                        ArcOwnershipAction::Retain { node: source_node },
                                        *span,
                                    );
                                }
                            }
                        }
                    }

                    self.push_ownership_action(
                        *id,
                        local_node.clone(),
                        ArcOwnershipAction::Initialize {
                            node: local_node.clone(),
                        },
                        *span,
                    );
                }

                if kind.is_just_ptr_type() {
                    if let Some(value) = value {
                        if let Some((targets, status)) =
                            self.get_pointer_alias_from_expression(value)
                        {
                            self.get_mut_context()
                                .get_mut_aliases()
                                .set_pointer_aliases(local_node.clone(), targets, status);
                        }
                    }
                }

                self.get_mut_context()
                    .declare_local((*name).to_string(), local_node);

                let value_fact = value
                    .as_ref()
                    .and_then(|value| self.get_context().get_facts().evaluate_value(value));

                self.get_mut_context()
                    .get_mut_facts()
                    .set_constant(name, value_fact);

                Ok(ArcIfElseFlowOutcome::Reachable)
            }

            Ast::If {
                condition,
                then_branch,
                else_if_branch,
                else_branch,
                ..
            } => {
                self.analyze_expr(condition)?;

                self.analyze_if(
                    condition,
                    then_branch,
                    else_if_branch,
                    else_branch.as_deref(),
                )
            }

            Ast::Elif {
                condition, block, ..
            } => {
                self.analyze_expr(condition)?;

                let entry: ArcFlowSnapshot = self.get_context().new_snapshot_flow_copy();

                let truth: Option<bool> =
                    self.get_context().get_facts().evaluate_condition(condition);

                if truth == Some(false) {
                    return Ok(ArcIfElseFlowOutcome::Reachable);
                }

                if truth != Some(true) {
                    self.get_mut_context()
                        .get_mut_facts()
                        .assume_condition(condition, true);
                }

                let outcome: ArcIfElseFlowOutcome = self.analyze_stmt(block)?;

                if truth != Some(true) && outcome == ArcIfElseFlowOutcome::Terminated {
                    self.get_mut_context()
                        .restore_flow_from_specific_flow_snapshot(entry);
                    return Ok(ArcIfElseFlowOutcome::Reachable);
                }

                Ok(outcome)
            }

            Ast::Else { block, .. } => self.analyze_stmt(block),

            Ast::For {
                local,
                condition,
                actions,
                block,
                ..
            } => {
                self.analyze_stmt(local)?;
                self.analyze_expr(condition)?;

                let truth: Option<bool> =
                    self.get_context().get_facts().evaluate_condition(condition);

                if truth == Some(false) {
                    return Ok(ArcIfElseFlowOutcome::Reachable);
                }

                let entry: ArcFlowSnapshot = self.get_context().new_snapshot_flow_copy();

                let mut current: ArcFlowSnapshot = entry.clone();

                loop {
                    let previous_ownership = current.ownership_states().clone();

                    self.get_mut_context()
                        .restore_flow_from_specific_flow_snapshot(current.clone());

                    if truth != Some(true) {
                        self.get_mut_context()
                            .get_mut_facts()
                            .assume_condition(condition, true);
                    }

                    let block_outcome: ArcIfElseFlowOutcome = self.analyze_stmt(block)?;
                    let actions_outcome: ArcIfElseFlowOutcome = self.analyze_stmt(actions)?;
                    let body_snapshot: ArcFlowSnapshot =
                        self.get_context().new_snapshot_flow_copy();

                    self.get_mut_context()
                        .restore_flow_from_specific_flow_snapshot(entry.clone());
                    self.get_mut_context().merge_flow(&body_snapshot);

                    current = self.get_context().new_snapshot_flow_copy();

                    if block_outcome != ArcIfElseFlowOutcome::Reachable
                        || actions_outcome != ArcIfElseFlowOutcome::Reachable
                        || current.ownership_states() == &previous_ownership
                    {
                        break;
                    }
                }

                self.get_mut_context()
                    .restore_flow_from_specific_flow_snapshot(current);

                if truth != Some(true) {
                    self.get_mut_context()
                        .get_mut_facts()
                        .assume_condition(condition, false);
                }

                Ok(ArcIfElseFlowOutcome::Reachable)
            }

            Ast::While {
                variable,
                condition,
                block,
                ..
            } => {
                if let Some(variable) = variable {
                    self.analyze_stmt(variable)?;
                }

                self.analyze_expr(condition)?;

                self.analyze_loop_body(condition, block)
            }

            Ast::Loop { block, .. } => {
                let entry: ArcFlowSnapshot = self.get_context().new_snapshot_flow_copy();
                let outcome: ArcIfElseFlowOutcome = self.analyze_stmt(block)?;

                if outcome == ArcIfElseFlowOutcome::Reachable {
                    let body_snapshot: ArcFlowSnapshot =
                        self.get_context().new_snapshot_flow_copy();
                    self.get_mut_context()
                        .restore_flow_from_specific_flow_snapshot(entry);
                    self.get_mut_context().merge_flow(&body_snapshot);
                } else {
                    self.get_mut_context()
                        .restore_flow_from_specific_flow_snapshot(entry);
                }

                Ok(ArcIfElseFlowOutcome::Reachable)
            }

            Ast::Continue { .. }
            | Ast::ContinueAll { .. }
            | Ast::Break { .. }
            | Ast::BreakAll { .. } => Ok(ArcIfElseFlowOutcome::Terminated),

            Ast::Mutation {
                source,
                value,
                id,
                span,
                ..
            } => {
                self.analyze_expr(source)?;
                self.analyze_expr(value)?;

                if let Ast::Reference {
                    name: target_name,
                    kind,
                    ..
                } = source.as_ref()
                {
                    if self.is_arc_managed_type(kind) {
                        if let Some(target_node) =
                            self.get_context().find_local(target_name).cloned()
                        {
                            if self
                                .get_context()
                                .get_state(&target_node)
                                .is_some_and(|states| states.has_moved_or_released())
                            {
                                self.report_arc_invalid_use_error(
                                    "This managed value was already moved or released.",
                                    *span,
                                );
                            }

                            if let Ast::Reference {
                                name: value_name,
                                kind: value_kind,
                                ..
                            } = value.as_ref()
                            {
                                if self.is_arc_managed_type(value_kind) {
                                    if let Some(value_node) =
                                        self.get_context().find_local(value_name).cloned()
                                    {
                                        if self
                                            .get_context()
                                            .get_state(&value_node)
                                            .is_some_and(|states| states.has_moved_or_released())
                                        {
                                            self.report_arc_invalid_use_error(
                                                "This managed value was already moved or released.",
                                                *span,
                                            );
                                        } else {
                                            self.push_ownership_action(
                                                *id,
                                                value_node.clone(),
                                                ArcOwnershipAction::Retain { node: value_node },
                                                *span,
                                            );
                                        }
                                    }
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

                if let Ast::Reference {
                    name: target_name,
                    kind,
                    ..
                } = source.as_ref()
                {
                    let value_fact: Option<crate::context::ArcConstantValue> =
                        self.get_context().get_facts().evaluate_value(value);

                    self.get_mut_context()
                        .get_mut_facts()
                        .set_constant(target_name, value_fact);

                    if kind.is_just_ptr_type() {
                        if let Some(target_key) =
                            self.get_context().find_local(target_name).cloned()
                        {
                            let copy_taint: ArcCopyTaint = ArcCopyRule::new()
                                .classify_copy_expression(value, self.get_context());

                            self.get_mut_context()
                                .set_copy_taint(target_key.clone(), copy_taint);

                            if let Some((targets, status)) =
                                self.get_pointer_alias_from_expression(value)
                            {
                                self.get_mut_context()
                                    .get_mut_aliases()
                                    .set_pointer_aliases(target_key, targets, status);
                            } else {
                                self.get_mut_context()
                                    .get_mut_aliases()
                                    .mark_pointer_status(&target_key, ArcAliasStatus::Unknown);
                            }
                        }
                    }
                }

                Ok(ArcIfElseFlowOutcome::Reachable)
            }

            Ast::Block {
                nodes,
                post,
                id,
                span,
                ..
            } => {
                self.get_mut_context().begin_scope();

                let mut outcome: ArcIfElseFlowOutcome = ArcIfElseFlowOutcome::Reachable;
                let mut pending_error: Option<CompilationIssue> = None;
                let mut node_defers: Vec<&Ast> = Vec::new();

                for node in nodes.iter() {
                    if matches!(node, Ast::Defer { .. }) {
                        node_defers.push(node);
                        continue;
                    }

                    match self.analyze_stmt(node) {
                        Ok(node_outcome) => {
                            if node_outcome == ArcIfElseFlowOutcome::Terminated {
                                outcome = ArcIfElseFlowOutcome::Terminated;
                                break;
                            }
                        }
                        Err(error) => {
                            pending_error = Some(error);
                            break;
                        }
                    }
                }

                if pending_error.is_none() {
                    for node in post.iter().rev() {
                        match self.analyze_stmt(node) {
                            Ok(node_outcome) => {
                                if node_outcome == ArcIfElseFlowOutcome::Terminated {
                                    outcome = ArcIfElseFlowOutcome::Terminated;
                                    break;
                                }
                            }
                            Err(error) => {
                                pending_error = Some(error);
                                break;
                            }
                        }
                    }
                }

                if pending_error.is_none() {
                    for node in node_defers.iter().rev() {
                        match self.analyze_stmt(node) {
                            Ok(node_outcome) => {
                                if node_outcome == ArcIfElseFlowOutcome::Terminated {
                                    outcome = ArcIfElseFlowOutcome::Terminated;
                                    break;
                                }
                            }
                            Err(error) => {
                                pending_error = Some(error);
                                break;
                            }
                        }
                    }
                }

                let scope_keys: Vec<NodeKey> = self.get_context().get_current_scope_keys();

                for node in scope_keys.iter() {
                    let is_local: bool = matches!(node.get_root(), NodeRoot::Local(_));
                    let should_release: bool = self
                        .get_context()
                        .get_state(node)
                        .is_some_and(|states| states.is_owned());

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

                match pending_error {
                    Some(error) => Err(error),
                    None => Ok(outcome),
                }
            }

            Ast::Defer { node, .. } => {
                let _ = self.analyze_stmt(node)?;

                Ok(ArcIfElseFlowOutcome::Reachable)
            }

            Ast::Return {
                expression,
                id,
                span,
                ..
            } => {
                if let Some(expression) = expression {
                    self.analyze_expr(expression)?;

                    let expression_type: Type =
                        expression.get_any_type().remove_all_constant_type();

                    if self.is_arc_managed_type(&expression_type) {
                        let mut current: &Ast = expression;
                        let mut base: Option<NodeKey> = None;

                        loop {
                            match current {
                                Ast::Group { node, .. } => current = node,
                                Ast::As { from, .. } => current = from,
                                Ast::Property { source, .. } | Ast::Index { source, .. } => {
                                    current = source;
                                }
                                Ast::Reference { name, .. } => {
                                    base = self.get_context().find_local(name).cloned();
                                    break;
                                }
                                _ => break,
                            }
                        }

                        if let Some(node) = base {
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

                Ok(ArcIfElseFlowOutcome::Terminated)
            }

            Ast::Unreachable { .. } => Ok(ArcIfElseFlowOutcome::Terminated),

            node => {
                self.analyze_expr(node)?;

                Ok(ArcIfElseFlowOutcome::Reachable)
            }
        }
    }

    fn analyze_if(
        &mut self,
        condition: &'arc_analyzer Ast,
        then_branch: &'arc_analyzer Ast,
        else_if_branch: &'arc_analyzer [Ast<'arc_analyzer>],
        else_branch: Option<&'arc_analyzer Ast>,
    ) -> Result<ArcIfElseFlowOutcome, CompilationIssue> {
        let entry: ArcFlowSnapshot = self.get_context().new_snapshot_flow_copy();

        let condition_truth: Option<bool> =
            self.get_context().get_facts().evaluate_condition(condition);

        let mut merged: Option<ArcFlowSnapshot> = None;
        let mut fallthrough: Option<ArcFlowSnapshot> = None;
        let mut any_reachable: bool = false;

        if condition_truth != Some(false) {
            self.get_mut_context()
                .restore_flow_from_specific_flow_snapshot(entry.clone());

            if condition_truth != Some(true) {
                self.get_mut_context()
                    .get_mut_facts()
                    .assume_condition(condition, true);
            }

            let outcome: ArcIfElseFlowOutcome = self.analyze_stmt(then_branch)?;

            if outcome == ArcIfElseFlowOutcome::Reachable {
                any_reachable = true;

                let branch_snapshot: ArcFlowSnapshot = self.get_context().new_snapshot_flow_copy();
                self.merge_branch_snapshot(&mut merged, branch_snapshot);
            }
        }

        if condition_truth != Some(true) {
            self.get_mut_context()
                .restore_flow_from_specific_flow_snapshot(entry.clone());

            self.get_mut_context()
                .get_mut_facts()
                .assume_condition(condition, false);

            fallthrough = Some(self.get_context().new_snapshot_flow_copy());
        }

        for branch in else_if_branch.iter() {
            let Some(previous) = fallthrough.clone() else {
                break;
            };

            let Ast::Elif {
                condition, block, ..
            } = branch
            else {
                continue;
            };

            self.get_mut_context()
                .restore_flow_from_specific_flow_snapshot(previous.clone());

            self.analyze_expr(condition)?;

            let truth: Option<bool> = self.get_context().get_facts().evaluate_condition(condition);

            if truth != Some(false) {
                self.get_mut_context()
                    .restore_flow_from_specific_flow_snapshot(previous.clone());

                if truth != Some(true) {
                    self.get_mut_context()
                        .get_mut_facts()
                        .assume_condition(condition, true);
                }

                let outcome: ArcIfElseFlowOutcome = self.analyze_stmt(block)?;

                if outcome == ArcIfElseFlowOutcome::Reachable {
                    any_reachable = true;

                    let branch_snapshot: ArcFlowSnapshot =
                        self.get_context().new_snapshot_flow_copy();

                    self.merge_branch_snapshot(&mut merged, branch_snapshot);
                }
            }

            if truth != Some(true) {
                self.get_mut_context()
                    .restore_flow_from_specific_flow_snapshot(previous);

                self.get_mut_context()
                    .get_mut_facts()
                    .assume_condition(condition, false);

                fallthrough = Some(self.get_context().new_snapshot_flow_copy());
            } else {
                fallthrough = None;
            }
        }

        if let Some(else_branch) = else_branch {
            if let Some(previous) = fallthrough.clone() {
                self.get_mut_context()
                    .restore_flow_from_specific_flow_snapshot(previous);
                let outcome: ArcIfElseFlowOutcome = self.analyze_stmt(else_branch)?;

                if outcome == ArcIfElseFlowOutcome::Reachable {
                    any_reachable = true;

                    let branch_snapshot: ArcFlowSnapshot =
                        self.get_context().new_snapshot_flow_copy();

                    self.merge_branch_snapshot(&mut merged, branch_snapshot);
                }
            }
        } else if let Some(previous) = fallthrough {
            any_reachable = true;

            self.merge_branch_snapshot(&mut merged, previous);
        }

        if let Some(merged_snapshot) = merged {
            self.get_mut_context()
                .restore_flow_from_specific_flow_snapshot(merged_snapshot);

            if any_reachable {
                return Ok(ArcIfElseFlowOutcome::Reachable);
            }
        } else {
            self.get_mut_context()
                .restore_flow_from_specific_flow_snapshot(entry);
        }

        Ok(ArcIfElseFlowOutcome::Terminated)
    }

    fn analyze_loop_body(
        &mut self,
        condition: &'arc_analyzer Ast,
        block: &'arc_analyzer Ast,
    ) -> Result<ArcIfElseFlowOutcome, CompilationIssue> {
        let entry: ArcFlowSnapshot = self.get_context().new_snapshot_flow_copy();
        let condition_truth: Option<bool> =
            self.get_context().get_facts().evaluate_condition(condition);

        if condition_truth == Some(false) {
            return Ok(ArcIfElseFlowOutcome::Reachable);
        }

        let mut current: ArcFlowSnapshot = entry.clone();

        loop {
            let previous_ownership = current.ownership_states().clone();

            self.get_mut_context()
                .restore_flow_from_specific_flow_snapshot(current.clone());

            if condition_truth != Some(true) {
                self.get_mut_context()
                    .get_mut_facts()
                    .assume_condition(condition, true);
            }

            let outcome: ArcIfElseFlowOutcome = self.analyze_stmt(block)?;
            let body_snapshot: ArcFlowSnapshot = self.get_context().new_snapshot_flow_copy();

            self.get_mut_context()
                .restore_flow_from_specific_flow_snapshot(entry.clone());

            self.get_mut_context().merge_flow(&body_snapshot);

            current = self.get_context().new_snapshot_flow_copy();

            if outcome != ArcIfElseFlowOutcome::Reachable
                || current.ownership_states() == &previous_ownership
            {
                break;
            }
        }

        self.get_mut_context()
            .restore_flow_from_specific_flow_snapshot(current);

        if condition_truth != Some(true) {
            self.get_mut_context()
                .get_mut_facts()
                .assume_condition(condition, false);
        }

        Ok(ArcIfElseFlowOutcome::Reachable)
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

        if !self.is_std_compilation_unit() {
            let found = self.ub_analyzer.analyze(&self.context, node);

            for (code, result) in found {
                self.add_warning(CompilationIssue::Warning(
                    code,
                    result.get_message().to_string(),
                    result.get_span(),
                ));
            }
        }

        self.check_raw_memory_copy(node);

        self.get_mut_context().leave_node();

        result
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn merge_branch_snapshot(
        &mut self,
        merged: &mut Option<ArcFlowSnapshot>,
        branch: ArcFlowSnapshot,
    ) {
        match merged {
            None => {
                *merged = Some(branch);
            }
            Some(existing) => {
                let existing_snapshot: ArcFlowSnapshot = existing.clone();

                self.get_mut_context()
                    .restore_flow_from_specific_flow_snapshot(existing_snapshot);
                self.get_mut_context().merge_flow(&branch);

                *existing = self.get_context().new_snapshot_flow_copy();
            }
        }
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    #[inline]
    fn is_std_compilation_unit(&self) -> bool {
        let root: PathBuf = self
            .options
            .get_std_root_path()
            .map_or_else(thrustc_std::util::get_default_std_root, PathBuf::from);

        self.file.get_path().starts_with(root)
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn classify_arc_type(&self, kind: &Type) -> ArcManagedType {
        let stripped: Type = kind.remove_all_constant_type();

        if !stripped.is_struct_type() {
            return ArcManagedType::NotManaged;
        }

        if stripped
            .get_struct_metadata()
            .is_some_and(|metadata| metadata.is_unsafe())
        {
            return ArcManagedType::NotManaged;
        }

        let Some(name) = stripped.get_struct_name() else {
            return ArcManagedType::NotManaged;
        };

        let Some(origin) = stripped.get_struct_origin() else {
            return ArcManagedType::NotManaged;
        };

        let module_path: &str = origin.get_module_path();

        if module_path == "std::rt::weak" && name == "Weak" {
            return ArcManagedType::Weak;
        }

        if !module_path.starts_with("std::") {
            return ArcManagedType::Strong;
        }

        if thrustc_typesystem::std_type::is_arc_std_moved_listed_module_or_type(&stripped) {
            return ArcManagedType::StdUnmanaged;
        }

        ArcManagedType::Strong
    }

    #[inline]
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

    #[inline]
    fn is_arc_managed_type(&self, kind: &Type) -> bool {
        matches!(
            self.classify_arc_type(kind),
            ArcManagedType::Strong | ArcManagedType::Weak
        )
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    fn get_pointer_alias_from_expression(
        &self,
        expression: &Ast,
    ) -> Option<(HashSet<ArcAliasTarget>, ArcAliasStatus)> {
        let mut current: &Ast = expression;

        loop {
            match current {
                Ast::Group { node, .. } => current = node,
                Ast::As { from, .. } => current = from,
                _ => break,
            }
        }

        match current {
            Ast::GetLocation { expr, .. } | Ast::Address { source: expr, .. } => {
                let mut base: &Ast = expr;

                loop {
                    match base {
                        Ast::Group { node, .. } => base = node,
                        Ast::Property { source, .. } | Ast::Index { source, .. } => {
                            base = source;
                        }
                        Ast::Deref { value, .. } => base = value,
                        _ => break,
                    }
                }

                let Ast::Reference { name, .. } = base else {
                    return None;
                };

                let target_key: NodeKey = self.get_context().find_local(name)?.clone();

                Some((
                    HashSet::from([ArcAliasTarget::Slot(target_key)]),
                    ArcAliasStatus::Active,
                ))
            }
            Ast::Reference { name, .. } => {
                let source_key: NodeKey = self.get_context().find_local(name)?.clone();

                let targets: HashSet<ArcAliasTarget> = self
                    .get_context()
                    .get_aliases()
                    .get_targets(&source_key)?
                    .clone();

                let status: ArcAliasStatus = self
                    .get_context()
                    .get_aliases()
                    .get_status(&source_key)
                    .unwrap_or(ArcAliasStatus::Unknown);

                Some((targets, status))
            }
            _ => None,
        }
    }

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

        match &action {
            ArcOwnershipAction::Move { node } | ArcOwnershipAction::Release { node } => {
                self.get_mut_context()
                    .get_mut_aliases()
                    .mark_target_status(node, ArcAliasStatus::Dangling);
            }
            ArcOwnershipAction::Initialize { node } | ArcOwnershipAction::Retain { node } => {
                self.get_mut_context()
                    .get_mut_aliases()
                    .mark_target_status(node, ArcAliasStatus::Active);
            }
            _ => {}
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
    fn find_missing_copy_type(&self, kind: &Type, visited: &mut HashSet<String>) -> Option<Type> {
        let stripped: Type = kind.remove_all_constant_type();

        if !std_type::type_needs_deep_copy(&stripped) {
            return None;
        }

        let key: String = format!("{}", stripped);

        if !visited.insert(key) {
            return None;
        }

        let is_std: bool = stripped
            .get_struct_origin()
            .is_some_and(|origin| origin.get_module_path().starts_with("std::"));

        if !is_std && !self.get_table().has_copy_constructor(&stripped) {
            return Some(stripped);
        }

        match &stripped {
            Type::Struct { fields, .. } => {
                for field in fields.iter() {
                    let field_type: Type = field.remove_all_constant_type();
                    let candidate: Type = match field_type {
                        Type::Ptr {
                            subtype: Some(subtype),
                            ..
                        } => subtype.as_ref().remove_all_constant_type(),
                        Type::Ptr { subtype: None, .. } => continue,
                        other => other,
                    };

                    if let Some(missing) = self.find_missing_copy_type(&candidate, visited) {
                        return Some(missing);
                    }
                }

                None
            }
            Type::FixedArray { base_type, .. } | Type::Array { base_type, .. } => {
                self.find_missing_copy_type(base_type.as_ref(), visited)
            }
            Type::NativeVector { element_type, .. } => {
                self.find_missing_copy_type(element_type.as_ref(), visited)
            }
            _ => None,
        }
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    pub fn check_copy_call(&mut self, name: &str, span: Span) {
        if self.is_std_compilation_unit() {
            return;
        }

        let Some(target): Option<Type> = self
            .get_table()
            .get_copy_constructor_function(name)
            .cloned()
        else {
            return;
        };

        let mut visited: HashSet<String> = HashSet::new();

        let Some(missing): Option<Type> = self.find_missing_copy_type(&target, &mut visited) else {
            return;
        };

        let missing_name: String = missing
            .get_struct_name()
            .map(ToString::to_string)
            .unwrap_or_else(|| format!("{}", missing));

        self.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0067,
            format!(
                "Copying '{}' duplicates managed handles without a copy constructor.",
                missing_name
            ),
            format!(
                "Add @copyConstructor for '{}' before copying it, or copy its managed fields explicitly.",
                missing_name
            ),
            None,
            span,
        ));
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    pub fn check_copy_constructor_functions(&mut self) {
        if self.is_std_compilation_unit() {
            return;
        }

        for node in self.ast.iter() {
            let Ast::Function {
                attributes,
                body: Some(_),
                ..
            } = node
            else {
                continue;
            };

            if !attributes.has_copy_constructor_attribute() {
                continue;
            }

            let Some(issue): Option<crate::error::ArcCopyIssue> =
                ArcCopyAnalyzer::analyze_copy_constructor_function(
                    node,
                    self.get_table().get_copy_constructor_types(),
                )
            else {
                continue;
            };

            self.add_error(CompilationIssue::Error(
                CompilationIssueCode::E0067,
                issue.get_message().to_string(),
                issue.get_help().to_string(),
                None,
                issue.get_span(),
            ));
        }
    }
}

impl<'arc_analyzer> ArcMemoryChecker<'arc_analyzer> {
    pub fn check_raw_memory_copy(&mut self, node: &Ast) {
        if self.is_std_compilation_unit() {
            return;
        }

        let Some(issue): Option<crate::error::ArcCopyIssue> =
            ArcCopyRule::new().examine_raw_copy(node, self.get_context())
        else {
            return;
        };

        self.add_error(CompilationIssue::Error(
            CompilationIssueCode::E0067,
            issue.get_message().to_string(),
            issue.get_help().to_string(),
            None,
            issue.get_span(),
        ));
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

            if thrustc_typesystem::std_type::is_arc_std_moved_listed_module_or_type(&stripped) {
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
                "The standard type '{}' manages its own ownership, so ARC will not retain or release it automatically.",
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
