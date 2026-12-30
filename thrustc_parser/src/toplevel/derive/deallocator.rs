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
use thrustc_ast::NodeId;
use thrustc_ast::ast_builtins::AstBuiltin;
use thrustc_ast::ast_logic_data::PropertyData;
use thrustc_ast::ast_metadata::{
    FunctionParameterMetadata, LocalMetadata, PropertyMetadata, ReferenceMetadata, ReferenceType,
};
use thrustc_attributes::ThrustAttribute;
use thrustc_attributes::ThrustAttributes;
use thrustc_code_location::Span;
use thrustc_entities::parser_entities::{FunctionParameterNames, FunctionParametersTypes};
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_parser_external_table::ExternalParserSymbolTable;
use thrustc_parser_table::GenericFunction;
use thrustc_typesystem::Type;
use thrustc_typesystem::type_modificators::{
    FunctionReferenceTypeModificator, GCCFunctionReferenceTypeModificator,
    LLVMFunctionReferenceTypeModificator,
};

use crate::ParserContext;

pub fn build_function_deallocator<'parser>(
    ctx: &mut ParserContext<'parser>,
    struct_name: &str,
    type_params: &[String],
    structure_type: &Type,
    fields: &[(String, Type, u32, Span)],
    module_access: &[String],
    span: Span,
) -> Result<Ast<'parser>, CompilationIssue> {
    let resolved: bool = ExternalParserSymbolTable::new(ctx.import_context().get_modules())
        .resolve(module_access)
        .is_some();

    if !resolved {
        return Err(CompilationIssue::Error(
            CompilationIssueCode::E0035,
            format!(
                "The '@runtimeDealloc' runtime path '{}' could not be resolved.",
                module_access.join("::")
            ),
            "Import the runtime module before naming it in the attribute.".into(),
            None,
            span,
        ));
    }

    let modificator: FunctionReferenceTypeModificator = FunctionReferenceTypeModificator::new(
        LLVMFunctionReferenceTypeModificator::new(false),
        GCCFunctionReferenceTypeModificator::default(),
    );

    let hook_type: Type = Type::Fn {
        return_type: std::boxed::Box::new(Type::S32 { span }),
        parameter_types: vec![Type::Ptr {
            subtype: None,
            address_space: None,
            span,
        }],
        modificator,
        span,
    };

    let parameter_type: Type = Type::Ptr {
        subtype: Some(std::boxed::Box::new(structure_type.clone())),
        address_space: None,
        span,
    };

    let parameter_reference: Ast<'parser> = Ast::Reference {
        name: "value".to_string(),
        generic_args: Vec::with_capacity(0),
        kind: parameter_type.clone(),
        metadata: ReferenceMetadata::new(true, false, ReferenceType::Parameter, false, None),
        span,
        id: NodeId::new(),
    };

    let mut nodes: Vec<Ast<'parser>> = Vec::with_capacity(fields.len());

    for (_, field_type, field_index, field_span) in fields.iter().rev() {
        let field_pointer: Type = Type::Ptr {
            subtype: Some(std::boxed::Box::new(field_type.clone())),
            address_space: None,
            span: *field_span,
        };

        let property_data: PropertyData = vec![(
            structure_type.clone(),
            (field_pointer.clone(), *field_index),
        )];

        let property: Ast<'parser> = Ast::Property {
            source: std::boxed::Box::new(parameter_reference.clone()),
            data: property_data,
            metadata: PropertyMetadata::new(true, false, false),
            kind: field_pointer,
            span: *field_span,
            id: NodeId::new(),
        };

        let drop_variable: Ast<'parser> = Ast::Var {
            name: "fieldDrop",
            ascii_name: "fieldDrop",
            kind: hook_type.clone(),
            value: Some(std::boxed::Box::new(Ast::Builtin {
                builtin: AstBuiltin::DeallocatorOf {
                    ty: field_type.clone(),
                    span: *field_span,
                },
                kind: hook_type.clone(),
                span: *field_span,
                id: NodeId::new(),
            })),
            attributes: ThrustAttributes::new(),
            modificators: Vec::new(),
            metadata: LocalMetadata::new(false, true, false, None),
            span: *field_span,
            id: NodeId::new(),
        };

        let call: Ast<'parser> = Ast::IndirectCall {
            function: std::boxed::Box::new(Ast::Reference {
                name: "fieldDrop".to_string(),
                generic_args: Vec::with_capacity(0),
                kind: hook_type.clone(),
                metadata: ReferenceMetadata::new(true, false, ReferenceType::Local, false, None),
                span: *field_span,
                id: NodeId::new(),
            }),
            function_type: hook_type.clone(),
            args: vec![property],
            kind: Type::Void { span: *field_span },
            span: *field_span,
            id: NodeId::new(),
        };

        let then_branch: Ast<'parser> = Ast::Block {
            nodes: vec![drop_variable, call],
            post: Vec::new(),
            post_positions: Vec::new(),
            kind: Type::Void { span: *field_span },
            span: *field_span,
            id: NodeId::new(),
        };

        let else_branch: Ast<'parser> = Ast::Else {
            block: std::boxed::Box::new(Ast::Block {
                nodes: Vec::new(),
                post: Vec::new(),
                post_positions: Vec::new(),
                kind: Type::Void { span: *field_span },
                span: *field_span,
                id: NodeId::new(),
            }),
            kind: Type::Void { span: *field_span },
            span: *field_span,
            id: NodeId::new(),
        };

        let condition: Ast<'parser> = Ast::Builtin {
            builtin: AstBuiltin::HasDeallocator {
                ty: field_type.clone(),
                span: *field_span,
            },
            kind: Type::Bool { span: *field_span },
            span: *field_span,
            id: NodeId::new(),
        };

        nodes.push(Ast::CompileTimeIf {
            condition: std::boxed::Box::new(condition),
            then_branch: std::boxed::Box::new(then_branch),
            else_if_branch: Vec::new(),
            else_branch: Some(std::boxed::Box::new(else_branch)),
            kind: Type::Void { span: *field_span },
            span: *field_span,
            id: NodeId::new(),
        });
    }

    let body: Ast<'parser> = Ast::Block {
        nodes,
        post: Vec::new(),
        post_positions: Vec::new(),
        kind: Type::Void { span },
        span,
        id: NodeId::new(),
    };

    let parameter: Ast<'parser> = Ast::FunctionParameter {
        name: "value".to_string(),
        ascii_name: "value".to_string(),
        kind: parameter_type.clone(),
        position: 0,
        metadata: FunctionParameterMetadata::new(true),
        span,
        id: NodeId::new(),
    };

    let derived_name: String = format!("__derived_drop_{}", struct_name);

    let attributes: ThrustAttributes = vec![ThrustAttribute::Deallocator(None, span)];

    let derived: Ast<'parser> = Ast::Function {
        name: derived_name.clone(),
        ascii_name: derived_name.clone(),
        demangling_name: format!("{}.{}", ctx.get_file().get_base_name(), derived_name),
        original_name: Some(struct_name.to_string()),
        parameters: vec![parameter],
        parameter_types: vec![parameter_type.clone()],
        body: Some(std::boxed::Box::new(body)),
        return_type: Type::Void { span },
        attributes: attributes.clone(),
        span,
        id: NodeId::new(),
    };

    if type_params.is_empty() {
        ctx.get_mut_symbols().new_function(
            derived_name,
            (
                Type::Void { span },
                FunctionParametersTypes(vec![parameter_type]),
                FunctionParameterNames(vec!["value".to_string()]),
                false,
            ),
        )?;
    } else {
        ctx.get_mut_symbols().new_generic_function(
            derived_name.clone(),
            GenericFunction::new(
                derived_name,
                type_params.to_vec(),
                (
                    vec![parameter_type],
                    vec!["value".to_string()],
                    Type::Void { span },
                ),
                attributes,
                true,
                false,
                span,
            ),
        );
    }

    ctx.mark_has_deferred_builtin();
    ctx.mark_has_local_deallocator_builtin();

    Ok(derived)
}
