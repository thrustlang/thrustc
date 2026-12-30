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

use std::hash::{Hash, Hasher};

use thrustc_ast::Ast;
use thrustc_ast::NodeId;
use thrustc_ast::ast_metadata::{FunctionParameterMetadata, ReferenceMetadata, ReferenceType};
use thrustc_code_location::Span;
use thrustc_errors::CompilationIssue;
use thrustc_typesystem::Type;
use thrustc_typesystem::type_modificators::{
    FunctionReferenceTypeModificator, GCCFunctionReferenceTypeModificator,
    LLVMFunctionReferenceTypeModificator,
};

use thrustc_import::attributes;
use thrustc_import::context::ImportContext;
use thrustc_options::CompilerOptions;

use crate::metadata::CopyConstructorMetadata;

pub fn build_copy_constructor_value<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    copy_constructor_metadata: &[CopyConstructorMetadata],
    ty: Type,
    span: Span,
    options: &CompilerOptions,
) -> Result<Option<(Ast<'parser>, Ast<'parser>)>, CompilationIssue> {
    let mut candidate: Option<(String, Vec<Type>)> =
        attributes::search_and_build_copy_constructor_for_type(ctx, &ty, span, options)?;

    if candidate.is_none() {
        candidate =
            self::find_local_copy_constructor_candidate(ctx, copy_constructor_metadata, &ty, span);
    }

    let Some((copy_constructor_name, generic_args)) = candidate else {
        return Ok(None);
    };

    let mut hasher: std::collections::hash_map::DefaultHasher =
        std::collections::hash_map::DefaultHasher::new();

    format!("{:?}:{}", ty, copy_constructor_name).hash(&mut hasher);

    let wrapper_name: String = format!("__copy_constructor_of_{:016x}", hasher.finish());

    let parameter_type: Type = Type::Ptr {
        subtype: Some(std::boxed::Box::new(ty.clone())),
        address_space: None,
        span,
    };

    let value_reference: Ast<'parser> = Ast::Reference {
        name: "value".to_string(),
        generic_args: Vec::new(),
        kind: parameter_type.clone(),
        metadata: ReferenceMetadata::new(true, true, ReferenceType::Parameter, false, None),
        span,
        id: NodeId::new(),
    };

    let copy_call: Ast<'parser> = Ast::Call {
        name: copy_constructor_name,
        args: vec![value_reference],
        generic_args,
        kind: ty.clone(),
        span,
        id: NodeId::new(),
    };

    let return_node: Ast<'parser> = Ast::Return {
        expression: Some(std::boxed::Box::new(copy_call)),
        kind: ty.clone(),
        span,
        id: NodeId::new(),
    };

    let body: Ast<'parser> = Ast::Block {
        nodes: vec![return_node],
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

    let wrapper: Ast<'parser> = Ast::Function {
        name: wrapper_name.clone(),
        ascii_name: wrapper_name.clone(),
        demangling_name: wrapper_name.clone(),
        original_name: Some(wrapper_name.clone()),
        parameters: vec![parameter],
        parameter_types: vec![parameter_type.clone()],
        body: Some(std::boxed::Box::new(body)),
        return_type: ty.clone(),
        attributes: Vec::new(),
        span,
        id: NodeId::new(),
    };

    let modificator: FunctionReferenceTypeModificator = FunctionReferenceTypeModificator::new(
        LLVMFunctionReferenceTypeModificator::new(false),
        GCCFunctionReferenceTypeModificator::default(),
    );

    let reference: Ast<'parser> = Ast::Reference {
        name: wrapper_name,
        generic_args: Vec::new(),
        kind: Type::Fn {
            return_type: std::boxed::Box::new(ty),
            parameter_types: vec![parameter_type],
            modificator,
            span,
        },
        metadata: ReferenceMetadata::new(true, false, ReferenceType::default(), false, None),
        span,
        id: NodeId::new(),
    };

    Ok(Some((wrapper, reference)))
}

pub fn find_local_copy_constructor_candidate<'parser>(
    ctx: &ImportContext<'parser, '_>,
    copy_constructor_metadata: &[CopyConstructorMetadata],
    kind: &Type,
    span: Span,
) -> Option<(String, Vec<Type>)> {
    for metadata in copy_constructor_metadata {
        let parameter_types: &[Type] = metadata.get_parameter_types();

        if parameter_types.len() != 1 {
            continue;
        }

        let Type::Ptr {
            subtype: Some(subtype),
            ..
        } = &parameter_types[0]
        else {
            continue;
        };

        if self::copy_type_matches(subtype.as_ref(), kind) {
            return Some((metadata.get_name().to_string(), Vec::new()));
        }

        let Some(entry) = ctx.get_symbols().get_generic_function(metadata.get_name()) else {
            continue;
        };

        let argument_type: Type = Type::Ptr {
            subtype: Some(std::boxed::Box::new(kind.clone())),
            address_space: None,
            span,
        };

        if let Ok(result) = thrustc_generics::solve_generic_call(
            entry.get_type_params(),
            &[],
            entry.get_parameter_types(),
            &[argument_type],
            entry.get_return_type(),
            entry.has_varargs(),
            span,
        ) {
            let mut solved_env: std::collections::HashMap<String, Type> = result.into_env();

            let substituted_parameter: Type =
                thrustc_generics::substitute(&parameter_types[0], &solved_env);

            let parameter_matches: bool = match &substituted_parameter {
                Type::Ptr {
                    subtype: Some(subtype),
                    ..
                } => self::copy_type_matches(subtype.as_ref(), kind),
                _ => false,
            };

            let generic_args: Vec<Type> = entry
                .get_type_params()
                .iter()
                .filter_map(|parameter| solved_env.remove(parameter))
                .collect();

            if parameter_matches && generic_args.len() == entry.get_type_params().len() {
                return Some((metadata.get_name().to_string(), generic_args));
            }
        }
    }

    None
}

fn copy_type_matches(left: &Type, right: &Type) -> bool {
    match (left, right) {
        (Type::Unresolved { .. }, _) | (_, Type::Unresolved { .. }) => true,
        (Type::Const(left, _), Type::Const(right, _)) => copy_type_matches(left, right),
        (Type::Const(left, _), right) => copy_type_matches(left, right),
        (left, Type::Const(right, _)) => copy_type_matches(left, right),
        (Type::Struct { name: left, .. }, Type::Struct { name: right, .. }) => left == right,
        (
            Type::Ptr {
                subtype: Some(left),
                ..
            },
            Type::Ptr {
                subtype: Some(right),
                ..
            },
        ) => copy_type_matches(left, right),
        (Type::Ptr { subtype: None, .. }, Type::Ptr { subtype: None, .. }) => true,
        (Type::Ptr { .. }, _) | (_, Type::Ptr { .. }) => false,
        (
            Type::FixedArray {
                base_type: left,
                size: left_size,
                ..
            },
            Type::FixedArray {
                base_type: right,
                size: right_size,
                ..
            },
        ) => left_size == right_size && copy_type_matches(left, right),
        (
            Type::Array {
                base_type: left, ..
            },
            Type::Array {
                base_type: right, ..
            },
        ) => copy_type_matches(left, right),
        (
            Type::NativeVector {
                element_type: left,
                element_count: left_count,
                ..
            },
            Type::NativeVector {
                element_type: right,
                element_count: right_count,
                ..
            },
        ) => left_count == right_count && copy_type_matches(left, right),
        (
            Type::Fn {
                return_type: left_return,
                parameter_types: left_parameters,
                ..
            },
            Type::Fn {
                return_type: right_return,
                parameter_types: right_parameters,
                ..
            },
        ) => {
            left_parameters.len() == right_parameters.len()
                && left_parameters
                    .iter()
                    .zip(right_parameters.iter())
                    .all(|(left, right)| copy_type_matches(left, right))
                && copy_type_matches(left_return, right_return)
        }
        _ => std::mem::discriminant(left) == std::mem::discriminant(right),
    }
}
