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
use thrustc_ast::ast_metadata::{
    CastingMetadata, FunctionParameterMetadata, ReferenceMetadata, ReferenceType,
};
use thrustc_code_location::Span;
use thrustc_errors::CompilationIssue;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{
    ConstantTypeExtensions, TypeIsExtensions, TypeStructExtensions,
};
use thrustc_typesystem::type_modificators::{
    FunctionReferenceTypeModificator, GCCFunctionReferenceTypeModificator,
    LLVMFunctionReferenceTypeModificator,
};

use thrustc_import::context::ImportContext;
use thrustc_import::attributes;
use thrustc_options::CompilerOptions;

use crate::metadata::DeallocatorMetadata;

/*
 * Deferred value construction for the hasDeallocator/deallocatorOf pair.
 *
 * The deallocator of a type is a void function that receives ptr[T].
 * deallocatorOf must produce a Fn[ptr] -> s32 value, so the resolver
 * synthesizes one erased wrapper per type: it casts the erased pointer
 * back to ptr[T], calls the deallocator and returns zero.
 */

pub fn build_deallocator_value<'parser>(
    ctx: &mut ImportContext<'parser, '_>,
    deallocator_metadata: &[DeallocatorMetadata],
    ty: Type,
    span: Span,
    options: &CompilerOptions,
) -> Result<Option<(Ast<'parser>, Ast<'parser>)>, CompilationIssue> {
    let mut candidate: Option<(String, Vec<Type>)> =
        attributes::search_and_build_deallocator_for_type(ctx, &ty, span, options)?;

    if candidate.is_none() {
        candidate = self::find_local_deallocator_candidate(ctx, deallocator_metadata, &ty, span);
    }

    let derived_arc_drop: bool =
        candidate.is_none() && self::supports_arc_derived_drop(&ty, options);

    let (parameter_type, deallocator_call): (Type, Option<(String, Vec<Type>)>) =
        if let Some((deallocator_name, generic_args)) = candidate {
            let erased_parameter: Type = Type::Ptr {
                subtype: None,
                address_space: None,
                span,
            };

            (erased_parameter, Some((deallocator_name, generic_args)))
        } else if derived_arc_drop {
            let typed_parameter: Type = Type::Ptr {
                subtype: Some(std::boxed::Box::new(ty.clone())),
                address_space: None,
                span,
            };

            (typed_parameter, None)
        } else {
            return Ok(None);
        };

    let mut hasher: std::collections::hash_map::DefaultHasher =
        std::collections::hash_map::DefaultHasher::new();

    if let Some((deallocator_name, _)) = &deallocator_call {
        format!("{:?}:{}", ty, deallocator_name).hash(&mut hasher);
    } else {
        format!("{:?}:arc_derived_drop", ty).hash(&mut hasher);
    }

    let wrapper_name: String = format!("__deallocator_of_{:016x}", hasher.finish());

    let hook_parameter: Type = Type::Ptr {
        subtype: None,
        address_space: None,
        span,
    };

    let value_reference: Ast<'parser> = Ast::Reference {
        name: "value".to_string(),
        generic_args: Vec::with_capacity(0),
        kind: hook_parameter.clone(),
        metadata: ReferenceMetadata::new(true, true, ReferenceType::Parameter, false, None),
        span,
        id: NodeId::new(),
    };

    let erased_argument: Ast<'parser> = Ast::As {
        from: std::boxed::Box::new(value_reference),
        cast: Type::Ptr {
            subtype: Some(std::boxed::Box::new(ty)),
            address_space: None,
            span,
        },
        metadata: CastingMetadata::new(false, true),
        span,
        id: NodeId::new(),
    };

    let deallocator_call: Option<Ast<'parser>> =
        deallocator_call.map(|(deallocator_name, generic_args)| Ast::Call {
            name: deallocator_name,
            args: vec![erased_argument],
            generic_args,
            kind: Type::Void { span },
            span,
            id: NodeId::new(),
        });

    let return_node: Ast<'parser> = Ast::Return {
        expression: Some(std::boxed::Box::new(Ast::new_integer(
            Type::S32 { span },
            0,
            span,
        ))),
        kind: Type::S32 { span },
        span,
        id: NodeId::new(),
    };

    let mut body_nodes: Vec<Ast<'parser>> = Vec::with_capacity(2);

    if let Some(deallocator_call) = deallocator_call {
        body_nodes.push(deallocator_call);
    }

    body_nodes.push(return_node);

    let body: Ast<'parser> = Ast::Block {
        nodes: body_nodes,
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
        parameter_types: vec![parameter_type],
        body: Some(std::boxed::Box::new(body)),
        return_type: Type::S32 { span },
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
        generic_args: Vec::with_capacity(0),
        kind: Type::Fn {
            return_type: std::boxed::Box::new(Type::S32 { span }),
            parameter_types: vec![hook_parameter],
            modificator,
            span,
        },
        metadata: ReferenceMetadata::new(true, false, ReferenceType::default(), false, None),
        span,
        id: NodeId::new(),
    };

    Ok(Some((wrapper, reference)))
}

pub fn find_local_deallocator_candidate<'parser>(
    ctx: &ImportContext<'parser, '_>,
    deallocator_metadata: &[DeallocatorMetadata],
    kind: &Type,
    span: Span,
) -> Option<(String, Vec<Type>)> {
    for metadata in deallocator_metadata {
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

        if subtype.as_ref() == kind {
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
            let mut solved_env = result.into_env();

            let generic_args: Vec<Type> = entry
                .get_type_params()
                .iter()
                .filter_map(|parameter| solved_env.remove(parameter))
                .collect();

            return Some((metadata.get_name().to_string(), generic_args));
        }
    }

    None
}

pub fn supports_arc_derived_drop(ty: &Type, options: &CompilerOptions) -> bool {
    if !options.is_arc_memory_safety_enabled() {
        return false;
    }

    let stripped: Type = ty.remove_all_constant_type();

    if !stripped.is_struct_type() {
        return false;
    }

    if stripped
        .get_struct_metadata()
        .is_some_and(|metadata| metadata.is_unsafe())
    {
        return false;
    }

    let Some(origin) = stripped.get_struct_origin() else {
        return false;
    };

    if origin.get_module_path() == "std::rt::weak" && stripped.get_struct_name() == Some("Weak") {
        return false;
    }

    true
}
