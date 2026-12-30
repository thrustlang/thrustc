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
    Ast, ModuleExpressionValues,
    ast_builtins::{AstBuiltin, DeferredBuiltinArgument},
    ast_logic_data::{ConstructorData, EnumData, PropertyData, StructureData},
    traits::AstGetType,
};
use thrustc_code_location::Span;
use thrustc_typesystem::Type;
use thrustc_typesystem::type_metadata::FixedArrayTypeMetadata;

use crate::solve::TypeEnv;

pub fn substitute(ty: &Type, env: &TypeEnv) -> Type {
    match ty {
        Type::Unresolved { hint, .. } => {
            if let Some(concrete) = env.get(hint) {
                concrete.clone()
            } else {
                ty.clone()
            }
        }
        Type::Const(inner, span) => {
            Type::Const(std::boxed::Box::new(self::substitute(inner, env)), *span)
        }
        Type::Ptr {
            subtype,
            address_space,
            span,
        } => Type::Ptr {
            subtype: subtype
                .as_ref()
                .map(|inner| std::boxed::Box::new(self::substitute(inner, env))),
            address_space: *address_space,
            span: *span,
        },
        Type::Struct {
            name,
            fields,
            field_names,
            metadata,
            span,
        } => Type::Struct {
            name: name.clone(),
            fields: fields
                .iter()
                .map(|field| self::substitute(field, env))
                .collect(),
            field_names: field_names.clone(),
            metadata: metadata.clone(),
            span: *span,
        },
        Type::FixedArray {
            base_type,
            size,
            metadata,
            span,
        } => Type::FixedArray {
            base_type: std::boxed::Box::new(self::substitute(base_type, env)),
            size: *size,
            metadata: FixedArrayTypeMetadata::new(metadata.get_address_space()),
            span: *span,
        },
        Type::Array {
            base_type,
            infered_type,
            metadata,
            span,
        } => Type::Array {
            base_type: std::boxed::Box::new(self::substitute(base_type, env)),
            infered_type: infered_type
                .as_ref()
                .map(|(inner, count)| (std::boxed::Box::new(self::substitute(inner, env)), *count)),
            metadata: metadata.clone(),
            span: *span,
        },
        Type::NativeVector {
            element_type,
            element_count,
            span,
        } => Type::NativeVector {
            element_type: std::boxed::Box::new(self::substitute(element_type, env)),
            element_count: *element_count,
            span: *span,
        },
        Type::Fn {
            return_type,
            parameter_types,
            modificator,
            span,
        } => Type::Fn {
            return_type: std::boxed::Box::new(self::substitute(return_type, env)),
            parameter_types: parameter_types
                .iter()
                .map(|parameter| self::substitute(parameter, env))
                .collect(),
            modificator: *modificator,
            span: *span,
        },
        other => other.clone(),
    }
}

pub fn substitute_ast<'ast>(node: &Ast<'ast>, env: &TypeEnv) -> Ast<'ast> {
    match node {
        Ast::CString {
            bytes,
            kind,
            span,
            id,
        } => Ast::CString {
            bytes: bytes.clone(),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::CNString {
            bytes,
            kind,
            span,
            id,
        } => Ast::CNString {
            bytes: bytes.clone(),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Char {
            kind,
            byte,
            span,
            id,
        } => Ast::Char {
            kind: self::substitute(kind, env),
            byte: *byte,
            span: *span,
            id: *id,
        },
        Ast::Boolean {
            kind,
            value,
            span,
            id,
        } => Ast::Boolean {
            kind: self::substitute(kind, env),
            value: *value,
            span: *span,
            id: *id,
        },
        Ast::Integer {
            kind,
            value,
            span,
            id,
        } => Ast::Integer {
            kind: self::substitute(kind, env),
            value: *value,
            span: *span,
            id: *id,
        },
        Ast::Float {
            kind,
            value,
            span,
            id,
        } => Ast::Float {
            kind: self::substitute(kind, env),
            value: *value,
            span: *span,
            id: *id,
        },
        Ast::NullPtr { span, kind } => Ast::NullPtr {
            span: *span,
            kind: self::substitute(kind, env),
        },
        Ast::GlobalAssembler {
            asm,
            span,
            kind,
            id,
        } => Ast::GlobalAssembler {
            asm: asm.clone(),
            span: *span,
            kind: self::substitute(kind, env),
            id: *id,
        },
        Ast::FixedArray {
            items,
            kind,
            span,
            id,
        } => Ast::FixedArray {
            items: self::substitute_ast_list(items, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::NativeVector {
            items,
            kind,
            span,
            id,
        } => Ast::NativeVector {
            items: self::substitute_ast_list(items, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Array {
            items,
            kind,
            span,
            id,
        } => Ast::Array {
            items: self::substitute_ast_list(items, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Index {
            source,
            index,
            metadata,
            kind,
            span,
        } => Ast::Index {
            source: std::boxed::Box::new(self::substitute_ast(source.as_ref(), env)),
            index: std::boxed::Box::new(self::substitute_ast(index.as_ref(), env)),
            metadata: *metadata,
            kind: self::substitute(kind, env),
            span: *span,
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
            path: path.clone(),
            literal,
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Struct {
            name,
            data,
            kind,
            span,
            attributes,
            id,
        } => Ast::Struct {
            name: name.clone(),
            data: self::substitute_structure_data(data, env),
            kind: self::substitute(kind, env),
            span: *span,
            attributes: attributes.clone(),
            id: *id,
        },
        Ast::Constructor {
            name,
            data,
            kind,
            span,
            id,
        } => Ast::Constructor {
            name: name.clone(),
            data: self::substitute_constructor_data(data, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Property {
            source,
            data,
            metadata,
            kind,
            span,
            id,
        } => Ast::Property {
            source: std::boxed::Box::new(self::substitute_ast(source.as_ref(), env)),
            data: self::substitute_property_data(data, env),
            metadata: *metadata,
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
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
            condition: std::boxed::Box::new(self::substitute_ast(condition.as_ref(), env)),
            then_branch: std::boxed::Box::new(self::substitute_ast(then_branch.as_ref(), env)),
            else_if_branch: self::substitute_ast_list(else_if_branch, env),
            else_branch: else_branch
                .as_deref()
                .map(|branch| std::boxed::Box::new(self::substitute_ast(branch, env))),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Elif {
            condition,
            block,
            kind,
            span,
            id,
        } => Ast::Elif {
            condition: std::boxed::Box::new(self::substitute_ast(condition.as_ref(), env)),
            block: std::boxed::Box::new(self::substitute_ast(block.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Else {
            block,
            kind,
            span,
            id,
        } => Ast::Else {
            block: std::boxed::Box::new(self::substitute_ast(block.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::CompileTimeIf {
            condition,
            then_branch,
            else_if_branch,
            else_branch,
            kind,
            span,
            id,
        } => Ast::CompileTimeIf {
            condition: std::boxed::Box::new(self::substitute_ast(condition.as_ref(), env)),
            then_branch: std::boxed::Box::new(self::substitute_ast(then_branch.as_ref(), env)),
            else_if_branch: self::substitute_ast_list(else_if_branch, env),
            else_branch: else_branch
                .as_deref()
                .map(|branch| std::boxed::Box::new(self::substitute_ast(branch, env))),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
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
            local: std::boxed::Box::new(self::substitute_ast(local.as_ref(), env)),
            condition: std::boxed::Box::new(self::substitute_ast(condition.as_ref(), env)),
            actions: std::boxed::Box::new(self::substitute_ast(actions.as_ref(), env)),
            block: std::boxed::Box::new(self::substitute_ast(block.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::While {
            variable,
            condition,
            block,
            kind,
            span,
            id,
        } => Ast::While {
            variable: variable
                .as_deref()
                .map(|local| std::boxed::Box::new(self::substitute_ast(local, env))),
            condition: std::boxed::Box::new(self::substitute_ast(condition.as_ref(), env)),
            block: std::boxed::Box::new(self::substitute_ast(block.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Loop {
            block,
            kind,
            span,
            id,
        } => Ast::Loop {
            block: std::boxed::Box::new(self::substitute_ast(block.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Continue { kind, span, id } => Ast::Continue {
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Break { kind, span, id } => Ast::Break {
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::ContinueAll { kind, span, id } => Ast::ContinueAll {
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::BreakAll { kind, span, id } => Ast::BreakAll {
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Block {
            nodes,
            post,
            post_positions,
            kind,
            span,
            id,
        } => Ast::Block {
            nodes: self::substitute_ast_list(nodes, env),
            post: self::substitute_ast_list(post, env),
            post_positions: post_positions.clone(),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Defer {
            node,
            kind,
            span,
            id,
        } => Ast::Defer {
            node: std::boxed::Box::new(self::substitute_ast(node.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::CustomType {
            name,
            kind,
            span,
            id,
        } => Ast::CustomType {
            name: name.clone(),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Enum {
            name,
            data,
            attributes,
            kind,
            span,
            id,
        } => Ast::Enum {
            name: name.clone(),
            data: self::substitute_enum_data(data, env),
            attributes: attributes.clone(),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::EnumValue {
            name,
            value,
            kind,
            span,
            id,
        } => Ast::EnumValue {
            name: name.clone(),
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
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
            name: name.clone(),
            external_name: external_name.clone(),
            parameters: self::substitute_ast_list(parameters, env),
            parameters_types: self::substitute_type_list(parameters_types, env),
            return_type: self::substitute(return_type, env),
            attributes: attributes.clone(),
            span: *span,
            id: *id,
        },
        Ast::CompilerIntrinsicParameter { kind, span, id } => Ast::CompilerIntrinsicParameter {
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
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
            parameters: self::substitute_ast_list(parameters, env),
            parameters_types: self::substitute_type_list(parameters_types, env),
            assembler: assembler.clone(),
            return_type: self::substitute(return_type, env),
            attributes: attributes.clone(),
            span: *span,
            id: *id,
        },
        Ast::AssemblerFunctionParameter {
            name,
            kind,
            position,
            span,
            id,
        } => Ast::AssemblerFunctionParameter {
            name,
            kind: self::substitute(kind, env),
            position: *position,
            span: *span,
            id: *id,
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
            name: name.clone(),
            ascii_name: ascii_name.clone(),
            demangling_name: demangling_name.clone(),
            original_name: original_name.clone(),
            parameters: self::substitute_ast_list(parameters, env),
            parameter_types: self::substitute_type_list(parameter_types, env),
            body: body
                .as_deref()
                .map(|block| std::boxed::Box::new(self::substitute_ast(block, env))),
            return_type: self::substitute(return_type, env),
            attributes: attributes.clone(),
            span: *span,
            id: *id,
        },
        Ast::FunctionParameter {
            name,
            ascii_name,
            kind,
            position,
            metadata,
            span,
            id,
        } => Ast::FunctionParameter {
            name: name.clone(),
            ascii_name: ascii_name.clone(),
            kind: self::substitute(kind, env),
            position: *position,
            metadata: *metadata,
            span: *span,
            id: *id,
        },
        Ast::Return {
            expression,
            kind,
            span,
            id,
        } => Ast::Return {
            expression: expression
                .as_deref()
                .map(|value| std::boxed::Box::new(self::substitute_ast(value, env))),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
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
            name: name.clone(),
            ascii_name: ascii_name.clone(),
            kind: self::substitute(kind, env),
            value: value
                .as_deref()
                .map(|initializer| std::boxed::Box::new(self::substitute_ast(initializer, env))),
            attributes: attributes.clone(),
            modificators: modificators.clone(),
            metadata: *metadata,
            span: *span,
            id: *id,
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
            name: name.clone(),
            ascii_name: ascii_name.clone(),
            kind: self::substitute(kind, env),
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            attributes: attributes.clone(),
            modificators: modificators.clone(),
            metadata: *metadata,
            span: *span,
            id: *id,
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
            kind: self::substitute(kind, env),
            value: value
                .as_deref()
                .map(|initializer| std::boxed::Box::new(self::substitute_ast(initializer, env))),
            attributes: attributes.clone(),
            modificators: modificators.clone(),
            metadata: *metadata,
            span: *span,
            id: *id,
        },
        Ast::Reference {
            name,
            generic_args,
            kind,
            metadata,
            span,
            id,
        } => Ast::Reference {
            name: name.clone(),
            generic_args: self::substitute_type_list(generic_args, env),
            kind: self::substitute(kind, env),
            metadata: *metadata,
            span: *span,
            id: *id,
        },
        Ast::Mutation {
            source,
            value,
            kind,
            span,
            id,
        } => Ast::Mutation {
            source: std::boxed::Box::new(self::substitute_ast(source.as_ref(), env)),
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Address {
            source,
            indexes,
            kind,
            span,
            id,
        } => Ast::Address {
            source: std::boxed::Box::new(self::substitute_ast(source.as_ref(), env)),
            indexes: self::substitute_ast_list(indexes, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Write {
            source,
            write_value,
            write_type,
            span,
            id,
        } => Ast::Write {
            source: std::boxed::Box::new(self::substitute_ast(source.as_ref(), env)),
            write_value: std::boxed::Box::new(self::substitute_ast(write_value.as_ref(), env)),
            write_type: self::substitute(write_type, env),
            span: *span,
            id: *id,
        },
        Ast::Load {
            source,
            kind,
            modificators,
            metadata,
            span,
            id,
        } => Ast::Load {
            source: std::boxed::Box::new(self::substitute_ast(source.as_ref(), env)),
            kind: self::substitute(kind, env),
            modificators: modificators.clone(),
            metadata: *metadata,
            span: *span,
            id: *id,
        },
        Ast::Deref {
            value,
            kind,
            modificators,
            metadata,
            span,
            id,
        } => Ast::Deref {
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            kind: self::substitute(kind, env),
            modificators: modificators.clone(),
            metadata: *metadata,
            span: *span,
            id: *id,
        },
        Ast::As {
            from,
            cast,
            metadata,
            span,
            id,
        } => Ast::As {
            from: std::boxed::Box::new(self::substitute_ast(from.as_ref(), env)),
            cast: self::substitute(cast, env),
            metadata: *metadata,
            span: *span,
            id: *id,
        },
        Ast::GetLocation {
            expr,
            kind,
            span,
            id,
        } => Ast::GetLocation {
            expr: std::boxed::Box::new(self::substitute_ast(expr.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::ModuleExpression {
            data,
            values,
            span,
            id,
        } => Ast::ModuleExpression {
            data: data.clone(),
            values: self::substitute_module_expression_values(values, env),
            span: *span,
            id: *id,
        },
        Ast::Call {
            name,
            args,
            generic_args,
            kind,
            span,
            id,
        } => Ast::Call {
            name: name.clone(),
            args: self::substitute_ast_list(args, env),
            generic_args: self::substitute_type_list(generic_args, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::IndirectCall {
            function,
            function_type,
            args,
            kind,
            span,
            id,
        } => Ast::IndirectCall {
            function: std::boxed::Box::new(self::substitute_ast(function.as_ref(), env)),
            function_type: self::substitute(function_type, env),
            args: self::substitute_ast_list(args, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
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
            assembler: assembler.clone(),
            parameters_types: self::substitute_type_list(parameters_types, env),
            args: self::substitute_ast_list(args, env),
            kind: self::substitute(kind, env),
            attributes: attributes.clone(),
            span: *span,
            id: *id,
        },
        Ast::BinaryOp {
            left,
            operator,
            right,
            kind,
            span,
            id,
        } => Ast::BinaryOp {
            left: std::boxed::Box::new(self::substitute_ast(left.as_ref(), env)),
            operator: *operator,
            right: std::boxed::Box::new(self::substitute_ast(right.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::UnaryOp {
            operator,
            kind,
            node,
            before,
            span,
            id,
        } => Ast::UnaryOp {
            operator: *operator,
            kind: self::substitute(kind, env),
            node: std::boxed::Box::new(self::substitute_ast(node.as_ref(), env)),
            before: *before,
            span: *span,
            id: *id,
        },
        Ast::Group {
            node,
            kind,
            span,
            id,
        } => Ast::Group {
            node: std::boxed::Box::new(self::substitute_ast(node.as_ref(), env)),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Builtin {
            builtin,
            kind,
            span,
            id,
        } => Ast::Builtin {
            builtin: self::substitute_builtin(builtin, env),
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
        Ast::Import { span, kind, id } => Ast::Import {
            span: *span,
            kind: self::substitute(kind, env),
            id: *id,
        },
        Ast::ImportC {
            path,
            alias,
            span,
            path_span,
            kind,
            id,
        } => Ast::ImportC {
            path: path.clone(),
            alias: alias.clone(),
            span: *span,
            path_span: *path_span,
            kind: self::substitute(kind, env),
            id: *id,
        },
        Ast::Unreachable { span, kind, id } => Ast::Unreachable {
            span: *span,
            kind: self::substitute(kind, env),
            id: *id,
        },
        Ast::Invalid { kind, span, id } => Ast::Invalid {
            kind: self::substitute(kind, env),
            span: *span,
            id: *id,
        },
    }
}

fn substitute_structure_data(data: &StructureData, env: &TypeEnv) -> StructureData {
    let (name, fields, metadata, span) = data;

    let fields: Vec<(String, Type, u32, Span)> = fields
        .iter()
        .map(|(field_name, field_type, position, field_span)| {
            (
                field_name.clone(),
                self::substitute(field_type, env),
                *position,
                *field_span,
            )
        })
        .collect();

    (name.clone(), fields, metadata.clone(), *span)
}

fn substitute_constructor_data<'ast>(
    data: &ConstructorData<'ast>,
    env: &TypeEnv,
) -> ConstructorData<'ast> {
    data.iter()
        .map(|(field_name, expression, target_type, position)| {
            (
                field_name.clone(),
                self::substitute_ast(expression, env),
                self::substitute(target_type, env),
                *position,
            )
        })
        .collect()
}

fn substitute_property_data(data: &PropertyData, env: &TypeEnv) -> PropertyData {
    data.iter()
        .map(|(ty, (inner_ty, index))| {
            (
                self::substitute(ty, env),
                (self::substitute(inner_ty, env), *index),
            )
        })
        .collect()
}

fn substitute_enum_data<'ast>(data: &EnumData<'ast>, env: &TypeEnv) -> EnumData<'ast> {
    data.iter()
        .map(|(name, ty, expression)| {
            (
                name.clone(),
                self::substitute(ty, env),
                self::substitute_ast(expression, env),
            )
        })
        .collect()
}

fn substitute_module_expression_values<'ast>(
    values: &ModuleExpressionValues<'ast>,
    env: &TypeEnv,
) -> ModuleExpressionValues<'ast> {
    match values {
        ModuleExpressionValues::Call { arguments, span } => ModuleExpressionValues::Call {
            arguments: self::substitute_ast_list(arguments, env),
            span: *span,
        },
        ModuleExpressionValues::Reference { name, span } => ModuleExpressionValues::Reference {
            name: name.clone(),
            span: *span,
        },
    }
}

fn substitute_builtin<'ast>(builtin: &AstBuiltin<'ast>, env: &TypeEnv) -> AstBuiltin<'ast> {
    match builtin {
        AstBuiltin::Halloc { of, span } => AstBuiltin::Halloc {
            of: self::substitute(of, env),
            span: *span,
        },
        AstBuiltin::MemCpy {
            src,
            dst,
            size,
            span,
        } => AstBuiltin::MemCpy {
            src: std::boxed::Box::new(self::substitute_ast(src.as_ref(), env)),
            dst: std::boxed::Box::new(self::substitute_ast(dst.as_ref(), env)),
            size: std::boxed::Box::new(self::substitute_ast(size.as_ref(), env)),
            span: *span,
        },
        AstBuiltin::MemMove {
            src,
            dst,
            size,
            span,
        } => AstBuiltin::MemMove {
            src: std::boxed::Box::new(self::substitute_ast(src.as_ref(), env)),
            dst: std::boxed::Box::new(self::substitute_ast(dst.as_ref(), env)),
            size: std::boxed::Box::new(self::substitute_ast(size.as_ref(), env)),
            span: *span,
        },
        AstBuiltin::MemSet {
            dst,
            new_size,
            size,
            span,
        } => AstBuiltin::MemSet {
            dst: std::boxed::Box::new(self::substitute_ast(dst.as_ref(), env)),
            new_size: std::boxed::Box::new(self::substitute_ast(new_size.as_ref(), env)),
            size: std::boxed::Box::new(self::substitute_ast(size.as_ref(), env)),
            span: *span,
        },
        AstBuiltin::BitSizeOf { ty, span } => AstBuiltin::BitSizeOf {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::AbiSizeOf { ty, span } => AstBuiltin::AbiSizeOf {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::AbiAlignOf { ty, span } => AstBuiltin::AbiAlignOf {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::ArbitraryArg { ty, span } => AstBuiltin::ArbitraryArg {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::ArbitraryArgs { span } => AstBuiltin::ArbitraryArgs { span: *span },
        AstBuiltin::AtomicRMW {
            operation,
            destination,
            value,
            span,
        } => AstBuiltin::AtomicRMW {
            operation: *operation,
            destination: std::boxed::Box::new(self::substitute_ast(destination.as_ref(), env)),
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            span: *span,
        },
        AstBuiltin::AtomicCompareAndSwap {
            destination,
            expected,
            new_value,
            success,
            failure,
            span,
        } => AstBuiltin::AtomicCompareAndSwap {
            destination: std::boxed::Box::new(self::substitute_ast(destination.as_ref(), env)),
            expected: std::boxed::Box::new(self::substitute_ast(expected.as_ref(), env)),
            new_value: std::boxed::Box::new(self::substitute_ast(new_value.as_ref(), env)),
            success: *success,
            failure: *failure,
            span: *span,
        },
        AstBuiltin::AtomicFence { ordering, span } => AstBuiltin::AtomicFence {
            ordering: *ordering,
            span: *span,
        },
        AstBuiltin::HasDeallocator { ty, span } => AstBuiltin::HasDeallocator {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::DeallocatorOf { ty, span } => AstBuiltin::DeallocatorOf {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::HasCopyConstructor { ty, span } => AstBuiltin::HasCopyConstructor {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::CopyConstructorOf { ty, span } => AstBuiltin::CopyConstructorOf {
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::ARCRTWeakDowngrade { value, ty, span } => AstBuiltin::ARCRTWeakDowngrade {
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::ARCRTWeakUpgrade { value, ty, span } => AstBuiltin::ARCRTWeakUpgrade {
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::ARCRTWeakIsNull { value, span } => AstBuiltin::ARCRTWeakIsNull {
            value: std::boxed::Box::new(self::substitute_ast(value.as_ref(), env)),
            span: *span,
        },
        AstBuiltin::ArbitraryArgsStart { span } => AstBuiltin::ArbitraryArgsStart { span: *span },
        AstBuiltin::ArbitraryArgsCopy { source, span } => AstBuiltin::ArbitraryArgsCopy {
            source: std::boxed::Box::new(self::substitute_ast(source.as_ref(), env)),
            span: *span,
        },
        AstBuiltin::ArbitraryArgsEnd { list, span } => AstBuiltin::ArbitraryArgsEnd {
            list: std::boxed::Box::new(self::substitute_ast(list.as_ref(), env)),
            span: *span,
        },
        AstBuiltin::ArbitraryArgFrom { list, ty, span } => AstBuiltin::ArbitraryArgFrom {
            list: std::boxed::Box::new(self::substitute_ast(list.as_ref(), env)),
            ty: self::substitute(ty, env),
            span: *span,
        },
        AstBuiltin::ArbitraryArgsCount { span } => AstBuiltin::ArbitraryArgsCount { span: *span },
        AstBuiltin::DeferredCompileTime {
            name,
            arguments,
            span,
        } => AstBuiltin::DeferredCompileTime {
            name,
            arguments: arguments
                .iter()
                .map(|argument| match argument {
                    DeferredBuiltinArgument::Type { ty, span } => DeferredBuiltinArgument::Type {
                        ty: self::substitute(ty, env),
                        span: *span,
                    },
                    DeferredBuiltinArgument::Value { expression, span } => {
                        DeferredBuiltinArgument::Value {
                            expression: std::boxed::Box::new(self::substitute_ast(
                                expression.as_ref(),
                                env,
                            )),
                            span: *span,
                        }
                    }
                })
                .collect(),
            span: *span,
        },
    }
}

fn substitute_ast_list<'ast>(nodes: &[Ast<'ast>], env: &TypeEnv) -> Vec<Ast<'ast>> {
    nodes
        .iter()
        .map(|node| self::substitute_ast(node, env))
        .collect()
}

fn substitute_type_list(types: &[Type], env: &TypeEnv) -> Vec<Type> {
    types.iter().map(|ty| self::substitute(ty, env)).collect()
}

pub fn collect_unresolved_hints(node: &Ast<'_>, out: &mut std::collections::HashSet<String>) {
    self::collect_unresolved_type_hints(node.get_any_type(), out);

    match node {
        Ast::Builtin { builtin, .. } => self::collect_unresolved_builtin_hints(builtin, out),
        Ast::Call { generic_args, .. } | Ast::Reference { generic_args, .. } => {
            for ty in generic_args.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }
        }
        Ast::Function {
            parameters,
            parameter_types,
            body,
            return_type,
            ..
        } => {
            for ty in parameter_types.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }

            self::collect_unresolved_type_hints(return_type, out);

            for parameter in parameters.iter() {
                self::collect_unresolved_ast_hints(parameter, out);
            }

            if let Some(body) = body {
                self::collect_unresolved_ast_hints(body, out);
            }
        }
        _ => (),
    }
}

fn collect_unresolved_ast_hints(node: &Ast<'_>, out: &mut std::collections::HashSet<String>) {
    self::collect_unresolved_type_hints(node.get_any_type(), out);

    match node {
        Ast::Builtin { builtin, .. } => self::collect_unresolved_builtin_hints(builtin, out),
        Ast::Call {
            args, generic_args, ..
        } => {
            for ty in generic_args.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }
            for arg in args.iter() {
                self::collect_unresolved_ast_hints(arg, out);
            }
        }
        Ast::FixedArray { items, .. }
        | Ast::NativeVector { items, .. }
        | Ast::Array { items, .. } => {
            for item in items.iter() {
                self::collect_unresolved_ast_hints(item, out);
            }
        }
        Ast::Index { source, index, .. } => {
            self::collect_unresolved_ast_hints(source, out);
            self::collect_unresolved_ast_hints(index, out);
        }
        Ast::Struct { data, .. } => {
            for (_, ty, _, _) in data.1.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }
        }
        Ast::Constructor { data, .. } => {
            for (_, expression, target_type, _) in data.iter() {
                self::collect_unresolved_ast_hints(expression, out);
                self::collect_unresolved_type_hints(target_type, out);
            }
        }
        Ast::Property { source, data, .. } => {
            self::collect_unresolved_ast_hints(source, out);

            for (ty, (inner_ty, _)) in data.iter() {
                self::collect_unresolved_type_hints(ty, out);
                self::collect_unresolved_type_hints(inner_ty, out);
            }
        }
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
            self::collect_unresolved_ast_hints(condition, out);
            self::collect_unresolved_ast_hints(then_branch, out);
            for branch in else_if_branch.iter() {
                self::collect_unresolved_ast_hints(branch, out);
            }
            if let Some(else_branch) = else_branch {
                self::collect_unresolved_ast_hints(else_branch, out);
            }
        }
        Ast::Elif {
            condition, block, ..
        } => {
            self::collect_unresolved_ast_hints(condition, out);
            self::collect_unresolved_ast_hints(block, out);
        }
        Ast::Else { block, .. } => self::collect_unresolved_ast_hints(block, out),
        Ast::For {
            local,
            condition,
            actions,
            block,
            ..
        } => {
            self::collect_unresolved_ast_hints(local, out);
            self::collect_unresolved_ast_hints(condition, out);
            self::collect_unresolved_ast_hints(actions, out);
            self::collect_unresolved_ast_hints(block, out);
        }
        Ast::While {
            variable,
            condition,
            block,
            ..
        } => {
            if let Some(variable) = variable {
                self::collect_unresolved_ast_hints(variable, out);
            }
            self::collect_unresolved_ast_hints(condition, out);
            self::collect_unresolved_ast_hints(block, out);
        }
        Ast::Loop { block, .. } => self::collect_unresolved_ast_hints(block, out),
        Ast::Block { nodes, post, .. } => {
            for node in nodes.iter() {
                self::collect_unresolved_ast_hints(node, out);
            }
            for node in post.iter() {
                self::collect_unresolved_ast_hints(node, out);
            }
        }
        Ast::Defer { node, .. } => self::collect_unresolved_ast_hints(node, out),
        Ast::Enum { data, .. } => {
            for (_, ty, expression) in data.iter() {
                self::collect_unresolved_type_hints(ty, out);
                self::collect_unresolved_ast_hints(expression, out);
            }
        }
        Ast::EnumValue { value, .. } => self::collect_unresolved_ast_hints(value, out),
        Ast::CompilerIntrinsic {
            parameters,
            parameters_types,
            return_type,
            ..
        } => {
            for parameter in parameters.iter() {
                self::collect_unresolved_ast_hints(parameter, out);
            }
            for ty in parameters_types.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }
            self::collect_unresolved_type_hints(return_type, out);
        }
        Ast::CompilerIntrinsicParameter { .. } => (),
        Ast::AssemblerFunction {
            parameters,
            parameters_types,
            return_type,
            ..
        } => {
            for parameter in parameters.iter() {
                self::collect_unresolved_ast_hints(parameter, out);
            }
            for ty in parameters_types.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }
            self::collect_unresolved_type_hints(return_type, out);
        }
        Ast::AssemblerFunctionParameter { .. } => (),
        Ast::Function {
            parameters,
            parameter_types,
            body,
            return_type,
            ..
        } => {
            for ty in parameter_types.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }

            self::collect_unresolved_type_hints(return_type, out);

            for parameter in parameters.iter() {
                self::collect_unresolved_ast_hints(parameter, out);
            }

            if let Some(body) = body {
                self::collect_unresolved_ast_hints(body, out);
            }
        }
        Ast::FunctionParameter { .. } => (),
        Ast::Return { expression, .. } => {
            if let Some(expression) = expression {
                self::collect_unresolved_ast_hints(expression, out);
            }
        }
        Ast::Static { value, .. } => {
            if let Some(value) = value {
                self::collect_unresolved_ast_hints(value, out);
            }
        }
        Ast::Const { value, .. } => self::collect_unresolved_ast_hints(value, out),
        Ast::Var { value, .. } => {
            if let Some(value) = value {
                self::collect_unresolved_ast_hints(value, out);
            }
        }
        Ast::Reference { generic_args, .. } => {
            for ty in generic_args.iter() {
                self::collect_unresolved_type_hints(ty, out);
            }
        }
        Ast::Mutation { source, value, .. } => {
            self::collect_unresolved_ast_hints(source, out);

            self::collect_unresolved_ast_hints(value, out);
        }
        Ast::Address {
            source, indexes, ..
        } => {
            self::collect_unresolved_ast_hints(source, out);
            for index in indexes.iter() {
                self::collect_unresolved_ast_hints(index, out);
            }
        }
        Ast::Write {
            source,
            write_value,
            write_type,
            ..
        } => {
            self::collect_unresolved_ast_hints(source, out);
            self::collect_unresolved_ast_hints(write_value, out);
            self::collect_unresolved_type_hints(write_type, out);
        }
        Ast::Load { source, .. } => self::collect_unresolved_ast_hints(source, out),
        Ast::Deref { value, .. } => self::collect_unresolved_ast_hints(value, out),
        Ast::As { from, cast, .. } => {
            self::collect_unresolved_ast_hints(from, out);
            self::collect_unresolved_type_hints(cast, out);
        }
        Ast::GetLocation { expr, .. } => self::collect_unresolved_ast_hints(expr, out),
        Ast::ModuleExpression { values, .. } => match values {
            ModuleExpressionValues::Call { arguments, .. } => {
                for argument in arguments.iter() {
                    self::collect_unresolved_ast_hints(argument, out);
                }
            }
            ModuleExpressionValues::Reference { .. } => (),
        },
        Ast::IndirectCall {
            function,
            function_type,
            args,
            ..
        } => {
            self::collect_unresolved_ast_hints(function, out);
            self::collect_unresolved_type_hints(function_type, out);

            for arg in args.iter() {
                self::collect_unresolved_ast_hints(arg, out);
            }
        }
        Ast::AsmValue {
            parameters_types,
            args,
            ..
        } => {
            for parameter_type in parameters_types.iter() {
                self::collect_unresolved_type_hints(parameter_type, out);
            }

            for arg in args.iter() {
                self::collect_unresolved_ast_hints(arg, out);
            }
        }
        Ast::BinaryOp { left, right, .. } => {
            self::collect_unresolved_ast_hints(left, out);
            self::collect_unresolved_ast_hints(right, out);
        }
        Ast::UnaryOp { node, .. } => self::collect_unresolved_ast_hints(node, out),
        Ast::Group { node, .. } => self::collect_unresolved_ast_hints(node, out),
        Ast::Import { .. }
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
        | Ast::CustomType { .. } => (),
    }
}

fn collect_unresolved_builtin_hints(
    builtin: &AstBuiltin<'_>,
    out: &mut std::collections::HashSet<String>,
) {
    match builtin {
        AstBuiltin::Halloc { of, .. }
        | AstBuiltin::BitSizeOf { ty: of, .. }
        | AstBuiltin::AbiSizeOf { ty: of, .. }
        | AstBuiltin::AbiAlignOf { ty: of, .. }
        | AstBuiltin::ArbitraryArg { ty: of, .. } => self::collect_unresolved_type_hints(of, out),
        AstBuiltin::MemCpy { src, dst, size, .. }
        | AstBuiltin::MemMove { src, dst, size, .. }
        | AstBuiltin::MemSet {
            dst: src,
            new_size: dst,
            size,
            ..
        } => {
            self::collect_unresolved_ast_hints(src, out);
            self::collect_unresolved_ast_hints(dst, out);
            self::collect_unresolved_ast_hints(size, out);
        }
        AstBuiltin::AtomicRMW {
            destination, value, ..
        } => {
            self::collect_unresolved_ast_hints(destination, out);
            self::collect_unresolved_ast_hints(value, out);
        }
        AstBuiltin::AtomicCompareAndSwap {
            destination,
            expected,
            new_value,
            ..
        } => {
            self::collect_unresolved_ast_hints(destination, out);
            self::collect_unresolved_ast_hints(expected, out);
            self::collect_unresolved_ast_hints(new_value, out);
        }
        AstBuiltin::AtomicFence { .. } => (),
        AstBuiltin::HasDeallocator { ty, .. }
        | AstBuiltin::DeallocatorOf { ty, .. }
        | AstBuiltin::HasCopyConstructor { ty, .. }
        | AstBuiltin::CopyConstructorOf { ty, .. } => {
            self::collect_unresolved_type_hints(ty, out);
        }
        AstBuiltin::ARCRTWeakDowngrade { value, ty, .. }
        | AstBuiltin::ARCRTWeakUpgrade { value, ty, .. } => {
            self::collect_unresolved_type_hints(ty, out);
            self::collect_unresolved_ast_hints(value, out);
        }
        AstBuiltin::ARCRTWeakIsNull { value, .. } => {
            self::collect_unresolved_ast_hints(value, out);
        }
        AstBuiltin::ArbitraryArgFrom { list, ty, .. } => {
            self::collect_unresolved_type_hints(ty, out);
            self::collect_unresolved_ast_hints(list, out);
        }
        AstBuiltin::ArbitraryArgsCopy { source, .. } => {
            self::collect_unresolved_ast_hints(source, out);
        }
        AstBuiltin::ArbitraryArgsEnd { list, .. } => {
            self::collect_unresolved_ast_hints(list, out);
        }
        AstBuiltin::ArbitraryArgsStart { .. } => (),
        AstBuiltin::ArbitraryArgsCount { .. } => (),
        AstBuiltin::ArbitraryArgs { .. } => (),
        AstBuiltin::DeferredCompileTime { arguments, .. } => {
            for argument in arguments {
                match argument {
                    DeferredBuiltinArgument::Type { ty, .. } => {
                        self::collect_unresolved_type_hints(ty, out);
                    }
                    DeferredBuiltinArgument::Value { expression, .. } => {
                        self::collect_unresolved_ast_hints(expression, out);
                    }
                }
            }
        }
    }
}

pub fn collect_unresolved_type_hints(ty: &Type, out: &mut std::collections::HashSet<String>) {
    match ty {
        Type::Unresolved { hint, .. } => {
            out.insert(hint.clone());
        }
        Type::Const(inner, _) => self::collect_unresolved_type_hints(inner, out),
        Type::Ptr { subtype, .. } => {
            if let Some(inner) = subtype {
                self::collect_unresolved_type_hints(inner, out);
            }
        }
        Type::Struct { fields, .. } => {
            for field in fields.iter() {
                self::collect_unresolved_type_hints(field, out);
            }
        }
        Type::FixedArray { base_type, .. } => self::collect_unresolved_type_hints(base_type, out),
        Type::NativeVector { element_type, .. } => {
            self::collect_unresolved_type_hints(element_type, out)
        }
        Type::Array {
            base_type,
            infered_type,
            ..
        } => {
            self::collect_unresolved_type_hints(base_type, out);

            if let Some((inner, _)) = infered_type {
                self::collect_unresolved_type_hints(inner, out);
            }
        }
        Type::Fn {
            return_type,
            parameter_types,
            ..
        } => {
            self::collect_unresolved_type_hints(return_type, out);

            for parameter in parameter_types.iter() {
                self::collect_unresolved_type_hints(parameter, out);
            }
        }
        _ => (),
    }
}
