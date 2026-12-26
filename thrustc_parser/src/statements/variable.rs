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

use thrustc_ast::{Ast, NodeId, ast_metadata::LocalMetadata, traits::AstGetType};
use thrustc_ast_modificators::{Modificators, traits::ModificatorsExtensions};
use thrustc_atomic_ordering::ThrustAtomicOrdering;
use thrustc_attributes::traits::ThrustAttributesExtensions;
use thrustc_attributes::{ThrustAttribute, ThrustAttributeComparator, ThrustAttributes};
use thrustc_code_location::Span;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_options::CompilerOptions;
use thrustc_parser_context::{Position, traits::TypeContextExtensions};
use thrustc_token::{Token, traits::TokenExtensions};
use thrustc_token_type::TokenType;
use thrustc_typesystem::{Type, traits::InfererTypeExtensions};

use crate::{ParserContext, attributes, expressions, modificators, typegeneration};

pub fn build_variable_stmt<'parser>(
    ctx: &mut ParserContext<'parser>,
) -> Result<Ast<'parser>, CompilationIssue> {
    ctx.consume(
        TokenType::Var,
        CompilationIssueCode::E0001,
        "Expected 'var' keyword.".into(),
    )?;

    let modificators: Modificators =
        modificators::build_statement_modificator(ctx, &[TokenType::Identifier])?;
    let is_volatile: bool = modificators.has_volatile_modificator();
    let atomic_ord: Option<ThrustAtomicOrdering> = modificators.get_atomic_ordering_modificator();

    let local_tk: &Token = ctx.consume(
        TokenType::Identifier,
        CompilationIssueCode::E0001,
        "Expected identifier.".into(),
    )?;

    let name: &str = local_tk.get_lexeme();
    let ascii_name: &str = local_tk.get_ascii_lexeme();
    let span: Span = local_tk.get_code_location();

    let mut attributes: ThrustAttributes =
        attributes::build_compiler_attributes(ctx, &[TokenType::Colon])?;

    ctx.consume(
        TokenType::Colon,
        CompilationIssueCode::E0001,
        "Expected ':'.".into(),
    )?;

    let mut assume_local_value_type: bool = false;

    let mut local_type: Type = if ctx.check(TokenType::Eq) {
        assume_local_value_type = true;
        Type::Void { span }
    } else {
        typegeneration::build_type(ctx, false)?
    };

    if ctx.match_token(TokenType::SemiColon)? {
        let metadata: LocalMetadata = LocalMetadata::new(true, true, is_volatile, atomic_ord);

        if !ctx.is_main_scope() {
            self::exist_or_add_deallocator_function_for_type(ctx, &attributes, &local_type, span)?;

            ctx.get_mut_symbols().new_local(
                name.to_string(),
                (local_type.clone(), metadata, span),
                span,
            )?;

            let local: Ast = Ast::Var {
                name,
                ascii_name,
                kind: local_type,
                value: None,
                attributes,
                modificators,
                metadata,
                span,
                id: NodeId::new(),
            };

            Ok(local)
        } else {
            Ok(Ast::invalid_ast(span))
        }
    } else {
        let trailing_attributes: ThrustAttributes =
            attributes::build_compiler_attributes(ctx, &[TokenType::SemiColon, TokenType::Eq])?;

        for attribute in trailing_attributes {
            attributes.push(attribute);
        }

        let metadata: LocalMetadata = LocalMetadata::new(false, true, is_volatile, atomic_ord);

        ctx.consume(
            TokenType::Eq,
            CompilationIssueCode::E0001,
            String::from("Expected '='."),
        )?;

        if !assume_local_value_type {
            ctx.get_mut_type_context()
                .add_infered_type(local_type.clone());
        }

        ctx.get_mut_control_context()
            .set_position(Position::Variable);

        let value: Ast = expressions::parse_expression(ctx)?;
        let value_type: &Type = value.get_value_type()?;

        if assume_local_value_type {
            local_type = value_type.clone();
        }

        if !assume_local_value_type {
            ctx.get_mut_type_context().pop_infered_type();
        }

        ctx.get_mut_control_context().reset_position();

        if let Some(infered_inner_type) = local_type.pass_inner_type_from_type(value_type) {
            local_type = infered_inner_type;
        }

        if !ctx.is_main_scope() {
            self::exist_or_add_deallocator_function_for_type(ctx, &attributes, &local_type, span)?;

            ctx.get_mut_symbols().new_local(
                name.to_string(),
                (local_type.clone(), metadata, span),
                span,
            )?;

            let local: Ast = Ast::Var {
                name,
                ascii_name,
                kind: local_type,
                value: Some(value.into()),
                attributes,
                modificators,
                metadata,
                span,
                id: NodeId::new(),
            };

            Ok(local)
        } else {
            Ok(Ast::invalid_ast(span))
        }
    }
}

fn exist_or_add_deallocator_function_for_type<'parser>(
    ctx: &mut ParserContext<'parser>,
    attributes: &ThrustAttributes,
    kind: &Type,
    _span: Span,
) -> Result<(), CompilationIssue> {
    let Some(ThrustAttribute::Dealloc(deallocator, attr_span)) =
        attributes.get_attr(ThrustAttributeComparator::Dealloc)
    else {
        return Ok(());
    };

    if deallocator.is_some() {
        return Ok(());
    }

    let options: &CompilerOptions = ctx.get_options();

    let _ = thrustc_import::attributes::search_and_build_deallocator_for_type(
        &mut ctx.import_context(),
        kind,
        attr_span,
        options,
    )?;

    Ok(())
}
