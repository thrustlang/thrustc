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

use thrustc_ast::{
    Ast, NodeId, ast_logic_data::StructureData, traits::AstStructFieldsDataExtensions,
};
use thrustc_attributes::traits::ThrustAttributesExtensions;
use thrustc_attributes::{ThrustAttribute, ThrustAttributeComparator, ThrustAttributes};
use thrustc_code_location::Span;
use thrustc_entities::parser_entities::Struct;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_token::{Token, traits::TokenExtensions};
use thrustc_token_type::TokenType;
use thrustc_typesystem::{
    Type, type_metadata::StructTypeMetadata, type_metadata::StructTypeOrigin,
    type_modificators::StructureTypeModificator,
};

use thrustc_ast::traits::AstStructureDataExtensions;
use thrustc_parser_table::GenericStruct;

use crate::toplevel::r#derive::deallocator;
use crate::{ParserContext, attributes, modificators, typegeneration};

pub fn build_structure<'parser>(
    ctx: &mut ParserContext<'parser>,
    parse_forward: bool,
) -> Result<Ast<'parser>, CompilationIssue> {
    ctx.consume(
        TokenType::Struct,
        CompilationIssueCode::E0001,
        "Expected 'struct' keyword.".into(),
    )?;

    let name_tk: &Token = ctx.consume(
        TokenType::Identifier,
        CompilationIssueCode::E0001,
        "Expected identifier.".into(),
    )?;

    let name: &str = name_tk.get_lexeme();
    let span: Span = name_tk.get_code_location();

    let has_generics: bool = ctx.check(TokenType::LBracket);

    if has_generics {
        ctx.get_mut_symbols().begin_generic_scope();
    }

    let type_params: Vec<String> =
        thrustc_generics_monomorphization::generics::parse_type_parameters(
            &mut ctx.generics_context(),
        )?;

    let attributes: ThrustAttributes =
        attributes::build_compiler_attributes(ctx, &[TokenType::LBrace])?;
    let modificator: StructureTypeModificator =
        modificators::build_structure_modificator(&attributes);

    ctx.consume(
        TokenType::LBrace,
        CompilationIssueCode::E0001,
        "Expected '{'.".into(),
    )?;

    let source_path: String = ctx.get_file().get_path().to_string_lossy().into_owned();
    let origin: StructTypeOrigin = StructTypeOrigin::from_source_path(&source_path);

    let is_unsafe: bool = attributes.has_unsafe_attribute();

    let metadata: StructTypeMetadata = StructTypeMetadata::new(modificator, origin, is_unsafe);

    let mut data: StructureData = StructureData::new(name.to_string(), metadata.clone(), span);
    let mut field_position: u32 = 0;

    loop {
        if ctx.check(TokenType::RBrace) {
            break;
        }

        if ctx.check(TokenType::Identifier) {
            let field_tk: &Token = ctx.consume(
                TokenType::Identifier,
                CompilationIssueCode::E0001,
                "Expected identifier.".into(),
            )?;

            let field_name: &str = field_tk.get_lexeme();
            let field_span: Span = field_tk.get_code_location();

            ctx.consume(
                TokenType::Colon,
                CompilationIssueCode::E0001,
                "Expected ':'.".into(),
            )?;

            let field_type: Type = typegeneration::build_type(ctx, false)?;

            data.1.push((
                field_name.to_string(),
                field_type,
                field_position,
                field_span,
            ));

            field_position = field_position.saturating_add(1);

            if ctx.check(TokenType::RBrace) {
                break;
            } else if ctx.match_token(TokenType::Comma)? {
                if ctx.check(TokenType::RBrace) {
                    break;
                }
            } else if ctx.check_to(TokenType::Identifier, 0) {
                ctx.consume(
                    TokenType::Comma,
                    CompilationIssueCode::E0001,
                    "Expected ','.".into(),
                )?;
            } else {
                ctx.consume(
                    TokenType::Identifier,
                    CompilationIssueCode::E0001,
                    "Expected identifier.".into(),
                )?;
            }
        } else {
            ctx.consume(
                TokenType::Identifier,
                CompilationIssueCode::E0001,
                "Expected identifier.".into(),
            )?;
        }
    }

    ctx.consume(
        TokenType::RBrace,
        CompilationIssueCode::E0001,
        "Expected '}'.".into(),
    )?;

    if has_generics {
        ctx.get_mut_symbols().end_generic_scope();
    }

    let is_generic: bool = !type_params.is_empty();

    if parse_forward {
        if is_generic {
            ctx.get_mut_symbols().new_generic_struct(
                name.to_string(),
                GenericStruct::new(
                    type_params,
                    data.1
                        .iter()
                        .map(|(field_name, ..)| field_name.clone())
                        .collect(),
                    data.1.iter().map(|(_, ty, ..)| ty.clone()).collect(),
                    metadata,
                    span,
                ),
            );
        } else {
            let struct_: Struct = (name.to_string(), data.1, attributes, metadata, span);

            ctx.get_mut_symbols()
                .new_global_struct(name.to_string(), struct_)?;
        }

        Ok(Ast::new_nullptr(span))
    } else {
        if is_generic {
            ctx.get_mut_symbols().new_generic_struct(
                name.to_string(),
                GenericStruct::new(
                    type_params.clone(),
                    data.1
                        .iter()
                        .map(|(field_name, ..)| field_name.clone())
                        .collect(),
                    data.1.iter().map(|(_, ty, ..)| ty.clone()).collect(),
                    metadata,
                    span,
                ),
            );
        }

        let structure_type: Type = data.get_struct_type();

        if let Some(ThrustAttribute::RuntimeDealloc(module_access, attribute_span)) =
            attributes.get_attr(ThrustAttributeComparator::RuntimeDealloc)
        {
            let derived: Ast<'parser> = deallocator::build_function_deallocator(
                ctx,
                name,
                &type_params,
                &structure_type,
                &data.1,
                &module_access,
                attribute_span,
            )?;

            ctx.add_ast_node(derived);
        }

        let struct_: Ast<'_> = Ast::Struct {
            name: name.to_string(),
            data,
            kind: structure_type,
            attributes,
            span,
            id: NodeId::new(),
        };

        Ok(struct_)
    }
}
