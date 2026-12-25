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

use thrustc_ast::{Ast, NodeId};
use thrustc_attributes::{ThrustAttributes, traits::ThrustAttributesExtensions};
use thrustc_code_location::Span;
use thrustc_entities::parser_entities::AssemblerFunctionParametersTypes;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_token::{Token, traits::TokenExtensions};
use thrustc_token_type::TokenType;
use thrustc_typesystem::{Type, traits::TypeCodeLocation};

use crate::{ParserContext, attributes, typegeneration};

#[derive(Debug)]
enum AssemblerBodyNode {
    Assembler(String),
    Label { name: String, span: Span },
    Goto { name: String, span: Span },
}

pub fn build_assembler_function<'parser>(
    ctx: &mut ParserContext<'parser>,
    parse_forward: bool,
) -> Result<Ast<'parser>, CompilationIssue> {
    ctx.consume(
        TokenType::Asm,
        CompilationIssueCode::E0001,
        "Expected 'asm' keyword.".into(),
    )?;

    ctx.consume(
        TokenType::Fn,
        CompilationIssueCode::E0001,
        "Expected 'fn' keyword.".into(),
    )?;

    let asm_function_name_tk: &Token = ctx.consume(
        TokenType::Identifier,
        CompilationIssueCode::E0001,
        "Expected identifier.".into(),
    )?;

    ctx.consume(
        TokenType::LParen,
        CompilationIssueCode::E0001,
        "Expected '('.".into(),
    )?;

    let asm_function_name: &str = asm_function_name_tk.get_lexeme();
    let asm_function_ascii_name: &str = asm_function_name_tk.get_ascii_lexeme();

    let span: Span = asm_function_name_tk.get_code_location();

    let mut parameters: Vec<Ast> = Vec::with_capacity(u8::MAX as usize);
    let mut parameters_types: Vec<Type> = Vec::with_capacity(u8::MAX as usize);

    let mut parameter_position: u32 = 0;

    loop {
        if ctx.check(TokenType::RParen) {
            break;
        }

        let parameter_type: Type = typegeneration::build_type(ctx, false)?;
        let parameter_span: Span = parameter_type.get_code_location();

        parameters_types.push(parameter_type.clone());

        parameters.push(Ast::AssemblerFunctionParameter {
            name: "",
            kind: parameter_type,
            position: parameter_position,
            span: parameter_span,
            id: NodeId::new(),
        });

        parameter_position = parameter_position.saturating_add(1);

        if ctx.check(TokenType::RParen) {
            break;
        } else {
            ctx.consume(
                TokenType::Comma,
                CompilationIssueCode::E0001,
                "Expected ','.".into(),
            )?;
        }
    }

    ctx.consume(
        TokenType::RParen,
        CompilationIssueCode::E0001,
        "Expected ')'.".into(),
    )?;

    let return_type: Type = typegeneration::build_type(ctx, false)?;

    let attributes: ThrustAttributes =
        attributes::build_compiler_attributes(ctx, &[TokenType::Assembler, TokenType::LBrace])?;
    let is_public: bool = attributes.has_public_attribute();

    let raw_assembler: String = if ctx.check(TokenType::LBrace) {
        let _ = ctx.consume(
            TokenType::LBrace,
            CompilationIssueCode::E0001,
            "Expected '{'.".into(),
        )?;

        let mut body_items: Vec<AssemblerBodyNode> = Vec::new();

        loop {
            if ctx.check(TokenType::RBrace) {
                let _ = ctx.consume(
                    TokenType::RBrace,
                    CompilationIssueCode::E0001,
                    "Expected '}'.".into(),
                )?;

                break;
            }

            if ctx.is_eof() {
                return Err(CompilationIssue::Error(
                    CompilationIssueCode::E0002,
                    "EOF has been reached.".into(),
                    "Close the assembler function body with '}'.".into(),
                    None,
                    ctx.previous().get_code_location(),
                ));
            }

            if ctx.match_token(TokenType::SemiColon)? {
                continue;
            }

            if ctx.check(TokenType::Assembler) {
                let assembler_tk: &Token = ctx.consume(
                    TokenType::Assembler,
                    CompilationIssueCode::E0001,
                    "Expected a '#asm{' block.".into(),
                )?;

                body_items.push(AssemblerBodyNode::Assembler(
                    assembler_tk.get_lexeme().to_string(),
                ));

                let _ = ctx.match_token(TokenType::SemiColon)?;

                continue;
            }

            if ctx.check(TokenType::Goto) {
                let _ = ctx.consume(
                    TokenType::Goto,
                    CompilationIssueCode::E0001,
                    "Expected 'goto'.".into(),
                )?;

                let label_tk: &Token = ctx.consume(
                    TokenType::Identifier,
                    CompilationIssueCode::E0001,
                    "Expected a label name after 'goto'.".into(),
                )?;

                let label_name: String = label_tk.get_lexeme().to_string();
                let label_span: Span = label_tk.get_code_location();

                ctx.consume(
                    TokenType::SemiColon,
                    CompilationIssueCode::E0001,
                    "Expected ';' after the goto label.".into(),
                )?;

                body_items.push(AssemblerBodyNode::Goto {
                    name: label_name,
                    span: label_span,
                });

                continue;
            }

            if ctx.check(TokenType::Identifier) && ctx.check_to(TokenType::Colon, 1) {
                let label_tk: &Token = ctx.consume(
                    TokenType::Identifier,
                    CompilationIssueCode::E0001,
                    "Expected a label name.".into(),
                )?;

                let label_name: String = label_tk.get_lexeme().to_string();
                let label_span: Span = label_tk.get_code_location();

                ctx.consume(
                    TokenType::Colon,
                    CompilationIssueCode::E0001,
                    "Expected ':' after the label name.".into(),
                )?;

                body_items.push(AssemblerBodyNode::Label {
                    name: label_name,
                    span: label_span,
                });

                continue;
            }

            let span: Span = ctx.peek().get_code_location();

            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                "Expected an assembler block, label or goto.".into(),
                "Use '#asm{...}', 'label:' or 'goto label;' inside the assembler function body.".into(),
                None,
                span,
            ));
        }

        let mut labels: Vec<String> = Vec::new();

        for item in body_items.iter() {
            if let AssemblerBodyNode::Label { name, span } = item {
                if labels.contains(name) {
                    return Err(CompilationIssue::Error(
                        CompilationIssueCode::E0071,
                        format!(
                            "Label '{}' is declared more than once in this assembler function.",
                            name
                        ),
                        "Rename one of the labels.".into(),
                        None,
                        *span,
                    ));
                }

                labels.push(name.clone());
            }
        }

        for item in body_items.iter() {
            if let AssemblerBodyNode::Goto { name, span } = item {
                if !labels.contains(name) {
                    return Err(CompilationIssue::Error(
                        CompilationIssueCode::E0072,
                        format!("Unknown assembler label '{}'.", name),
                        "Declare the label in this assembler function or fix its name.".into(),
                        None,
                        *span,
                    ));
                }
            }
        }

        let mut rendered_lines: Vec<String> = Vec::new();

        for item in body_items.iter() {
            match item {
                AssemblerBodyNode::Assembler(text) => {
                    for line in text.lines() {
                        rendered_lines.push(line.to_string());
                    }
                }
                AssemblerBodyNode::Label { name, .. } => {
                    rendered_lines.push(format!(".L__thrust_asm_{}_${{:uid}}:", name));
                }
                AssemblerBodyNode::Goto { name, .. } => {
                    rendered_lines.push(format!("jmp .L__thrust_asm_{}_${{:uid}}", name));
                }
            }
        }

        rendered_lines.join("\n")
    } else {
        let assembler_tk: &Token = ctx.consume(
            TokenType::Assembler,
            CompilationIssueCode::E0001,
            "Expected a '#asm{' block.".into(),
        )?;

        assembler_tk.get_lexeme().to_string()
    };

    let mut assembler_lines: Vec<&str> = raw_assembler.lines().collect();

    while let Some(last) = assembler_lines.last() {
        let instruction: &str = last.trim();

        if instruction.is_empty() {
            assembler_lines.pop();

            continue;
        }

        if instruction.eq_ignore_ascii_case("ret") || instruction.eq_ignore_ascii_case("retq") {
            assembler_lines.pop();
        }

        break;
    }

    let assembler: String = assembler_lines.join("\n");

    let _ = ctx.match_token(TokenType::SemiColon)?;

    if parse_forward {
        let parameters_types_repr: AssemblerFunctionParametersTypes =
            AssemblerFunctionParametersTypes(parameters_types);

        ctx.get_mut_symbols().new_asm_function(
            asm_function_name.to_string(),
            (return_type, parameters_types_repr, is_public),
        )?;

        Ok(Ast::new_nullptr(span))
    } else {
        Ok(Ast::AssemblerFunction {
            name: asm_function_name,
            ascii_name: asm_function_ascii_name,
            parameters,
            parameters_types,
            assembler,
            return_type,
            attributes,
            span,
            id: NodeId::new(),
        })
    }
}
