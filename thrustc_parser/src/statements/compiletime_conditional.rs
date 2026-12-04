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
use thrustc_ast::traits::AstBuiltinExtensions;
use thrustc_code_location::Span;
use thrustc_compile_time::BuiltinValue;
use thrustc_errors::{CompilationIssue, CompilationIssueCode};
use thrustc_token::{Token, traits::TokenExtensions};
use thrustc_token_type::TokenType;
use thrustc_typesystem::Type;

use crate::{ParserContext, expressions, statements, statements::code_block};

pub fn build_compiletime_conditional<'parser>(
    ctx: &mut ParserContext<'parser>,
) -> Result<Ast<'parser>, CompilationIssue> {
    let span: Span = ctx.peek().get_code_location();

    let first_condition: CompileTimeCondition<'parser> = self::evaluate_condition(ctx)?;

    let mut active: Option<Ast<'parser>> = None;

    match first_condition {
        CompileTimeCondition::Known(true) => active = Some(self::parse_branch(ctx)?),
        CompileTimeCondition::Known(false) => self::parse_discarded_branch(ctx)?,
        CompileTimeCondition::Deferred(condition) => {
            return self::parse_deferred_compiletime_conditional(ctx, *condition, span);
        }
    }

    loop {
        if ctx.check(TokenType::ElseAttribute) && ctx.check_to(TokenType::If, 1) {
            ctx.consume(
                TokenType::ElseAttribute,
                CompilationIssueCode::E0001,
                "Expected '@else'.".into(),
            )?;

            let condition: CompileTimeCondition<'parser> = self::evaluate_condition(ctx)?;

            match condition {
                CompileTimeCondition::Known(true) if active.is_none() => {
                    active = Some(self::parse_branch(ctx)?)
                }
                CompileTimeCondition::Known(_) => self::parse_discarded_branch(ctx)?,
                CompileTimeCondition::Deferred(condition) if active.is_none() => {
                    return self::parse_deferred_compiletime_conditional(ctx, *condition, span);
                }
                CompileTimeCondition::Deferred(_) => self::parse_discarded_branch(ctx)?,
            }

            continue;
        }

        if ctx.check(TokenType::ElseAttribute) {
            ctx.consume(
                TokenType::ElseAttribute,
                CompilationIssueCode::E0001,
                "Expected '@else'.".into(),
            )?;

            if active.is_none() {
                active = Some(self::parse_branch(ctx)?);
            } else {
                self::parse_discarded_branch(ctx)?;
            }

            break;
        }

        break;
    }

    match active {
        Some(ast) => Ok(ast),
        None => {
            ctx.add_error_report(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                "The '@if' compile-time conditional has no active branch.".into(),
                "Every '@if'/'@else if' condition was false and there is no '@else' branch. Make a condition true or add an '@else' branch.".into(),
                None,
                span,
            ));

            Ok(Ast::invalid_ast(span))
        }
    }
}

fn parse_deferred_compiletime_conditional<'parser>(
    ctx: &mut ParserContext<'parser>,
    condition: Ast<'parser>,
    span: Span,
) -> Result<Ast<'parser>, CompilationIssue> {
    let then_branch: Ast<'parser> = self::parse_branch(ctx)?;
    let mut else_if_branch: Vec<Ast<'parser>> = Vec::with_capacity(4);
    let mut else_branch: Option<std::boxed::Box<Ast<'parser>>> = None;

    loop {
        if ctx.check(TokenType::ElseAttribute) && ctx.check_to(TokenType::If, 1) {
            let else_span: Span = ctx.peek().get_code_location();

            ctx.consume(
                TokenType::ElseAttribute,
                CompilationIssueCode::E0001,
                "Expected '@else'.".into(),
            )?;

            let condition: Ast<'parser> = self::evaluate_condition(ctx)?.into_ast();
            let block: Ast<'parser> = self::parse_branch(ctx)?;

            else_if_branch.push(Ast::Elif {
                condition: std::boxed::Box::new(condition),
                block: std::boxed::Box::new(block),
                kind: Type::Void { span: else_span },
                span: else_span,
                id: thrustc_ast::NodeId::new(),
            });

            continue;
        }

        if ctx.check(TokenType::ElseAttribute) {
            let else_span: Span = ctx.peek().get_code_location();

            ctx.consume(
                TokenType::ElseAttribute,
                CompilationIssueCode::E0001,
                "Expected '@else'.".into(),
            )?;

            let block: Ast<'parser> = self::parse_branch(ctx)?;

            else_branch = Some(std::boxed::Box::new(Ast::Else {
                block: std::boxed::Box::new(block),
                kind: Type::Void { span: else_span },
                span: else_span,
                id: thrustc_ast::NodeId::new(),
            }));

            break;
        }

        break;
    }

    let compile_time_if: Ast<'_> = Ast::CompileTimeIf {
        condition: std::boxed::Box::new(condition),
        then_branch: std::boxed::Box::new(then_branch),
        else_if_branch,
        else_branch,
        kind: Type::Void { span },
        span,
        id: thrustc_ast::NodeId::new(),
    };

    Ok(compile_time_if)
}

pub fn evaluate_condition<'parser>(
    ctx: &mut ParserContext<'parser>,
) -> Result<CompileTimeCondition<'parser>, CompilationIssue> {
    let if_tk: &Token = ctx.advance()?;

    ctx.consume(
        TokenType::LParen,
        CompilationIssueCode::E0001,
        "Expected '('.".into(),
    )?;

    let expression: Ast = expressions::parse_expr(ctx)?;

    ctx.consume(
        TokenType::RParen,
        CompilationIssueCode::E0001,
        "Expected ')'.".into(),
    )?;

    match thrustc_compile_time::fold(&expression) {
        Some(BuiltinValue::Bool(condition)) => Ok(CompileTimeCondition::Known(condition)),
        _ if expression.contains_deferred_builtin() => Ok(CompileTimeCondition::Deferred(
            std::boxed::Box::new(expression),
        )),
        _ => Err(CompilationIssue::Error(
            CompilationIssueCode::E0019,
            "The compile-time condition must be a constant boolean.".into(),
            "You should use a constant expression, like @if(isLinux()) or @if(1 + 1 == 2).".into(),
            None,
            if_tk.get_code_location(),
        )),
    }
}

fn skip_branch_tokens<'parser>(ctx: &mut ParserContext<'parser>) -> Result<(), CompilationIssue> {
    let mut depth: usize = 0;

    loop {
        if ctx.is_eof() {
            break;
        }

        let token: TokenType = ctx.peek().get_type();

        match token {
            TokenType::LBrace => {
                depth = depth.saturating_add(1);
                ctx.only_advance()?;
            }
            TokenType::RBrace => {
                if depth == 0 {
                    break;
                }

                depth = depth.saturating_sub(1);
                ctx.only_advance()?;

                if depth == 0 {
                    if ctx.check(TokenType::Else) {
                        ctx.only_advance()?;
                        continue;
                    }

                    break;
                }
            }
            TokenType::SemiColon if depth == 0 => {
                ctx.only_advance()?;

                if ctx.check(TokenType::Else) {
                    ctx.only_advance()?;
                    continue;
                }

                break;
            }
            _ => {
                ctx.only_advance()?;
            }
        }
    }

    Ok(())
}

fn skip_condition_expression<'parser>(
    ctx: &mut ParserContext<'parser>,
) -> Result<(), CompilationIssue> {
    ctx.only_advance()?;
    ctx.consume(
        TokenType::LParen,
        CompilationIssueCode::E0001,
        "Expected '('.".into(),
    )?;

    let mut depth: usize = 1;

    while depth > 0 {
        if ctx.is_eof() {
            break;
        }

        match ctx.peek().get_type() {
            TokenType::LParen => depth = depth.saturating_add(1),
            TokenType::RParen => depth = depth.saturating_sub(1),
            _ => (),
        }

        ctx.only_advance()?;
    }

    Ok(())
}

fn skip_conditional_branch<'parser>(
    ctx: &mut ParserContext<'parser>,
) -> Result<(), CompilationIssue> {
    self::skip_condition_expression(ctx)?;
    self::skip_branch_tokens(ctx)?;

    loop {
        if ctx.check(TokenType::ElseAttribute) && ctx.check_to(TokenType::If, 1) {
            ctx.only_advance()?;
            self::skip_condition_expression(ctx)?;
            self::skip_branch_tokens(ctx)?;

            continue;
        }

        if ctx.check(TokenType::ElseAttribute) {
            ctx.only_advance()?;
            self::skip_branch_tokens(ctx)?;
        }

        break;
    }

    Ok(())
}

fn parse_branch<'parser>(
    ctx: &mut ParserContext<'parser>,
) -> Result<Ast<'parser>, CompilationIssue> {
    if ctx.check(TokenType::LBrace) {
        code_block::parse_code_block_stmt(ctx)
    } else {
        statements::parse(ctx)
    }
}

fn parse_discarded_branch<'parser>(
    ctx: &mut ParserContext<'parser>,
) -> Result<(), CompilationIssue> {
    if ctx.check(TokenType::IfAttribute) {
        return self::skip_conditional_branch(ctx);
    }

    self::skip_branch_tokens(ctx)
}

#[derive(Debug)]
pub enum CompileTimeCondition<'parser> {
    Known(bool),
    Deferred(Box<Ast<'parser>>),
}

impl<'parser> CompileTimeCondition<'parser> {
    fn into_ast(self) -> Ast<'parser> {
        match self {
            Self::Known(value) => Ast::new_boolean(
                Type::Bool {
                    span: Span::nothing(),
                },
                value as u64,
                Span::nothing(),
            ),
            Self::Deferred(ast) => *ast,
        }
    }
}
