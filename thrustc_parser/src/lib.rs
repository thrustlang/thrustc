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

use thrustc_ast::{Ast, traits::AstStandardExtensions};
use thrustc_builtins::BuiltinRegistry;
use thrustc_c_transpiler_macro_api::types::MacroExpansion;
use thrustc_code_location::Span;
use thrustc_diagnostician::Diagnostician;
use thrustc_directive::FileOptions;
use thrustc_entities::parser_entities::{AssemblerFunctions, Functions};
use thrustc_errors::{CompilationIssue, CompilationIssueCode, CompilationPosition};
use thrustc_lexer::Lexer;
use thrustc_logging::LoggingType;
use thrustc_options::{CompilationUnit, CompilerOptions};
use thrustc_parser_context::{ControlContext, TypeContext};
use thrustc_parser_table::SymbolTable;
use thrustc_preprocessor::module::Module;

use thrustc_generics_monomorphization::context::GenericsContext;
use thrustc_import::context::ImportContext;
use thrustc_token::{Token, traits::TokenExtensions};
use thrustc_token_type::TokenType;
use thrustc_typesystem::Type;

mod abort;
mod attributes;
mod builtins;
mod expressions;
mod macro_imports;
mod macro_scope;
mod modificators;
mod reinterpret;
mod statements;
mod synchronize;
mod toplevel;
mod typegeneration;

pub struct ParserContext<'parser> {
    tokens: &'parser [Token],
    ast: Vec<Ast<'parser>>,
    modules: &'parser [Module],

    errors: Vec<CompilationIssue>,
    bugs: Vec<CompilationIssue>,
    warnings: Vec<CompilationIssue>,

    control_context: ControlContext,
    type_context: TypeContext,

    options: &'parser CompilerOptions,
    file_options: &'parser FileOptions<'parser, 'parser>,
    file: &'parser CompilationUnit,
    builtins: &'parser mut BuiltinRegistry,

    current_function_name: Option<&'parser str>,

    has_deferred_builtins: bool,
    has_local_deallocator_builtins: bool,
    has_local_copy_constructor_builtins: bool,

    diagnostician: Diagnostician,
    table: SymbolTable<'parser>,

    position: usize,
    scope: usize,
    macro_expansion_depth: usize,
    macro_scopes: Vec<crate::macro_scope::MacroScope<'parser>>,
}

#[derive(Debug)]
pub struct Parser<'parser> {
    tokens: &'parser [Token],
    file: &'parser CompilationUnit,
}

impl<'parser> Parser<'parser> {
    #[inline]
    pub fn parse(
        tokens: &'parser [Token],
        modules: &'parser [Module],
        file: &'parser CompilationUnit,
        options: &'parser CompilerOptions,
        file_options: &'parser FileOptions<'parser, 'parser>,
        builtins: &'parser mut BuiltinRegistry,
    ) -> (ParserContext<'parser>, bool) {
        Self { tokens, file }.start_parsing_nodes(modules, options, file_options, builtins, true)
    }

    #[inline]
    pub fn parse_for_lsp(
        tokens: &'parser [Token],
        modules: &'parser [Module],
        file: &'parser CompilationUnit,
        options: &'parser CompilerOptions,
        file_options: &'parser FileOptions<'parser, 'parser>,
        builtins: &'parser mut BuiltinRegistry,
    ) -> (ParserContext<'parser>, bool) {
        Self { tokens, file }.start_parsing_nodes(modules, options, file_options, builtins, false)
    }
}

impl<'parser> Parser<'parser> {
    fn start_parsing_nodes(
        &mut self,
        modules: &'parser [Module],
        options: &'parser CompilerOptions,
        file_options: &'parser FileOptions<'parser, 'parser>,
        builtins: &'parser mut BuiltinRegistry,
        verify: bool,
    ) -> (ParserContext<'parser>, bool) {
        let mut ctx: ParserContext = ParserContext::new(
            self.tokens,
            modules,
            self.file,
            options,
            file_options,
            builtins,
        );

        toplevel::parse_forward(&mut ctx);

        // Clear forward-pass errors: it pre-registers symbols and re-reports ordering artifacts on the real pass below.
        ctx.errors.clear();

        while !ctx.is_eof() {
            let top_node: Result<Ast<'_>, CompilationIssue> = toplevel::parse(&mut ctx);

            if let Ok(ast) = top_node {
                if !ast.is_invalid_ast_node() {
                    ctx.add_ast_node(ast);
                }
                continue;
            }

            if let Err(error) = top_node {
                if error.is_bug() {
                    ctx.add_bug_report(error);
                } else {
                    ctx.add_error_report(error);
                }

                ctx.synchronize();
                continue;
            }
        }

        let force_deferred_builtins: bool = ctx.has_deferred_builtins();
        let needs_deallocator_metadata: bool = ctx.has_local_deallocator_builtins();
        let needs_copy_constructor_metadata: bool = ctx.has_local_copy_constructor_builtins();

        thrustc_generics_monomorphization::generics::resolve_generics(
            &mut ctx.generics_context(),
            force_deferred_builtins,
            needs_deallocator_metadata,
            needs_copy_constructor_metadata,
        );

        ctx.reset_deferred_builtins();
        ctx.reset_local_deallocator_builtins();
        ctx.reset_local_copy_constructor_builtins();

        let throwed_errors: bool = if verify {
            ctx.verify()
        } else {
            ctx.has_reports()
        };

        (ctx, throwed_errors)
    }
}

impl<'parser> ParserContext<'parser> {
    pub fn new(
        tokens: &'parser [Token],
        modules: &'parser [Module],
        file: &'parser CompilationUnit,
        options: &'parser CompilerOptions,
        file_options: &'parser FileOptions<'parser, 'parser>,
        builtins: &'parser mut BuiltinRegistry,
    ) -> Self {
        let functions: Functions = Functions::with_capacity(u8::MAX as usize);
        let asm_functions: AssemblerFunctions = AssemblerFunctions::with_capacity(u8::MAX as usize);

        let control_context: ControlContext = ControlContext::new();

        let table: SymbolTable =
            SymbolTable::with_functions(functions, asm_functions, options, file);

        let type_context: TypeContext = TypeContext::new();

        Self {
            tokens,
            ast: Vec::with_capacity(u8::MAX as usize),
            modules,

            errors: Vec::with_capacity(u8::MAX as usize),
            bugs: Vec::new(),
            warnings: Vec::new(),

            control_context,
            type_context,

            options,
            file_options,
            file,
            builtins,

            current_function_name: None,

            has_deferred_builtins: false,
            has_local_deallocator_builtins: false,
            has_local_copy_constructor_builtins: false,

            diagnostician: Diagnostician::new(file, options),
            table,

            position: 0,
            scope: 0,
            macro_expansion_depth: 0,
            macro_scopes: Vec::new(),
        }
    }
}

impl<'parser> ParserContext<'parser> {
    pub fn parse_expanded_macro_expression(
        &mut self,
        expansion: &MacroExpansion,
        module: &'parser Module,
        access: &[String],
        span: Span,
    ) -> Result<Ast<'parser>, CompilationIssue> {
        let source: &str = expansion.get_source();
        if self.macro_expansion_depth >= 64 {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many nested C macro expansions.".into(),
                "You should simplify the macro expansion chain.".into(),
                None,
                span,
            ));
        }

        let unit: CompilationUnit = CompilationUnit::new(
            self.file.get_name().to_string(),
            self.file.get_path().to_path_buf(),
            source.to_string(),
            self.file.get_base_name(),
        );

        let tokens: Vec<Token> =
            Lexer::lex_for_preprocessor(&unit, self.options).map_err(|_| {
                CompilationIssue::Error(
                    CompilationIssueCode::E0001,
                    "Could not expand the C macro expression.".into(),
                    "The C macro expansion failed.".into(),
                    None,
                    span,
                )
            })?;

        let expanded: &'static [Token] = Box::leak(tokens.into_boxed_slice());

        let original_tokens: &'parser [Token] = self.tokens;
        let original_position: usize = self.position;

        self.macro_expansion_depth = self.macro_expansion_depth.saturating_add(1);
        self.macro_scopes.push(crate::macro_scope::MacroScope::new(
            module,
            access.to_vec(),
            expansion.get_argument_ranges().to_vec(),
        ));
        self.tokens = expanded;
        self.position = 0;

        let parsed: Result<Ast<'parser>, CompilationIssue> = crate::expressions::parse_expr(self);

        let has_trailing_tokens: bool = !self.is_eof();

        self.tokens = original_tokens;
        self.position = original_position;
        self.macro_expansion_depth = self.macro_expansion_depth.saturating_sub(1);
        self.macro_scopes.pop();

        if has_trailing_tokens {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                "Unexpected tokens after the C macro expansion.".into(),
                "The macro produced more than one expression.".into(),
                None,
                span,
            ));
        }

        parsed
    }
}

impl<'parser> ParserContext<'parser> {
    pub fn parse_expanded_macro_block(
        &mut self,
        expansion: &MacroExpansion,
        module: &'parser Module,
        access: &[String],
        span: Span,
    ) -> Result<Ast<'parser>, CompilationIssue> {
        let source: &str = expansion.get_source();
        if self.macro_expansion_depth >= 64 {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many nested C macro expansions.".into(),
                "You should simplify the macro expansion chain.".into(),
                None,
                span,
            ));
        }

        let unit: CompilationUnit = CompilationUnit::new(
            self.file.get_name().to_string(),
            self.file.get_path().to_path_buf(),
            source.to_string(),
            self.file.get_base_name(),
        );

        let tokens: Vec<Token> =
            Lexer::lex_for_preprocessor(&unit, self.options).map_err(|_| {
                CompilationIssue::Error(
                    CompilationIssueCode::E0001,
                    "Could not expand the C macro statement.".into(),
                    "The C macro expansion failed.".into(),
                    None,
                    span,
                )
            })?;

        let expanded: &'parser [Token] = Box::leak(tokens.into_boxed_slice());

        let original_tokens: &'parser [Token] = self.tokens;
        let original_position: usize = self.position;

        self.macro_expansion_depth = self.macro_expansion_depth.saturating_add(1);
        self.macro_scopes.push(crate::macro_scope::MacroScope::new(
            module,
            access.to_vec(),
            expansion.get_argument_ranges().to_vec(),
        ));
        self.tokens = expanded;
        self.position = 0;

        let parsed: Result<Ast<'parser>, CompilationIssue> =
            crate::statements::code_block::parse_code_block_stmt(self);

        let has_trailing_tokens: bool = !self.is_eof();

        self.tokens = original_tokens;
        self.position = original_position;
        self.macro_expansion_depth = self.macro_expansion_depth.saturating_sub(1);
        self.macro_scopes.pop();

        if has_trailing_tokens {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                "Unexpected tokens after the C macro statement expansion.".into(),
                "The macro produced more than one code block.".into(),
                None,
                span,
            ));
        }

        parsed
    }
}

impl<'parser> ParserContext<'parser> {
    pub fn parse_expanded_macro_type(
        &mut self,
        expansion: &MacroExpansion,
        module: &'parser Module,
        access: &[String],
        span: Span,
    ) -> Result<Type, CompilationIssue> {
        let source: &str = expansion.get_source();
        if self.macro_expansion_depth >= 64 {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many nested C macro expansions.".into(),
                "You should simplify the macro expansion chain.".into(),
                None,
                span,
            ));
        }

        let unit: CompilationUnit = CompilationUnit::new(
            self.file.get_name().to_string(),
            self.file.get_path().to_path_buf(),
            source.to_string(),
            self.file.get_base_name(),
        );

        let tokens: Vec<Token> =
            Lexer::lex_for_preprocessor(&unit, self.options).map_err(|_| {
                CompilationIssue::Error(
                    CompilationIssueCode::E0001,
                    "Could not expand the C macro type.".into(),
                    "The C macro expansion failed.".into(),
                    None,
                    span,
                )
            })?;

        let expanded: &'static [Token] = Box::leak(tokens.into_boxed_slice());

        let original_tokens: &'parser [Token] = self.tokens;
        let original_position: usize = self.position;

        self.macro_expansion_depth = self.macro_expansion_depth.saturating_add(1);
        self.macro_scopes.push(crate::macro_scope::MacroScope::new(
            module,
            access.to_vec(),
            expansion.get_argument_ranges().to_vec(),
        ));
        self.tokens = expanded;
        self.position = 0;

        let parsed: Result<Type, CompilationIssue> = crate::typegeneration::build_type(self, false);

        let has_trailing_tokens: bool = !self.is_eof();

        self.tokens = original_tokens;
        self.position = original_position;
        self.macro_expansion_depth = self.macro_expansion_depth.saturating_sub(1);
        self.macro_scopes.pop();

        if has_trailing_tokens {
            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0001,
                "Unexpected tokens after the C macro type expansion.".into(),
                "The macro produced more than one type.".into(),
                None,
                span,
            ));
        }

        parsed
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    pub fn get_modules(&self) -> &'parser [Module] {
        self.modules
    }

    #[inline]
    pub fn get_macro_scope(&self) -> Option<&crate::macro_scope::MacroScope<'parser>> {
        self.macro_scopes.last()
    }

    #[inline]
    pub fn is_macro_argument_token(&self, span: Span) -> bool {
        self.macro_scopes
            .last()
            .is_some_and(|scope| scope.is_argument_token(span))
    }

    pub(crate) fn get_mut_ast(&mut self) -> &mut Vec<Ast<'parser>> {
        &mut self.ast
    }
}

impl<'parser> ParserContext<'parser> {
    pub fn verify(&mut self) -> bool {
        if !self.bugs.is_empty() {
            for bug in self.bugs.iter() {
                self.diagnostician
                    .dispatch_diagnostic(bug, LoggingType::Bug);
            }

            return true;
        }

        if !self.warnings.is_empty() {
            let warnings_to_disable =
                thrustc_directive::combine_warnings_to_disable(self.file_options);

            thrustc_errors::filter_warnings(&warnings_to_disable, &mut self.warnings);

            for warning in self.warnings.iter() {
                self.diagnostician
                    .dispatch_diagnostic(warning, LoggingType::Warning);
            }
        }

        if !self.errors.is_empty() {
            for error in self.errors.iter() {
                self.diagnostician
                    .dispatch_diagnostic(error, LoggingType::Error);
            }

            return true;
        }

        false
    }

    #[inline]
    pub fn has_reports(&self) -> bool {
        !self.errors.is_empty() || !self.bugs.is_empty()
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    #[must_use]
    pub fn peek(&mut self) -> &'parser Token {
        self.tokens.get(self.position).unwrap_or_else(|| {
            let span: Span = self.previous().get_code_location();

            abort::abort_compilation(
                self.get_mut_diagnostician(),
                CompilationPosition::Parser,
                "Unable to get a lexical token!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
    }

    #[inline(always)]
    #[must_use]
    pub fn previous(&mut self) -> &'parser Token {
        let index: (usize, bool) = self.position.overflowing_sub(1);

        let is_overflow: bool = index.1;
        let idx: usize = index.0;

        if is_overflow {
            let span: Span = self.peek().get_code_location();

            abort::abort_compilation(
                &mut self.diagnostician,
                CompilationPosition::Parser,
                "Unable to parse previous token position!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        }

        self.tokens.get(idx).unwrap_or_else(|| {
            let span: Span = self.peek().get_code_location();

            abort::abort_compilation(
                &mut self.diagnostician,
                CompilationPosition::Parser,
                "Unable to get a lexical token!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        })
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    #[must_use]
    pub fn check(&mut self, kind: TokenType) -> bool {
        if self.is_eof() {
            return false;
        }

        self.peek().kind == kind
    }

    #[inline(always)]
    #[must_use]
    pub fn check_to(&mut self, kind: TokenType, modifier: usize) -> bool {
        if self.is_eof() {
            return false;
        }

        let next_index: usize = self.position.saturating_add(modifier);

        if next_index >= self.tokens.len() {
            return false;
        }

        self.tokens[next_index].kind == kind
    }

    #[inline(always)]
    #[must_use]
    pub fn check_ahead(&mut self, target: TokenType, breakers: &[TokenType]) -> bool {
        let mut last_position: usize = self.position;

        let has_ahead: bool = loop {
            if last_position >= self.tokens.len() {
                break false;
            }

            if breakers.contains(&self.tokens[last_position].kind) {
                break false;
            }

            if self.tokens[last_position].kind == target {
                break true;
            }

            last_position = last_position.saturating_add(1);
        };

        has_ahead
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    pub fn consume(
        &mut self,
        kind: TokenType,
        code: CompilationIssueCode,
        help: String,
    ) -> Result<&'parser Token, CompilationIssue> {
        if self.peek().get_type() == kind {
            return self.advance();
        }

        Err(CompilationIssue::Error(
            code,
            help,
            "You should make it match.".into(),
            None,
            self.previous().get_code_location(),
        ))
    }

    #[inline(always)]
    pub fn consume_these(
        &mut self,
        these: &[TokenType],
        code: CompilationIssueCode,
        help: String,
    ) -> Result<&'parser Token, CompilationIssue> {
        if these.contains(&self.peek().get_type()) {
            return self.advance();
        }

        Err(CompilationIssue::Error(
            code,
            help,
            "You should make it match.".into(),
            None,
            self.previous().get_code_location(),
        ))
    }

    #[inline(always)]
    pub fn go_back(&mut self) {
        self.position = self.position.saturating_sub(1);
    }

    #[inline(always)]
    pub fn match_token(&mut self, kind: TokenType) -> Result<bool, CompilationIssue> {
        if self.peek().kind == kind {
            self.only_advance()?;
            return Ok(true);
        }

        Ok(false)
    }

    #[inline(always)]
    pub fn only_advance(&mut self) -> Result<(), CompilationIssue> {
        if !self.is_eof() {
            self.position = self.position.saturating_add(1);
            Ok(())
        } else {
            Err(CompilationIssue::Error(
                CompilationIssueCode::E0002,
                "EOF has been reached.".into(),
                "EOF".into(),
                None,
                self.peek().get_code_location(),
            ))
        }
    }

    #[inline(always)]
    pub fn advance(&mut self) -> Result<&'parser Token, CompilationIssue> {
        if !self.is_eof() {
            self.position = self.position.saturating_add(1);
            Ok(self.previous())
        } else {
            Err(CompilationIssue::Error(
                CompilationIssueCode::E0002,
                "EOF has been reached.".into(),
                "EOF".into(),
                None,
                self.peek().get_code_location(),
            ))
        }
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    pub fn enter_expression(&mut self) -> Result<(), CompilationIssue> {
        let control: &mut ControlContext = self.get_mut_control_context();

        control.increase_expression_depth();

        if control.get_expression_depth() > thrustc_constants::COMPILER_TOO_MANY_EXPRESSION_DEPTH {
            let span: Span = self.peek().get_code_location();

            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many depth for a expression.".into(),
                "You should remove the expression nesting".into(),
                None,
                span,
            ));
        }

        Ok(())
    }

    #[inline(always)]
    pub fn leave_expression(&mut self) {
        self.get_mut_control_context().decrease_expression_depth();
    }

    #[inline(always)]
    pub fn enter_type(&mut self) -> Result<(), CompilationIssue> {
        let control: &mut ControlContext = self.get_mut_control_context();

        control.increase_type_depth();

        if control.get_type_depth() > thrustc_constants::COMPILER_TOO_MANY_TYPE_DEPTH {
            let span: Span = self.peek().get_code_location();

            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many depth for a type.".into(),
                "You should remove the type nesting".into(),
                None,
                span,
            ));
        }

        Ok(())
    }

    #[inline(always)]
    pub fn leave_type(&mut self) {
        self.get_mut_control_context().decrease_type_depth();
    }

    #[inline(always)]
    pub fn enter_block(&mut self) -> Result<(), CompilationIssue> {
        let control: &mut ControlContext = self.get_mut_control_context();

        control.increase_block_depth();

        if control.get_block_depth() > thrustc_constants::COMPILER_TOO_MANY_BLOCK_DEPTH {
            let span: Span = self.peek().get_code_location();

            return Err(CompilationIssue::Error(
                CompilationIssueCode::E0037,
                "Too many depth for a code block.".into(),
                "You should remove the code block nesting".into(),
                None,
                span,
            ));
        }

        Ok(())
    }

    #[inline(always)]
    pub fn leave_block(&mut self) {
        self.get_mut_control_context().decrease_block_depth();
    }
}

impl ParserContext<'_> {
    #[inline(always)]
    pub fn reset_position(&mut self) {
        self.position = 0;
    }

    #[inline(always)]
    pub fn reset_scope(&mut self) {
        self.scope = 0;
    }

    #[inline(always)]
    pub fn begin_scope(&mut self) {
        self.scope = self.scope.saturating_add(1);
    }

    #[inline(always)]
    pub fn end_scope(&mut self) {
        self.scope = self.scope.saturating_sub(1);
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    pub fn get_symbols(&self) -> &SymbolTable<'parser> {
        &self.table
    }

    #[inline(always)]
    pub fn get_control_context(&self) -> &ControlContext {
        &self.control_context
    }

    #[inline(always)]
    pub fn get_type_context(&self) -> &TypeContext {
        &self.type_context
    }

    #[inline(always)]
    pub fn get_options(&self) -> &'parser CompilerOptions {
        self.options
    }

    #[inline(always)]
    pub fn get_file(&self) -> &'parser CompilationUnit {
        self.file
    }

    #[inline(always)]
    pub fn get_builtins(&self) -> &BuiltinRegistry {
        self.builtins
    }

    #[inline(always)]
    pub fn get_ast(&self) -> &[Ast<'parser>] {
        &self.ast
    }

    #[inline(always)]
    pub fn get_errors(&self) -> &[CompilationIssue] {
        &self.errors
    }

    #[inline(always)]
    pub fn get_warnings(&self) -> &[CompilationIssue] {
        &self.warnings
    }

    #[inline(always)]
    pub fn get_bugs(&self) -> &[CompilationIssue] {
        &self.bugs
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    pub fn get_mut_symbols(&mut self) -> &mut SymbolTable<'parser> {
        &mut self.table
    }

    #[inline(always)]
    pub fn get_mut_control_context(&mut self) -> &mut ControlContext {
        &mut self.control_context
    }

    #[inline]
    pub fn get_mut_type_context(&mut self) -> &mut TypeContext {
        &mut self.type_context
    }

    #[inline(always)]
    pub fn get_mut_diagnostician(&mut self) -> &mut Diagnostician {
        &mut self.diagnostician
    }

    #[inline(always)]
    pub fn get_mut_builtins(&mut self) -> &mut BuiltinRegistry {
        self.builtins
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    pub fn add_ast_node(&mut self, ast: Ast<'parser>) {
        self.ast.push(ast);
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline(always)]
    pub fn add_error_report(&mut self, error: CompilationIssue) {
        self.errors.push(error);
    }

    #[inline(always)]
    pub fn add_warning_report(&mut self, warning: CompilationIssue) {
        self.warnings.push(warning);
    }

    #[inline(always)]
    pub fn add_bug_report(&mut self, error: CompilationIssue) {
        self.bugs.push(error);
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline]
    pub fn mark_has_deferred_builtin(&mut self) {
        self.has_deferred_builtins = true;
    }

    #[inline]
    pub fn reset_deferred_builtins(&mut self) {
        self.has_deferred_builtins = false;
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline]
    pub fn mark_has_local_deallocator_builtin(&mut self) {
        self.has_local_deallocator_builtins = true;
    }

    #[inline]
    pub fn reset_local_deallocator_builtins(&mut self) {
        self.has_local_deallocator_builtins = false;
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline]
    pub fn mark_has_local_copy_constructor_builtin(&mut self) {
        self.has_local_copy_constructor_builtins = true;
    }

    #[inline]
    pub fn reset_local_copy_constructor_builtins(&mut self) {
        self.has_local_copy_constructor_builtins = false;
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline]
    pub fn has_deferred_builtins(&self) -> bool {
        self.has_deferred_builtins
    }

    #[inline]
    pub fn has_local_deallocator_builtins(&self) -> bool {
        self.has_local_deallocator_builtins
    }

    #[inline]
    pub fn has_local_copy_constructor_builtins(&self) -> bool {
        self.has_local_copy_constructor_builtins
    }
}

impl<'parser> ParserContext<'parser> {
    pub fn evaluate_builtin(
        &mut self,
        name: &str,
        args: &[thrustc_compile_time::BuiltinArgument],
        span: Span,
    ) -> Result<Ast<'parser>, CompilationIssue> {
        let result: Result<(Ast<'parser>, Vec<CompilationIssue>), CompilationIssue> =
            self.builtins.evaluate_function_to_ast_node(
                name,
                args,
                span,
                self.current_function_name,
                self.options,
                self.file,
            );

        match result {
            Ok((ast, warnings)) => {
                self.warnings.extend(warnings);

                Ok(ast)
            }
            Err(error) => Err(error),
        }
    }
}

impl<'parser> ParserContext<'parser> {
    #[inline]
    pub fn set_current_function_name(&mut self, name: &'parser str) {
        self.current_function_name = Some(name);
    }

    #[inline]
    pub fn clear_current_function_name(&mut self) {
        self.current_function_name = None;
    }
}

impl ParserContext<'_> {
    #[must_use]
    #[inline(always)]
    pub fn is_main_scope(&self) -> bool {
        self.scope == 0
    }

    #[must_use]
    #[inline(always)]
    pub fn get_scope(&self) -> usize {
        self.scope
    }

    #[must_use]
    #[inline(always)]
    pub fn is_eof(&mut self) -> bool {
        self.peek().kind == TokenType::Eof
    }
}

impl<'parser> ParserContext<'parser> {
    pub fn generics_context(&mut self) -> GenericsContext<'parser, '_> {
        GenericsContext::new(
            self.tokens,
            &mut self.position,
            &mut self.ast,
            &mut *self.builtins,
            &mut self.table,
            self.modules,
            self.file,
            self.options,
            self.current_function_name,
            &mut self.errors,
            &mut self.warnings,
            &mut self.diagnostician,
        )
    }

    pub fn import_context(&mut self) -> ImportContext<'parser, '_> {
        ImportContext::new(self.modules, &mut self.table, &mut self.ast)
    }
}
