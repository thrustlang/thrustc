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

use thrustc_code_location::Span;

#[derive(Debug)]
pub struct UBFound {
    message: String,
    help: String,
    span: Span,
}

impl UBFound {
    pub fn new(message: String, help: String, span: Span) -> Self {
        Self {
            message,
            help,
            span,
        }
    }
}

impl UBFound {
    #[inline]
    pub fn get_message(&self) -> &str {
        &self.message
    }

    #[inline]
    pub fn get_help(&self) -> &str {
        &self.help
    }

    #[inline]
    pub fn get_span(&self) -> Span {
        self.span
    }
}

#[derive(Debug)]
pub struct ArcCopyIssue {
    message: String,
    help: String,
    span: Span,
}

impl ArcCopyIssue {
    pub fn new(message: String, help: String, span: Span) -> Self {
        Self {
            message,
            help,
            span,
        }
    }
}

impl ArcCopyIssue {
    #[inline]
    pub fn get_message(&self) -> &str {
        &self.message
    }

    #[inline]
    pub fn get_help(&self) -> &str {
        &self.help
    }

    #[inline]
    pub fn get_span(&self) -> Span {
        self.span
    }
}
