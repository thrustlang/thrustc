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

mod array_type;
mod constant_type;
mod fixed_array_type;
mod function_reference_type;
mod impls;
mod native_vector;
mod pointer_dereference;
mod pointer_type;
pub mod std_type;
mod structure_type;
pub mod traits;
mod type_cast;
mod type_id;
mod type_indexation;
mod type_inference;
pub mod type_layout;
mod type_location;
pub mod type_metadata;
pub mod type_modificators;
mod type_precedence;
mod void_type;

use serde::Serialize;
use thrustc_code_location::Span;

use crate::type_metadata::ArrayTypeMetadata;
use crate::type_metadata::FixedArrayTypeMetadata;
use crate::type_metadata::StructTypeMetadata;
use crate::type_modificators::FunctionReferenceTypeModificator;

#[cfg(feature = "fuzz")]
use arbitrary::Arbitrary;

#[cfg_attr(feature = "fuzz", derive(Arbitrary))]
#[derive(Debug, Clone, Eq, Serialize)]
pub enum Type {
    S8 {
        span: Span,
    },
    S16 {
        span: Span,
    },
    S32 {
        span: Span,
    },
    S64 {
        span: Span,
    },
    SSize {
        span: Span,
    },

    // Unsigned Integer Type
    U8 {
        span: Span,
    },
    U16 {
        span: Span,
    },
    U32 {
        span: Span,
    },
    U64 {
        span: Span,
    },
    U128 {
        span: Span,
    },
    USize {
        span: Span,
    },

    // Floating Point Type
    F32 {
        span: Span,
    },
    F64 {
        span: Span,
    },
    F128 {
        span: Span,
    },
    FX8680 {
        span: Span,
    },
    FPPC128 {
        span: Span,
    },

    // Boolean Type
    Bool {
        span: Span,
    },

    // Char Type
    Char {
        span: Span,
    },

    // Constant Type
    Const(std::boxed::Box<Type>, Span),

    // Ptr Type
    Ptr {
        subtype: Option<std::boxed::Box<Type>>,
        address_space: Option<u16>,
        span: Span,
    },

    // Struct Type
    Struct {
        name: String,
        fields: std::vec::Vec<Type>,
        field_names: std::vec::Vec<String>,
        metadata: StructTypeMetadata,
        span: Span,
    },

    // Fixed Array
    FixedArray {
        base_type: std::boxed::Box<Type>,
        size: u32,
        metadata: FixedArrayTypeMetadata,
        span: Span,
    },

    // Array Type
    Array {
        base_type: std::boxed::Box<Type>,
        infered_type: Option<(std::boxed::Box<Type>, usize)>,
        metadata: ArrayTypeMetadata,
        span: Span,
    },

    // Native LLVM IR Vector Type
    NativeVector {
        element_type: std::boxed::Box<Type>,
        element_count: u32,
        span: Span,
    },

    // Function Referece
    Fn {
        return_type: std::boxed::Box<Type>,
        parameter_types: std::vec::Vec<Type>,
        modificator: FunctionReferenceTypeModificator,
        span: Span,
    },

    // Void Type
    Void {
        span: Span,
    },

    // Unresolved Type
    Unresolved {
        hint: String,
        span: Span,
    },
}
