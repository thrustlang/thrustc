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

use crate::{Type, traits::TypeStructExtensions, type_metadata::{StructTypeMetadata, StructTypeOrigin}};

impl TypeStructExtensions for Type {
    #[inline]
    fn create_struct_type(
        name: String,
        fields: &[Type],
        field_names: &[String],
        metadata: StructTypeMetadata,
        span: Span,
    ) -> Type {
        Type::Struct {
            name,
            fields: fields.to_vec(),
            field_names: field_names.to_vec(),
            metadata,
            span,
        }
    }

    #[inline]
    fn get_struct_fields(&self) -> Option<&[Type]> {
        if let Type::Struct { fields, .. } = self {
            return Some(fields);
        }

        None
    }

    #[inline]
    fn get_struct_name(&self) -> Option<&str> {
        if let Type::Struct { name, .. } = self {
            return Some(name);
        }

        None
    }

    #[inline]
    fn get_struct_metadata(&self) -> Option<&StructTypeMetadata> {
        if let Type::Struct { metadata, .. } = self {
            return Some(metadata);
        }

        None
    }

    #[inline]
    fn get_struct_origin(&self) -> Option<&StructTypeOrigin> {
        if let Type::Struct { metadata, .. } = self {
            return Some(metadata.get_origin());
        }

        None
    }
}
