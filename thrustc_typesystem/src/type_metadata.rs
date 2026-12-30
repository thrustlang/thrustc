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

use std::hash::Hash;
use std::hash::Hasher;
use std::path::PathBuf;

use crate::type_id::TypeIdGenerator;
use crate::type_id::UNKNOWN_TYPE_ID;
use crate::{Type, type_modificators::StructureTypeModificator};

#[cfg(feature = "fuzz")]
use arbitrary::Arbitrary;
use serde::Serialize;

#[cfg_attr(feature = "fuzz", derive(Arbitrary))]
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ArrayTypeMetadata {
    infered_size_of_type: Option<std::boxed::Box<Type>>,
    address_space: Option<u16>,
}

impl ArrayTypeMetadata {
    pub fn new(
        infered_size_of_type: Option<std::boxed::Box<Type>>,
        address_space: Option<u16>,
    ) -> Self {
        Self {
            infered_size_of_type,
            address_space,
        }
    }
}

impl ArrayTypeMetadata {
    #[inline]
    pub fn get_infered_size_of_type(&self) -> Option<&Type> {
        self.infered_size_of_type.as_deref()
    }

    #[inline]
    pub fn get_address_space(&self) -> Option<u16> {
        self.address_space
    }
}

#[cfg_attr(feature = "fuzz", derive(Arbitrary))]
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct FixedArrayTypeMetadata {
    address_space: Option<u16>,
}

impl FixedArrayTypeMetadata {
    pub fn new(address_space: Option<u16>) -> Self {
        Self { address_space }
    }
}

impl FixedArrayTypeMetadata {
    #[inline]
    pub fn get_address_space(&self) -> Option<u16> {
        self.address_space
    }
}

#[derive(Debug, Clone, Serialize)]
pub struct StructTypeOrigin {
    origin_id: u32,

    module_path: String,
    source_path: String,
}

impl StructTypeOrigin {
    pub fn new(module_path: String, source_path: String) -> Self {
        Self {
            origin_id: TypeIdGenerator::next_for_struct_type_origin(&module_path, &source_path),
            module_path,
            source_path,
        }
    }

    pub fn unknown() -> Self {
        Self {
            origin_id: UNKNOWN_TYPE_ID,
            module_path: String::new(),
            source_path: String::new(),
        }
    }
}

impl StructTypeOrigin {
    pub fn from_source_path(source_path: &str) -> Self {
        let normalized_path: String = source_path.replace('\\', "/");

        let parts: Vec<&str> = normalized_path
            .split('/')
            .filter(|part| !part.is_empty())
            .collect();

        if let Some(std_index) = parts.iter().position(|part| *part == "std") {
            let after_std: &[&str] = &parts[std_index + 1..];

            let has_version: bool = after_std.first().is_some_and(|part| {
                part.starts_with('v')
                    && part
                        .chars()
                        .nth(1)
                        .is_some_and(|character| character.is_ascii_digit())
            });

            let is_std_path: bool = has_version || std_index == 0;

            if is_std_path {
                let module_parts: &[&str] = if has_version {
                    &after_std[1..]
                } else {
                    after_std
                };

                if !module_parts.is_empty() {
                    let relative_path: String = module_parts.join("/");

                    let module_path: String = format!(
                        "std::{}",
                        relative_path
                            .strip_suffix(".thrust")
                            .unwrap_or(&relative_path)
                            .replace('/', "::")
                    );

                    let std_source_path: String = format!("std/{}", relative_path);

                    return Self::new(module_path, std_source_path);
                }
            }
        }

        let canonical_path: PathBuf = std::fs::canonicalize(&normalized_path)
            .unwrap_or_else(|_| PathBuf::from(&normalized_path));

        let canonical_source_path: String = canonical_path.to_string_lossy().replace('\\', "/");

        Self::new(String::new(), canonical_source_path)
    }
}

impl Default for StructTypeOrigin {
    fn default() -> Self {
        Self::unknown()
    }
}

impl PartialEq for StructTypeOrigin {
    fn eq(&self, other: &Self) -> bool {
        self.origin_id == other.origin_id
    }
}

impl Eq for StructTypeOrigin {}

impl Hash for StructTypeOrigin {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.origin_id.hash(state);
    }
}

#[cfg(feature = "fuzz")]
impl<'a> Arbitrary<'a> for StructTypeOrigin {
    fn arbitrary(input: &mut arbitrary::Unstructured<'a>) -> arbitrary::Result<Self> {
        let module_path: String = String::arbitrary(input)?;
        let source_path: String = String::arbitrary(input)?;

        Ok(Self::new(module_path, source_path))
    }
}

impl StructTypeOrigin {
    #[inline]
    pub fn get_origin_id(&self) -> u32 {
        self.origin_id
    }

    #[inline]
    pub fn get_module_path(&self) -> &str {
        &self.module_path
    }

    #[inline]
    pub fn get_source_path(&self) -> &str {
        &self.source_path
    }
}

impl StructTypeOrigin {
    #[inline]
    pub fn get_mut_module_path(&mut self) -> &mut String {
        &mut self.module_path
    }

    #[inline]
    pub fn get_mut_source_path(&mut self) -> &mut String {
        &mut self.source_path
    }
}

#[cfg_attr(feature = "fuzz", derive(Arbitrary))]
#[derive(Debug, Clone, PartialEq, Eq, Hash, Default, Serialize)]
pub struct StructTypeMetadata {
    type_modificator: StructureTypeModificator,
    origin: StructTypeOrigin,
    is_unsafe: bool,
}

impl StructTypeMetadata {
    pub fn new(
        type_modificator: StructureTypeModificator,
        origin: StructTypeOrigin,
        is_unsafe: bool,
    ) -> Self {
        Self {
            type_modificator,
            origin,
            is_unsafe,
        }
    }
}

impl StructTypeMetadata {
    #[inline]
    pub fn get_origin(&self) -> &StructTypeOrigin {
        &self.origin
    }

    #[inline]
    pub fn get_type_modificator(&self) -> &StructureTypeModificator {
        &self.type_modificator
    }

    #[inline]
    pub fn get_struct_type_modificator(&self) -> &StructureTypeModificator {
        &self.type_modificator
    }

    #[inline]
    pub fn is_unsafe(&self) -> bool {
        self.is_unsafe
    }
}

impl StructTypeMetadata {
    #[inline]
    pub fn get_mut_origin(&mut self) -> &mut StructTypeOrigin {
        &mut self.origin
    }
}

impl StructTypeMetadata {
    #[inline]
    pub fn set_unsafe(&mut self, is_unsafe: bool) {
        self.is_unsafe = is_unsafe;
    }
}

impl std::fmt::Display for StructTypeMetadata {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.type_modificator)
    }
}

#[cfg(test)]
mod tests {
    use super::StructTypeOrigin;

    #[test]
    fn origin_ids_are_unique_per_module() {
        let first = StructTypeOrigin::new("std::collections::tarray".into(), "std/collections/tarray.thrust".into());
        let second = StructTypeOrigin::new("std::collections::vector".into(), "std/collections/vector.thrust".into());
        let first_again = StructTypeOrigin::new("std::collections::tarray".into(), "std/collections/tarray.thrust".into());

        assert_ne!(first.get_origin_id(), second.get_origin_id());
        assert_eq!(first.get_origin_id(), first_again.get_origin_id());
    }

    #[test]
    fn cloned_origin_keeps_its_id() {
        let origin = StructTypeOrigin::new("std::collections::tarray".into(), "std/collections/tarray.thrust".into());
        let cloned = origin.clone();

        assert_eq!(origin.get_origin_id(), cloned.get_origin_id());
    }

    #[test]
    fn unknown_origin_uses_zero() {
        assert_eq!(StructTypeOrigin::unknown().get_origin_id(), 0);
    }

    #[test]
    fn std_paths_use_logical_module_names() {
        let origin = StructTypeOrigin::from_source_path("std/v0.2.7/collections/tarray.thrust");

        assert_eq!(origin.get_module_path(), "std::collections::tarray");
        assert_eq!(origin.get_source_path(), "std/collections/tarray.thrust");
    }
}
