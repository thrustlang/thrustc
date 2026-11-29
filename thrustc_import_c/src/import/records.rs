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

use std::hash::{Hash, Hasher};

use crate::diagnostics::{CImportDiagnostic, CImportDiagnosticKind};
use crate::import::ImportC;
use crate::model::CImportedStruct;
use crate::type_map;
use thrustc_typesystem::{Type, type_metadata::StructTypeMetadata};

pub fn import_structs<'clang>(
    struct_decls: &[clang::Entity<'clang>],
    union_decls: &[clang::Entity<'clang>],
    import_c: &mut ImportC<'clang>,
) {
    let span: thrustc_code_location::Span = import_c.get_span();

    for entity in struct_decls.iter() {
        let canonical_decl: clang::Entity<'clang> = entity.get_canonical_entity();

        let definition: clang::Entity<'clang> =
            canonical_decl.get_definition().unwrap_or(canonical_decl);

        if !definition.is_definition() {
            import_c.get_mut_diagnostics().push(CImportDiagnostic::new(
                CImportDiagnosticKind::SkippedDeclaration,
                format!(
                    "C struct '{}' skipped: incomplete type",
                    entity.get_name().unwrap_or_else(|| "<anonymous>".into())
                ),
            ));

            continue;
        }

        let Some(ty) = definition.get_type() else {
            import_c.get_mut_diagnostics().push(CImportDiagnostic::new(
                CImportDiagnosticKind::SkippedDeclaration,
                format!(
                    "C struct '{}' skipped: missing type",
                    entity.get_name().unwrap_or_else(|| "<anonymous>".into())
                ),
            ));
            continue;
        };

        let Ok(_) = ({
            let (struct_cache, diagnostics) = import_c.get_mut_struct_cache_and_diagnostics();
            type_map::map_type(&ty, span, struct_cache, diagnostics)
        }) else {
            import_c.get_mut_diagnostics().push(CImportDiagnostic::new(
                CImportDiagnosticKind::SkippedDeclaration,
                format!(
                    "C struct '{}' skipped: unsupported field types",
                    entity.get_name().unwrap_or_else(|| "<anonymous>".into())
                ),
            ));

            continue;
        };

        let Some((fields, kind)) = import_c
            .get_mut_struct_cache()
            .get(&canonical_decl)
            .cloned()
        else {
            continue;
        };

        let name: String = match &kind {
            Type::Struct { name, .. } => name.clone(),

            _ => entity
                .get_name()
                .or_else(|| definition.get_name())
                .unwrap_or_else(|| {
                    let mut hasher: std::collections::hash_map::DefaultHasher =
                        std::collections::hash_map::DefaultHasher::new();

                    canonical_decl.hash(&mut hasher);

                    format!("__c_anon_record_{}", hasher.finish())
                }),
        };

        if import_c.get_mut_exported_structs().insert(name.clone()) {
            let metadata: StructTypeMetadata = match &kind {
                Type::Struct { metadata, .. } => metadata.clone(),
                _ => StructTypeMetadata::default(),
            };

            import_c
                .get_mut_structs()
                .push(CImportedStruct::new(name, fields, metadata));
        }
    }

    for entity in union_decls.iter() {
        if let Some(name) = entity.get_name() {
            import_c.get_mut_diagnostics().push(CImportDiagnostic::new(
                CImportDiagnosticKind::SkippedUnion,
                format!("C union '{name}' skipped: unions are not supported yet"),
            ));
        } else {
            import_c.get_mut_diagnostics().push(CImportDiagnostic::new(
                CImportDiagnosticKind::SkippedUnion,
                "C union '<anonymous>' skipped: unions are not supported yet".into(),
            ));
        }
    }
}
