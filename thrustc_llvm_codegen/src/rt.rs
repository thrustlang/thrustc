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

use inkwell::module::Linkage;
use inkwell::types::FunctionType;
use inkwell::values::{FunctionValue, PointerValue};
use thrustc_code_location::Span;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::{ConstantTypeExtensions, TypeStructExtensions};
use thrustc_typesystem::type_metadata::StructTypeOrigin;

use crate::abort;
use crate::context::LLVMCodeGenContext;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RtRuntime {
    Rc,
    Arc,
    ManagedArc,
    ManagedWeak,
}

impl RtRuntime {
    #[inline]
    pub fn get_module_path(&self) -> &'static str {
        match self {
            RtRuntime::Rc => "std::rt::rc",
            RtRuntime::Arc => "std::rt::arc",
            RtRuntime::ManagedArc => "std::rt::arc",
            RtRuntime::ManagedWeak => "std::rt::weak",
        }
    }
}

impl RtRuntime {
    #[inline]
    pub fn get_handle_name(&self) -> &'static str {
        match self {
            RtRuntime::Rc => "Rc",
            RtRuntime::Arc => "Arc",
            RtRuntime::ManagedArc => "Arc",
            RtRuntime::ManagedWeak => "Weak",
        }
    }
}

impl RtRuntime {
    #[inline]
    pub fn get_release_symbol(&self) -> &'static str {
        match self {
            RtRuntime::Rc => "rc.rtRcRelease",
            RtRuntime::Arc => "arc.rtArcRelease",
            RtRuntime::ManagedArc => "thrustc_arc_release",
            RtRuntime::ManagedWeak => "thrustc_arc_weak_release",
        }
    }
}

pub fn declare_release_function<'a, 'ctx>(
    context: &mut LLVMCodeGenContext<'a, 'ctx>,
    runtime: RtRuntime,
) -> FunctionValue<'ctx> {
    let release_symbol: &str = runtime.get_release_symbol();

    if let Some(existing) = context.get_llvm_module().get_function(release_symbol) {
        return existing;
    }

    let function_parameter: inkwell::types::PointerType<'ctx> = context
        .get_llvm_context()
        .ptr_type(inkwell::AddressSpace::default());

    let function_type: FunctionType<'ctx> = context
        .get_llvm_context()
        .void_type()
        .fn_type(&[function_parameter.into()], false);

    context
        .get_llvm_module()
        .add_function(release_symbol, function_type, Some(Linkage::External))
}

pub fn emit_release_function_call<'a, 'ctx>(
    context: &mut LLVMCodeGenContext<'a, 'ctx>,
    runtime: RtRuntime,
    handle: PointerValue<'ctx>,
    span: Span,
) {
    let hook: FunctionValue<'ctx> = self::declare_release_function(context, runtime);

    context
        .get_llvm_builder()
        .build_call(hook, &[handle.into()], "")
        .unwrap_or_else(|_| {
            abort::abort_codegen(
                context,
                "Failed to build a runtime release call!",
                span,
                std::path::PathBuf::from(file!()),
                line!(),
            )
        });
}

pub fn is_runtime_dealloction_type(ty: &Type) -> Option<RtRuntime> {
    let stripped: Type = ty.remove_all_constant_type();

    let name: &str = stripped.get_struct_name()?;
    let origin: &StructTypeOrigin = stripped.get_struct_origin()?;
    let module_path: &str = origin.get_module_path();

    [RtRuntime::Rc, RtRuntime::Arc].into_iter().find(|runtime| {
        module_path == runtime.get_module_path() && name == runtime.get_handle_name()
    })
}
