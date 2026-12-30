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

use crate::Type;
use crate::traits::{ConstantTypeExtensions, TypeIsExtensions, TypeStructExtensions};

pub fn is_arc_std_moved_listed_module_or_type(kind: &Type) -> bool {
    let stripped: Type = kind.remove_all_constant_type();

    if !stripped.is_struct_type() {
        return false;
    }

    let Some(name) = stripped.get_struct_name() else {
        return false;
    };

    let Some(origin) = stripped.get_struct_origin() else {
        return false;
    };

    let module_path: &str = origin.get_module_path();

    if module_path.starts_with("std::ffi::c") {
        return true;
    }

    matches!(
        (module_path, name),
        (
            "std::rt::rc",
            "Rc" | "RcBox" | "RcBoxHeader" | "RcSlotView" | "RcValueView"
        ) | (
            "std::rt::arc",
            "Arc" | "ArcBox" | "ArcBoxHeader" | "ArcSlotView" | "ArcValueView"
        ) | ("std::rt::weak", "Weak")
            | ("std::mutex", "Mutex")
            | ("std::file", "File" | "Directory")
            | (
                "std::process",
                "Stdio" | "ChildStdin" | "ChildStdout" | "ChildStderr" | "Child"
            )
            | ("std::net::tcp", "TcpListener" | "TcpStream")
            | ("std::net::udp", "UdpSocket")
            | ("std::net::tls", "TlsConnection")
            | ("std::net::websocket", "WebSocket")
            | (
                "std::net::httpx",
                "HttpConnection" | "HttpServer" | "HttpOptions" | "HttpTlsOptions"
            )
            | (
                "std::async",
                "Executor" | "Task" | "TaskBox" | "TaskNotifier" | "JoinHandle"
            )
            | (
                "std::threads",
                "ThreadId" | "Thread" | "ThreadBuilder" | "ThreadContext" | "JoinHandle"
            )
            | ("std::collections::vector", "VectorIterator")
            | ("std::collections::tarray", "TArrayIterator")
            | ("std::collections::hashmap", "HashMapEntry")
            | ("std::collections::hashset", "HashSetEntry")
    )
}

pub fn is_arc_managed_layout_type(kind: &Type) -> bool {
    let stripped: Type = kind.remove_all_constant_type();

    if !stripped.is_struct_type() {
        return false;
    }

    if stripped
        .get_struct_metadata()
        .is_some_and(|metadata| metadata.is_unsafe())
    {
        return false;
    }

    let Some(name) = stripped.get_struct_name() else {
        return false;
    };

    let Some(origin) = stripped.get_struct_origin() else {
        return false;
    };

    let module_path: &str = origin.get_module_path();

    if module_path == "std::rt::weak" && name == "Weak" {
        return true;
    }

    if module_path.starts_with("std::") {
        return !self::is_arc_std_moved_listed_module_or_type(&stripped);
    }

    true
}

pub fn type_needs_deep_copy(kind: &Type) -> bool {
    let stripped: Type = kind.remove_all_constant_type();

    match &stripped {
        Type::Ptr { .. } => false,
        Type::FixedArray { base_type, .. } | Type::Array { base_type, .. } => {
            self::type_needs_deep_copy(base_type)
        }
        Type::NativeVector { element_type, .. } => self::type_needs_deep_copy(element_type),
        Type::Struct {
            fields, metadata, ..
        } => {
            if metadata.is_unsafe() {
                return false;
            }

            let is_std_managed: bool = self::is_arc_managed_layout_type(&stripped)
                && stripped
                    .get_struct_origin()
                    .is_some_and(|origin| origin.get_module_path().starts_with("std::"));

            if is_std_managed {
                fields.iter().any(|field| {
                    let stripped_field: Type = field.remove_all_constant_type();

                    match stripped_field {
                        Type::Ptr { .. } => true,
                        other => self::type_needs_deep_copy(&other),
                    }
                })
            } else {
                fields.iter().any(self::type_needs_deep_copy)
            }
        }
        _ => false,
    }
}
