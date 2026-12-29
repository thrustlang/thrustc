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

mod hashing;
mod pending;
mod scope;
mod solve;
mod substitution;

pub use self::hashing::get_key;
pub use self::pending::{
    PendingInstantiation, SerialPendingGuard, has_pending_for, has_pending_instantiations,
    pending_module_paths, record_pending_module, reset_pending_instantiations, take_pending,
};
pub use self::scope::GenericScope;
pub use self::solve::{SolveResult, TypeEnv, solve_generic_call, solve_explicit_generic_arguments_only};
pub use self::substitution::{
    collect_unresolved_hints, collect_unresolved_type_hints, substitute, substitute_ast,
};
