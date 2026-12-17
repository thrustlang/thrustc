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

use std::collections::HashMap;

use crate::table::{ArcOwnershipState, NodeKey};

#[derive(Debug)]
pub struct ArcMemoryContext {
    node_depth: u32,
    current_function: Option<thrustc_ast::NodeId>,
    local_scopes: Vec<HashMap<String, crate::table::NodeKey>>,
    ownership_states: HashMap<crate::table::NodeKey, crate::table::ArcOwnershipState>,
}

impl ArcMemoryContext {
    #[inline]
    pub fn new() -> Self {
        Self {
            node_depth: 0,
            current_function: None,
            local_scopes: Vec::with_capacity(u8::MAX as usize),
            ownership_states: HashMap::new(),
        }
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn begin_scope(&mut self) {
        self.local_scopes.push(HashMap::new());
    }

    #[inline]
    pub fn end_scope(&mut self) {
        self.local_scopes.pop();
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn declare_local(&mut self, name: String, key: NodeKey) {
        if let Some(scope) = self.local_scopes.last_mut() {
            scope.insert(name, key);
        }
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn set_state(&mut self, key: NodeKey, state: ArcOwnershipState) {
        self.ownership_states.insert(key, state);
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn enter_node(&mut self) {
        self.node_depth = self.node_depth.saturating_add(1);
    }

    #[inline]
    pub fn leave_node(&mut self) {
        self.node_depth = self.node_depth.saturating_sub(1);
    }

    #[inline]
    pub fn reset_node_depth(&mut self) {
        self.node_depth = 0;
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn find_local(&self, name: &str) -> Option<&NodeKey> {
        for scope in self.local_scopes.iter().rev() {
            if let Some(key) = scope.get(name) {
                return Some(key);
            }
        }

        None
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn get_state(&self, key: &NodeKey) -> Option<&crate::table::ArcOwnershipState> {
        self.ownership_states.get(key)
    }

    #[inline]
    pub fn get_current_scope_keys(&self) -> Vec<NodeKey> {
        self.local_scopes
            .last()
            .map(|scope| scope.values().cloned().collect())
            .unwrap_or_default()
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn get_node_depth(&self) -> u32 {
        self.node_depth
    }

    #[inline]
    pub fn get_current_function(&self) -> Option<thrustc_ast::NodeId> {
        self.current_function
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn set_current_function(&mut self, current_function: Option<thrustc_ast::NodeId>) {
        self.current_function = current_function;
    }
}
