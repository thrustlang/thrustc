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

use crate::context::ArcConditionFacts;
use crate::table::{ArcAliasTable, ArcCopyTaint, ArcOwnershipStateSet, NodeKey};

#[derive(Debug, Clone)]
pub struct ArcFlowSnapshot {
    ownership_states: HashMap<NodeKey, ArcOwnershipStateSet>,
    facts: ArcConditionFacts,
    aliases: ArcAliasTable,
    copy_taints: HashMap<NodeKey, ArcCopyTaint>,
}

impl ArcFlowSnapshot {
    #[inline]
    pub fn new(
        ownership_states: HashMap<NodeKey, ArcOwnershipStateSet>,
        facts: ArcConditionFacts,
        aliases: ArcAliasTable,
        copy_taints: HashMap<NodeKey, ArcCopyTaint>,
    ) -> Self {
        Self {
            ownership_states,
            facts,
            aliases,
            copy_taints,
        }
    }
}

impl ArcFlowSnapshot {
    #[inline]
    pub fn ownership_states(&self) -> &HashMap<NodeKey, ArcOwnershipStateSet> {
        &self.ownership_states
    }

    #[inline]
    pub fn facts(&self) -> &ArcConditionFacts {
        &self.facts
    }

    #[inline]
    pub fn aliases(&self) -> &ArcAliasTable {
        &self.aliases
    }

    #[inline]
    pub fn copy_taints(&self) -> &HashMap<NodeKey, ArcCopyTaint> {
        &self.copy_taints
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArcIfElseFlowOutcome {
    Reachable,
    Terminated,
}
