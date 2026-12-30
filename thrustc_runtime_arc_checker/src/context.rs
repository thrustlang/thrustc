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

use std::collections::{HashMap, HashSet};

use thrustc_ast::{Ast, NodeId};
use thrustc_token_type::TokenType;

use crate::flow::ArcFlowSnapshot;
use crate::table::{
    ArcAliasTable, ArcCopyTaint, ArcOwnershipState, ArcOwnershipStateSet, NodeKey,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArcConstantValue {
    Bool(bool),
    Integer(i128),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum ArcRelationOperator {
    Equal,
    NotEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum ArcConditionOperand {
    Boolean(bool),
    Integer(i128),
    Variable(String),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct ArcConditionRelation {
    left: ArcConditionOperand,
    operator: ArcRelationOperator,
    right: ArcConditionOperand,
}

#[derive(Debug, Clone)]
pub struct ArcConditionFacts {
    constants: HashMap<String, ArcConstantValue>,
    relations: HashSet<ArcConditionRelation>,
}

impl ArcConditionFacts {
    #[inline]
    pub fn new() -> Self {
        Self {
            constants: HashMap::new(),
            relations: HashSet::new(),
        }
    }
}

impl ArcConditionFacts {
    pub fn evaluate_value(&self, node: &Ast) -> Option<ArcConstantValue> {
        match node {
            Ast::Boolean { value, .. } => Some(ArcConstantValue::Bool(*value != 0)),
            Ast::Integer { value, .. } => Some(ArcConstantValue::Integer(*value as i128)),
            Ast::Group { node, .. } => self.evaluate_value(node),
            Ast::Reference { name, .. } => self.constants.get(name).copied(),
            Ast::UnaryOp { operator, node, .. } if *operator == TokenType::Bang => {
                self.evaluate_value(node).map(|value| {
                    let truth: bool = match value {
                        ArcConstantValue::Bool(value) => !value,
                        ArcConstantValue::Integer(value) => value == 0,
                    };

                    ArcConstantValue::Bool(truth)
                })
            }
            Ast::UnaryOp { operator, node, .. } if *operator == TokenType::Minus => {
                match self.evaluate_value(node) {
                    Some(ArcConstantValue::Integer(value)) => {
                        Some(ArcConstantValue::Integer(value.wrapping_neg()))
                    }
                    _ => None,
                }
            }
            Ast::BinaryOp {
                left,
                operator,
                right,
                ..
            } => self.evaluate_binary(left, *operator, right),
            _ => None,
        }
    }
}

impl ArcConditionFacts {
    pub fn evaluate_condition(&self, node: &Ast) -> Option<bool> {
        match node {
            Ast::Group { node, .. } => self.evaluate_condition(node),
            Ast::UnaryOp { operator, node, .. } if *operator == TokenType::Bang => {
                self.evaluate_condition(node).map(|value| !value)
            }
            Ast::BinaryOp {
                left,
                operator,
                right,
                ..
            } if *operator == TokenType::And => {
                let left_value: Option<bool> = self.evaluate_condition(left);
                let right_value: Option<bool> = self.evaluate_condition(right);

                if left_value == Some(false) || right_value == Some(false) {
                    Some(false)
                } else if left_value == Some(true) && right_value == Some(true) {
                    Some(true)
                } else {
                    None
                }
            }
            Ast::BinaryOp {
                left,
                operator,
                right,
                ..
            } if *operator == TokenType::Or => {
                let left_value: Option<bool> = self.evaluate_condition(left);
                let right_value: Option<bool> = self.evaluate_condition(right);

                if left_value == Some(true) || right_value == Some(true) {
                    Some(true)
                } else if left_value == Some(false) && right_value == Some(false) {
                    Some(false)
                } else {
                    None
                }
            }
            _ => self.evaluate_value(node).map(|value| match value {
                ArcConstantValue::Bool(value) => value,
                ArcConstantValue::Integer(value) => value != 0,
            }),
        }
    }
}

impl ArcConditionFacts {
    pub fn assume_condition(&mut self, node: &Ast, truth: bool) {
        match node {
            Ast::Group { node, .. } => self.assume_condition(node, truth),
            Ast::UnaryOp { operator, node, .. } if *operator == TokenType::Bang => {
                self.assume_condition(node, !truth)
            }
            Ast::Reference { name, .. } => {
                self.set_constant(name, Some(ArcConstantValue::Bool(truth)));
            }
            Ast::BinaryOp {
                left,
                operator,
                right,
                ..
            } if *operator == TokenType::EqEq || *operator == TokenType::BangEq => {
                let left_operand: Option<ArcConditionOperand> = self.operand_from_ast(left);
                let right_operand: Option<ArcConditionOperand> = self.operand_from_ast(right);

                let Some(left_operand) = left_operand else {
                    return;
                };

                let Some(right_operand) = right_operand else {
                    return;
                };

                let equal_condition: bool = if *operator == TokenType::EqEq {
                    truth
                } else {
                    !truth
                };

                let operator: ArcRelationOperator = if equal_condition {
                    ArcRelationOperator::Equal
                } else {
                    ArcRelationOperator::NotEqual
                };

                self.relations.insert(ArcConditionRelation {
                    left: left_operand,
                    operator,
                    right: right_operand,
                });
            }
            _ => {}
        }
    }
}

impl ArcConditionFacts {
    #[inline]
    pub fn set_constant(&mut self, name: &str, value: Option<ArcConstantValue>) {
        match value {
            Some(value) => {
                self.constants.insert(name.to_string(), value);
            }
            None => {
                self.constants.remove(name);
            }
        }

        self.relations.retain(|relation| {
            !matches!(&relation.left, ArcConditionOperand::Variable(left) if left == name)
                && !matches!(&relation.right, ArcConditionOperand::Variable(right) if right == name)
        });
    }
}

impl ArcConditionFacts {
    #[inline]
    pub fn invalidate(&mut self) {
        self.constants.clear();
        self.relations.clear();
    }

    #[inline]
    pub fn merge(&mut self, other: &Self) {
        self.constants
            .retain(|name, value| other.constants.get(name) == Some(value));

        self.relations
            .retain(|relation| other.relations.contains(relation));
    }
}

impl ArcConditionFacts {
    fn operand_from_ast(&self, node: &Ast) -> Option<ArcConditionOperand> {
        match node {
            Ast::Group { node, .. } => self.operand_from_ast(node),
            Ast::Reference { name, .. } => match self.constants.get(name) {
                Some(ArcConstantValue::Bool(value)) => Some(ArcConditionOperand::Boolean(*value)),
                Some(ArcConstantValue::Integer(value)) => {
                    Some(ArcConditionOperand::Integer(*value))
                }
                None => Some(ArcConditionOperand::Variable(name.clone())),
            },
            _ => match self.evaluate_value(node) {
                Some(ArcConstantValue::Bool(value)) => Some(ArcConditionOperand::Boolean(value)),
                Some(ArcConstantValue::Integer(value)) => Some(ArcConditionOperand::Integer(value)),
                None => None,
            },
        }
    }
}

impl ArcConditionFacts {
    fn evaluate_binary(
        &self,
        left: &Ast,
        operator: TokenType,
        right: &Ast,
    ) -> Option<ArcConstantValue> {
        let left_value: Option<ArcConstantValue> = self.evaluate_value(left);
        let right_value: Option<ArcConstantValue> = self.evaluate_value(right);

        if let (Some(ArcConstantValue::Integer(left)), Some(ArcConstantValue::Integer(right))) =
            (left_value, right_value)
        {
            let integer_result: Option<i128> = match operator {
                TokenType::Plus => Some(left.wrapping_add(right)),
                TokenType::Minus => Some(left.wrapping_sub(right)),
                TokenType::Star => left.checked_mul(right),

                TokenType::Slash if right != 0 => left.checked_div(right),
                TokenType::Arith if right != 0 => left.checked_rem(right),
                _ => None,
            };

            if let Some(result) = integer_result {
                return Some(ArcConstantValue::Integer(result));
            }
        }

        let left_operand: Option<ArcConditionOperand> = self.operand_from_ast(left);
        let right_operand: Option<ArcConditionOperand> = self.operand_from_ast(right);

        let (Some(left_operand), Some(right_operand)) = (left_operand, right_operand) else {
            return None;
        };

        let relation_operator: Option<ArcRelationOperator> = match operator {
            TokenType::EqEq => Some(ArcRelationOperator::Equal),
            TokenType::BangEq => Some(ArcRelationOperator::NotEqual),
            TokenType::Less => Some(ArcRelationOperator::Less),
            TokenType::LessEq => Some(ArcRelationOperator::LessEqual),
            TokenType::Greater => Some(ArcRelationOperator::Greater),
            TokenType::GreaterEq => Some(ArcRelationOperator::GreaterEqual),
            _ => None,
        };

        let operator = relation_operator?;

        // 0000 0000, 0000, 0000, 0000, 0000, 0000, 0000

        let relation: ArcConditionRelation = ArcConditionRelation {
            left: left_operand.clone(),
            operator,
            right: right_operand.clone(),
        };

        if self.relations.contains(&relation) {
            return Some(ArcConstantValue::Bool(true));
        }

        let negated: ArcConditionRelation = ArcConditionRelation {
            left: left_operand,
            operator: Self::negate_operator(operator),
            right: right_operand,
        };

        if self.relations.contains(&negated) {
            return Some(ArcConstantValue::Bool(false));
        }

        None
    }

    fn negate_operator(operator: ArcRelationOperator) -> ArcRelationOperator {
        match operator {
            ArcRelationOperator::Equal => ArcRelationOperator::NotEqual,
            ArcRelationOperator::NotEqual => ArcRelationOperator::Equal,
            ArcRelationOperator::Less => ArcRelationOperator::GreaterEqual,
            ArcRelationOperator::LessEqual => ArcRelationOperator::Greater,
            ArcRelationOperator::Greater => ArcRelationOperator::LessEqual,
            ArcRelationOperator::GreaterEqual => ArcRelationOperator::Less,
        }
    }
}

#[derive(Debug)]
pub struct ArcMemoryContext {
    node_depth: u32,
    current_function: Option<NodeId>,
    local_scopes: Vec<HashMap<String, NodeKey>>,
    ownership_states: HashMap<NodeKey, ArcOwnershipStateSet>,
    facts: ArcConditionFacts,
    aliases: ArcAliasTable,
    copy_taints: HashMap<NodeKey, ArcCopyTaint>,
}

impl ArcMemoryContext {
    #[inline]
    pub fn new() -> Self {
        Self {
            node_depth: 0,
            current_function: None,
            local_scopes: Vec::with_capacity(u8::MAX as usize),
            ownership_states: HashMap::new(),
            facts: ArcConditionFacts::new(),
            aliases: ArcAliasTable::new(),
            copy_taints: HashMap::new(),
        }
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn new_snapshot_flow_copy(&self) -> ArcFlowSnapshot {
        ArcFlowSnapshot::new(
            self.ownership_states.clone(),
            self.facts.clone(),
            self.aliases.clone(),
            self.copy_taints.clone(),
        )
    }

    #[inline]
    pub fn restore_flow_from_specific_flow_snapshot(&mut self, snapshot: ArcFlowSnapshot) {
        self.ownership_states = snapshot.ownership_states().clone();
        self.facts = snapshot.facts().clone();
        self.aliases = snapshot.aliases().clone();
        self.copy_taints = snapshot.copy_taints().clone();
    }
}

impl ArcMemoryContext {
    pub fn merge_flow(&mut self, snapshot: &ArcFlowSnapshot) {
        for (key, states) in snapshot.ownership_states().iter() {
            match self.ownership_states.get_mut(key) {
                Some(current) => current.merge(*states),
                None => {
                    self.ownership_states.insert(key.clone(), *states);
                }
            }
        }

        self.facts.merge(snapshot.facts());
        self.aliases.merge(snapshot.aliases());

        for (key, taint) in snapshot.copy_taints().iter() {
            match self.copy_taints.get_mut(key) {
                Some(current) => *current = current.clone().merge(taint.clone()),
                None => {
                    self.copy_taints.insert(key.clone(), taint.clone());
                }
            }
        }
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn get_copy_taint(&self, key: &NodeKey) -> Option<&ArcCopyTaint> {
        self.copy_taints.get(key)
    }

    #[inline]
    pub fn set_copy_taint(&mut self, key: NodeKey, taint: ArcCopyTaint) {
        self.copy_taints.insert(key, taint);
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn get_aliases(&self) -> &ArcAliasTable {
        &self.aliases
    }

    #[inline]
    pub fn get_mut_aliases(&mut self) -> &mut ArcAliasTable {
        &mut self.aliases
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn get_facts(&self) -> &ArcConditionFacts {
        &self.facts
    }

    #[inline]
    pub fn get_mut_facts(&mut self) -> &mut ArcConditionFacts {
        &mut self.facts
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
        self.ownership_states
            .insert(key, ArcOwnershipStateSet::from_state(state));
    }

    #[inline]
    pub fn merge_state(&mut self, key: NodeKey, state: ArcOwnershipState) {
        self.ownership_states
            .entry(key)
            .and_modify(|states| states.insert(state))
            .or_insert_with(|| ArcOwnershipStateSet::from_state(state));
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
    pub fn get_state(&self, key: &NodeKey) -> Option<ArcOwnershipStateSet> {
        self.ownership_states.get(key).copied()
    }
}

impl ArcMemoryContext {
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
    pub fn get_current_function(&self) -> Option<NodeId> {
        self.current_function
    }
}

impl ArcMemoryContext {
    #[inline]
    pub fn set_current_function(&mut self, current_function: Option<NodeId>) {
        self.current_function = current_function;
    }
}
