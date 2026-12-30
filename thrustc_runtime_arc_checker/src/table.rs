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

use thrustc_ast::NodeId;
use thrustc_code_location::Span;
use thrustc_typesystem::Type;
use thrustc_typesystem::traits::ConstantTypeExtensions;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct NodeKey {
    function: NodeId,
    root: NodeRoot,
    projections: Vec<NodeProjection>,
}

impl NodeKey {
    #[inline]
    pub fn new(function: NodeId, root: NodeRoot, projections: Vec<NodeProjection>) -> Self {
        Self {
            function,
            root,
            projections,
        }
    }
}

impl NodeKey {
    #[inline]
    pub fn get_function(&self) -> NodeId {
        self.function
    }

    #[inline]
    pub fn get_root(&self) -> &NodeRoot {
        &self.root
    }

    #[inline]
    pub fn get_projections(&self) -> &[NodeProjection] {
        &self.projections
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum NodeRoot {
    Local(NodeId),
    Parameter(NodeId),
    Temp(NodeId),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum NodeProjection {
    Field(u32),
    Index(NodeId),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TypeKey {
    name: String,
}

impl TypeKey {
    #[inline]
    pub fn new(name: String) -> Self {
        Self { name }
    }
}

impl TypeKey {
    #[inline]
    pub fn get_name(&self) -> &str {
        &self.name
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct StructKey {
    module_path: String,
    name: String,
    instantiation: String,
}

impl StructKey {
    #[inline]
    pub fn new(module_path: String, name: String, instantiation: String) -> Self {
        Self {
            module_path,
            name,
            instantiation,
        }
    }
}

impl StructKey {
    #[inline]
    pub fn get_module_path(&self) -> &str {
        &self.module_path
    }

    #[inline]
    pub fn get_name(&self) -> &str {
        &self.name
    }

    #[inline]
    pub fn get_instantiation(&self) -> &str {
        &self.instantiation
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct FunctionKey {
    module_path: String,
    name: String,
    instantiation: String,
}

impl FunctionKey {
    #[inline]
    pub fn new(module_path: String, name: String, instantiation: String) -> Self {
        Self {
            module_path,
            name,
            instantiation,
        }
    }
}

impl FunctionKey {
    #[inline]
    pub fn get_module_path(&self) -> &str {
        &self.module_path
    }

    #[inline]
    pub fn get_name(&self) -> &str {
        &self.name
    }

    #[inline]
    pub fn get_instantiation(&self) -> &str {
        &self.instantiation
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct BranchPath {
    segments: Vec<u32>,
}

impl BranchPath {
    #[inline]
    pub fn new(segments: Vec<u32>) -> Self {
        Self { segments }
    }
}

impl BranchPath {
    #[inline]
    pub fn get_segments(&self) -> &[u32] {
        &self.segments
    }
}

#[derive(Debug)]
pub enum ArcStructRole {
    Strong,
    Weak,
    Foreign,
    Legacy,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArcManagedType {
    Strong,
    Weak,
    StdUnmanaged,
    NotManaged,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ArcCopyTaint {
    Safe,
    ManagedCopy(Type),
    Unknown,
}

impl ArcCopyTaint {
    #[inline]
    pub fn merge(self, other: Self) -> Self {
        match (self, other) {
            (Self::Unknown, _) | (_, Self::Unknown) => Self::Unknown,
            (Self::ManagedCopy(kind), _) | (_, Self::ManagedCopy(kind)) => {
                Self::ManagedCopy(kind)
            }
            (Self::Safe, Self::Safe) => Self::Safe,
        }
    }
}

#[derive(Debug)]
pub struct ArcStructInfo {
    role: ArcStructRole,
    managed_fields: Vec<String>,
    drop_symbol: String,
}

impl ArcStructInfo {
    #[inline]
    pub fn new(role: ArcStructRole, managed_fields: Vec<String>, drop_symbol: String) -> Self {
        Self {
            role,
            managed_fields,
            drop_symbol,
        }
    }
}

impl ArcStructInfo {
    #[inline]
    pub fn get_role(&self) -> &ArcStructRole {
        &self.role
    }

    #[inline]
    pub fn get_managed_fields(&self) -> &[String] {
        &self.managed_fields
    }

    #[inline]
    pub fn get_drop_symbol(&self) -> &str {
        &self.drop_symbol
    }
}

#[derive(Debug)]
pub enum ArcParameterMode {
    Borrowed,
    Owned,
    Moved,
}

#[derive(Debug)]
pub enum ArcReturnMode {
    Owned,
    Borrowed,
    Void,
}

#[derive(Debug)]
pub struct ArcFunctionSignature {
    parameters: Vec<ArcParameterMode>,
    return_mode: ArcReturnMode,
    is_extern: bool,
    is_import_c: bool,
    is_assembler: bool,
    is_intrinsic: bool,
}

impl ArcFunctionSignature {
    #[inline]
    pub fn new(
        parameters: Vec<ArcParameterMode>,
        return_mode: ArcReturnMode,
        is_extern: bool,
        is_import_c: bool,
        is_assembler: bool,
        is_intrinsic: bool,
    ) -> Self {
        Self {
            parameters,
            return_mode,
            is_extern,
            is_import_c,
            is_assembler,
            is_intrinsic,
        }
    }
}

impl ArcFunctionSignature {
    #[inline]
    pub fn get_parameters(&self) -> &[ArcParameterMode] {
        &self.parameters
    }

    #[inline]
    pub fn get_return_mode(&self) -> &ArcReturnMode {
        &self.return_mode
    }
}

impl ArcFunctionSignature {
    #[inline]
    pub fn is_extern(&self) -> bool {
        self.is_extern
    }

    #[inline]
    pub fn is_import_c(&self) -> bool {
        self.is_import_c
    }

    #[inline]
    pub fn is_assembler(&self) -> bool {
        self.is_assembler
    }

    #[inline]
    pub fn is_intrinsic(&self) -> bool {
        self.is_intrinsic
    }
}

#[derive(Debug)]
pub struct DropArcTypeInfo {
    drop_symbol: String,
    managed_fields: Vec<String>,
    needs_destructor: bool,
    size: usize,
    align: usize,
}

impl DropArcTypeInfo {
    #[inline]
    pub fn new(
        drop_symbol: String,
        managed_fields: Vec<String>,
        needs_destructor: bool,
        size: usize,
        align: usize,
    ) -> Self {
        Self {
            drop_symbol,
            managed_fields,
            needs_destructor,
            size,
            align,
        }
    }
}

impl DropArcTypeInfo {
    #[inline]
    pub fn get_drop_symbol(&self) -> &str {
        &self.drop_symbol
    }

    #[inline]
    pub fn get_managed_fields(&self) -> &[String] {
        &self.managed_fields
    }

    #[inline]
    pub fn get_size(&self) -> usize {
        self.size
    }

    #[inline]
    pub fn get_align(&self) -> usize {
        self.align
    }
}

impl DropArcTypeInfo {
    #[inline]
    pub fn is_destructor_needed(&self) -> bool {
        self.needs_destructor
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArcOwnershipState {
    Owned,
    Moved,
    Borrowed,
    Released,
    Uninitialized,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ArcOwnershipStateSet {
    flags: u8,
}

impl ArcOwnershipStateSet {
    #[inline]
    pub const fn new() -> Self {
        Self { flags: 0 }
    }

    #[inline]
    pub const fn from_state(state: ArcOwnershipState) -> Self {
        let flags: u8 = match state {
            ArcOwnershipState::Owned => 1 << 0,
            ArcOwnershipState::Moved => 1 << 1,
            ArcOwnershipState::Borrowed => 1 << 2,
            ArcOwnershipState::Released => 1 << 3,
            ArcOwnershipState::Uninitialized => 1 << 4,
        };

        Self { flags }
    }
}

impl ArcOwnershipStateSet {
    #[inline]
    pub fn insert(&mut self, state: ArcOwnershipState) {
        self.flags |= Self::from_state(state).flags;
    }

    #[inline]
    pub fn merge(&mut self, other: Self) {
        self.flags |= other.flags;
    }
}

impl ArcOwnershipStateSet {
    // a bit mask
    #[inline]
    pub fn has_moved_or_released(&self) -> bool {
        self.flags & ((1 << 1) | (1 << 3)) != 0
    }
}

impl ArcOwnershipStateSet {
    #[inline]
    pub fn is_owned(&self) -> bool {
        self.flags & (1 << 0) != 0
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.flags == 0
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArcFlowOutcome {
    Reachable,
    Terminated,
}

#[derive(Debug, Clone)]
pub enum ArcOwnershipAction {
    Retain { node: NodeKey },
    Release { node: NodeKey },
    Move { node: NodeKey },
    Borrow { node: NodeKey },
    Initialize { node: NodeKey },
    DropTemp { node: NodeKey },
    WarnUnsafe { span: Span },
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ArcAliasTarget {
    Slot(NodeKey),
    External,
    Unknown,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArcAliasStatus {
    Active,
    Dangling,
    Escaped,
    Unknown,
}

impl ArcAliasStatus {
    fn merge(self, other: Self) -> Self {
        if self == Self::Dangling || other == Self::Dangling {
            return Self::Dangling;
        }

        if self == Self::Escaped || other == Self::Escaped {
            return Self::Escaped;
        }

        if self == Self::Unknown || other == Self::Unknown {
            return Self::Unknown;
        }

        Self::Active
    }
}

#[derive(Debug, Clone)]
pub struct ArcAliasTable {
    targets: HashMap<NodeKey, HashSet<ArcAliasTarget>>,
    statuses: HashMap<NodeKey, ArcAliasStatus>,
}

impl ArcAliasTable {
    #[inline]
    pub fn new() -> Self {
        Self {
            targets: HashMap::new(),
            statuses: HashMap::new(),
        }
    }
}

impl ArcAliasTable {
    pub fn set_pointer_aliases(
        &mut self,
        pointer: NodeKey,
        targets: HashSet<ArcAliasTarget>,
        status: ArcAliasStatus,
    ) {
        if targets.is_empty() {
            self.targets.remove(&pointer);
            self.statuses.insert(pointer, ArcAliasStatus::Unknown);
            return;
        }

        self.targets.insert(pointer.clone(), targets);
        self.statuses.insert(pointer, status);
    }

    pub fn link_pointer(&mut self, pointer: NodeKey, source: &NodeKey) {
        let targets: HashSet<ArcAliasTarget> = self
            .targets
            .get(source)
            .cloned()
            .unwrap_or_else(|| HashSet::from([ArcAliasTarget::Unknown]));
        let status: ArcAliasStatus = self
            .statuses
            .get(source)
            .copied()
            .unwrap_or(ArcAliasStatus::Unknown);

        self.targets.insert(pointer.clone(), targets);
        self.statuses.insert(pointer, status);
    }

    pub fn mark_target_status(&mut self, target: &NodeKey, status: ArcAliasStatus) {
        let affected: Vec<NodeKey> = self
            .targets
            .iter()
            .filter_map(|(pointer, targets)| {
                if targets.contains(&ArcAliasTarget::Slot(target.clone())) {
                    Some(pointer.clone())
                } else {
                    None
                }
            })
            .collect();

        for pointer in affected {
            if status == ArcAliasStatus::Active {
                self.statuses.insert(pointer, ArcAliasStatus::Active);
            } else {
                let previous: ArcAliasStatus = self
                    .statuses
                    .get(&pointer)
                    .copied()
                    .unwrap_or(ArcAliasStatus::Unknown);
                self.statuses.insert(pointer, previous.merge(status));
            }
        }
    }

    pub fn mark_pointer_status(&mut self, pointer: &NodeKey, status: ArcAliasStatus) {
        self.statuses.insert(pointer.clone(), status);
    }

    pub fn merge(&mut self, other: &Self) {
        for (pointer, targets) in other.targets.iter() {
            self.targets
                .entry(pointer.clone())
                .or_default()
                .extend(targets.iter().cloned());
        }

        for (pointer, status) in other.statuses.iter() {
            match self.statuses.get(pointer).copied() {
                Some(previous) => {
                    self.statuses
                        .insert(pointer.clone(), previous.merge(*status));
                }
                None => {
                    self.statuses.insert(pointer.clone(), *status);
                }
            }
        }
    }
}

impl ArcAliasTable {
    #[inline]
    pub fn get_targets(&self, pointer: &NodeKey) -> Option<&HashSet<ArcAliasTarget>> {
        self.targets.get(pointer)
    }

    #[inline]
    pub fn get_status(&self, pointer: &NodeKey) -> Option<ArcAliasStatus> {
        self.statuses.get(pointer).copied()
    }
}

#[derive(Debug)]
pub struct ArcDropEvent {
    node_id: NodeId,
    node: NodeKey,
    action: ArcOwnershipAction,
    span: Span,
    branch_path: BranchPath,
}

impl ArcDropEvent {
    #[inline]
    pub fn new(
        node_id: NodeId,
        node: NodeKey,
        action: ArcOwnershipAction,
        span: Span,
        branch_path: BranchPath,
    ) -> Self {
        Self {
            node_id,
            node,
            action,
            span,
            branch_path,
        }
    }
}

impl ArcDropEvent {
    #[inline]
    pub fn get_node_id(&self) -> NodeId {
        self.node_id
    }

    #[inline]
    pub fn get_node(&self) -> &NodeKey {
        &self.node
    }

    #[inline]
    pub fn get_action(&self) -> &ArcOwnershipAction {
        &self.action
    }

    #[inline]
    pub fn get_span(&self) -> Span {
        self.span
    }

    #[inline]
    pub fn get_branch_path(&self) -> &BranchPath {
        &self.branch_path
    }
}

#[derive(Debug)]
pub struct ArcDropHistory {
    events: Vec<ArcDropEvent>,
}

impl ArcDropHistory {
    #[inline]
    pub fn new() -> Self {
        Self { events: Vec::new() }
    }
}

impl ArcDropHistory {
    #[inline]
    pub fn get_events(&self) -> &[ArcDropEvent] {
        &self.events
    }
}

impl ArcDropHistory {
    #[inline]
    pub fn push(&mut self, event: ArcDropEvent) {
        self.events.push(event);
    }
}

#[derive(Debug)]
pub struct ArcOwnershipStrategyTable {
    actions: HashMap<NodeId, Vec<ArcOwnershipAction>>,
}

impl ArcOwnershipStrategyTable {
    #[inline]
    pub fn new() -> Self {
        Self {
            actions: HashMap::new(),
        }
    }
}

impl ArcOwnershipStrategyTable {
    #[inline]
    pub fn get_actions(&self) -> &HashMap<NodeId, Vec<ArcOwnershipAction>> {
        &self.actions
    }

    #[inline]
    pub fn get_actions_for(&self, node_id: NodeId) -> Option<&Vec<ArcOwnershipAction>> {
        self.actions.get(&node_id)
    }
}

impl ArcOwnershipStrategyTable {
    #[inline]
    pub fn push_action(&mut self, node_id: NodeId, action: ArcOwnershipAction) {
        self.actions.entry(node_id).or_default().push(action);
    }
}

#[derive(Debug)]
pub struct ArcMemoryTable {
    structs: HashMap<StructKey, ArcStructInfo>,
    function_signatures: HashMap<FunctionKey, ArcFunctionSignature>,
    drop_type_info: HashMap<TypeKey, DropArcTypeInfo>,
    ownership_type_history: HashMap<NodeKey, Vec<ArcDropEvent>>,
    ownership_strategy_table: ArcOwnershipStrategyTable,
    deallocator_functions: HashSet<String>,
    copy_constructor_types: HashSet<String>,
    copy_constructor_functions: HashMap<String, Type>,
}

impl ArcMemoryTable {
    #[inline]
    pub fn new() -> Self {
        Self {
            structs: HashMap::new(),
            function_signatures: HashMap::new(),
            drop_type_info: HashMap::new(),
            ownership_type_history: HashMap::new(),
            ownership_strategy_table: ArcOwnershipStrategyTable::new(),
            deallocator_functions: HashSet::new(),
            copy_constructor_types: HashSet::new(),
            copy_constructor_functions: HashMap::new(),
        }
    }
}

impl ArcMemoryTable {
    #[inline]
    pub fn set_deallocator_functions(&mut self, deallocator_functions: HashSet<String>) {
        self.deallocator_functions = deallocator_functions;
    }
}

impl ArcMemoryTable {
    #[inline]
    pub fn get_structs(&self) -> &HashMap<StructKey, ArcStructInfo> {
        &self.structs
    }

    #[inline]
    pub fn get_function_signatures(&self) -> &HashMap<FunctionKey, ArcFunctionSignature> {
        &self.function_signatures
    }

    #[inline]
    pub fn get_drop_type_info(&self) -> &HashMap<TypeKey, DropArcTypeInfo> {
        &self.drop_type_info
    }

    #[inline]
    pub fn get_ownership_type_history(&self) -> &HashMap<NodeKey, Vec<ArcDropEvent>> {
        &self.ownership_type_history
    }

    #[inline]
    pub fn get_ownership_strategy_table(&self) -> &ArcOwnershipStrategyTable {
        &self.ownership_strategy_table
    }

    #[inline]
    pub fn get_deallocator_functions(&self) -> &HashSet<String> {
        &self.deallocator_functions
    }

    #[inline]
    pub fn get_copy_constructor_types(&self) -> &HashSet<String> {
        &self.copy_constructor_types
    }

    #[inline]
    pub fn get_copy_constructor_function(&self, name: &str) -> Option<&Type> {
        self.copy_constructor_functions.get(name)
    }
}

impl ArcMemoryTable {
    #[inline]
    pub fn has_copy_constructor(&self, kind: &Type) -> bool {
        let stripped: Type = kind.remove_all_constant_type();

        self.copy_constructor_types.contains(&format!("{}", stripped))
    }
}

impl ArcMemoryTable {
    #[inline]
    pub fn get_mut_ownership_type_history(&mut self) -> &mut HashMap<NodeKey, Vec<ArcDropEvent>> {
        &mut self.ownership_type_history
    }

    #[inline]
    pub fn get_mut_drop_type_info(&mut self) -> &mut HashMap<TypeKey, DropArcTypeInfo> {
        &mut self.drop_type_info
    }

    #[inline]
    pub fn get_mut_function_signatures(
        &mut self,
    ) -> &mut HashMap<FunctionKey, ArcFunctionSignature> {
        &mut self.function_signatures
    }

    #[inline]
    pub fn get_mut_structs(&mut self) -> &mut HashMap<StructKey, ArcStructInfo> {
        &mut self.structs
    }

    #[inline]
    pub fn get_mut_ownership_strategy_table(&mut self) -> &mut ArcOwnershipStrategyTable {
        &mut self.ownership_strategy_table
    }
}

impl ArcMemoryTable {
    #[inline]
    pub fn get_mut_deallocator_functions(&mut self) -> &mut HashSet<String> {
        &mut self.deallocator_functions
    }

    #[inline]
    pub fn get_mut_copy_constructor_types(&mut self) -> &mut HashSet<String> {
        &mut self.copy_constructor_types
    }

    #[inline]
    pub fn get_mut_copy_constructor_functions(&mut self) -> &mut HashMap<String, Type> {
        &mut self.copy_constructor_functions
    }
}
