use crate::provider::ScopeOwner;
use crate::provider::{ProviderChangeSet, ToolOutcome, TurnAddress};
use forge_provider_api::{
    ItemCompletion, ItemEvent, ItemId, ItemStart, TextUpdate, ToolCompletion, ToolDescriptor,
    ToolInputUpdate, ToolItemEvent,
};
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

/// Preserve native tool lifecycle independently of display text.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ToolState {
    Running,
    Completed,
    Failed,
    Denied,
    Cancelled,
    Interrupted,
}

/// Read one instant on both clocks a tool timer can use.
///
/// `active_ms` reads the owning exchange's tool clock, which pauses with the Working timer
/// during approval and input waits. It is absent for host-generated tools that no exchange
/// clock owns, and those tools, like records saved before active readings existed, time
/// themselves by `wall_ms`.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ToolInstant {
    pub wall_ms: i64,
    pub active_ms: Option<u64>,
}

impl ToolInstant {
    /// Create an instant that only a wall clock measures.
    pub fn wall(wall_ms: i64) -> Self {
        Self {
            wall_ms,
            active_ms: None,
        }
    }
}

/// Own the display projection of one provider operation.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "ToolCallWire")]
pub struct ToolCall {
    pub started_at_ms: Option<i64>,
    pub completed_at_ms: Option<i64>,
    /// Exchange tool-clock reading at the first execution start.
    pub started_active_ms: Option<u64>,
    /// Exchange tool-clock reading at the first terminal observation.
    pub completed_active_ms: Option<u64>,
    pub checklist_item_id: Option<String>,
    pub id: String,
    pub kind: String,
    pub title: String,
    pub command_shell: Option<String>,
    pub output: super::ToolOutputText,
    pub status: String,
    pub failed: bool,
    pub change: ProviderChangeSet,
    state: ToolState,
}

#[derive(Deserialize)]
struct ToolCallWire {
    started_at_ms: Option<i64>,
    completed_at_ms: Option<i64>,
    #[serde(default)]
    started_active_ms: Option<u64>,
    #[serde(default)]
    completed_active_ms: Option<u64>,
    checklist_item_id: Option<String>,
    id: String,
    kind: String,
    title: String,
    command_shell: Option<String>,
    output: super::ToolOutputText,
    status: String,
    failed: bool,
    change: ProviderChangeSet,
    state: ToolState,
}

impl TryFrom<ToolCallWire> for ToolCall {
    type Error = ToolStoreLoadError;

    /// Validate the typed lifecycle projection independently of its serialized display strings.
    fn try_from(wire: ToolCallWire) -> Result<Self, Self::Error> {
        let ToolCallWire {
            started_at_ms,
            completed_at_ms,
            started_active_ms,
            completed_active_ms,
            checklist_item_id,
            id,
            kind,
            title,
            command_shell,
            output,
            status,
            failed,
            change,
            state,
        } = wire;
        if id.trim().is_empty()
            || status != state_label(state)
            || failed != (state == ToolState::Failed)
            || state == ToolState::Running && completed_at_ms.is_some()
            || completed_at_ms
                .zip(started_at_ms)
                .is_some_and(|(end, start)| end < start)
            || completed_active_ms
                .zip(started_active_ms)
                .is_some_and(|(end, start)| end < start)
        {
            return Err(ToolStoreLoadError::Lifecycle);
        }
        Ok(Self {
            started_at_ms,
            completed_at_ms,
            started_active_ms,
            completed_active_ms,
            checklist_item_id,
            id,
            kind,
            title,
            command_shell,
            output,
            status,
            failed,
            change,
            state,
        })
    }
}

impl ToolCall {
    /// Borrow the stored tool projection. The output body belongs to its chunk stream.
    pub(crate) fn history_metadata(&self) -> impl Serialize + '_ {
        #[derive(Serialize)]
        struct Projection<'a> {
            started_at_ms: Option<i64>,
            completed_at_ms: Option<i64>,
            started_active_ms: Option<u64>,
            completed_active_ms: Option<u64>,
            checklist_item_id: Option<&'a str>,
            id: &'a str,
            kind: &'a str,
            title: &'a str,
            command_shell: Option<&'a str>,
            output: &'static str,
            status: &'a str,
            failed: bool,
            change: &'a ProviderChangeSet,
            state: ToolState,
        }
        Projection {
            started_at_ms: self.started_at_ms,
            completed_at_ms: self.completed_at_ms,
            started_active_ms: self.started_active_ms,
            completed_active_ms: self.completed_active_ms,
            checklist_item_id: self.checklist_item_id.as_deref(),
            id: &self.id,
            kind: &self.kind,
            title: &self.title,
            command_shell: self.command_shell.as_deref(),
            output: "",
            status: &self.status,
            failed: self.failed,
            change: &self.change,
            state: self.state,
        }
    }

    /// Create a host-generated tool display record from an explicit typed lifecycle.
    pub(crate) fn projection(
        id: String,
        kind: String,
        title: String,
        state: ToolState,
        started_at_ms: Option<i64>,
        completed_at_ms: Option<i64>,
    ) -> Self {
        Self {
            started_at_ms,
            completed_at_ms,
            started_active_ms: None,
            completed_active_ms: None,
            checklist_item_id: None,
            id,
            kind,
            title,
            command_shell: None,
            output: Default::default(),
            status: state_label(state).into(),
            failed: state == ToolState::Failed,
            change: Default::default(),
            state,
        }
    }
    /// Copy heading metadata without retaining output or file-change payloads.
    pub(crate) fn heading(&self) -> Self {
        Self {
            started_at_ms: self.started_at_ms,
            completed_at_ms: self.completed_at_ms,
            started_active_ms: self.started_active_ms,
            completed_active_ms: self.completed_active_ms,
            checklist_item_id: None,
            id: self.id.clone(),
            kind: self.kind.clone(),
            title: self.title.clone(),
            command_shell: self.command_shell.clone(),
            output: Default::default(),
            status: self.status.clone(),
            failed: self.failed,
            change: Default::default(),
            state: self.state,
        }
    }
    /// Get observed execution time, frozen at the first terminal observation.
    ///
    /// A tool started on its exchange's tool clock excludes the approval and input waits
    /// that pause that clock; other tools fall back to wall time.
    pub fn elapsed_ms(&self, now: ToolInstant) -> Option<u64> {
        // A denied call never executed. Some providers announce a call as running before its
        // approval, so its recorded interval measures the wait, not execution.
        if self.state == ToolState::Denied {
            return None;
        }
        if let Some(start) = self.started_active_ms
            && let Some(end) = self.completed_active_ms.or_else(|| {
                (self.state == ToolState::Running)
                    .then_some(now.active_ms)
                    .flatten()
            })
        {
            return Some(end.saturating_sub(start));
        }
        let start = self.started_at_ms?;
        let end = self
            .completed_at_ms
            .or_else(|| (self.state == ToolState::Running).then_some(now.wall_ms))?;
        u64::try_from(end.saturating_sub(start).max(0)).ok()
    }
    /// Get the typed lifecycle without interpreting the display projection.
    pub fn state(&self) -> ToolState {
        self.state
    }
}

/// Store tool items in admission order under checked normalized identities.
#[derive(Debug, Default, Deserialize, Serialize)]
#[serde(try_from = "ToolStoreWire")]
pub struct ToolStore {
    order: Vec<ItemId>,
    item: HashMap<ItemId, ToolCall>,
    execution: HashMap<ItemId, ToolExecution>,
}

/// The lifecycle transition that the original exchange accepted for one tool.
#[derive(Clone, Copy, Debug)]
pub(crate) enum ToolLifecycle {
    Admitted,
    ExecutionStarted,
    Backgrounded,
    Completed,
}

/// Retain the exact fields a native tool metadata edit replaces.
#[derive(Debug)]
pub(crate) enum ToolMetadataChange {
    Descriptor {
        descriptor: Arc<ToolDescriptor>,
        title: String,
        shell: Option<String>,
    },
    Title {
        title: String,
        descriptor: Arc<ToolDescriptor>,
    },
    InputAppended {
        bytes: usize,
    },
    InputReplaced(String),
    Arguments(Arc<ToolDescriptor>),
    Changes(ProviderChangeSet),
}

impl ToolMetadataChange {
    /// Capture only the fields touched by accepted descriptor, title, input or file evidence.
    pub(crate) fn prepare(
        tool: &ToolCall,
        execution: &ToolExecution,
        event: &ItemEvent,
    ) -> Option<Self> {
        let ItemEvent::Tool { event } = event else {
            return None;
        };
        Some(match event {
            ToolItemEvent::DescriptorUpdated(_) => Self::descriptor(tool, execution),
            ToolItemEvent::TitleChanged(_) => Self::Title {
                title: tool.title.clone(),
                descriptor: Arc::clone(&execution.descriptor),
            },
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(_))) => {
                Self::InputAppended {
                    bytes: execution.input.len(),
                }
            }
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Replace(_))) => {
                Self::InputReplaced(execution.input.clone())
            }
            ToolItemEvent::Input(ToolInputUpdate::Arguments(_)) => {
                Self::Arguments(Arc::clone(&execution.descriptor))
            }
            ToolItemEvent::Changes(_) => Self::Changes(tool.change.clone()),
            ToolItemEvent::ExecutionStarted
            | ToolItemEvent::Backgrounded
            | ToolItemEvent::Output(_) => return None,
        })
    }

    fn descriptor(tool: &ToolCall, execution: &ToolExecution) -> Self {
        Self::Descriptor {
            descriptor: execution.descriptor.clone(),
            title: tool.title.clone(),
            shell: tool.command_shell.clone(),
        }
    }

    /// Check the original metadata fields without inspecting other tool events.
    pub(crate) fn matches(&self, tool: &ToolCall, execution: &ToolExecution) -> bool {
        match self {
            Self::Descriptor {
                descriptor,
                title,
                shell,
            } => {
                execution.descriptor == *descriptor
                    && tool.title == *title
                    && tool.command_shell == *shell
            }
            Self::Title { title, descriptor } => {
                tool.title == *title && execution.descriptor.title == descriptor.title
            }
            Self::InputAppended { bytes } => execution.input.len() == *bytes,
            Self::InputReplaced(input) => execution.input == *input,
            Self::Arguments(descriptor) => execution.descriptor.arguments == descriptor.arguments,
            Self::Changes(changes) => tool.change == *changes,
        }
    }

    /// Classify evidence which updates native arguments without changing transcript rows.
    pub(crate) fn is_input_only(&self) -> bool {
        matches!(
            self,
            Self::InputAppended { .. } | Self::InputReplaced(_) | Self::Arguments(_)
        )
    }
}

/// Validate persisted identities and native outcomes before restoring a tool owner.
#[derive(Debug, thiserror::Error)]
enum ToolStoreLoadError {
    #[error("tool store contains duplicate, missing, or conflicting item identities")]
    Identity,
    #[error("tool store changes an item's original normalized turn owner")]
    Owner,
    #[error("tool store changes an item's immutable native type")]
    ItemType,
    #[error("tool store contains contradictory lifecycle or timing observations")]
    Lifecycle,
    #[error("tool store contains a conflicting retained native final snapshot")]
    FinalSnapshot,
}

#[derive(Deserialize)]
struct ToolStoreWire {
    order: Vec<ItemId>,
    item: HashMap<ItemId, ToolCall>,
    execution: HashMap<ItemId, ToolExecution>,
}

impl TryFrom<ToolStoreWire> for ToolStore {
    type Error = ToolStoreLoadError;

    /// Validate all related maps before publishing a restored native tool store.
    fn try_from(wire: ToolStoreWire) -> Result<Self, Self::Error> {
        let ToolStoreWire {
            order,
            item,
            execution,
        } = wire;
        if order.len() != item.len() || item.len() != execution.len() {
            return Err(ToolStoreLoadError::Identity);
        }
        let mut seen = std::collections::HashSet::new();
        let mut original_owner = None;
        for id in &order {
            if !seen.insert(id) {
                return Err(ToolStoreLoadError::Identity);
            }
            let tool = item.get(id).ok_or(ToolStoreLoadError::Identity)?;
            let native = execution.get(id).ok_or(ToolStoreLoadError::Identity)?;
            if tool.id != id.as_str() || native.item_id != *id {
                return Err(ToolStoreLoadError::Identity);
            }
            if native.address.thread_id != native.address.scope.owner().thread_id()
                || native.address.scope.turn_id().as_ref() != Ok(&native.address.turn_id)
                || original_owner.is_some_and(|owner| owner != &native.address)
            {
                return Err(ToolStoreLoadError::Owner);
            }
            original_owner = Some(&native.address);
            if tool.kind != native.kind.label() {
                return Err(ToolStoreLoadError::ItemType);
            }
            if tool.status != state_label(tool.state)
                || tool.failed != (tool.state == ToolState::Failed)
                || tool.title != native.descriptor.title
                || tool.command_shell != command_shell(&native.descriptor)
                || tool
                    .completed_at_ms
                    .zip(tool.started_at_ms)
                    .is_some_and(|(end, start)| end < start)
            {
                return Err(ToolStoreLoadError::Lifecycle);
            }
            let expected = match &native.outcome {
                None => ToolState::Running,
                Some(ToolOutcome::Succeeded) => ToolState::Completed,
                Some(ToolOutcome::Failed { .. }) => ToolState::Failed,
                Some(ToolOutcome::Denied { .. }) => ToolState::Denied,
                Some(ToolOutcome::Cancelled) => ToolState::Cancelled,
                Some(ToolOutcome::Interrupted) => ToolState::Interrupted,
            };
            if tool.state != expected
                || (tool.state == ToolState::Running) != tool.completed_at_ms.is_none()
                || native.lifetime == ToolExecutionLifetime::Background
                    && (native.kind != ToolKind::CommandExecution || tool.started_at_ms.is_none())
            {
                return Err(ToolStoreLoadError::Lifecycle);
            }
            if let Some(snapshot) = &native.final_snapshot
                && native.outcome.as_ref() != Some(&snapshot.outcome)
            {
                return Err(ToolStoreLoadError::FinalSnapshot);
            }
        }
        Ok(Self {
            order,
            item,
            execution,
        })
    }
}

/// Preserve the immutable tool item type admitted by its start event.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ToolKind {
    CommandExecution,
    FileChange,
    ToolCall,
}

impl ToolKind {
    /// Get the heading kind used by the transcript renderer.
    pub(crate) fn label(self) -> &'static str {
        match self {
            Self::CommandExecution => "command",
            Self::FileChange => "file_change",
            Self::ToolCall => "tool_call",
        }
    }
}

/// Preserve provider-confirmed work lifetime independently of turn status.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
enum ToolExecutionLifetime {
    Foreground,
    Background,
}

/// Retain one item's original owner, descriptor, arguments, and native outcome.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "ToolExecutionWire")]
pub struct ToolExecution {
    pub address: TurnAddress,
    pub item_id: ItemId,
    pub descriptor: Arc<ToolDescriptor>,
    pub input: String,
    pub outcome: Option<ToolOutcome>,
    kind: ToolKind,
    initial_descriptor: Arc<ToolDescriptor>,
    final_snapshot: Option<Arc<ToolCompletionEvidence>>,
    lifetime: ToolExecutionLifetime,
}

/// Preserve exact native completion identity without duplicating its saved output bytes.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
struct ToolCompletionEvidence {
    outcome: ToolOutcome,
    descriptor: Option<ToolDescriptor>,
    output_digest: Option<String>,
    changes: ProviderChangeSet,
}

impl From<&ToolCompletion> for ToolCompletionEvidence {
    fn from(completion: &ToolCompletion) -> Self {
        Self {
            outcome: completion.outcome.clone(),
            descriptor: completion.descriptor.clone(),
            output_digest: completion
                .output
                .as_ref()
                .map(|output| crate::plan::digest(output.as_bytes())),
            changes: completion.changes.clone(),
        }
    }
}

/// Certify the indexed tool fields consumed or replaced by a native transition.
#[derive(Debug)]
pub(crate) struct ToolTransitionPredecessor {
    state: ToolState,
    started_at_ms: Option<i64>,
    started_active_ms: Option<u64>,
    completed_at_ms: Option<i64>,
    completed_active_ms: Option<u64>,
    lifetime: ToolExecutionLifetime,
    outcome: Option<ToolOutcome>,
    has_final_snapshot: bool,
    metadata: Option<ToolMetadataChange>,
    completion_changes: Option<ProviderChangeSet>,
}

impl ToolTransitionPredecessor {
    /// Capture the retained lifecycle and the exact metadata that evidence can replace.
    pub(crate) fn capture(tool: &ToolCall, execution: &ToolExecution, event: &ItemEvent) -> Self {
        let (metadata, completion_changes) = if let ItemEvent::Completed(completion) = event {
            let completion = finish_tool(completion).map(|(_, completion)| completion);
            let metadata = completion
                .filter(|completion| completion.descriptor.is_some())
                .map(|_| ToolMetadataChange::descriptor(tool, execution));
            let changes = completion
                .filter(|completion| !completion.changes.is_empty())
                .map(|_| tool.change.clone());
            (metadata, changes)
        } else {
            (ToolMetadataChange::prepare(tool, execution, event), None)
        };
        Self {
            state: tool.state,
            started_at_ms: tool.started_at_ms,
            started_active_ms: tool.started_active_ms,
            completed_at_ms: tool.completed_at_ms,
            completed_active_ms: tool.completed_active_ms,
            lifetime: execution.lifetime,
            outcome: execution.outcome.clone(),
            has_final_snapshot: execution.final_snapshot.is_some(),
            metadata,
            completion_changes,
        }
    }

    /// Check whether the projected tool retains the committed transition's predecessor.
    pub(crate) fn matches(&self, tool: &ToolCall, execution: &ToolExecution) -> bool {
        tool.state == self.state
            && tool.started_at_ms == self.started_at_ms
            && tool.started_active_ms == self.started_active_ms
            && tool.completed_at_ms == self.completed_at_ms
            && tool.completed_active_ms == self.completed_active_ms
            && execution.lifetime == self.lifetime
            && execution.outcome == self.outcome
            && execution.final_snapshot.is_some() == self.has_final_snapshot
            && self
                .metadata
                .as_ref()
                .is_none_or(|metadata| metadata.matches(tool, execution))
            && self
                .completion_changes
                .as_ref()
                .is_none_or(|changes| tool.change == *changes)
    }
}

/// Restore one tool's projected and native lifecycle after a failed commit.
pub(crate) struct ToolFinishUndo {
    completed_at_ms: Option<i64>,
    completed_active_ms: Option<u64>,
    status: String,
    failed: bool,
    outcome: Option<ToolOutcome>,
}

/// Keep the prior fields changed by a staged checklist tool event.
pub(crate) struct ChecklistToolEventUndo(ChecklistToolEventFields);

enum ChecklistToolEventFields {
    Output(super::ToolOutputText),
    Started {
        wall_ms: Option<i64>,
        active_ms: Option<u64>,
    },
    Lifetime(ToolExecutionLifetime),
}

/// Settle only the execution and timing of a tool interrupted by its native turn.
#[derive(Debug)]
pub(crate) struct ToolTurnFinish {
    pub call: super::ToolAddress,
    pub previous_background: bool,
    pub started_at_ms: Option<i64>,
    pub started_active_ms: Option<u64>,
    previous_completed_at_ms: Option<i64>,
    previous_completed_active_ms: Option<u64>,
    previous_outcome: Option<ToolOutcome>,
    pub completed_at_ms: Option<i64>,
    pub completed_active_ms: Option<u64>,
    pub outcome: ToolOutcome,
}

impl ToolTurnFinish {
    pub(crate) fn is_required(
        tool: &ToolCall,
        execution: &ToolExecution,
        outcome: super::TurnOutcome,
    ) -> bool {
        tool.state == ToolState::Running
            && (!matches!(outcome, super::TurnOutcome::Completed { .. })
                || execution.lifetime != ToolExecutionLifetime::Background)
    }

    pub(crate) fn prepare(
        tool: &ToolCall,
        execution: &ToolExecution,
        outcome: super::TurnOutcome,
        now: ToolInstant,
    ) -> Option<Self> {
        if !Self::is_required(tool, execution, outcome) {
            return None;
        }
        let outcome = turn_tool_outcome(execution.lifetime, outcome)?;
        let (completed_at_ms, completed_active_ms) = settlement_time(tool, now);
        Some(Self {
            call: super::ToolAddress {
                turn: execution.address.clone(),
                item_id: execution.item_id.clone(),
            },
            previous_background: execution.is_running_background(tool),
            started_at_ms: tool.started_at_ms,
            started_active_ms: tool.started_active_ms,
            previous_completed_at_ms: tool.completed_at_ms,
            previous_completed_active_ms: tool.completed_active_ms,
            previous_outcome: execution.outcome.clone(),
            completed_at_ms,
            completed_active_ms,
            outcome,
        })
    }

    pub(crate) fn can_apply(&self, tool: &ToolCall, execution: &ToolExecution) -> bool {
        tool.id == self.call.item_id.as_str()
            && execution.item_id == self.call.item_id
            && execution.address == self.call.turn
            && tool.state == ToolState::Running
            && execution.is_running_background(tool) == self.previous_background
            && tool.started_at_ms == self.started_at_ms
            && tool.started_active_ms == self.started_active_ms
            && tool.completed_at_ms == self.previous_completed_at_ms
            && tool.completed_active_ms == self.previous_completed_active_ms
            && execution.outcome == self.previous_outcome
    }

    pub(crate) fn apply(&self, tool: &mut ToolCall, execution: &mut ToolExecution) {
        debug_assert!(self.can_apply(tool, execution));
        tool.completed_at_ms = self.completed_at_ms;
        tool.completed_active_ms = self.completed_active_ms;
        retain_outcome(tool, execution, self.outcome.clone());
    }
}

#[derive(Deserialize)]
struct ToolExecutionWire {
    address: TurnAddress,
    item_id: ItemId,
    descriptor: Arc<ToolDescriptor>,
    input: String,
    outcome: Option<ToolOutcome>,
    kind: ToolKind,
    initial_descriptor: Arc<ToolDescriptor>,
    final_snapshot: Option<Arc<ToolCompletionEvidence>>,
    lifetime: ToolExecutionLifetime,
}

impl TryFrom<ToolExecutionWire> for ToolExecution {
    type Error = ToolStoreLoadError;

    /// Validate original normalized ownership and retained native terminal evidence on load.
    fn try_from(wire: ToolExecutionWire) -> Result<Self, Self::Error> {
        let ToolExecutionWire {
            address,
            item_id,
            descriptor,
            input,
            outcome,
            kind,
            initial_descriptor,
            final_snapshot,
            lifetime,
        } = wire;
        if address.thread_id != address.scope.owner().thread_id()
            || address.scope.turn_id().as_ref() != Ok(&address.turn_id)
        {
            return Err(ToolStoreLoadError::Owner);
        }
        if lifetime == ToolExecutionLifetime::Background && kind != ToolKind::CommandExecution {
            return Err(ToolStoreLoadError::ItemType);
        }
        if let Some(snapshot) = &final_snapshot
            && outcome.as_ref() != Some(&snapshot.outcome)
        {
            return Err(ToolStoreLoadError::FinalSnapshot);
        }
        let descriptor = if descriptor == initial_descriptor {
            Arc::clone(&initial_descriptor)
        } else {
            descriptor
        };
        Ok(Self {
            address,
            item_id,
            descriptor,
            input,
            outcome,
            kind,
            initial_descriptor,
            final_snapshot,
            lifetime,
        })
    }
}

impl ToolStore {
    /// Retain the previous stream or execution fields that this event can change.
    pub(crate) fn stage_checklist_event(
        &self,
        item: &ItemId,
        event: &ItemEvent,
    ) -> Option<ChecklistToolEventUndo> {
        let ItemEvent::Tool { event } = event else {
            return None;
        };
        let tool = self.get_item(item)?;
        let previous = match event {
            ToolItemEvent::Output(_) => ChecklistToolEventFields::Output(tool.output.clone()),
            ToolItemEvent::ExecutionStarted => ChecklistToolEventFields::Started {
                wall_ms: tool.started_at_ms,
                active_ms: tool.started_active_ms,
            },
            ToolItemEvent::Backgrounded => {
                ChecklistToolEventFields::Lifetime(self.execution[item].lifetime)
            }
            ToolItemEvent::DescriptorUpdated(_)
            | ToolItemEvent::TitleChanged(_)
            | ToolItemEvent::Input(_)
            | ToolItemEvent::Changes(_) => return None,
        };
        Some(ChecklistToolEventUndo(previous))
    }

    /// Restore the staged fields without touching an unrelated tool or output prefix.
    pub(crate) fn restore_checklist_event(&mut self, item: &ItemId, undo: ChecklistToolEventUndo) {
        let tool = self.item.get_mut(item).expect("staged checklist tool");
        match undo.0 {
            ChecklistToolEventFields::Output(output) => tool.output = output,
            ChecklistToolEventFields::Started { wall_ms, active_ms } => {
                tool.started_at_ms = wall_ms;
                tool.started_active_ms = active_ms;
            }
            ChecklistToolEventFields::Lifetime(lifetime) => {
                self.execution
                    .get_mut(item)
                    .expect("staged checklist execution")
                    .lifetime = lifetime;
            }
        }
    }

    /// Remove one staged admission from the tail of its commentary group.
    pub(crate) fn restore_tail_admission(&mut self, item: &ItemId) -> ToolCall {
        assert_eq!(self.order.pop().as_ref(), Some(item));
        self.execution.remove(item).expect("admitted execution");
        self.item.remove(item).expect("admitted tool")
    }

    /// Copy the committed metadata fields into the retained tool with the same predecessor.
    pub(crate) fn project_metadata(
        &mut self,
        item: &ItemId,
        change: &ToolMetadataChange,
        source: &ToolCall,
        evidence: &ToolExecution,
    ) {
        let tool = self.item.get_mut(item).expect("indexed tool projection");
        let execution = self
            .execution
            .get_mut(item)
            .expect("indexed tool execution");
        match change {
            ToolMetadataChange::Descriptor { .. } => {
                tool.title.clone_from(&source.title);
                tool.command_shell.clone_from(&source.command_shell);
                execution.descriptor.clone_from(&evidence.descriptor);
            }
            ToolMetadataChange::Title { descriptor, .. } => {
                tool.title.clone_from(&source.title);
                if Arc::ptr_eq(&execution.descriptor, descriptor) {
                    execution.descriptor.clone_from(&evidence.descriptor);
                } else if execution.descriptor.title != evidence.descriptor.title {
                    Arc::make_mut(&mut execution.descriptor)
                        .title
                        .clone_from(&evidence.descriptor.title);
                }
            }
            ToolMetadataChange::InputAppended { bytes } => {
                execution.input.push_str(&evidence.input[*bytes..])
            }
            ToolMetadataChange::InputReplaced(_) => execution.input.clone_from(&evidence.input),
            ToolMetadataChange::Arguments(descriptor) => {
                if Arc::ptr_eq(&execution.descriptor, descriptor) {
                    execution.descriptor.clone_from(&evidence.descriptor);
                } else if execution.descriptor.arguments != evidence.descriptor.arguments {
                    Arc::make_mut(&mut execution.descriptor)
                        .arguments
                        .clone_from(&evidence.descriptor.arguments);
                }
            }
            ToolMetadataChange::Changes(_) => tool.change.clone_from(&source.change),
        }
        tool.checklist_item_id.clone_from(&source.checklist_item_id);
    }

    /// Restore the prior fields after an addressed metadata write was rejected.
    pub(crate) fn restore_metadata(&mut self, item: &ItemId, change: &ToolMetadataChange) {
        let tool = self.item.get_mut(item).expect("indexed tool projection");
        let execution = self
            .execution
            .get_mut(item)
            .expect("indexed tool execution");
        match change {
            ToolMetadataChange::Descriptor {
                descriptor,
                title,
                shell,
            } => {
                tool.title.clone_from(title);
                tool.command_shell.clone_from(shell);
                execution.descriptor.clone_from(descriptor);
            }
            ToolMetadataChange::Title { title, descriptor } => {
                tool.title.clone_from(title);
                execution.descriptor.clone_from(descriptor);
            }
            ToolMetadataChange::InputAppended { bytes } => execution.input.truncate(*bytes),
            ToolMetadataChange::InputReplaced(input) => execution.input.clone_from(input),
            ToolMetadataChange::Arguments(descriptor) => {
                execution.descriptor.clone_from(descriptor)
            }
            ToolMetadataChange::Changes(changes) => tool.change.clone_from(changes),
        }
    }

    /// Capture only the newly admitted item for installation in its projected turn.
    pub(crate) fn project_admission(&self, item: &ItemId, defer_output: bool) -> Self {
        let source = &self.item[item];
        let tool = if defer_output {
            let mut tool = source.heading();
            tool.checklist_item_id.clone_from(&source.checklist_item_id);
            tool.change.clone_from(&source.change);
            tool
        } else {
            source.clone()
        };
        Self {
            order: vec![item.clone()],
            item: HashMap::from([(item.clone(), tool)]),
            execution: HashMap::from([(item.clone(), self.execution[item].clone())]),
        }
    }

    /// Apply a committed transition without copying input, output, or changes it did not update.
    pub(crate) fn project_lifecycle(
        &mut self,
        item: &ItemId,
        lifecycle: ToolLifecycle,
        source: &Self,
        defer_output: bool,
    ) {
        let tool = self.item.get_mut(item).expect("projected tool");
        let execution = self.execution.get_mut(item).expect("projected execution");
        let next = &source.item[item];
        let evidence = &source.execution[item];
        tool.checklist_item_id.clone_from(&next.checklist_item_id);
        match lifecycle {
            ToolLifecycle::Admitted => unreachable!("admissions install a new record"),
            ToolLifecycle::ExecutionStarted => {
                tool.started_at_ms = next.started_at_ms;
                tool.started_active_ms = next.started_active_ms;
            }
            ToolLifecycle::Backgrounded => execution.lifetime = evidence.lifetime,
            ToolLifecycle::Completed => {
                let completion = evidence
                    .final_snapshot
                    .as_ref()
                    .expect("committed tool completion");
                tool.completed_at_ms = next.completed_at_ms;
                tool.completed_active_ms = next.completed_active_ms;
                tool.status.clone_from(&next.status);
                tool.failed = next.failed;
                tool.state = next.state;
                if completion.descriptor.is_some() {
                    execution.descriptor.clone_from(&evidence.descriptor);
                    tool.title.clone_from(&next.title);
                    tool.command_shell.clone_from(&next.command_shell);
                }
                if completion.output_digest.is_some() && !defer_output {
                    tool.output.clone_from(&next.output);
                }
                if !completion.changes.is_empty() {
                    tool.change.clone_from(&next.change);
                }
                execution.outcome.clone_from(&evidence.outcome);
                execution
                    .final_snapshot
                    .clone_from(&evidence.final_snapshot);
            }
        }
    }

    /// Borrow the tool identities in their original group order.
    pub(crate) fn item_order(&self) -> &[ItemId] {
        &self.order
    }

    /// Move newly prepared items into their commentary group.
    pub(crate) fn install(&mut self, mut admitted: Self) {
        self.order.append(&mut admitted.order);
        self.item.extend(admitted.item);
        self.execution.extend(admitted.execution);
    }

    /// Visit the projection and native evidence for each owned tool.
    pub(crate) fn history_records(&self) -> impl Iterator<Item = (&ToolCall, &ToolExecution)> {
        self.order
            .iter()
            .map(|id| (&self.item[id], &self.execution[id]))
    }

    /// Verify every admitted item retains the original turn selected by its containing exchange entry.
    pub(crate) fn belongs_to(&self, address: &TurnAddress) -> bool {
        self.execution
            .values()
            .all(|execution| &execution.address == address)
    }

    /// Visit tool projections in their native admission order.
    pub(crate) fn iter(&self) -> impl Iterator<Item = &ToolCall> {
        self.order.iter().filter_map(|id| self.item.get(id))
    }

    /// Restrict a history view to the tools requested in one conversational exchange.
    pub(crate) fn history_section(&self, items: &HashSet<&str>) -> Self {
        let mut section = Self::default();
        for id in self.order.iter().filter(|id| items.contains(id.as_str())) {
            section.order.push(id.clone());
            section.item.insert(id.clone(), self.item[id].clone());
            section
                .execution
                .insert(id.clone(), self.execution[id].clone());
        }
        section
    }
    /// Close one running tool unless normal completion leaves it in the background.
    pub(crate) fn stage_finish(
        &mut self,
        id: &ItemId,
        outcome: super::TurnOutcome,
        now: ToolInstant,
    ) -> Option<ToolFinishUndo> {
        let execution = self.execution.get_mut(id).expect("admitted tool execution");
        let terminal = turn_tool_outcome(execution.lifetime, outcome)?;
        let tool = self.item.get_mut(id).expect("admitted tool projection");
        assert_eq!(tool.state, ToolState::Running);
        let undo = ToolFinishUndo {
            completed_at_ms: tool.completed_at_ms,
            completed_active_ms: tool.completed_active_ms,
            status: std::mem::take(&mut tool.status),
            failed: tool.failed,
            outcome: execution.outcome.take(),
        };
        settle(tool, execution, terminal, now);
        Some(undo)
    }

    /// Apply a prepared terminal transition in the item's existing owner.
    pub(crate) fn apply_turn_finish(&mut self, finish: &ToolTurnFinish) {
        let id = &finish.call.item_id;
        let tool = self.item.get_mut(id).expect("prepared tool projection");
        let execution = self.execution.get_mut(id).expect("prepared tool execution");
        finish.apply(tool, execution);
    }

    /// Restore a running tool's lifecycle without copying its descriptor or output.
    pub(crate) fn restore_finish(&mut self, id: &ItemId, undo: ToolFinishUndo) {
        let tool = self.item.get_mut(id).expect("staged tool projection");
        tool.state = ToolState::Running;
        tool.completed_at_ms = undo.completed_at_ms;
        tool.completed_active_ms = undo.completed_active_ms;
        tool.status = undo.status;
        tool.failed = undo.failed;
        self.execution
            .get_mut(id)
            .expect("staged tool execution")
            .outcome = undo.outcome;
    }
    /// Interrupt proven background work when exclusive recovery finds no native runtime owner.
    pub(crate) fn interrupt_detached_background(
        &mut self,
        observed_at: ToolInstant,
    ) -> Result<bool, crate::provider::ProviderError> {
        let mut changed = false;
        for (id, execution) in &mut self.execution {
            let tool = self
                .item
                .get_mut(id)
                .expect("each admitted execution owns a projection");
            if execution.lifetime == ToolExecutionLifetime::Background
                && tool.state == ToolState::Running
            {
                settle(tool, execution, ToolOutcome::Interrupted, observed_at);
                changed = true;
            }
        }
        Ok(changed)
    }
    /// Attribute a call once without moving historical ownership.
    pub(crate) fn attribute(&mut self, id: &ItemId, checklist_item_id: &str) -> bool {
        let Some(tool) = self.item.get_mut(id) else {
            return false;
        };
        if tool.checklist_item_id.is_some() {
            return false;
        }
        tool.checklist_item_id = Some(checklist_item_id.to_owned());
        true
    }

    /// Restore an attribution staged by a rejected structural history write.
    pub(crate) fn restore_attribution(&mut self, id: &ItemId, checklist_item_id: &str) {
        let tool = self.item.get_mut(id).expect("staged tool attribution");
        assert_eq!(tool.checklist_item_id.as_deref(), Some(checklist_item_id));
        tool.checklist_item_id = None;
    }
    /// Apply one typed item event atomically under its original turn and immutable item type.
    pub(crate) fn record_item(
        &mut self,
        address: &TurnAddress,
        item_id: &ItemId,
        event: &ItemEvent,
        now: ToolInstant,
    ) -> Result<bool, crate::provider::ProviderError> {
        let (execution, tool) = match self.execution.get_mut(item_id) {
            Some(execution) if &execution.address == address => (
                execution,
                self.item
                    .get_mut(item_id)
                    .expect("each execution owns a projection"),
            ),
            Some(_) => return Err(protocol()),
            None => {
                let ItemEvent::Started(start) = event else {
                    return Err(protocol());
                };
                let (kind, descriptor) = start_tool(start).ok_or_else(protocol)?;
                let descriptor = Arc::new(descriptor.clone());
                let execution = ToolExecution {
                    address: address.clone(),
                    item_id: item_id.clone(),
                    descriptor: Arc::clone(&descriptor),
                    input: String::new(),
                    outcome: None,
                    kind,
                    initial_descriptor: Arc::clone(&descriptor),
                    final_snapshot: None,
                    lifetime: ToolExecutionLifetime::Foreground,
                };
                let tool = ToolCall {
                    started_at_ms: None,
                    completed_at_ms: None,
                    started_active_ms: None,
                    completed_active_ms: None,
                    checklist_item_id: None,
                    id: item_id.to_string(),
                    kind: kind.label().into(),
                    title: descriptor.title.clone(),
                    command_shell: command_shell(&descriptor),
                    output: Default::default(),
                    status: "running".into(),
                    failed: false,
                    change: Default::default(),
                    state: ToolState::Running,
                };
                self.order.push(item_id.clone());
                self.execution.insert(item_id.clone(), execution);
                self.item.insert(item_id.clone(), tool);
                return Ok(true);
            }
        };
        execution.record(tool, event, now)
    }
    /// Get a display projection by its normalized identity spelling.
    pub(crate) fn get(&self, id: &str) -> Option<&ToolCall> {
        self.item.get(id)
    }
    /// Get the projection of an already normalized item.
    pub(crate) fn get_item(&self, id: &ItemId) -> Option<&ToolCall> {
        self.item.get(id)
    }
    /// Extend the display projection only when its committed byte offset matches.
    pub(crate) fn append_projected_output(
        &mut self,
        id: &ItemId,
        offset: usize,
        text: &str,
    ) -> bool {
        let Some(tool) = self
            .item
            .get_mut(id)
            .filter(|tool| tool.output.len() == offset)
        else {
            return false;
        };
        tool.output.push_str(text);
        true
    }

    /// Install authoritative output on one retained tool without altering lifecycle evidence.
    pub(crate) fn replace_projected_output(
        &mut self,
        item: &ItemId,
        output: &super::ToolOutputText,
    ) {
        self.item
            .get_mut(item)
            .expect("projected tool")
            .output
            .clone_from(output);
    }

    /// Install an already committed record while retaining its existing output when appropriate.
    pub(crate) fn project_record(
        &mut self,
        item: &ItemId,
        mut tool: ToolCall,
        execution: ToolExecution,
        defer_output: bool,
    ) {
        let previous = self.item.get_mut(item).expect("projected tool");
        if defer_output || !execution.has_output_snapshot() {
            tool.output = std::mem::take(&mut previous.output);
        }
        *previous = tool;
        *self.execution.get_mut(item).expect("projected execution") = execution;
    }
    /// Get retained execution metadata by its normalized identity spelling.
    pub fn execution(&self, id: &str) -> Option<&ToolExecution> {
        self.execution.get(id)
    }
    /// Permit late completion only for the original running background item.
    pub(crate) fn accepts_background_completion(
        &self,
        address: &TurnAddress,
        item_id: &ItemId,
    ) -> bool {
        self.execution.get(item_id).is_some_and(|execution| {
            execution.address == *address
                && self
                    .item
                    .get(item_id)
                    .is_some_and(|tool| execution.is_running_background(tool))
        })
    }
}

impl ToolExecution {
    /// Validate a repeated start against the tool's original family and descriptor.
    pub(crate) fn replay_provider_start(
        &self,
        start: &ItemStart,
    ) -> Result<(), crate::provider::ProviderError> {
        let (kind, descriptor) = start_tool(start).ok_or_else(protocol)?;
        if kind != self.kind || descriptor != self.initial_descriptor.as_ref() {
            return Err(protocol());
        }
        Ok(())
    }

    /// Apply native evidence to one retained item under the normal turn reducer's policy.
    pub(crate) fn record_existing(
        &mut self,
        tool: &mut ToolCall,
        call: &super::ToolAddress,
        event: &ItemEvent,
        now: ToolInstant,
        turn_running: bool,
    ) -> anyhow::Result<bool> {
        if self.address != call.turn
            || self.item_id != call.item_id
            || tool.id != call.item_id.as_str()
        {
            return Err(protocol().into());
        }
        anyhow::ensure!(
            turn_running || self.accepts_event_after_turn(tool, event),
            "completed turn rejects tool events"
        );
        Ok(self.record(tool, event, now)?)
    }

    /// Admit late native updates only while certified background work still runs.
    pub(crate) fn accepts_event_after_turn(&self, tool: &ToolCall, event: &ItemEvent) -> bool {
        matches!(event, ItemEvent::Tool { .. } | ItemEvent::Completed(_))
            && self.is_running_background(tool)
    }

    /// Apply evidence to the original certified background command after its turn settled.
    pub(crate) fn record_settled(
        &mut self,
        tool: &mut ToolCall,
        call: &super::ToolAddress,
        event: &ItemEvent,
        now: ToolInstant,
    ) -> anyhow::Result<bool> {
        anyhow::ensure!(
            self.address == call.turn
                && self.item_id == call.item_id
                && tool.id == call.item_id.as_str(),
            "stored background tool disagrees with its address"
        );
        let completing = matches!(event, ItemEvent::Completed(_));
        let metadata = matches!(event, ItemEvent::Tool { event } if !matches!(event, ToolItemEvent::Output(_)));
        anyhow::ensure!(
            self.lifetime == ToolExecutionLifetime::Background
                && self.kind == ToolKind::CommandExecution
                && tool.started_at_ms.is_some()
                && (tool.state == ToolState::Running
                    || (completing && self.final_snapshot.is_some()))
                && (metadata || completing),
            "completed turn rejects tool events"
        );
        Ok(self.record(tool, event, now)?)
    }

    fn record(
        &mut self,
        tool: &mut ToolCall,
        event: &ItemEvent,
        now: ToolInstant,
    ) -> Result<bool, crate::provider::ProviderError> {
        match event {
            ItemEvent::Started(start) => {
                self.replay_provider_start(start)?;
                return Ok(false);
            }
            ItemEvent::Tool { event } => match event {
                ToolItemEvent::DescriptorUpdated(descriptor) => {
                    self.retain_descriptor(descriptor);
                    tool.title.clone_from(&descriptor.title);
                    tool.command_shell = command_shell(descriptor);
                }
                ToolItemEvent::TitleChanged(title) => {
                    tool.title.clone_from(title);
                    if self.descriptor.title != *title {
                        Arc::make_mut(&mut self.descriptor).title.clone_from(title);
                    }
                }
                ToolItemEvent::Input(update) => match update {
                    ToolInputUpdate::Text(TextUpdate::Append(text)) => self.input.push_str(text),
                    ToolInputUpdate::Text(TextUpdate::Replace(text)) => self.input.clone_from(text),
                    ToolInputUpdate::Arguments(arguments) => {
                        if self.descriptor.arguments != *arguments {
                            Arc::make_mut(&mut self.descriptor).arguments = arguments.clone();
                        }
                    }
                },
                ToolItemEvent::ExecutionStarted => {
                    if tool.state != ToolState::Running {
                        return Err(protocol());
                    }
                    if tool.started_at_ms.is_some() {
                        return Ok(false);
                    }
                    tool.started_at_ms = Some(now.wall_ms);
                    tool.started_active_ms = now.active_ms;
                }
                ToolItemEvent::Backgrounded => {
                    if self.kind != ToolKind::CommandExecution
                        || tool.state != ToolState::Running
                        || tool.started_at_ms.is_none()
                    {
                        return Err(protocol());
                    }
                    if self.lifetime == ToolExecutionLifetime::Background {
                        return Ok(false);
                    }
                    self.lifetime = ToolExecutionLifetime::Background;
                }
                ToolItemEvent::Output(TextUpdate::Append(text)) => {
                    if text.is_empty() {
                        return Ok(false);
                    }
                    tool.output.push_str(text);
                }
                ToolItemEvent::Output(TextUpdate::Replace(text)) => tool.output.replace(text),
                ToolItemEvent::Changes(changes) => tool.change.clone_from(changes),
            },
            ItemEvent::Completed(completion) => return self.complete(tool, completion, now),
            ItemEvent::Message { .. } => return Err(protocol()),
        }
        Ok(true)
    }

    fn complete(
        &mut self,
        tool: &mut ToolCall,
        completion: &ItemCompletion,
        now: ToolInstant,
    ) -> Result<bool, crate::provider::ProviderError> {
        let (kind, completion) = finish_tool(completion).ok_or_else(protocol)?;
        if kind != self.kind {
            return Err(protocol());
        }
        let evidence = ToolCompletionEvidence::from(completion);
        if let Some(previous) = &self.final_snapshot {
            if previous.as_ref() != &evidence {
                return Err(protocol());
            }
            return Ok(false);
        }
        if self
            .outcome
            .as_ref()
            .is_some_and(|outcome| *outcome != completion.outcome)
        {
            return Err(protocol());
        }
        if let Some(descriptor) = &completion.descriptor {
            self.retain_descriptor(descriptor);
            tool.title.clone_from(&descriptor.title);
            tool.command_shell = command_shell(descriptor);
        }
        if let Some(output) = &completion.output {
            tool.output.replace(output);
        }
        if !completion.changes.is_empty() {
            tool.change.clone_from(&completion.changes);
        }
        settle(tool, self, completion.outcome.clone(), now);
        self.final_snapshot = Some(Arc::new(evidence));
        Ok(true)
    }

    fn retain_descriptor(&mut self, descriptor: &ToolDescriptor) {
        if self.descriptor.as_ref() != descriptor {
            self.descriptor = if self.initial_descriptor.as_ref() == descriptor {
                Arc::clone(&self.initial_descriptor)
            } else {
                Arc::new(descriptor.clone())
            };
        }
    }

    /// Whether native completion supplied an authoritative replacement for streamed output.
    pub(crate) fn has_output_snapshot(&self) -> bool {
        self.final_snapshot
            .as_ref()
            .is_some_and(|snapshot| snapshot.output_digest.is_some())
    }

    /// Check that the provider certified this command and that it has no terminal state.
    pub(crate) fn is_running_background(&self, tool: &ToolCall) -> bool {
        self.lifetime == ToolExecutionLifetime::Background && tool.state == ToolState::Running
    }
}

/// Resolve only immutable tool starts; message items cannot enter this store.
fn start_tool(start: &ItemStart) -> Option<(ToolKind, &ToolDescriptor)> {
    match start {
        ItemStart::CommandExecution(descriptor) => Some((ToolKind::CommandExecution, descriptor)),
        ItemStart::FileChange(descriptor) => Some((ToolKind::FileChange, descriptor)),
        ItemStart::ToolCall(descriptor) => Some((ToolKind::ToolCall, descriptor)),
        ItemStart::UserMessage(_) | ItemStart::AgentMessage(_) | ItemStart::Reasoning(_) => None,
    }
}
/// Resolve only the matching tool completion alternatives.
fn finish_tool(completion: &ItemCompletion) -> Option<(ToolKind, &ToolCompletion)> {
    match completion {
        ItemCompletion::CommandExecution(completion) => {
            Some((ToolKind::CommandExecution, completion))
        }
        ItemCompletion::FileChange(completion) => Some((ToolKind::FileChange, completion)),
        ItemCompletion::ToolCall(completion) => Some((ToolKind::ToolCall, completion)),
        ItemCompletion::UserMessage(_)
        | ItemCompletion::AgentMessage(_)
        | ItemCompletion::Reasoning(_) => None,
    }
}
/// Project the immutable operation type at the display boundary.
/// Get the adapter-normalized shell without parsing raw arguments.
fn command_shell(descriptor: &ToolDescriptor) -> Option<String> {
    match &descriptor.semantics {
        forge_provider_api::tool::ToolSemantics::Command { shell, .. } => shell.clone(),
        forge_provider_api::tool::ToolSemantics::Read { .. }
        | forge_provider_api::tool::ToolSemantics::Other => None,
    }
}
/// Freeze the first terminal timestamp and update its display projection.
fn settle(
    tool: &mut ToolCall,
    execution: &mut ToolExecution,
    outcome: ToolOutcome,
    now: ToolInstant,
) {
    (tool.completed_at_ms, tool.completed_active_ms) = settlement_time(tool, now);
    retain_outcome(tool, execution, outcome);
}

fn turn_tool_outcome(
    lifetime: ToolExecutionLifetime,
    outcome: super::TurnOutcome,
) -> Option<ToolOutcome> {
    match outcome {
        super::TurnOutcome::Completed { .. } if lifetime == ToolExecutionLifetime::Background => {
            None
        }
        super::TurnOutcome::Failed { error, .. } => Some(ToolOutcome::Failed {
            diagnostic: crate::provider::ToolDiagnostic {
                kind: error.kind(),
                message: forge_provider_api::SanitizedMessage::new(
                    "Provider execution failed before tool completion",
                )
                .expect("static diagnostic is nonempty"),
            },
        }),
        super::TurnOutcome::Completed { .. } | super::TurnOutcome::Interrupted => {
            Some(ToolOutcome::Interrupted)
        }
    }
}

fn settlement_time(tool: &ToolCall, now: ToolInstant) -> (Option<i64>, Option<u64>) {
    if tool.completed_at_ms.is_some() {
        return (tool.completed_at_ms, tool.completed_active_ms);
    }
    let wall = now.wall_ms.max(tool.started_at_ms.unwrap_or(now.wall_ms));
    let active = tool
        .started_active_ms
        .zip(now.active_ms)
        .map(|(start, end)| end.max(start));
    (Some(wall), active)
}

fn retain_outcome(tool: &mut ToolCall, execution: &mut ToolExecution, outcome: ToolOutcome) {
    let (state, status) = match &outcome {
        ToolOutcome::Succeeded => (ToolState::Completed, "completed"),
        ToolOutcome::Failed { .. } => (ToolState::Failed, "failed"),
        ToolOutcome::Denied { .. } => (ToolState::Denied, "denied"),
        ToolOutcome::Cancelled => (ToolState::Cancelled, "cancelled"),
        ToolOutcome::Interrupted => (ToolState::Interrupted, "interrupted"),
    };
    tool.state = state;
    tool.status = status.into();
    tool.failed = state == ToolState::Failed;
    execution.outcome = Some(outcome);
}
/// Project an explicit lifecycle to its canonical display spelling.
fn state_label(state: ToolState) -> &'static str {
    match state {
        ToolState::Running => "running",
        ToolState::Completed => "completed",
        ToolState::Failed => "failed",
        ToolState::Denied => "denied",
        ToolState::Cancelled => "cancelled",
        ToolState::Interrupted => "interrupted",
    }
}
/// Classify a contradictory normalized item observation without retaining native payloads.
fn protocol() -> crate::provider::ProviderError {
    crate::provider::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::Protocol,
    ))
}
