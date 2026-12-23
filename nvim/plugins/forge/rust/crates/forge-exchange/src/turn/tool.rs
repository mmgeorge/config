use super::ToolOutputText;
use forge_provider_api::{
    ItemCompletion, ItemEvent, ItemId, ItemStart, TextUpdate, ToolCompletion, ToolDescriptor,
    ToolInputUpdate, ToolItemEvent,
};
use forge_provider_api::{ProviderChangeSet, ToolOutcome, TurnAddress};
use forge_thread_identity::ScopeOwner;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::{Arc, OnceLock};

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
    Unknown,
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
    pub id: String,
    pub kind: String,
    pub title: String,
    pub command_shell: Option<String>,
    pub output: super::ToolOutputText,
    pub status: String,
    pub failed: bool,
    pub change: ProviderChangeSet,
    state: ToolState,
    #[serde(skip)]
    saved_diagnostic: Option<String>,
}

#[derive(Deserialize)]
struct ToolCallWire {
    started_at_ms: Option<i64>,
    completed_at_ms: Option<i64>,
    #[serde(default)]
    started_active_ms: Option<u64>,
    #[serde(default)]
    completed_active_ms: Option<u64>,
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
            id,
            kind,
            title,
            command_shell,
            output,
            status,
            failed,
            change,
            state,
            saved_diagnostic: None,
        })
    }
}

/// Compare retained facts independently of the storage handle and read diagnostics.
impl PartialEq for ToolCall {
    fn eq(&self, other: &Self) -> bool {
        self.started_at_ms == other.started_at_ms
            && self.completed_at_ms == other.completed_at_ms
            && self.started_active_ms == other.started_active_ms
            && self.completed_active_ms == other.completed_active_ms
            && self.id == other.id
            && self.kind == other.kind
            && self.title == other.title
            && self.command_shell == other.command_shell
            && self.output == other.output
            && self.status == other.status
            && self.failed == other.failed
            && self.change == other.change
            && self.state == other.state
    }
}

impl ToolCall {
    /// Get the diagnostic persisted with historical tool display facts.
    pub fn saved_diagnostic(&self) -> Option<&str> {
        self.saved_diagnostic.as_deref()
    }

    /// Restore the saved display diagnostic independently of the native result.
    pub fn set_saved_diagnostic(&mut self, diagnostic: Option<String>) {
        self.saved_diagnostic = diagnostic;
    }

    /// Create a host-generated tool display record from an explicit typed lifecycle.
    pub fn projection(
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
            id,
            kind,
            title,
            command_shell: None,
            output: Default::default(),
            status: state_label(state).into(),
            failed: state == ToolState::Failed,
            change: Default::default(),
            state,
            saved_diagnostic: None,
        }
    }
    /// Copy heading metadata without retaining output or file-change payloads.
    pub fn heading(&self) -> Self {
        Self {
            started_at_ms: self.started_at_ms,
            completed_at_ms: self.completed_at_ms,
            started_active_ms: self.started_active_ms,
            completed_active_ms: self.completed_active_ms,
            id: self.id.clone(),
            kind: self.kind.clone(),
            title: self.title.clone(),
            command_shell: self.command_shell.clone(),
            output: Default::default(),
            status: self.status.clone(),
            failed: self.failed,
            change: Default::default(),
            state: self.state,
            saved_diagnostic: self.saved_diagnostic.clone(),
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
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(try_from = "ToolStoreWire")]
pub struct ToolStore {
    order: Vec<ItemId>,
    item: HashMap<ItemId, ToolCall>,
    execution: HashMap<ItemId, ToolExecution>,
}

/// The lifecycle transition that the original exchange accepted for one tool.
#[derive(Clone, Copy, Debug)]
pub enum ToolLifecycle {
    Admitted,
    ExecutionStarted,
    Backgrounded,
    Completed,
}

/// Retain the exact fields a native tool metadata edit replaces.
#[derive(Debug)]
pub enum ToolMetadataChange {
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
        prefix: ToolOutputText,
        delta: String,
    },
    InputReplaced(ToolOutputText),
    Arguments(Arc<ToolDescriptor>),
    Changes(ProviderChangeSet),
    Outcome(ToolOutcome),
}

impl ToolMetadataChange {
    /// Capture only the fields touched by accepted descriptor, title, input or file evidence.
    pub fn prepare(tool: &ToolCall, execution: &ToolExecution, event: &ItemEvent) -> Option<Self> {
        let ItemEvent::Tool { event } = event else {
            return None;
        };
        Some(match event {
            ToolItemEvent::DescriptorUpdated(_) => Self::descriptor(tool, execution),
            ToolItemEvent::TitleChanged(_) => Self::Title {
                title: tool.title.clone(),
                descriptor: Arc::clone(&execution.descriptor),
            },
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(delta))) => {
                Self::InputAppended {
                    prefix: execution.input.clone(),
                    delta: delta.clone(),
                }
            }
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Replace(_))) => {
                Self::InputReplaced(execution.input.clone())
            }
            ToolItemEvent::Input(ToolInputUpdate::Arguments(_)) => {
                Self::Arguments(Arc::clone(&execution.descriptor))
            }
            ToolItemEvent::Changes(_) => Self::Changes(tool.change.clone()),
            ToolItemEvent::OutcomeUnconfirmed => Self::Outcome(execution.outcome.clone()?),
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
    pub fn matches(&self, tool: &ToolCall, execution: &ToolExecution) -> bool {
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
            Self::InputAppended { prefix, .. } => {
                execution.input.len() == prefix.len() && execution.input.digest() == prefix.digest()
            }
            Self::InputReplaced(input) => {
                execution.input.len() == input.len() && execution.input.digest() == input.digest()
            }
            Self::Arguments(descriptor) => execution.descriptor.arguments == descriptor.arguments,
            Self::Changes(changes) => tool.change == *changes,
            Self::Outcome(outcome) => execution.outcome.as_ref() == Some(outcome),
        }
    }

    /// Classify evidence which updates native arguments without changing transcript rows.
    pub fn is_input_only(&self) -> bool {
        matches!(
            self,
            Self::InputAppended { .. } | Self::InputReplaced(_) | Self::Arguments(_)
        )
    }
}

/// Validate persisted identities and native outcomes before restoring a tool owner.
#[derive(Debug, thiserror::Error)]
pub enum ToolStoreLoadError {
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
                Some(ToolOutcome::Unknown) => ToolState::Unknown,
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
pub enum ToolKind {
    CommandExecution,
    FileChange,
    ToolCall,
}

impl ToolKind {
    /// Get the heading kind used by the transcript renderer.
    pub fn label(self) -> &'static str {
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
    pub input: ToolOutputText,
    pub outcome: Option<ToolOutcome>,
    kind: ToolKind,
    initial_descriptor: Arc<ToolDescriptor>,
    final_snapshot: Option<Arc<ToolCompletionEvidence>>,
    lifetime: ToolExecutionLifetime,
    #[serde(skip)]
    saved_tool_id: OnceLock<i64>,
}

/// Preserve native completion identity for duplicate observation checks.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
struct ToolCompletionEvidence {
    outcome: ToolOutcome,
    descriptor: Option<ToolDescriptor>,
    #[serde(skip_serializing_if = "Option::is_none")]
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
                .map(|output| forge_plan::digest(output.as_bytes())),
            changes: completion.changes.clone(),
        }
    }
}

/// Restore one tool's projected and native lifecycle after a failed commit.
pub struct ToolFinishUndo {
    completed_at_ms: Option<i64>,
    completed_active_ms: Option<u64>,
    status: String,
    failed: bool,
    outcome: Option<ToolOutcome>,
}

/// Keep the prior fields changed by a staged tool event.
#[derive(Debug)]
pub struct ToolEventUndo(ToolEventFields);

#[derive(Debug)]
enum ToolEventFields {
    Output(super::ToolOutputText),
    Append(forge_output::OutputAppendUndo),
    Completion(Box<(ToolCall, ToolExecution)>),
    Started {
        wall_ms: Option<i64>,
        active_ms: Option<u64>,
    },
    Lifetime(ToolExecutionLifetime),
}

/// Settle a tool that has no item completion of its own.
#[derive(Debug)]
pub struct ToolTurnFinish {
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
    pub input: ToolOutputText,
    pub changes: ProviderChangeSet,
    pub descriptor: Arc<ToolDescriptor>,
}

impl ToolTurnFinish {
    pub fn is_required(
        tool: &ToolCall,
        execution: &ToolExecution,
        outcome: super::TurnOutcome,
    ) -> bool {
        tool.state == ToolState::Running
            && (!matches!(
                outcome,
                super::TurnOutcome::Completed { .. } | super::TurnOutcome::Unknown
            ) || execution.lifetime != ToolExecutionLifetime::Background)
    }

    pub fn prepare(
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
            input: execution.input.clone(),
            changes: tool.change.clone(),
            descriptor: Arc::clone(&execution.descriptor),
        })
    }

    pub fn can_apply(&self, tool: &ToolCall, execution: &ToolExecution) -> bool {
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

    pub fn apply(&self, tool: &mut ToolCall, execution: &mut ToolExecution) {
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
    input: ToolOutputText,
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
            saved_tool_id: OnceLock::new(),
        })
    }
}

impl ToolStore {
    /// Reconstruct one saved tool group from its committed projection and execution facts.
    pub fn from_saved(tool: ToolCall, execution: ToolExecution) -> crate::error::Result<Self> {
        let item_id = execution.item_id.clone();
        Ok(Self::try_from(ToolStoreWire {
            order: vec![item_id.clone()],
            item: HashMap::from([(item_id.clone(), tool)]),
            execution: HashMap::from([(item_id, execution)]),
        })?)
    }

    /// Retain the previous stream or execution fields that this event can change.
    pub fn stage_event(&self, item: &ItemId, event: &ItemEvent) -> Option<ToolEventUndo> {
        let tool = self.get_item(item)?;
        let event = match event {
            ItemEvent::Completed(_) => {
                return Some(ToolEventUndo(ToolEventFields::Completion(Box::new((
                    tool.clone(),
                    self.execution[item].clone(),
                )))));
            }
            ItemEvent::Tool { event } => event,
            ItemEvent::Started(_) | ItemEvent::Message { .. } => return None,
        };
        let previous = match event {
            ToolItemEvent::Output(TextUpdate::Append(_)) => {
                ToolEventFields::Append(tool.output.stage_append())
            }
            ToolItemEvent::Output(TextUpdate::Replace(_)) => {
                ToolEventFields::Output(tool.output.clone())
            }
            ToolItemEvent::ExecutionStarted => ToolEventFields::Started {
                wall_ms: tool.started_at_ms,
                active_ms: tool.started_active_ms,
            },
            ToolItemEvent::Backgrounded => ToolEventFields::Lifetime(self.execution[item].lifetime),
            ToolItemEvent::DescriptorUpdated(_)
            | ToolItemEvent::TitleChanged(_)
            | ToolItemEvent::Input(_)
            | ToolItemEvent::Changes(_)
            | ToolItemEvent::OutcomeUnconfirmed => return None,
        };
        Some(ToolEventUndo(previous))
    }

    /// Restore the staged fields without touching an unrelated tool or output prefix.
    pub fn restore_event(&mut self, item: &ItemId, undo: ToolEventUndo) {
        let tool = self.item.get_mut(item).expect("staged tool");
        match undo.0 {
            ToolEventFields::Output(output) => tool.output = output,
            ToolEventFields::Append(previous) => {
                assert!(tool.output.restore_append(previous), "staged output stream");
            }
            ToolEventFields::Completion(previous) => {
                let (projection, execution) = *previous;
                *tool = projection;
                *self.execution.get_mut(item).expect("staged tool execution") = execution;
            }
            ToolEventFields::Started { wall_ms, active_ms } => {
                tool.started_at_ms = wall_ms;
                tool.started_active_ms = active_ms;
            }
            ToolEventFields::Lifetime(lifetime) => {
                self.execution
                    .get_mut(item)
                    .expect("staged execution")
                    .lifetime = lifetime;
            }
        }
    }

    /// Remove one staged admission from the tail of its commentary group.
    pub fn restore_tail_admission(&mut self, item: &ItemId) -> ToolCall {
        assert_eq!(self.order.pop().as_ref(), Some(item));
        self.execution.remove(item).expect("admitted execution");
        self.item.remove(item).expect("admitted tool")
    }

    /// Copy the committed metadata fields into the retained tool with the same predecessor.
    pub fn project_metadata(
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
            ToolMetadataChange::InputAppended { delta, .. } => execution.input.push_str(delta),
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
            ToolMetadataChange::Outcome(_) => revise_outcome(tool, execution, ToolOutcome::Unknown),
        }
    }

    /// Restore the prior fields after an addressed metadata write was rejected.
    pub fn restore_metadata(&mut self, item: &ItemId, change: &ToolMetadataChange) {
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
            ToolMetadataChange::InputAppended { prefix, .. } => execution.input.clone_from(prefix),
            ToolMetadataChange::InputReplaced(input) => execution.input.clone_from(input),
            ToolMetadataChange::Arguments(descriptor) => {
                execution.descriptor.clone_from(descriptor)
            }
            ToolMetadataChange::Changes(changes) => tool.change.clone_from(changes),
            ToolMetadataChange::Outcome(previous) => {
                revise_outcome(tool, execution, previous.clone())
            }
        }
    }

    /// Capture only the newly admitted item for installation in its projected turn.
    pub fn project_admission(&self, item: &ItemId) -> Self {
        let tool = self.item[item].clone();
        Self {
            order: vec![item.clone()],
            item: HashMap::from([(item.clone(), tool)]),
            execution: HashMap::from([(item.clone(), self.execution[item].clone())]),
        }
    }

    /// Apply a committed transition without copying input, output, or changes it did not update.
    pub fn project_lifecycle(&mut self, item: &ItemId, lifecycle: ToolLifecycle, source: &Self) {
        let tool = self.item.get_mut(item).expect("projected tool");
        let execution = self.execution.get_mut(item).expect("projected execution");
        let next = &source.item[item];
        let evidence = &source.execution[item];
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
                if completion.output_digest.is_some() {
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
    pub fn item_order(&self) -> &[ItemId] {
        &self.order
    }

    /// Move newly prepared items into their commentary group.
    pub fn install(&mut self, mut admitted: Self) {
        self.order.append(&mut admitted.order);
        self.item.extend(admitted.item);
        self.execution.extend(admitted.execution);
    }

    /// Verify every admitted item retains the original turn selected by its containing exchange entry.
    pub fn belongs_to(&self, address: &TurnAddress) -> bool {
        self.execution
            .values()
            .all(|execution| &execution.address == address)
    }

    /// Visit tool projections in their native admission order.
    pub fn iter(&self) -> impl Iterator<Item = &ToolCall> {
        self.order.iter().filter_map(|id| self.item.get(id))
    }

    /// Close one running tool unless normal completion leaves it in the background.
    pub fn stage_finish(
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
    pub fn apply_turn_finish(&mut self, finish: &ToolTurnFinish) {
        let id = &finish.call.item_id;
        let tool = self.item.get_mut(id).expect("prepared tool projection");
        let execution = self.execution.get_mut(id).expect("prepared tool execution");
        finish.apply(tool, execution);
    }

    /// Restore a running tool's lifecycle without copying its descriptor or output.
    pub fn restore_finish(&mut self, id: &ItemId, undo: ToolFinishUndo) {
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

    /// Apply one typed item event atomically under its original turn and immutable item type.
    pub fn record_item(
        &mut self,
        address: &TurnAddress,
        item_id: &ItemId,
        event: &ItemEvent,
        now: ToolInstant,
    ) -> Result<bool, forge_provider_api::ProviderError> {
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
                    input: ToolOutputText::default(),
                    outcome: None,
                    kind,
                    initial_descriptor: Arc::clone(&descriptor),
                    final_snapshot: None,
                    lifetime: ToolExecutionLifetime::Foreground,
                    saved_tool_id: OnceLock::new(),
                };
                let tool = ToolCall {
                    started_at_ms: None,
                    completed_at_ms: None,
                    started_active_ms: None,
                    completed_active_ms: None,
                    id: item_id.to_string(),
                    kind: kind.label().into(),
                    title: descriptor.title.clone(),
                    command_shell: command_shell(&descriptor),
                    output: Default::default(),
                    status: "running".into(),
                    failed: false,
                    change: Default::default(),
                    state: ToolState::Running,
                    saved_diagnostic: None,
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
    pub fn get(&self, id: &str) -> Option<&ToolCall> {
        self.item.get(id)
    }
    /// Get the projection of an already normalized item.
    pub fn get_item(&self, id: &ItemId) -> Option<&ToolCall> {
        self.item.get(id)
    }
    /// Extend the display projection only when its committed byte offset matches.
    pub fn append_projected_output(&mut self, id: &ItemId, offset: usize, text: &str) -> bool {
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
    pub fn replace_projected_output(&mut self, item: &ItemId, output: &super::ToolOutputText) {
        self.item
            .get_mut(item)
            .expect("projected tool")
            .output
            .clone_from(output);
    }

    /// Install an already committed record while retaining its existing output when appropriate.
    pub fn project_record(&mut self, item: &ItemId, mut tool: ToolCall, execution: ToolExecution) {
        let previous = self.item.get_mut(item).expect("projected tool");
        if !execution.has_output_snapshot() {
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
    pub fn accepts_background_completion(&self, address: &TurnAddress, item_id: &ItemId) -> bool {
        self.execution.get(item_id).is_some_and(|execution| {
            execution.address == *address
                && self
                    .item
                    .get(item_id)
                    .is_some_and(|tool| execution.is_running_background(tool))
        })
    }
}

/// Compare retained facts independently of the storage handle and read diagnostics.
impl PartialEq for ToolExecution {
    fn eq(&self, other: &Self) -> bool {
        self.address == other.address
            && self.item_id == other.item_id
            && self.descriptor == other.descriptor
            && self.input == other.input
            && self.outcome == other.outcome
            && self.kind == other.kind
            && self.initial_descriptor == other.initial_descriptor
            && self.final_snapshot == other.final_snapshot
            && self.lifetime == other.lifetime
    }
}

impl ToolExecution {
    /// Get the committed row for writes whose foreign key points to this tool.
    pub fn saved_tool_id(&self) -> Option<i64> {
        self.saved_tool_id.get().copied()
    }

    /// Attach the exact row identity acknowledged by the admission transaction.
    pub fn retain_saved_tool_id(&self, id: i64) -> crate::error::Result<()> {
        crate::error::ensure!(
            *self.saved_tool_id.get_or_init(|| id) == id,
            "tool admission changed its committed row ID"
        );
        Ok(())
    }

    /// Apply terminal facts committed after this tool's last execution snapshot.
    pub fn restore_committed_finish(
        &mut self,
        tool: &mut ToolCall,
        outcome: ToolOutcome,
        completed_at_ms: i64,
        completed_active_ms: Option<u64>,
    ) {
        tool.completed_at_ms = Some(completed_at_ms);
        tool.completed_active_ms = completed_active_ms;
        retain_outcome(tool, self, outcome);
    }

    /// Validate a repeated start against the tool's original family and descriptor.
    pub fn replay_provider_start(
        &self,
        start: &ItemStart,
    ) -> Result<(), forge_provider_api::ProviderError> {
        let (kind, descriptor) = start_tool(start).ok_or_else(protocol)?;
        if kind != self.kind || descriptor != self.initial_descriptor.as_ref() {
            return Err(protocol());
        }
        Ok(())
    }

    /// Admit late native updates only while certified background work still runs.
    pub fn accepts_event_after_turn(&self, tool: &ToolCall, event: &ItemEvent) -> bool {
        matches!(event, ItemEvent::Tool { .. } | ItemEvent::Completed(_))
            && self.is_running_background(tool)
    }

    /// Clear live-only stream details before encoding execution history.
    pub fn remove_history_output(&mut self) {
        if let Some(snapshot) = &mut self.final_snapshot {
            Arc::make_mut(snapshot).output_digest = None;
        }
    }

    /// Apply evidence to the original certified background command after its turn settled.
    pub fn record_settled(
        &mut self,
        tool: &mut ToolCall,
        call: &super::ToolAddress,
        event: &ItemEvent,
        now: ToolInstant,
    ) -> crate::error::Result<bool> {
        crate::error::ensure!(
            self.address == call.turn
                && self.item_id == call.item_id
                && tool.id == call.item_id.as_str(),
            "stored background tool disagrees with its address"
        );
        let completing = matches!(event, ItemEvent::Completed(_));
        let metadata = matches!(event, ItemEvent::Tool { event } if !matches!(event, ToolItemEvent::Output(_)));
        crate::error::ensure!(
            self.lifetime == ToolExecutionLifetime::Background
                && self.kind == ToolKind::CommandExecution
                && tool.started_at_ms.is_some()
                && (tool.state == ToolState::Running
                    || (completing && self.final_snapshot.is_some()))
                && (metadata || completing),
            "completed turn rejects tool events"
        );
        if let (Some(previous), ItemEvent::Completed(completion)) = (&self.final_snapshot, event) {
            let (kind, completion) = finish_tool(completion).ok_or_else(protocol)?;
            let mut evidence = ToolCompletionEvidence::from(completion);
            if previous.output_digest.is_none() {
                evidence.output_digest = None;
            }
            crate::error::ensure!(
                kind == self.kind && previous.as_ref() == &evidence,
                "completed tool received conflicting completion metadata"
            );
            return Ok(false);
        }
        Ok(self.record(tool, event, now)?)
    }

    fn record(
        &mut self,
        tool: &mut ToolCall,
        event: &ItemEvent,
        now: ToolInstant,
    ) -> Result<bool, forge_provider_api::ProviderError> {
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
                    ToolInputUpdate::Text(TextUpdate::Append(text)) => {
                        if text.is_empty() {
                            return Ok(false);
                        }
                        self.input.push_str(text);
                    }
                    ToolInputUpdate::Text(TextUpdate::Replace(text)) => {
                        if self.input == text.as_str() {
                            return Ok(false);
                        }
                        self.input = ToolOutputText::from(text.as_str());
                    }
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
                ToolItemEvent::OutcomeUnconfirmed => match self.outcome {
                    Some(ToolOutcome::Succeeded | ToolOutcome::Failed { .. }) => {
                        revise_outcome(tool, self, ToolOutcome::Unknown);
                    }
                    Some(_) => return Ok(false),
                    None => return Err(protocol()),
                },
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
    ) -> Result<bool, forge_provider_api::ProviderError> {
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
    pub fn has_output_snapshot(&self) -> bool {
        self.final_snapshot
            .as_ref()
            .is_some_and(|snapshot| snapshot.output_digest.is_some())
    }

    /// Check that the provider certified this command and that it has no terminal state.
    pub fn is_running_background(&self, tool: &ToolCall) -> bool {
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
        super::TurnOutcome::Completed { .. } | super::TurnOutcome::Unknown
            if lifetime == ToolExecutionLifetime::Background =>
        {
            None
        }
        super::TurnOutcome::Failed { error, .. } => Some(ToolOutcome::Failed {
            diagnostic: forge_provider_api::ToolDiagnostic {
                kind: error.kind(),
                message: forge_provider_api::SanitizedMessage::new(
                    "Provider execution failed before tool completion",
                )
                .expect("static diagnostic is nonempty"),
            },
        }),
        super::TurnOutcome::Completed { .. } | super::TurnOutcome::Unknown => {
            Some(ToolOutcome::Unknown)
        }
        super::TurnOutcome::Interrupted => Some(ToolOutcome::Interrupted),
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

fn revise_outcome(tool: &mut ToolCall, execution: &mut ToolExecution, outcome: ToolOutcome) {
    if let Some(snapshot) = &mut execution.final_snapshot {
        Arc::make_mut(snapshot).outcome.clone_from(&outcome);
    }
    retain_outcome(tool, execution, outcome);
}

fn retain_outcome(tool: &mut ToolCall, execution: &mut ToolExecution, outcome: ToolOutcome) {
    let (state, status) = match &outcome {
        ToolOutcome::Succeeded => (ToolState::Completed, "completed"),
        ToolOutcome::Failed { .. } => (ToolState::Failed, "failed"),
        ToolOutcome::Denied { .. } => (ToolState::Denied, "denied"),
        ToolOutcome::Cancelled => (ToolState::Cancelled, "cancelled"),
        ToolOutcome::Interrupted => (ToolState::Interrupted, "interrupted"),
        ToolOutcome::Unknown => (ToolState::Unknown, "unknown"),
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
        ToolState::Unknown => "unknown",
    }
}
/// Classify a contradictory normalized item observation without retaining native payloads.
fn protocol() -> forge_provider_api::ProviderError {
    forge_provider_api::ProviderError::failure(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::Protocol,
    )
}
