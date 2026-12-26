use super::ToolOutputText;
use forge_provider_api::{
    FinishedItem, ItemEvent, ItemId, ItemStart, TextUpdate, ToolDescriptor, ToolItemEvent,
    ToolSnapshot,
};
use forge_provider_api::{ProviderChangeSet, ToolOutcome, TurnAddress};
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
/// clock owns, and those tools time themselves by `wall_ms`.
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

/// Keep the transcript fields for one provider tool call.
#[derive(Clone, Debug, Deserialize, Serialize)]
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
    /// Get the diagnostic saved with this tool call.
    pub fn saved_diagnostic(&self) -> Option<&str> {
        self.saved_diagnostic.as_deref()
    }

    /// Restore the saved display diagnostic independently of the native result.
    pub fn set_saved_diagnostic(&mut self, diagnostic: Option<String>) {
        self.saved_diagnostic = diagnostic;
    }

    /// Create a host-generated tool display record from an explicit typed lifecycle.
    pub fn for_display(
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
    /// Get runtime frozen at the first final result.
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
    /// Get the tool state.
    pub fn state(&self) -> ToolState {
        self.state
    }
}

/// Store tool items in admission order under checked normalized identities.
#[derive(Clone, Debug, Default, PartialEq)]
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

/// Validate persisted identities and native outcomes before restoring a tool owner.
#[derive(Debug, thiserror::Error)]
pub enum ToolStoreLoadError {
    #[error("tool store contains duplicate, missing, or conflicting item identities")]
    Identity,
    #[error("tool store changes an item's original turn identity")]
    TurnIdentity,
    #[error("tool store changes an item's immutable native type")]
    ItemType,
    #[error("tool store contains contradictory lifecycle or timing observations")]
    Lifecycle,
    #[error("tool store contains a conflicting retained native final snapshot")]
    FinalSnapshot,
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
    #[serde(rename = "foreground")]
    TurnBound,
    Background,
}

/// Retain one item's original owner, descriptor, arguments, and native outcome.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ToolExecution {
    pub address: TurnAddress,
    pub(crate) item_id: ItemId,
    pub descriptor: Arc<ToolDescriptor>,
    pub input: ToolOutputText,
    pub outcome: Option<ToolOutcome>,
    kind: ToolKind,
    initial_descriptor: Arc<ToolDescriptor>,
    final_snapshot: Option<Arc<ToolFinalSnapshot>>,
    lifetime: ToolExecutionLifetime,
    #[serde(skip)]
    saved_tool_id: OnceLock<i64>,
}

/// Retain enough of the final tool snapshot to check a repeated result.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(rename = "ToolCompletionEvidence")]
struct ToolFinalSnapshot {
    outcome: ToolOutcome,
    descriptor: Option<ToolDescriptor>,
    #[serde(skip_serializing_if = "Option::is_none")]
    output_digest: Option<String>,
    changes: ProviderChangeSet,
}

impl From<&ToolSnapshot> for ToolFinalSnapshot {
    fn from(snapshot: &ToolSnapshot) -> Self {
        Self {
            outcome: snapshot.outcome.clone(),
            descriptor: snapshot.descriptor.clone(),
            output_digest: snapshot
                .output
                .as_ref()
                .map(|output| forge_plan::digest(output.as_bytes())),
            changes: snapshot.changes.clone(),
        }
    }
}

/// Settle a tool when the provider ends its turn without a result for the tool.
#[derive(Debug)]
pub struct ToolTurnFinish {
    pub call: super::ToolAddress,
    pub(crate) completed_at_ms: Option<i64>,
    pub(crate) completed_active_ms: Option<u64>,
    pub(crate) outcome: ToolOutcome,
}

impl ToolTurnFinish {
    pub fn prepare(
        tool: &ToolCall,
        execution: &ToolExecution,
        outcome: super::TurnOutcome,
        now: ToolInstant,
    ) -> Option<Self> {
        if tool.state != ToolState::Running {
            return None;
        }
        let outcome = turn_tool_outcome(execution.lifetime, outcome)?;
        let (completed_at_ms, completed_active_ms) = settlement_time(tool, now);
        Some(Self {
            call: super::ToolAddress {
                turn: execution.address.clone(),
                item_id: execution.item_id.clone(),
            },
            completed_at_ms,
            completed_active_ms,
            outcome,
        })
    }

    pub(crate) fn apply(&self, tool: &mut ToolCall, execution: &mut ToolExecution) {
        tool.completed_at_ms = self.completed_at_ms;
        tool.completed_active_ms = self.completed_active_ms;
        retain_outcome(tool, execution, self.outcome.clone());
    }
}

impl ToolStore {
    /// Restore one saved tool, rejecting a display row that contradicts its provider outcome.
    pub(crate) fn from_saved(
        tool: ToolCall,
        execution: ToolExecution,
    ) -> crate::error::Result<Self> {
        check_saved_tool(&tool, &execution)?;
        let item_id = execution.item_id.clone();
        Ok(Self {
            order: vec![item_id.clone()],
            item: HashMap::from([(item_id.clone(), tool)]),
            execution: HashMap::from([(item_id, execution)]),
        })
    }

    /// Borrow the tool identities in their original group order.
    pub(crate) fn item_order(&self) -> &[ItemId] {
        &self.order
    }

    /// Move newly prepared items into their commentary group.
    pub fn install(&mut self, mut admitted: Self) {
        self.order.append(&mut admitted.order);
        self.item.extend(admitted.item);
        self.execution.extend(admitted.execution);
    }

    /// Visit tool calls in their admission order.
    pub(crate) fn iter(&self) -> impl Iterator<Item = &ToolCall> {
        self.order.iter().filter_map(|id| self.item.get(id))
    }

    /// Close one running tool unless a successful turn leaves it in the background.
    pub(crate) fn finish(&mut self, id: &ItemId, outcome: super::TurnOutcome, now: ToolInstant) {
        let execution = self.execution.get_mut(id).expect("admitted tool execution");
        let Some(terminal) = turn_tool_outcome(execution.lifetime, outcome) else {
            return;
        };
        let tool = self.item.get_mut(id).expect("admitted tool call");
        assert_eq!(tool.state, ToolState::Running);
        settle(tool, execution, terminal, now);
    }

    /// Apply a prepared terminal transition in the item's existing owner.
    pub(crate) fn apply_turn_finish(&mut self, finish: &ToolTurnFinish) {
        let id = &finish.call.item_id;
        let tool = self.item.get_mut(id).expect("prepared tool call");
        let execution = self.execution.get_mut(id).expect("prepared tool execution");
        finish.apply(tool, execution);
    }

    /// Apply one typed item event atomically under its original turn and immutable item type.
    pub(crate) fn record_item(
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
                    .expect("each native tool has a tool call"),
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
                    lifetime: ToolExecutionLifetime::TurnBound,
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
    /// Get a tool call by item ID.
    pub fn get(&self, id: &str) -> Option<&ToolCall> {
        self.item.get(id)
    }
    /// Get a tool call by typed item ID.
    pub(crate) fn get_item(&self, id: &ItemId) -> Option<&ToolCall> {
        self.item.get(id)
    }
    /// Get retained execution metadata by its normalized identity spelling.
    pub fn execution(&self, id: &str) -> Option<&ToolExecution> {
        self.execution.get(id)
    }
    /// Accept a late result from the original running background tool.
    pub(crate) fn accepts_background_result(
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
    pub(crate) fn replay_provider_start(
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
    pub(crate) fn accepts_event_after_turn(&self, tool: &ToolCall, event: &ItemEvent) -> bool {
        matches!(event, ItemEvent::Tool { .. } | ItemEvent::Completed(_))
            && self.is_running_background(tool)
    }

    /// Clear live-only stream details before encoding execution history.
    pub fn remove_history_output(&mut self) {
        if let Some(snapshot) = &mut self.final_snapshot {
            Arc::make_mut(snapshot).output_digest = None;
        }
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
                ToolItemEvent::Input(update) => match update {
                    TextUpdate::Append(text) => {
                        if text.is_empty() {
                            return Ok(false);
                        }
                        self.input.push_str(text);
                    }
                    TextUpdate::Replace(text) => {
                        if self.input == text.as_str() {
                            return Ok(false);
                        }
                        self.input = ToolOutputText::from(text.as_str());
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
            ItemEvent::Completed(item) => return self.finish(tool, item, now),
            ItemEvent::Message { .. } => return Err(protocol()),
        }
        Ok(true)
    }

    fn finish(
        &mut self,
        tool: &mut ToolCall,
        item: &FinishedItem,
        now: ToolInstant,
    ) -> Result<bool, forge_provider_api::ProviderError> {
        let (kind, result) = tool_result(item).ok_or_else(protocol)?;
        if kind != self.kind {
            return Err(protocol());
        }
        let snapshot = ToolFinalSnapshot::from(result);
        if let Some(previous) = &self.final_snapshot {
            if previous.as_ref() != &snapshot {
                return Err(protocol());
            }
            return Ok(false);
        }
        if self
            .outcome
            .as_ref()
            .is_some_and(|outcome| *outcome != result.outcome)
        {
            return Err(protocol());
        }
        if let Some(descriptor) = &result.descriptor {
            self.retain_descriptor(descriptor);
            tool.title.clone_from(&descriptor.title);
            tool.command_shell = command_shell(descriptor);
        }
        if let Some(output) = &result.output {
            tool.output.replace(output);
        }
        if !result.changes.is_empty() {
            tool.change.clone_from(&result.changes);
        }
        settle(tool, self, result.outcome.clone(), now);
        self.final_snapshot = Some(Arc::new(snapshot));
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

    /// Whether the final tool result supplied an authoritative replacement for streamed output.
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
/// Render the provider's terminal diagnostic for a tool without a host decision.
pub fn native_outcome_line(outcome: &ToolOutcome) -> Option<String> {
    match outcome {
        ToolOutcome::Denied { reason } => Some(format!("Denied: {}", reason.as_str())),
        ToolOutcome::Failed { diagnostic } => {
            Some(format!("Failed: {}", diagnostic.message.as_str()))
        }
        ToolOutcome::Cancelled | ToolOutcome::Interrupted => {
            Some("Interrupted before it finished.".into())
        }
        ToolOutcome::Unknown => Some("Unknown outcome.".into()),
        ToolOutcome::Succeeded => None,
    }
}

fn start_tool(start: &ItemStart) -> Option<(ToolKind, &ToolDescriptor)> {
    match start {
        ItemStart::CommandExecution(descriptor) => Some((ToolKind::CommandExecution, descriptor)),
        ItemStart::FileChange(descriptor) => Some((ToolKind::FileChange, descriptor)),
        ItemStart::ToolCall(descriptor) => Some((ToolKind::ToolCall, descriptor)),
        ItemStart::UserMessage(_) | ItemStart::AgentMessage(_) | ItemStart::Reasoning(_) => None,
    }
}
/// Extract snapshots for tool items.
fn tool_result(item: &FinishedItem) -> Option<(ToolKind, &ToolSnapshot)> {
    match item {
        FinishedItem::CommandExecution(snapshot) => Some((ToolKind::CommandExecution, snapshot)),
        FinishedItem::FileChange(snapshot) => Some((ToolKind::FileChange, snapshot)),
        FinishedItem::ToolCall(snapshot) => Some((ToolKind::ToolCall, snapshot)),
        FinishedItem::UserMessage(_)
        | FinishedItem::AgentMessage(_)
        | FinishedItem::Reasoning(_) => None,
    }
}
/// Read shell highlighting settings from the tool descriptor.
/// Get the adapter-normalized shell without parsing raw arguments.
fn command_shell(descriptor: &ToolDescriptor) -> Option<String> {
    match &descriptor.semantics {
        forge_provider_api::tool::ToolSemantics::Command { shell, .. } => shell.clone(),
        forge_provider_api::tool::ToolSemantics::Read { .. }
        | forge_provider_api::tool::ToolSemantics::Other => None,
    }
}
/// Freeze the first terminal timestamp and update the displayed state.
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
                    "Provider execution failed before the tool finished",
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
/// Get the display label for a tool state.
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
        forge_provider_api::ProviderErrorKind::Protocol,
    )
}

fn check_saved_tool(tool: &ToolCall, execution: &ToolExecution) -> Result<(), ToolStoreLoadError> {
    let address = &execution.address;
    if tool.id != execution.item_id.as_str() {
        return Err(ToolStoreLoadError::Identity);
    }
    if !address
        .scope
        .matches_turn(&address.thread_id, &address.turn_id)
    {
        return Err(ToolStoreLoadError::TurnIdentity);
    }
    if tool.kind != execution.kind.label() {
        return Err(ToolStoreLoadError::ItemType);
    }
    let expected = match &execution.outcome {
        None => ToolState::Running,
        Some(ToolOutcome::Succeeded) => ToolState::Completed,
        Some(ToolOutcome::Failed { .. }) => ToolState::Failed,
        Some(ToolOutcome::Denied { .. }) => ToolState::Denied,
        Some(ToolOutcome::Cancelled) => ToolState::Cancelled,
        Some(ToolOutcome::Interrupted) => ToolState::Interrupted,
        Some(ToolOutcome::Unknown) => ToolState::Unknown,
    };
    let ends_before_start = tool
        .completed_at_ms
        .zip(tool.started_at_ms)
        .is_some_and(|(end, start)| end < start)
        || tool
            .completed_active_ms
            .zip(tool.started_active_ms)
            .is_some_and(|(end, start)| end < start);
    let background_without_command = execution.lifetime == ToolExecutionLifetime::Background
        && (execution.kind != ToolKind::CommandExecution || tool.started_at_ms.is_none());
    if tool.state != expected
        || tool.status != state_label(tool.state)
        || tool.failed != (tool.state == ToolState::Failed)
        || tool.title != execution.descriptor.title
        || tool.command_shell != command_shell(&execution.descriptor)
        || (tool.state == ToolState::Running) != tool.completed_at_ms.is_none()
        || ends_before_start
        || background_without_command
    {
        return Err(ToolStoreLoadError::Lifecycle);
    }
    if let Some(snapshot) = &execution.final_snapshot
        && execution.outcome.as_ref() != Some(&snapshot.outcome)
    {
        return Err(ToolStoreLoadError::FinalSnapshot);
    }
    Ok(())
}
