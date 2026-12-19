# Session runtime schemas

These declarations define session-state results and input queue payloads. Types are copied from their owning source, including serialization attributes. `Box<T>` has the same wire representation as `T`. `Vec<T>` is an array and maps are objects. Transparent identity types retain their underlying representation: task revisions are strings, while document, queue, and snapshot revision counters are integers. Fields marked `serde(skip)` never appear on the wire.

Optional fields serialize as JSON null unless an explicit skip rule says otherwise. The Lua decoder removes null object members and retains null array entries as `vim.NIL`. A top-level null result reaches the callback as nil with no error. The examples in the method reference retain the original wire nulls.

Session and snapshot revisions belong to one `runtime_epoch`. An asynchronous callback must still own the captured session, host generation, and epoch before applying these values. A snapshot does not transfer ownership of an interactive session. Exchange and timeline content arrive through their document or exchange APIs, rather than the skipped native fields below.

`SessionPurpose` defaults to `conversation`. Stored sessions require state version 117 and history schema 122. Forge validates the store version and required schema at open. An `inline_discussion` session retains the source session as its parent and runs with a read-only access ceiling. The session picker includes discussion forks once the opening input is confirmed.

## Editor attachment

An interactive initialize, new, resume or fork request can include `attachment`.
The editor supplies `editor_instance_id`, `request_id`, `document_id`, `view_id`
and the same `width` profile as a document open. The returned attachment
includes the request ID, document, input queue, publication cursor and
`execution_ready`. A `session_readiness` event carries the request ID and
runtime epoch. Discard replies and readiness changes for replaced views.
A publication gap requires reconciliation against the live owner.

Use `session.active.agent.history.list` to populate the saved agent picker.
The selected destination requires both its parent exchange and opaque agent ID.

## InitializeRequest

Source: [broker/mod.rs](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

```rust
/// Represents initialization state supplied by the Neovim client.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct InitializeRequest {
    /// Creates or resumes only a tool-free Background conversation when present.
    #[serde(default)]
    pub background: Option<crate::background::BackgroundIdentity>,
    #[serde(default)]
    /// Resolves the dotfiles-owned global Rulesync catalog independently of workspace.
    pub config_dir: Option<String>,
    pub data_root: String,
    #[serde(default)]
    pub permission_file: Option<String>,
    pub workspace: String,
    pub client_id: String,
    pub provider: ProviderLaunch,
    #[serde(default)]
    /// Supplies explicit launch descriptors for cross-provider children.
    pub provider_launch_by_provider: HashMap<String, ProviderLaunch>,
    #[serde(default = "default_model")]
    pub model: String,
    #[serde(default = "default_effort")]
    pub effort: String,
    pub session_id: Option<String>,
    #[serde(default)]
    pub new_session_name: Option<String>,
    #[serde(default = "default_goal_max_turns")]
    pub goal_max_turns: u32,
}
```

## BrokerSnapshot

Source: [broker/mod.rs](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

```rust
/// Represents the complete client-visible state for one active session.
#[derive(Clone, Debug, Serialize)]
pub struct BrokerSnapshot {
    pub ask_model: crate::settings::AskModel,
    /// Saved access choices before provider capability limits are applied.
    pub access_preference: crate::session::AccessPolicy,
    /// Confirmed access label computed by the authoritative filesystem policy.
    pub access_abbreviation: String,
    pub subagent_tools: bool,
    pub lsp_tools: bool,
    pub session_tools: bool,
    pub status_thoughts: bool,
    /// Effective visibility of top-level transcript gutter guides.
    pub show_transcript_guides: bool,
    pub show_exchange_timestamps: bool,
    pub show_sticky_prompt: bool,
    pub check_editing: bool,
    pub runtime_epoch: String,
    pub snapshot_revision: u64,
    pub checks_running: bool,
    pub check_timing: crate::checks::CheckTiming,
    /// Effective completion-check enablement, independent of manual and plan checks.
    pub automatic_checks: bool,
    pub checks_deferred: bool,
    pub active_check_run: Option<String>,
    pub task_operation: Option<Value>,
    pub session: HarnessSession,
    #[serde(skip)]
    pub exchange: Vec<Exchange>,
    pub capability: ProviderCapability,
    pub no_checkpoint: bool,
    pub restore_recovery: Option<Value>,
    pub active_plan: Option<PlanRecord>,
    pub active_elicitation: Option<ActiveElicitation>,
    pub artifact: Vec<ArtifactSummary>,
    #[serde(skip)]
    pub timeline: Vec<TimelineEntry>,
    pub timeline_revision: u64,
    pub status: crate::session::state_machine::SessionPhase,
    pub active_wait: Option<ActiveWait>,
    pub prompt_history: Vec<crate::attachment::PromptDraft>,
    pub agent: AgentSnapshot,
    pub approval: Vec<ApprovalRequestView>,
}
```

## AgentSnapshot

Source: [broker/mod.rs](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

```rust
/// Retains reusable child identities and their durable timelines inside one root.
#[derive(Clone, Debug, Serialize)]
pub struct AgentSnapshot {
    pub run: Vec<Agent>,
    pub summary: std::collections::HashMap<String, Value>,
    #[serde(skip)]
    pub exchange: Vec<Exchange>,
}
```

## SessionPreview

Source: [broker/mod.rs](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

```rust
/// Saved timeline rows for the session picker.
#[derive(Clone, Debug, Serialize)]
pub struct SessionPreview {
    /// The tail of the projected timeline in display order.
    pub lines: Vec<String>,
}
```

## ActiveElicitation

Source: [broker/mod.rs](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

```rust
/// Represents the durable owner and question state presented by the Harness question UI.
#[derive(Clone, Debug, Serialize)]
pub struct ActiveElicitation {
    pub owner: ElicitationOwner,
    pub plan_id: Option<String>,
    pub exchange_id: Option<String>,
    pub elicitation: PlanElicitation,
}
```

## PlanChoice

Source: [broker/observation/saved.rs](../../../rust/forge/crates/forge-harness/src/broker/observation/saved.rs).

```rust
#[derive(Serialize)]
struct PlanChoice {
    id: String,
    created_at_ms: i64,
    title: String,
    session_name: String,
    revision_count: u32,
    implemented: bool,
    state: PlanState,
    digest: Option<String>,
}
```

## ActiveWait

Source: [node.rs](../../../rust/forge/crates/forge-exchange/src/node.rs).

```rust
/// Tracks transient waiting chrome without adding it to durable history.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ActiveWait {
    pub exchange_id: String,
    pub started_at_ms: i64,
    pub agent_count: usize,
}
```

## ActiveTask

Source: [task/active.rs](../../../rust/forge/crates/forge-harness/src/task/active.rs).

```rust
/// Carries the only selected workflow in a session. Transcript entries do not own this state.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ActiveTask {
    pub revision: TaskRevision,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub entry: Option<TaskEntry>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub turn: Option<TaskTurn>,
    #[serde(flatten)]
    pub workflow: TaskWorkflow,
}
```

## HarnessSession

Source: [session/mod.rs](../../../rust/forge/crates/forge-harness/src/session/mod.rs).

```rust
/// Names the session an aside was forked from.
///
/// An aside is a full session the user opens with `/btw` to ask about a session that keeps
/// running. The marker selects its standing instructions, keeps the session-history tools on, and
/// addresses the messages it sends back.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AsideOrigin {
    pub session_id: String,
    /// The origin's display name when the aside was opened.
    #[serde(default)]
    pub session_name: String,
}

/// Represents one durable conversation and its provider identity.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct HarnessSession {
    /// Marks an aside and names its origin. A fork of an aside stays an aside of that origin.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub aside: Option<AsideOrigin>,
    /// Controls automatic resumption while retaining explicit access to every session.
    #[serde(default)]
    pub purpose: SessionPurpose,
    /// Distinguishes tool-free Background conversations from interactive sessions.
    #[serde(default)]
    pub background: Option<crate::background::BackgroundIdentity>,
    /// Skip future Git workspace checkpoint captures for this conversation.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub git_checkpoints_disabled: bool,
    /// Controls explicit compaction using reported context usage.
    #[serde(default)]
    pub auto_compaction: AutoCompaction,
    /// Prevents retry loops when compaction fails or leaves usage above the threshold.
    #[serde(default)]
    pub last_compaction_turn: Option<String>,
    pub id: String,
    /// Stable owner of the session's primary timeline and exchanges.
    pub primary_agent_id: String,
    pub name: String,
    pub workspace: String,
    pub provider: String,
    pub provider_session_id: Option<String>,
    pub provider_checkpoint_id: Option<String>,
    pub provider_fork_state: ProviderForkState,
    pub model: String,
    #[serde(default)]
    pub provider_label: String,
    #[serde(default)]
    pub resolved_model: Option<String>,
    pub effort: String,
    #[serde(default)]
    pub plan_executor: PlanExecutor,
    #[serde(default)]
    pub plan_compact: bool,
    #[serde(default)]
    /// Limits each pending approval independently.
    pub approval_timeout: InputTimeout,
    /// Limits each tool invocation and shell command independently.
    #[serde(default)]
    pub tool_timeout: InputTimeout,
    #[serde(default)]
    pub context_window: Option<String>,
    #[serde(default)]
    pub service_tier: crate::provider::ServiceTier,
    #[serde(default)]
    pub access: crate::session::AccessPolicy,
    #[serde(default)]
    pub shell: CheckShell,
    pub approval_mode: ApprovalMode,
    #[serde(default)]
    pub active_task: Option<crate::task::ActiveTask>,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
    pub lease_owner: Option<String>,
    #[serde(default)]
    pub native_fork: bool,
    #[serde(default)]
    pub native_compact: bool,
    #[serde(default)]
    pub context_usage: Option<ContextUsage>,
}
```

## SessionPurpose

Source: [session/mod.rs](../../../rust/forge/crates/forge-harness/src/session/mod.rs).

```rust
/// Distinguishes resumable user conversations from internal answer forks.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SessionPurpose {
    #[default]
    Conversation,
    InlineDiscussion,
}
```

## PlanExecutor

Source: [session/mod.rs](../../../rust/forge/crates/forge-harness/src/session/mod.rs).

```rust
/// Selects the model used after a plan is accepted.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanExecutor {
    pub enabled: bool,
    pub model: Option<String>,
    pub effort: Option<String>,
}
```

## ModelSetting

Source: [session/mod.rs](../../../rust/forge/crates/forge-harness/src/session/mod.rs).

```rust
/// Stores durable controls selected for one provider model.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct ModelSetting {
    pub reasoning: Option<String>,
    pub context_window: Option<String>,
}
```

## SessionPhase

Source: [session/state_machine.rs](../../../rust/forge/crates/forge-harness/src/session/state_machine.rs).

```rust
/// Represents the authoritative workflow phase exposed to one session timeline.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SessionPhase {
    #[default]
    Idle,
    Paused,
    /// The provider is still copying the source conversation into this forked session, and
    /// provider-bound input waits until it finishes.
    PreparingFork,
    Compacting {
        started_at_ms: i64,
        /// A turn of an unfinished exchange waits for this compaction: the turn it stopped runs
        /// again, or a running turn continues, once it ends. A compaction between turns, such as
        /// one while a plan waits in review, holds no turn.
        turn_waiting: bool,
    },
    Finalizing {
        exchange_id: String,
        outcome: Option<crate::exchange::ExchangeOutcome>,
        error: Option<String>,
    },
    Working {
        /// Accumulated execution intervals, excluding user waits.
        duration_ms: u64,
        /// Current execution interval, absent while processing a settled provider result.
        started_at_ms: Option<i64>,
        activity: WorkflowActivity,
        reasoning_summary: Option<String>,
        execution: Option<ExecutionStatus>,
    },
    AwaitingInput {
        owner: ElicitationOwner,
        plan_id: Option<String>,
        exchange_id: Option<String>,
    },
    AwaitingPlanReview {
        plan_id: String,
        revision: u32,
    },
    AwaitingApproval {
        /// Exchange whose permission request owns the wait.
        exchange_id: String,
    },
    RetryingPlanGeneration {
        plan_id: String,
        turn: u32,
        max_turn: u32,
        /// Accumulated execution intervals retained across planning continuations.
        duration_ms: u64,
        /// Current execution interval, excluding approval and question waits.
        started_at_ms: Option<i64>,
        activity: WorkflowActivity,
    },
    RetryingProvider {
        retry: crate::provider::retry::ProviderRetry,
        activity: WorkflowActivity,
    },
    PlanningFailed {
        plan_id: String,
        turn_count: u32,
        reason: String,
    },
    WaitingForAgent {
        agent_count: usize,
    },
}
```

## InputTimeout

Source: [timeout.rs](../../../rust/forge/crates/forge-protocol/src/timeout.rs).

```rust
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Configures one input deadline. Zero disables expiry.
pub struct InputTimeout {
    /// Holds a nonnegative whole count, with zero disabling expiry.
    pub amount: u32,
    /// Preserves the user's selected display unit.
    pub unit: TimeoutUnit,
}
```

## TimeoutUnit

Source: [timeout.rs](../../../rust/forge/crates/forge-protocol/src/timeout.rs).

```rust
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
/// Selects the display unit without changing the configured amount.
pub enum TimeoutUnit {
    /// Measures seconds.
    S,
    /// Measures minutes.
    M,
    /// Measures hours.
    H,
}
```

## AskModel

Source: [settings/ask_model.rs](../../../rust/forge/crates/forge-harness/src/settings/ask_model.rs).

```rust
/// Overrides the planning model only for forked Plan Review answers.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct AskModel {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub effort: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub service_tier: Option<ServiceTier>,
}
```

## InputIntent

Source: [input.rs](../../../rust/forge/crates/forge-exchange/src/input.rs).

```rust
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputIntent {
    #[default]
    Auto,
    Queue,
}
```

## InputRoute

Source: [input.rs](../../../rust/forge/crates/forge-exchange/src/input.rs).

```rust
/// Selects whether admission starts a queued turn or adds input to the active turn.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum InputRoute {
    Turn,
    Steering,
}
```

## InputDelivery

Source: [input.rs](../../../rust/forge/crates/forge-exchange/src/input.rs).

```rust
#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputDelivery {
    #[default]
    Queued,
    Delivering,
    Accepted,
    Failed,
}
```

## InputPurpose

Source: [input.rs](../../../rust/forge/crates/forge-exchange/src/input.rs).

```rust
/// Keeps user input independent of task selection and fences generated task input by revision.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum InputPurpose {
    #[default]
    User,
    /// Run compaction at this entry's position in the live input queue.
    Compact,
    /// Deliver a collected result only to the exchange that requested its run.
    CheckResult {
        exchange_id: String,
        run_id: String,
    },
    /// Resume the assigning exchange with child reports already in its recipient inbox.
    ChildResults {
        exchange_id: String,
    },
    /// Preserve the exact legacy planning/exchange question selected by the caller.
    Clarification {
        target: InputSubmissionTarget,
    },
    Question {
        #[serde(default, skip_serializing_if = "Option::is_none")]
        content_revision: Option<u64>,
        question_id: QuestionId,
        task_id: Option<String>,
        message_kind: QuestionMessageKind,
        reply: forge_provider_api::QuestionReply,
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        additional_replies: Vec<forge_provider_api::QuestionReply>,
    },
    /// Keep taskless continuation tied to the immutable exchange selected before admission.
    #[serde(
        rename = "workflow_continuation",
        alias = "explicit_question_continuation"
    )]
    ExplicitQuestionContinuation {
        exchange: ExchangeContinuationSelection,
    },
    QuestionContinuation {
        exchange_id: String,
    },
    /// Notify only the captured invocation. The actual entry stays on the task.
    #[serde(skip)]
    TaskNotice {
        revision: crate::task::TaskRevision,
    },
    TaskEntry {
        revision: crate::task::TaskRevision,
        id: crate::task::TaskInputId,
        /// Announce the task only on its first entry; a resumed entry continues the same task.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        start: Option<crate::task::TaskStart>,
    },
    TaskContinuation {
        revision: crate::task::TaskRevision,
        id: crate::task::TaskInputId,
        completed_turn_id: crate::task::TaskTurnId,
        reason: String,
    },
}
```

## InputMessage

[InputMessage](../../../rust/forge/crates/forge-exchange/src/input/message.rs) serializes as the following record. Decoding validates the delivery, route, reservation and receipt together. The pending queue stores the authored prompt ID separately from the message and provider input.

```rust
/// Decode the transport representation before validating its delivery combinations.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct InputRecord {
    id: String,
    #[serde(default)]
    revision: u64,
    text: String,
    #[serde(default)]
    purpose: InputPurpose,
    #[serde(default)]
    attachments: Vec<Value>,
    config: Option<Value>,
    #[serde(default)]
    intent: InputIntent,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    authored: Option<super::PromptDraft>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    turn: Option<Box<forge_provider_api::forge::TurnInput>>,
    #[serde(default)]
    delivery: InputDelivery,
    route: Option<InputRoute>,
    reservation: Option<String>,
    submission_id: Option<String>,
    error: Option<String>,
}
```

## InputEdit

Source: [input.rs](../../../rust/forge/crates/forge-harness/src/input.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct InputEdit {
    pub id: String,
    pub revision: u64,
    pub text: String,
    #[serde(default)]
    pub attachments: Vec<Value>,
    pub config: Option<Value>,
}
```

## InputAction

Source: [input.rs](../../../rust/forge/crates/forge-harness/src/input.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum InputAction {
    Retry {
        id: String,
        revision: u64,
    },
    Resume,
    Submit {
        message: Box<InputMessage>,
    },
    Reserve {
        id: String,
        revision: u64,
        reservation: String,
    },
    Commit {
        reservation: String,
        edits: Vec<InputEdit>,
    },
    /// Release the edit identity from every message it holds, or only from `id`.
    ///
    /// Queue navigation reserves each message it visits. A message the editor leaves
    /// unchanged is released alone, so it can be delivered while the edit continues.
    Release {
        reservation: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        id: Option<String>,
    },
    Remove {
        id: String,
        revision: u64,
    },
}
```

## InputOperation

Source: [input.rs](../../../rust/forge/crates/forge-harness/src/input.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct InputOperation {
    pub id: String,
    #[serde(default)]
    pub control_revision: u64,
    pub after_control: Option<String>,
    pub action: InputAction,
}
```

## InputUpdate

Source: [input.rs](../../../rust/forge/crates/forge-harness/src/input.rs).

```rust
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct InputUpdate {
    pub snapshot: Option<InputSnapshot>,
    pub operation_id: Option<String>,
    pub revision: u64,
    pub upsert: Vec<InputMessage>,
    pub removed: Vec<String>,
    pub suspended: bool,
    pub control_revision: u64,
    pub error: Option<String>,
    pub prepend: bool,
    /// Identity of the input this update retracted. A retracted user prompt's unsent copy is the
    /// update's only upsert, and it stays in the queue for the user to retry, edit, or remove.
    pub retracted: Option<String>,
}
```

## InputSnapshot

Source: [input.rs](../../../rust/forge/crates/forge-harness/src/input.rs).

```rust
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct InputSnapshot {
    pub revision: u64,
    pub messages: Vec<InputMessage>,
    pub suspended: bool,
    pub control_revision: u64,
    pub control_operation_id: Option<String>,
}
```

## PromptDraft

Source: [attachment.rs](../../../rust/forge/crates/forge-exchange/src/input/attachment.rs).

```rust
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
/// The authored composer text and independently selected file paths.
pub struct PromptDraft {
    /// Literal text typed in the composer.
    pub text: String,
    /// File paths in the order they were selected.
    #[serde(default)]
    pub attachments: Vec<AttachmentSelection>,
}
```

## AttachmentSelection

Source: [attachment.rs](../../../rust/forge/crates/forge-exchange/src/input/attachment.rs).

```rust
/// The ordered file path selected in the editor.
pub type AttachmentSelection = PathBuf;
```

## ProviderLaunch

Source: [model.rs](../../../rust/forge/crates/forge-provider-api/src/model.rs).

```rust
/// Represents one executable provider launch descriptor.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProviderLaunch {
    pub kind: ProviderId,
    pub command: Vec<String>,
}
```

## ProviderCapability

Source: [model.rs](../../../rust/forge/crates/forge-provider-api/src/model.rs).

```rust
/// Represents provider features that control visible Harness actions.
#[derive(Clone, Debug, Default, Deserialize, Serialize, Eq, PartialEq)]
pub struct ProviderCapability {
    /// Integration-owned support declarations consumed without provider identity switches.
    #[serde(default)]
    pub integration: ProviderIntegration,
    #[serde(default)]
    /// Enables OS isolation controls only for providers on the sandbox allowlist.
    pub os_sandbox: bool,
    pub native_fork: bool,
    /// Supports an explicit provider compaction request.
    pub native_compact: bool,
    #[serde(default)]
    /// Describes observable compaction evidence independently of manual request support.
    pub compaction: CompactionCapability,
    pub native_steer: bool,
    pub native_turn_rollback: bool,
    #[serde(default)]
    /// Discards settled conversation history after a recorded turn checkpoint.
    pub native_conversation_rewind: bool,
    #[serde(default)]
    /// Rewinds only to a recorded turn checkpoint, so a conversation rollback cannot discard the
    /// provider's whole conversation.
    pub conversation_rewind_requires_checkpoint: bool,
    #[serde(default)]
    /// Rewinds only to a checkpoint recorded after the conversation's newest compaction, because
    /// the compaction replaced the native history before it and no earlier entry can be resumed.
    pub conversation_rewind_stops_at_compaction: bool,
    pub model_selection: bool,
    pub effort_selection: bool,
    pub fast_mode: bool,
    /// Enables ultrafast tier selection for this provider.
    pub ultrafast_mode: bool,
    pub permission_control: bool,
    #[serde(default)]
    /// Exposes a provider-owned terminal inventory without running a model prompt.
    pub background_terminals: bool,
    #[serde(default)]
    pub approval_mode_list: Vec<ApprovalMode>,
    pub agent: AgentCapability,
    #[serde(default)]
    pub catalog: CatalogCapability,
}
```

## ProviderContextWindow

Source: [model.rs](../../../rust/forge/crates/forge-provider-api/src/model.rs).

```rust
/// Represents one selectable context-window tier advertised by a provider.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ProviderContextWindow {
    pub id: String,
    pub token_limit: Option<u64>,
}
```

## ProviderModel

Source: [model.rs](../../../rust/forge/crates/forge-provider-api/src/model.rs).

```rust
/// Represents one model and the controls advertised by its provider.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProviderModel {
    /// Native selection value sent back to the provider, such as an alias like `opus`.
    pub id: String,
    /// Provider-published display name, such as `Opus 5.5`, which can name the concrete
    /// model behind an alias `id`. Views fall back to `id` when it is absent.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,
    #[serde(default)]
    /// Service tiers explicitly advertised for this model.
    pub service_tiers: Vec<ServiceTier>,
    /// Reasoning choices in ascending effort order, normalized by the adapter.
    pub reasoning: Vec<String>,
    pub default_reasoning: Option<String>,
    pub selected_reasoning: Option<String>,
    pub context_window: Vec<ProviderContextWindow>,
    pub default_context_window: Option<String>,
    pub selected_context_window: Option<String>,
    pub vision: bool,
    pub description: Option<String>,
    #[serde(default)]
    pub is_default: bool,
}
```

## Support

Source: [capability.rs](../../../rust/forge/crates/forge-provider-api/src/capability.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
/// Distinguishes supported behavior from provider limitations.
pub enum Support {
    /// The operation preserves its full Harness contract.
    Supported,
    /// The operation works with the reported restriction.
    Limited { restrictions: Vec<CapabilityRestriction> },
    /// The adapter rejects the operation before dispatch.
    Unsupported,
}
```

## CapabilityRestriction

Source: [capability.rs](../../../rust/forge/crates/forge-provider-api/src/capability.rs).

```rust
/// Encode actionable limits independently of user-facing explanatory text.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityRestriction {
    /// Enforce filesystem scopes only for operations which use normalized permission callbacks.
    PermissionCallbacksOnly,
    /// The selected read scope is not enforced as operating-system read confinement.
    UnconfinedReads,
    /// Native edit tools may omit structured diff output; host checkpoint review remains available.
    UnstructuredDiffs,
    /// Provider enterprise terminal policy can execute without normalized approval callbacks.
    EnterpriseTerminalPolicy,
    /// Inherited project-native skills remain available despite the explicit portable selection.
    InheritedSkills,
    /// Require the exact source checkpoint for history mutation.
    CheckpointRequired,
    /// Require settled foreground execution before applying configuration or history mutation.
    SettledOnly,
}
```

## CapabilityId

Source: [capability.rs](../../../rust/forge/crates/forge-provider-api/src/capability.rs).

The provider API identifies only provider-implemented capabilities. Harness-owned workflows, such as goals, queues, plans, child agents, and the Harness tool settings, appear in the menu as `HostCapabilityId` rows instead. Steering applies to an active task of any kind whenever `native_steer` is supported; the manifest carries no per-task steering list.

```rust
/// Identify a provider-implemented capability independently of provider names or native
/// protocol methods. Harness-owned workflows are host capabilities, not provider capabilities.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityId {
    Prompt,
    Cancel,
    Resume,
    Cleanup,
    Tools,
    NativeFork,
    NativeCompact,
    NativeSteer,
    NativeTurnRollback,
    CompactionLifecycle,
    BackgroundCompaction,
    CompactionSummary,
    CompactionMetrics,
    ModelSelection,
    EffortSelection,
    FastMode,
    UltrafastMode,
    SkillCatalog,
    McpCatalog,
    PermissionCallbacks,
    OsSandbox,
    BackgroundTerminals,
    FileDiff,
    BackgroundTermination,
    IsolatedGeneration,
    NativeAgentSuppression,
    SkillMutation,
    McpMutation,
    McpRuntimeStatus,
    McpToolCatalog,
    FilesystemAccess,
}
```

## CapabilityApplication

Source: [capability.rs](../../../rust/forge/crates/forge-provider-api/src/capability.rs).

```rust
/// Specify when a changed setting takes effect.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityApplication {
    /// Applies live, even during a turn.
    Immediate,
    /// Needs an idle binding; keeps the same native process and session.
    Settled,
    /// Replaces the binding's native process or session and ends its native background work.
    Restart,
}
```

## Capability

Source: [capability.rs](../../../rust/forge/crates/forge-provider-api/src/capability.rs).

```rust
/// Report one provider capability's support and when a change to it takes effect.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct Capability {
    /// Identifies the operation across providers and refreshes.
    pub id: CapabilityId,
    /// Reports support independently of discovery availability.
    pub support: Support,
    /// Describes the configuration application boundary.
    pub application: CapabilityApplication,
}
```

## CapabilityManifest

Source: [capability.rs](../../../rust/forge/crates/forge-provider-api/src/capability.rs).

The manifest carries provider facts only. `session.active.provider.capabilities.get` returns the Harness-composed `CapabilityMenu` below rather than this record.

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CapabilityManifest {
    /// Identifies the selected provider.
    pub provider: ProviderId,
    /// Capability schema version, independent of event sequencing and negotiated support changes.
    pub revision: u64,
    /// Binding-local support revision, advanced by the adapter when negotiated support changes.
    pub effective_revision: u64,
    /// Retains the negotiated agent version when the transport exposes it.
    pub provider_version: Option<String>,
    /// Reports unavailable default resources without exposing credential values.
    pub notice: Vec<String>,
    /// Contains supported and unsupported operations.
    pub capability: Vec<Capability>,
}
```

## CapabilityMenu

Source: [capability_menu.rs](../../../rust/forge/crates/forge-harness/src/provider/capability_menu.rs).

Harness composes the `/capabilities` response from the effective manifest. It adds the provider label, each row's group, label, required-contract marker, implementing component, and explanation, and it adds the Harness-owned workflow rows. A row's `id` is a flat string from either `CapabilityId` or `HostCapabilityId`. When a provider reports `skill_mutation`, `mcp_mutation`, or `isolated_generation` as unsupported, the row's `reason` names that limitation instead of the default explanation.

```rust
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityImplementation {
    Forge,
    Provider,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum HostCapabilityId {
    Goals,
    Queue,
    Undo,
    Plans,
    Questions,
    SessionDelete,
    AgentObserve,
    AgentSpawn,
    AgentFollowup,
    AgentMessage,
    AgentInterrupt,
    AgentCrossProvider,
    LspTools,
    SubagentTools,
    SessionTools,
    NativeImport,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(untagged)]
pub enum CapabilityRowId {
    Provider(CapabilityId),
    Host(HostCapabilityId),
}

#[derive(Clone, Debug, Serialize)]
pub struct CapabilityRow {
    pub id: CapabilityRowId,
    pub group: &'static str,
    pub label: &'static str,
    pub required: bool,
    pub implementation: CapabilityImplementation,
    pub support: Support,
    pub application: CapabilityApplication,
    pub reason: &'static str,
}

#[derive(Clone, Debug, Serialize)]
pub struct CapabilityMenu {
    pub provider: forge_provider_api::ProviderId,
    pub label: String,
    pub revision: u64,
    pub effective_revision: u64,
    pub provider_version: Option<String>,
    pub notice: Vec<String>,
    pub capability: Vec<CapabilityRow>,
}
```

## SkillDefinition

Source: [catalog.rs](../../../rust/forge/crates/forge-provider-api/src/catalog.rs).

```rust
/// Describes one provider skill exposed to Harness callers.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SkillDefinition {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Identifies the shared definition when the skill has an explicit source binding.
    pub resource_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Records the definition's scope when Forge owns its source.
    pub scope: Option<ResourceScope>,
    pub name: String,
    pub description: String,
    pub enabled: bool,
    pub user_invocable: bool,
    pub path: Option<String>,
    pub source: Option<String>,
    pub argument_hint: Option<String>,
}
```

## McpStatus

Source: [catalog.rs](../../../rust/forge/crates/forge-provider-api/src/catalog.rs).

```rust
/// Defines the normalized lifecycle state shown by the MCP picker.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum McpStatus {
    Disabled,
    Loading,
    Connected,
    NeedsAuthentication,
    Failed,
    Unavailable,
}
```

## McpToolDefinition

Source: [catalog.rs](../../../rust/forge/crates/forge-provider-api/src/catalog.rs).

```rust
/// Describes one cached tool nested under its owning MCP server.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct McpToolDefinition {
    pub name: String,
    pub description: Option<String>,
}
```

## McpDefinition

Source: [catalog.rs](../../../rust/forge/crates/forge-provider-api/src/catalog.rs).

```rust
/// Describes one complete provider MCP row and its cached tool inventory.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct McpDefinition {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Identifies the shared definition independently of its provider-visible name.
    pub resource_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Records the definition's scope when Forge owns its source.
    pub scope: Option<ResourceScope>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Identifies the source configuration without exposing launch credentials.
    pub source_path: Option<String>,
    pub name: String,
    pub transport: String,
    pub enabled: bool,
    pub status: McpStatus,
    pub status_detail: Option<String>,
    pub token_count: Option<u64>,
    pub token_estimated: bool,
    #[serde(default)]
    pub tools: Vec<McpToolDefinition>,
    pub tool_error: Option<String>,
}
```

## ApprovalRequestView

Source: [approval_view.rs](../../../rust/forge/crates/forge-harness/src/provider/approval_view.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ApprovalRequestView {
    pub id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub execution_owner: Option<crate::provider::ThreadOwner>,
    pub exchange_id: Option<String>,
    pub turn_id: Option<String>,
    pub provider: String,
    pub reason: Option<String>,
    pub item_list: Vec<ApprovalItem>,
    /// Captures the original deadline independently of the active window.
    #[serde(default)]
    pub deadline: Option<InputDeadline>,
    /// Distinguishes automatic rejection from an explicit user decision.
    #[serde(default)]
    pub resolution_source: ResolutionSource,
}
```

## ApprovalAnswer

Source: [approval_view.rs](../../../rust/forge/crates/forge-harness/src/provider/approval_view.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
/// An explicit choice for one item in a pending approval request.
pub struct ApprovalAnswer {
    pub item_id: String,
    pub choice_id: String,
}
```

## ApprovalChoice

Source: [approval_view.rs](../../../rust/forge/crates/forge-harness/src/provider/approval_view.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ApprovalChoice {
    pub id: String,
    pub label: String,
    pub resolution: ApprovalResolution,
    #[serde(default)]
    pub rule_list: Vec<(String, String)>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub directory: Option<DirectoryGrant>,
}
```

## ApprovalItem

Source: [approval_view.rs](../../../rust/forge/crates/forge-harness/src/provider/approval_view.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
/// One unapproved target with choices scoped to that target.
pub struct ApprovalItem {
    pub id: String,
    pub title: String,
    pub detail: String,
    /// Full source commands containing this target, with all matching executable occurrences.
    pub command_list: Vec<ApprovalCommand>,
    pub choice_list: Vec<ApprovalChoice>,
}
```

## ApprovalResolution

Source: [approval_view.rs](../../../rust/forge/crates/forge-harness/src/provider/approval_view.rs).

```rust
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ApprovalResolution {
    AllowOnce,
    AllowExact,
    AllowBroad,
    DenyOnce,
    DenyExact,
    DenyBroad,
    /// Automatic denial by saved permissions or filesystem access policy.
    DenyPolicy,
    /// Automatic denial because approval prompts are disabled.
    DenyMode,
    /// Rejects an expired request without recording a persistent rule.
    TimedOut,
    Cancel,
}
```

## CheckRunRequest

Source: [forge-checks/selection.rs](../../../rust/forge/crates/forge-checks/src/selection.rs).

```rust
#[derive(Clone, Debug, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
/// Runs one saved check, with at most one explicit coverage override.
pub struct CheckRunRequest {
    pub check: CheckNames,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub inputs: Option<super::CheckInputValues>,
    #[serde(default)]
    pub all: bool,
}
```

## CheckNames

Source: [forge-checks/selection.rs](../../../rust/forge/crates/forge-checks/src/selection.rs).

```rust
#[derive(Clone, Debug, Deserialize, JsonSchema, Serialize)]
#[serde(untagged)]
pub enum CheckNames {
    One(String),
    Many(Vec<String>),
}
```

## CheckSelection

Source: [forge-checks/selection.rs](../../../rust/forge/crates/forge-checks/src/selection.rs).

```rust
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
/// Selects coverage without allowing the caller to replace configured commands.
pub enum CheckSelection {
    #[default]
    All,
    Inputs {
        inputs: super::CheckInputValues,
    },
    Files {
        files: Vec<String>,
    },
    Tests {
        tests: super::adapter::TestSelection,
    },
    Paths {
        paths: super::adapter::PathSelection,
    },
}
```

## CheckScope

Source: [forge-checks/config.rs](../../../rust/forge/crates/forge-checks/src/config.rs).

```rust
#[derive(Clone, Copy, Debug, Default, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Selects project-wide or task-derived coverage without changing command text.
pub enum CheckScope {
    #[default]
    All,
    Paths,
    Tests,
}
```

## CheckOverrides

Source: [forge-checks/config.rs](../../../rust/forge/crates/forge-checks/src/config.rs).

```rust
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
/// Retains user-selected check states independently of the project configuration.
pub struct CheckOverrides {
    #[serde(default)]
    pub enabled: BTreeMap<String, bool>,
    #[serde(default)]
    /// Task-local automatic selection preferences.
    pub auto: BTreeMap<String, bool>,
    #[serde(default)]
    pub scopes: BTreeMap<String, super::CheckScope>,
}
```

## CheckState

Source: [forge-checks/config.rs](../../../rust/forge/crates/forge-checks/src/config.rs).

```rust
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Separates command completion from interruption and execution prerequisites.
pub enum CheckState {
    Pending,
    Running,
    Passed,
    Failed,
    Blocked,
    Interrupted,
    Skipped,
    ConfigurationError,
    ExecutionError,
    Stale,
    Stopped,
}
```

## CommandCheck

Source: [checks/model.rs](../../../rust/forge/crates/forge-exchange/src/checks/model.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
/// Owns one exact accepted command and its durable output identities.
pub struct CommandCheck<CommandContext = Option<CheckCommand>> {
    #[serde(default)]
    /// Membership in this run's selection, independent of execution outcome.
    pub selected: bool,
    #[serde(default)]
    /// Stable inputs and selection certified by this attempt.
    pub evidence: Option<super::evidence::CheckEvidence>,
    #[serde(default)]
    /// Original run and command when an automatic run reused recorded evidence.
    pub reused_from: Option<(String, String)>,
    pub id: String,
    pub command: String,
    #[serde(default)]
    pub context: CommandContext,
    pub state: CheckState,
    pub started_at_ms: Option<i64>,
    pub completed_at_ms: Option<i64>,
    pub exit_code: Option<i32>,
    pub error: Option<String>,
    pub stdout: PathBuf,
    pub stderr: PathBuf,
    pub output: PathBuf,
    pub output_bytes: u64,
    pub preview: String,
    /// Validated structured outcome of the adapter's category contract.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub result: Option<forge_checks::adapter_result::AdapterResult>,
    /// Accepted live progress from the adapter's category contract.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub adapter_progress: Option<forge_checks::adapter_result::AdapterProgress>,
}
```

## CheckRun

Source: [checks/model.rs](../../../rust/forge/crates/forge-exchange/src/checks/model.rs).

```rust
/// Retains a Harness-owned gate without creating a provider exchange.
#[derive(Clone, Debug, Serialize)]
pub struct CheckRun<RunContext = Option<CheckRunContext>, CommandContext = Option<CheckCommand>> {
    pub id: String,
    /// Destination and source position captured before check execution begins.
    pub owner: Box<crate::timeline::TimelineOwner>,
    pub revision: u32,
    #[serde(default)]
    pub context: RunContext,
    #[serde(default)]
    pub lifecycle: Vec<CheckEvent>,
    pub shell: forge_checks::CheckShell,
    pub executable: Option<PathBuf>,
    pub workspace: String,
    pub environment_digest: String,
    pub started_at_ms: i64,
    pub completed_at_ms: Option<i64>,
    #[serde(default)]
    /// Inputs of the cancelled attempt, used to prevent an automatic retry of unchanged work.
    pub cancelled_inputs: Option<forge_checkpoint::CheckpointRecord>,
    #[serde(default)]
    /// Interrupted run that prevents automatic execution of unchanged inputs.
    pub cancelled_run_id: Option<String>,
    pub state: CheckState,
    pub progress: SemanticProgress,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub planned_tests: Option<super::PlannedTestExecution>,
    pub workspace_identity: Option<String>,
    pub workspace_digest: BTreeMap<String, String>,
    pub commands: Vec<CommandCheck<CommandContext>>,
}
```

`planned_tests` is present for plan Check attempts. It retains the authored test
inventory, the required `test_scopes` map of reviewer choices (`planned` or
`whole_suite`), and pending, resolved, or invalidated evidence. Resolved entries hold
an exact case identity, verified removal, or a resolution problem; observed case
statuses remain separate from removal outcomes. Its validated reader rejects
mismatched inventories, duplicate required-case mappings, and absence attributed
to a non-removed entry. Pending and invalidated evidence cannot pass the gate.

Resolved and invalidated states also require `inventories`. Each entry contains a
check ID, primary discovery result, and supplementary result. Primary results are
`Available` with a validated exact discovery or `Failed` with its cause.
Supplementary results additionally allow `NotRequested`. A resolved case's
`source` is `Exact` or `Static` with a path and optional line, or `Unverified`.
The reader recomputes resolutions from these inventories and rejects changed
identities, locations, duplicate checks, non-exact primary inventories, and
inconsistent removal outcomes.

Each non-null planned `result` contains `command_id` and `status`. The ID names
the selected test-verification command in this same attempt that last reported
the exact `(check ID, item ID)` outcome. The complete `CheckRun` reader validates
this reference and status against `commands`, rejecting missing or duplicate
command IDs, duplicate case results, different owners or statuses, unstarted or
skipped commands, preparation commands, and reused outcomes from earlier runs.
A null result remains unfinished
and cannot pass the planned-test gate. Invalidated attempts retain the same
reference validation while remaining unsatisfied. This format uses disposable
state 45, check history 23, plan schema 24, and verification ledger 5. Removed
legacy selection fields are not migrated from earlier disposable records.

Once discovery begins, `planned_tests.inputs` retains `source_snapshot`,
`discovery`, `context`, `test_scopes`, and `verification`. The discovery value
contains the base configuration and helper identities, task ID, and task
preferences. The context is the exact enclosing run context, including effective
reviewer exclusions and task-adjusted configuration. Verification contains the
captured ledger record and the source identity used to derive pending obligations.
The reader validates the configuration digest, task namespace, reviewer choices,
ledger structure and owner, source identity, and complete participating-check set.
Resolved records require these inputs. Pending or early-invalidated attempts may
lack them, but cannot satisfy the gate. Live execution rejects a changed ledger
generation or obligation identity; satisfying a captured obligation does not
invalidate that same run. Every retry captures a new input in a new check run.

## SubmissionWarnings

Source: [forge-plan/submission.rs](../../../rust/forge/crates/forge-plan/src/submission.rs).

`DeclarationDesign.submission_warnings` is an optional advisory record. When
present, it requires `document_version`, `plan_inputs`, `source_snapshot`,
`inputs`, and `warnings`. `inputs` retains the discovery configuration (including
helper digests), task ID, and task overrides. Each warning requires `file`,
`name`, `change`, a positive authored `line`, and `message`. Missing record fields,
empty identities, duplicate entries, and warnings for new tests are rejected.
The containing plan revision owns the record; `plan_inputs` binds its locations
to the submitted test artifact and reviewer selections.

The plan-open and plan-update responses expose this record as
`submission_warnings`. These are the observations recorded at submission. The optional comparison field `submission_warning_status` is null. Rendering uses the saved test-artifact fingerprint to attach line locations only while the authored tests and reviewer selections match.

The submission-warning addition first used disposable state version 40 and plan
schema version 19; it is also present in the newer versions described above.

## CheckCommand

`CheckPurpose` is defined in `forge-checks/src/config.rs` and belongs to each admitted
command. Definitions have no purpose field. Internal custom-runner records
require `CheckOperation.prepare`; authored configuration retains its optional
`action.prepare` flag, defaulting to false. Admission derives custom-command
purpose from that flag and adapter-command purpose from the selected operation.
Current-version records with the removed definition field or a missing internal
preparation flag are rejected.

Source: [checks/model.rs](../../../rust/forge/crates/forge-exchange/src/checks/model.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
/// Retains configured identity, requested coverage, and the handler's resolved coverage.
pub struct CheckCommand {
    /// Record whether this invocation verifies inputs or prepares changed source.
    pub purpose: super::CheckPurpose,
    /// Retain source snapshots even when preparation fails or is interrupted.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub preparation: Option<PreparationSnapshot>,
    #[serde(default)]
    /// Configured operation before named inputs resolve.
    pub operation: Option<super::CheckOperation>,
    #[serde(default)]
    /// Frozen direct invocation executed without shell interpolation.
    pub invocation: Option<super::invocation::CheckInvocation>,
    pub definition_id: String,
    pub name: String,
    /// Functional area retained with the run's frozen configuration.
    pub area: String,
    /// Reason this check was selected or excluded for this change set.
    pub reason: String,
    /// Trigger-matching paths before the handler resolves executable coverage.
    pub matched_files: Vec<String>,
    pub category: super::CheckCategory,
    pub directory: String,
    pub selection: super::CheckSelection,
    pub resolved: Option<super::CheckSelection>,
    pub depends_on: Vec<String>,
}
```

## CheckRunContext

Source: [checks/model.rs](../../../rust/forge/crates/forge-exchange/src/checks/model.rs).

```rust
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "RawCheckRunContext")]
/// Freezes project configuration and user overrides independently from the design document.
pub struct CheckRunContext {
    #[serde(default)]
    /// Permits automatic execution to reuse current recorded coverage.
    pub automatic: bool,
    pub trigger: String,
    pub task_id: Option<String>,
    pub snapshot: super::ConfigSnapshot,
    pub overrides: BTreeMap<String, bool>,
    /// Task settings captured before reviewer exclusions are applied.
    pub task_overrides: super::CheckOverrides,
    /// Complete task-relative path changes used to evaluate all check triggers.
    pub changed_files: Vec<String>,
}
```

`CheckRunContext` rejects unknown fields, including removed `planned_cases`.
Decoding validates captured task scopes and reapplies them to the authored
configuration snapshot. This preserves task choices such as whole-suite coverage
across history restoration without adding them to project configuration.

## CheckEvent

Source: [checks/model.rs](../../../rust/forge/crates/forge-exchange/src/checks/model.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
/// Anchors a check transition at a stable chronological timeline position.
pub struct CheckEvent {
    pub id: String,
    pub created_at_ms: i64,
    pub kind: CheckEventKind,
    pub check_id: Option<String>,
    pub text: String,
}
```

## CheckEventKind

Source: [checks/model.rs](../../../rust/forge/crates/forge-exchange/src/checks/model.rs).

```rust
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
/// Records lifecycle transitions once, independently of timer or output refreshes.
pub enum CheckEventKind {
    Started,
    CheckStarted,
    CheckFinished,
    CheckSkipped,
    ConfigurationError,
    ExecutionError,
    Interrupted,
    Resumed,
    Finished,
    ConfigurationSaved,
}
```

## TraceStatus

Source: [store.rs](../../../rust/forge/crates/forge-trace/src/store.rs).

```rust
#[derive(Clone, Debug, Serialize)]
pub struct TraceStatus {
    pub enabled: bool,
    pub path: String,
    pub configured: bool,
}
```

## SpawnAgentRequest

Source: [agent/coordinator.rs](../../../rust/forge/crates/forge-harness/src/agent/coordinator.rs).

```rust
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
/// Describes a new child and its initial assignment.
pub struct SpawnAgentRequest {
    pub profile: Option<String>,
    /// Use the profile's access mode when omitted.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub access: Option<SpawnAccess>,
    pub text: String,
}
```

Supply `profile` by name to select a built-in such as `worker`. `SpawnAccess` accepts `read` and `write`. Both `agent_spawn` and `session.active.agent.start` apply the profile's History setting and reject a caller-supplied `fork`.

## Agent

Source: [agent/identity.rs](../../../rust/forge/crates/forge-harness/src/agent/identity.rs).

```rust
/// Stores one reusable provider-backed agent identity and lifecycle.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Agent {
    pub id: String,
    pub session_id: String,
    pub provider_thread_id: Option<String>,
    pub definition: String,
    pub nickname: Option<String>,
    /// Retains the unique generic task name independently of native provider roles.
    pub task_name: String,
    /// Resolves stable tool targets inside this root session.
    pub task_path: String,
    /// Distinguishes model delegation from manual admission and root ownership.
    pub source: super::AgentSource,
    /// Retains independent child tuning and the effective access policy.
    pub selection: Option<super::AgentSelection>,
    /// Preserves informational messages across interruption and process restart.
    pub inbox: Vec<super::AgentMessage>,
    pub state: AgentState,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}
```

## PlanRecord

Source: [plan/mod.rs](../../../rust/forge/crates/forge-harness/src/plan/mod.rs).

```rust
/// Represents one durable plan and the exact digest under review.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanRecord {
    pub id: String,
    pub session_id: String,
    pub request: String,
    #[serde(default)]
    pub title: String,
    pub state: PlanState,
    pub working_path: String,
    #[serde(default)]
    pub document_version: u64,
    pub model_revision: u32,
    #[serde(default)]
    pub submitted_version: Option<u64>,
    #[serde(default)]
    pub accepted_revision: Option<u32>,
    pub user_revision: u32,
    #[serde(default)]
    /// Retains ordered edits the user applied with the review tools, which the next review
    /// decision reports to the model.
    pub manual_changes: Vec<forge_provider_api::forge::PlanEdit>,
    pub review_digest: Option<String>,
    pub accepted_digest: Option<String>,
    #[serde(default)]
    pub elicitation: Option<PlanElicitation>,
    /// Retain revision-scoped review evidence without creating a separate approval lifecycle.
    #[serde(default, alias = "acceptance")]
    pub review: Option<PlanReview>,
    #[serde(default)]
    pub question_ledger: PlanQuestionLedger,
    #[serde(default)]
    pub generation: PlanGeneration,
    #[serde(default)]
    pub validation_warning: Vec<PlanViolation>,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}
```

## PlanReview

Review evidence belongs to one reviewed digest. It retains source evidence,
comments, annotations, execution choices, and questions; its presence is not an
independent approval lifecycle. Schema 7 moves live legacy `acceptance` values to
`review` in plan and task records. Loading old evidence preserves its question and
answer identities and never grants new execution authority. New review attempts
have distinct set and approval-question identities. Review timeout policy uses a
typed purpose, rather than a sentinel question-set ID.

Source: [plan/mod.rs](../../../rust/forge/crates/forge-harness/src/plan/mod.rs).

```rust
/// Retain revision-scoped reviewer evidence and questions; presence is not a lifecycle state.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(from = "StoredPlanReview")]
pub struct PlanReview {
    pub review_digest: String,
    /// Identify the approval question without interpreting opaque set or question identities.
    approval_question_id: String,
    /// Inline feedback captured with the approved source snapshot.
    #[serde(default)]
    pub annotations: Vec<PlanAnnotationInput>,
    #[serde(default)]
    /// Retains the reviewer's optional acceptance note without changing the reviewed design.
    pub overall_comment: Option<String>,
    #[serde(default)]
    pub saved_source_digest: Option<String>,
    pub approval_mode_list: Vec<ApprovalMode>,
    pub elicitation: PlanElicitation,
}

```

## PlanQuestionResponse

Source: [forge-plan/src/question.rs](../../../rust/forge/crates/forge-plan/src/question.rs).

```rust
/// Defines one committed response to a planning question.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum PlanQuestionResponse {
    Selected {
        option: String,
        feedback: Option<String>,
    },
    Other {
        text: String,
    },
    Skipped,
}
```

## PlanTestSelection

Source: [forge-plan/src/design/test_selection.rs](../../../rust/forge/crates/forge-plan/src/design/test_selection.rs).

```rust
#[derive(Clone, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(deny_unknown_fields)]
/// Identifies one inventory entry independently of its rendered row or array index.
pub struct PlanTestSelection {
    pub file: String,
    pub name: String,
}
```

## QuestionOwner

Source: [plan/question_answer.rs](../../../rust/forge/crates/forge-harness/src/plan/question_answer.rs).
The target decoder uses the typed `PlanQuestionOwner`. The old `plan_acceptance`
spelling remains a decoding alias for historical targets and immutable receipts;
new review notifications use `plan_review`.

```rust
/// Select the persisted question source without exposing storage paths to callers.
#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum PlanQuestionOwner {
    /// The question set belongs to one exchange's persisted workflow state.
    Interaction,
    /// The question set belongs to the selected plan's planning decisions.
    Plan,
    /// The question set belongs to revision-scoped plan review evidence.
    #[serde(alias = "plan_acceptance")]
    PlanReview,
}

```

## QuestionTarget

Source: [plan/question_answer.rs](../../../rust/forge/crates/forge-harness/src/plan/question_answer.rs).
`PlanQuestionAnswerRequest` validates these source/set identities and a positive
revision before owner intake. The source identity and question set are not
reselected when the queued event is applied.

```rust
#[derive(Deserialize)]
struct RawQuestionTarget {
    owner: PlanQuestionOwner,
    id: String,
    set_id: String,
    revision: u32,
}
```

## PresentationOpen

Source: [buffer/session.rs](../../../rust/forge/crates/forge-harness/src/buffer/session.rs).

```rust
#[derive(Serialize)]
pub struct PresentationOpen {
    pub diff_view: forge_diff::view::DiffViewOptions,
    pub status: BufferSnapshot,
    pub syntax_pending: bool,
    pub transcript: BufferSnapshot,
    pub startup_timing: std::collections::BTreeMap<&'static str, f64>,
}
```

## PresentationSync

Source: [buffer/session.rs](../../../rust/forge/crates/forge-harness/src/buffer/session.rs).

```rust
#[derive(Serialize)]
pub struct PresentationSync {
    pub diff_view: forge_diff::view::DiffViewOptions,
    pub status: BufferSnapshot,
    pub syntax_pending: bool,
    pub patch: Vec<BufferPatch>,
    pub snapshot: Option<BufferSnapshot>,
}
```

The opening result includes all collapsed local history. Sync catches up from the applied revision.

## OutputDelivery

Source: [forge-session-view/src/output.rs](../../../rust/forge/crates/forge-session-view/src/output.rs).

```rust
#[derive(Serialize)]
pub struct OutputDelivery {
    pub patch: Option<BufferPatch>,
    pub more: bool,
}
```

## TranscriptAction

Source: [buffer/projection.rs](../../../rust/forge/crates/forge-harness/src/buffer/projection.rs).

```rust
#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TranscriptAction {
    Question {
        question_set_id: String,
    },
    Tool {
        call_id: super::identity::DisplayId,
    },
    Diff {
        text: String,
        #[serde(skip)]
        syntax: bool,
    },
    File {
        path: String,
        line: usize,
    },
    Declaration {
        plan_id: String,
        revision: u32,
        path: String,
        baseline: bool,
        document: bool,
        line: usize,
    },
    Plan {
        plan_id: String,
        revision: Option<u32>,
    },
    Agent {
        run_id: String,
    },
    Session {
        session_id: String,
    },
    Url {
        url: String,
    },
}
```
