//! Active session state, input queue reads, and turn control.
use forge_exchange::question::QuestionSnapshot;
use forge_harness::protocol::input::{EventCursor, InputSnapshot, PromptDraft, SessionStatus};
use forge_harness::session::SessionInfo;
use forge_harness::task::{Task, TaskStatus};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Read the active session's input queue.
#[derive(Serialize)]
pub struct GetInput {}

impl RpcRequest for GetInput {
    const METHOD: &'static str = "session.active.input.get";
    type Response = InputSnapshot;
}

/// Read the active session's state.
#[derive(Serialize)]
pub struct GetState {}

impl RpcRequest for GetState {
    const METHOD: &'static str = "session.active.state.get";
    type Response = ActiveState;
}

/// Session and input queue at one editor event cursor.
#[derive(Debug, Deserialize)]
pub struct ActiveState {
    pub session: SessionInfo,
    pub status: SessionStatus,
    pub input: InputSnapshot,
    #[serde(rename = "live_publication")]
    pub event_cursor: EventCursor,
    pub questions: QuestionSnapshot,
    pub artifact: Vec<Artifact>,
    pub agent: Agents,
    pub prompt_history: Option<Vec<PromptDraft>>,
}

/// Child agents shown for the session.
#[derive(Debug, Deserialize)]
pub struct Agents {
    pub children: Vec<AgentRow>,
}

/// One child agent and its displayed state.
#[derive(Debug, Deserialize)]
pub struct AgentRow {
    pub state: String,
}

impl ActiveState {
    /// Get the task status, which can be paused while an unrelated chat turn works.
    pub fn task_status(&self) -> Option<TaskStatus> {
        self.session.active_task.as_ref().map(Task::status)
    }
}

/// Plan listed in the session state.
#[derive(Debug, Deserialize)]
pub struct Artifact {
    pub id: String,
}

/// List child agents retained in the session's history.
#[derive(Serialize)]
pub struct AgentHistory {}

impl RpcRequest for AgentHistory {
    const METHOD: &'static str = "session.active.agent.history.list";
    type Response = serde_json::Value;
}

/// Compact the provider's context.
#[derive(Serialize)]
pub struct CompactContext {
    pub operation_id: String,
}

impl RpcRequest for CompactContext {
    const METHOD: &'static str = "session.active.compact";
    type Response = CompactionReceipt;
}

/// Outcome of a compaction request.
#[derive(Debug, Deserialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum CompactionReceipt {
    Completed,
    OutcomeUnknown { error: String },
}

/// Interrupt the active turn to collect pending steering input.
#[derive(Serialize)]
pub struct InterruptTurn {}

impl RpcRequest for InterruptTurn {
    const METHOD: &'static str = "session.active.turn.interrupt";
    type Response = InterruptReceipt;
}

/// Outcome of an interrupt request.
#[derive(Deserialize)]
pub struct InterruptReceipt {
    outcome: InterruptOutcome,
}

impl InterruptReceipt {
    /// Check whether the interrupt found no eligible turn.
    pub fn no_work(&self) -> bool {
        let InterruptOutcome::Cancelled(cancellation) = &self.outcome;
        cancellation.disposition == "no_work"
    }
}

#[derive(Deserialize)]
#[serde(tag = "outcome", content = "result", rename_all = "snake_case")]
enum InterruptOutcome {
    Cancelled(Cancellation),
}

#[derive(Deserialize)]
struct Cancellation {
    disposition: String,
}
