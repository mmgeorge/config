//! Editor requests for creating a conversation and reading its initial settings.

use crate::session_info::SessionInfo;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Deserializer, Serialize, de};

/// Unload the session addressed by the envelope.
#[derive(Debug, Default, Deserialize, Serialize)]
pub struct StopSession {}

impl RpcRequest for StopSession {
    const METHOD: &'static str = "session.active.stop";
    type Response = StoppedSession;
}

/// Identifies the retired owner, including when a stop is retried.
#[derive(Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct StoppedSession {
    /// ID of the saved session that stopped running.
    pub stopped: String,
    /// Epoch that the editor must retire.
    pub runtime_epoch: String,
}

/// Create an independent conversation, optionally inheriting from a source session.
#[derive(Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct NewSessionRequest {
    /// Source whose workspace and settings apply when the envelope omits its session.
    #[serde(
        skip_serializing_if = "Option::is_none",
        deserialize_with = "optional_field"
    )]
    pub source_session_id: Option<String>,
    /// Initial display name, left unset for automatic naming.
    #[serde(
        skip_serializing_if = "Option::is_none",
        deserialize_with = "optional_field"
    )]
    pub name: Option<String>,
    /// Selectable provider ID, inherited when absent.
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "provider")]
    pub provider: Option<String>,
    /// Workspace for a conversation with no source.
    #[serde(
        skip_serializing_if = "Option::is_none",
        deserialize_with = "workspace"
    )]
    pub workspace: Option<String>,
    /// Transfer finished history from an idle source to a different provider.
    #[serde(
        skip_serializing_if = "std::ops::Not::not",
        deserialize_with = "optional_field"
    )]
    pub fork: bool,
    /// Exact model ID to validate against the destination catalog.
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "model")]
    pub model: Option<String>,
    /// Thinking level offered by the specified model.
    #[serde(
        skip_serializing_if = "Option::is_none",
        deserialize_with = "reasoning_effort"
    )]
    pub reasoning_effort: Option<String>,
}

impl RpcRequest for NewSessionRequest {
    const METHOD: &'static str = "session.new";
    type Response = SessionSnapshot;
}

/// Compare effective saved selections with the current binding.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct PermissionState {
    pub sandbox: PermissionStatus,
    pub subagent_tools: PermissionStatus,
    pub lsp_tools: PermissionStatus,
    pub session_tools: PermissionStatus,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct PermissionStatus {
    pub running: bool,
    pub saved: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub disabled_reason: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub pending_restart: Option<String>,
}

/// Read the opened session and effective settings from the full session state snapshot.
#[derive(Debug, Deserialize)]
pub struct SessionSnapshot {
    /// Persisted session created by the session state.
    pub session: SessionInfo,
    /// Identity of the live session owner.
    pub runtime_epoch: String,
    /// Access choices before applying provider limits.
    pub access_preference: forge_provider_api::access::AccessPolicy,
    /// Explicit sandbox selection for this conversation.
    #[serde(default)]
    pub sandbox_override: Option<bool>,
    #[serde(default)]
    pub permission_state: PermissionState,
    /// Initial visibility of transcript gutter guides.
    pub show_transcript_guides: bool,
    pub show_exchange_timestamps: bool,
    pub show_sticky_prompt: bool,
    /// Whether live transcript windows follow updates at the bottom.
    pub auto_scroll_timeline: bool,
    /// Visibility of token counts inherited from defaults.
    pub show_token_usage: Option<bool>,
}

/// Identify the saved session and the viewport that will display its preview.
#[derive(Deserialize, Serialize)]
pub struct SessionPreviewRequest {
    pub session_id: String,
    #[serde(default)]
    pub width: forge_buffer::width::WidthProfile,
    pub viewport_rows: usize,
}

/// Carry the same structured transcript snapshot as an opened timeline.
#[derive(Debug, Serialize, Deserialize)]
pub struct SessionPreview {
    #[serde(flatten)]
    pub transcript: forge_buffer::patch::BufferSnapshot,
    pub show_transcript_guides: bool,
    pub show_exchange_timestamps: bool,
    pub show_sticky_prompt: bool,
}

impl forge_protocol::RpcRequest for SessionPreviewRequest {
    const METHOD: &'static str = "session.preview";
    type Response = SessionPreview;
}

impl SessionPreviewRequest {
    /// Preview a saved session at the default editor width.
    pub fn new(id: &str, viewport_rows: usize) -> Self {
        Self {
            session_id: id.to_owned(),
            width: Default::default(),
            viewport_rows,
        }
    }
}

/// Rename the addressed conversation, optionally checking the previously observed name.
#[derive(Debug, Deserialize, Serialize)]
pub struct RenameSession {
    /// Match the target to the session state that owns the session.
    pub session_id: String,
    /// Replace the current display name.
    pub name: String,
    /// Reject stale generated titles after a manual rename.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expected_name: Option<String>,
    /// Opening exchange that owns an automatic title until undo or an explicit rename.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub opening_exchange_id: Option<String>,
}

impl RenameSession {
    /// Rename a session without requiring a previously observed name.
    pub fn new(session_id: impl Into<String>, name: impl Into<String>) -> Self {
        Self {
            session_id: session_id.into(),
            name: name.into(),
            expected_name: None,
            opening_exchange_id: None,
        }
    }
}

impl RpcRequest for RenameSession {
    const METHOD: &'static str = "session.active.rename";
    type Response = SessionInfo;
}

/// Select which saved conversations the picker lists, independently of resume eligibility.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SessionScope {
    /// Sessions in the requested worktree or non-Git workspace.
    #[default]
    Worktree,
    /// Sessions in worktrees sharing the requested workspace's Git common directory.
    Repo,
    /// Sessions from every workspace.
    All,
}

/// List visible conversations independently of their active owners.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
pub struct ListSessions {
    #[serde(deserialize_with = "list_scope")]
    pub scope: SessionScope,
    #[serde(
        skip_serializing_if = "Option::is_none",
        deserialize_with = "optional_field"
    )]
    pub workspace: Option<std::path::PathBuf>,
}

fn list_scope<'de, D: Deserializer<'de>>(input: D) -> Result<SessionScope, D::Error> {
    match optional_field::<Option<String>, _>(input)?.as_deref() {
        None | Some("worktree") => Ok(SessionScope::Worktree),
        Some("repo") => Ok(SessionScope::Repo),
        Some("all") => Ok(SessionScope::All),
        _ => Err(de::Error::custom("unknown session list scope")),
    }
}

impl ListSessions {
    /// Include sessions from every workspace.
    pub fn all() -> Self {
        Self {
            scope: SessionScope::All,
            workspace: None,
        }
    }
}

impl RpcRequest for ListSessions {
    const METHOD: &'static str = "session.list";
    type Response = Vec<SessionListEntry>;
}

/// Saved conversation metadata plus current ownership in this host.
#[derive(Debug, Deserialize, Serialize)]
pub struct SessionListEntry {
    #[serde(flatten)]
    pub listed: crate::history::ListedSession,
    pub active: bool,
}

/// Reopen a saved conversation and adopt its owner.
#[derive(Clone, Deserialize, Serialize)]
pub struct ResumeSession {
    pub session_id: String,
}

impl RpcRequest for ResumeSession {
    const METHOD: &'static str = "session.resume";
    type Response = SessionSnapshot;
}

/// Delete local history without deleting the native conversation.
#[derive(Deserialize, Serialize)]
pub struct DeleteSession {
    pub session_id: String,
}

impl RpcRequest for DeleteSession {
    const METHOD: &'static str = "session.delete";
    type Response = DeletedSession;
}

/// Confirm which conversation the host removed.
#[derive(Debug, Deserialize, Serialize)]
pub struct DeletedSession {
    pub deleted: String,
    pub provider_session_preserved: bool,
}

/// Change whether a conversation appears first in the picker.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PinSession {
    pub session_id: String,
    pub pinned: bool,
}

impl RpcRequest for PinSession {
    const METHOD: &'static str = "session.pin.set";
    type Response = SessionPin;
}

/// Confirm the saved pin state.
#[derive(Deserialize, Serialize)]
pub struct SessionPin {
    pub pinned: bool,
}

/// Change whether a conversation appears in the archive.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ArchiveSession {
    pub session_id: String,
    pub archived: bool,
}

impl RpcRequest for ArchiveSession {
    const METHOD: &'static str = "session.archive.set";
    type Response = SessionArchive;
}

/// Confirm the saved archive state.
#[derive(Deserialize, Serialize)]
pub struct SessionArchive {
    pub archived: bool,
}

/// Recall the immediately preceding authored draft, or the latest when no cursor is supplied.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct RecallPrompt {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub before: Option<String>,
}

impl RpcRequest for RecallPrompt {
    const METHOD: &'static str = "session.prompt.history.recall";
    type Response = PromptRecall;
}

/// An absent entry marks the beginning of history.
#[derive(Debug, Deserialize, Serialize)]
pub struct PromptRecall {
    pub entry: Option<RecalledPrompt>,
}

/// Saved user draft with its exclusive cursor for the next read.
#[derive(Debug, Deserialize, Serialize)]
pub struct RecalledPrompt {
    pub cursor: String,
    pub draft: crate::attachment::PromptDraft,
}

/// Save the draft as authored, before command expansion.
#[derive(Deserialize, Serialize)]
#[serde(transparent)]
pub struct RecordPrompt(pub crate::attachment::PromptDraft);

impl RpcRequest for RecordPrompt {
    const METHOD: &'static str = "session.active.prompt.history.record";
    type Response = RecordedPrompt;
}

/// Acknowledge the committed draft.
#[derive(Deserialize, Serialize)]
pub struct RecordedPrompt {
    pub recorded: bool,
}

/// Select the latest checkpoint or a specific turn in the source history.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
pub struct ForkSession {
    #[serde(
        skip_serializing_if = "Option::is_none",
        deserialize_with = "optional_field"
    )]
    pub session_id: Option<String>,
    #[serde(
        skip_serializing_if = "Option::is_none",
        deserialize_with = "optional_field"
    )]
    pub name: Option<String>,
    #[serde(
        skip_serializing_if = "std::ops::Not::not",
        deserialize_with = "optional_field"
    )]
    pub aside: bool,
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "fork_id")]
    pub exchange_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none", deserialize_with = "fork_id")]
    pub turn_id: Option<String>,
}

impl RpcRequest for ForkSession {
    const METHOD: &'static str = "session.fork";
    type Response = ForkSnapshot;
}

/// Carry fork timing alongside the child session snapshot.
#[derive(Debug, Deserialize, Serialize)]
pub struct ForkSnapshot<T = SessionSnapshot> {
    #[serde(flatten)]
    pub snapshot: T,
    pub fork_performance: ForkPerformance,
}

/// Distinguish local session creation from the native copy that may still be running.
#[derive(Debug, Deserialize, Serialize)]
pub struct ForkPerformance {
    pub total_ms: f64,
    pub timing: Vec<forge_provider_api::ProviderTimingRecord>,
    pub provider_pending: bool,
}

/// List the valid fork boundaries in visible history.
#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ListForkTurns {}

impl RpcRequest for ListForkTurns {
    const METHOD: &'static str = "session.fork.turn.list";
    type Response = Vec<ForkTurn>;
}

/// Identify an exchange and the checkpoint offered in the picker.
#[derive(Debug, Deserialize, PartialEq, Eq)]
pub struct ForkTurn {
    pub id: String,
    pub turn_id: String,
    pub prompt: String,
}

/// Keep explicit nulls distinct from omitted fork coordinates.
fn fork_id<'de, D: Deserializer<'de>>(input: D) -> Result<Option<String>, D::Error> {
    String::deserialize(input).map(Some)
}

/// Preserve the editor's lenient handling of non-string hints and non-boolean flags.
fn optional_field<'de, T: Deserialize<'de> + Default, D: Deserializer<'de>>(
    input: D,
) -> Result<T, D::Error> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Hint<T> {
        Valid(T),
        Ignored(de::IgnoredAny),
    }
    Ok(match Hint::deserialize(input)? {
        Hint::Valid(value) => value,
        Hint::Ignored(_) => T::default(),
    })
}

// Explicit nulls must fail instead of silently selecting inherited defaults.
fn provider<'de, D: Deserializer<'de>>(input: D) -> Result<Option<String>, D::Error> {
    String::deserialize(input)
        .map(Some)
        .map_err(|_| de::Error::custom("provider must be a provider ID"))
}

fn workspace<'de, D: Deserializer<'de>>(input: D) -> Result<Option<String>, D::Error> {
    String::deserialize(input)
        .map(Some)
        .map_err(|_| de::Error::custom("workspace must be a path"))
}

fn model<'de, D: Deserializer<'de>>(input: D) -> Result<Option<String>, D::Error> {
    String::deserialize(input)
        .map(Some)
        .map_err(|_| de::Error::custom("model must be a nonempty model ID"))
}

fn reasoning_effort<'de, D: Deserializer<'de>>(input: D) -> Result<Option<String>, D::Error> {
    String::deserialize(input)
        .map(Some)
        .map_err(|_| de::Error::custom("reasoning_effort must be a string"))
}
