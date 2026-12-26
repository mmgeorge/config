//! Editor requests for creating a conversation and reading its initial settings.

use crate::session_info::SessionInfo;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_protocol::{HostRequest, RpcRequest};
use serde::{Deserialize, Deserializer, Serialize, de};

/// Identifies the retired owner, including when a stop is retried.
#[derive(Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct StoppedSession {
    /// ID of the saved session that stopped running.
    pub stopped: String,
    /// Epoch that the editor must retire.
    pub runtime_epoch: String,
}

/// Start shared services, or open a conversation with the supplied configuration.
#[derive(Deserialize, Serialize)]
pub struct InitializeSession {
    #[serde(default, deserialize_with = "services_only")]
    pub services_only: bool,
    /// Prefer the saved provider when no conversation is named.
    #[serde(default)]
    pub use_saved_provider: bool,
    /// View that can accept input before the provider thread opens.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub attachment: Option<Attachment>,
    #[serde(flatten)]
    pub initialize: crate::session::InitializeRequest,
}

impl HostRequest for InitializeSession {
    fn method(&self) -> &'static str {
        "session.initialize"
    }
}

/// Editor view to open together with a conversation.
#[derive(Clone, Deserialize, Serialize)]
pub struct Attachment {
    pub editor_instance_id: String,
    pub request_id: String,
    pub document_id: DocumentId,
    pub view_id: ViewId,
    pub width: WidthProfile,
    #[serde(default)]
    pub viewport_rows: Option<usize>,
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
    pub(crate) saved: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) disabled_reason: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) pending_restart: Option<String>,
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
#[derive(Deserialize)]
pub struct SessionPreviewRequest {
    pub(crate) session_id: String,
    #[serde(default)]
    pub(crate) width: forge_buffer::width::WidthProfile,
    pub(crate) viewport_rows: usize,
}

/// Carry the same structured transcript snapshot as an opened timeline.
#[derive(Debug, Serialize, Deserialize)]
pub struct SessionPreview {
    #[serde(flatten)]
    pub transcript: forge_buffer::patch::BufferSnapshot,
    pub(crate) show_transcript_guides: bool,
    pub(crate) show_exchange_timestamps: bool,
    pub(crate) show_sticky_prompt: bool,
}

/// Rename the addressed conversation, optionally checking the previously observed name.
#[derive(Debug, Deserialize)]
pub struct RenameSession {
    /// Match the target to the session state that owns the session.
    pub(crate) session_id: String,
    /// Replace the current display name.
    pub(crate) name: String,
    /// Reject stale generated titles after a manual rename.
    pub expected_name: Option<String>,
    /// Opening exchange that owns an automatic title until undo or an explicit rename.
    pub opening_exchange_id: Option<String>,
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
    pub(crate) deleted: String,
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
    type Response = SessionSnapshot;
}

/// List the valid fork boundaries in visible history.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ListForkTurns {}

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

/// Retain the initialization diagnostic for a non-boolean mode.
fn services_only<'de, D: Deserializer<'de>>(input: D) -> Result<bool, D::Error> {
    bool::deserialize(input).map_err(|_| de::Error::custom("services_only must be a boolean"))
}
