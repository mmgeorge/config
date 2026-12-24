//! Describe Background transcript requests and reply payloads.
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

/// Return selectable sessions and the selected session's settings and transcript reply.
#[derive(Serialize)]
pub struct BackgroundTimeline<Summary> {
    pub(super) sessions: Vec<Summary>,
    pub(super) session: Option<Summary>,
    #[serde(skip_serializing_if = "Option::is_none", flatten)]
    pub(super) detail: Option<TimelineDetail>,
}

#[derive(Serialize)]
pub(super) struct TimelineDetail {
    pub(super) settings: crate::settings::SettingsSnapshot,
    pub(super) result: Option<BackgroundViewReply>,
}

/// Select a saved session and optionally update its transcript.
#[derive(Default, Deserialize)]
pub struct BackgroundTimelineRequest {
    pub data_root: PathBuf,
    pub workspace: String,
    pub session_id: Option<String>,
    #[serde(rename = "presentation")]
    pub view: Option<crate::session::timeline::ViewRequest>,
}

impl<Summary> BackgroundTimeline<Summary> {
    /// Get the result of the requested transcript operation.
    pub fn view(&self) -> Option<&BackgroundViewReply> {
        self.detail.as_ref()?.result.as_ref()
    }
}

/// The selected operation defines the editor's reply shape.
#[derive(Serialize)]
#[serde(untagged)]
pub enum BackgroundViewReply {
    Open(Box<crate::session::timeline::OpenedTranscript>),
    Sync(Box<crate::session::timeline::TranscriptSync>),
    Highlighted {},
    Diff(crate::session::timeline::diff_view::DiffUpdate),
    View(crate::session::timeline::ViewReply),
}
