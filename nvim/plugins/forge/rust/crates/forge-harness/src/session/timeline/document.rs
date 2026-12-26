//! Handle editor requests against the session's open transcript.
use super::pages::exclude_live_exchanges;
use super::*;
use serde::{Deserialize, Serialize};

#[derive(Serialize)]
#[serde(untagged)]
pub enum ViewReply {
    Empty {},
    Open(Box<OpenedTranscript>),
    Sync(Box<TranscriptSync>),
    Snapshot {
        #[serde(flatten)]
        snapshot: Box<BufferSnapshot>,
        #[serde(skip_serializing_if = "Option::is_none")]
        diff_view: Option<forge_diff_view::view::DiffViewOptions>,
    },
    Navigation(Box<forge_transcript::PromptNavigation>),
    Action(Box<TranscriptAction>),
    ToolOutput {
        snapshot: Box<BufferSnapshot>,
        more: bool,
        title: String,
    },
    Demand(Box<forge_transcript::output_document::OutputPage>),
    Diff {
        kind: DiffTarget,
    },
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffTarget {
    Diff,
}

/// Facts about the open transcript, sent with every opening and sync reply.
#[derive(Serialize)]
pub struct TranscriptState {
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub can_interrupt_steering: bool,
    /// Throughput for the newest exchange, absent until the provider reports complete timing.
    pub(crate) exchange_speed: Option<String>,
    pub(crate) diff_view: forge_diff_view::view::DiffViewOptions,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub(crate) suggestion_paths: Vec<String>,
    pub syntax_pending: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub history_pending: bool,
    /// Milliseconds until a pending steer becomes visible, absent during normal work.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub activity_due_in_ms: Option<u64>,
}

impl TranscriptState {
    fn read(open: &Transcript, records: &Records, steering: Option<&SteeringAvailability>) -> Self {
        Self {
            can_interrupt_steering: SessionTimeline::can_interrupt_steering(
                records, steering, open,
            ),
            exchange_speed: timeline_speed(open, records),
            diff_view: open.diff.view.committed(),
            suggestion_paths: suggestion_paths(open),
            syntax_pending: syntax::pending(open, records),
            history_pending: open.history_pending(),
            activity_due_in_ms: open.activity_due_in_ms(Instant::now().into_std()),
        }
    }
}

#[derive(Serialize)]
pub struct OpenedTranscript {
    #[serde(flatten)]
    pub state: TranscriptState,
    pub status: BufferSnapshot,
    pub transcript: BufferSnapshot,
}

/// Carry owned updates so the editor reply can be encoded after releasing the timeline lock.
#[derive(Serialize)]
pub struct TranscriptSync {
    #[serde(flatten)]
    pub state: TranscriptState,
    /// Updated status document, omitted when the client already holds the current revision.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<BufferSnapshot>,
    pub patch: Vec<BufferPatch>,
    pub snapshot: Option<BufferSnapshot>,
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case")]
pub enum ViewRequest {
    DiffInput {
        input: DocumentInput,
    },
    Node {
        #[serde(flatten)]
        request: forge_transcript::nodes::NodeRequest,
    },
    BackgroundTerminals,
    Recap {
        model: String,
    },
    SessionName {
        generation: Box<crate::settings::TextGenerationConfig>,
        opening_exchange_id: Option<String>,
    },
    TerminateTerminal {
        id: String,
    },
    Highlight {
        document: DocumentId,
    },
    SuggestionRefresh {
        document: DocumentId,
        path: String,
        source: Option<String>,
        applied: Option<TargetId>,
    },
    PlanOpen {
        #[serde(default)]
        expanded_files: std::collections::BTreeSet<String>,
        document: DocumentId,
        view: ViewId,
        plan_id: String,
        digest: String,
        revision: Option<u32>,
        width: WidthProfile,
        saved_source_digest: Option<String>,
        focused_annotation: Option<String>,
    },
    PlanAction {
        input: DocumentInput,
        /// Visible change blocks captured by a Visual viewed-state command.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        selected_blocks: Option<Vec<forge_buffer::identity::BlockId>>,
    },
    PlanBody {
        document: DocumentId,
        saved_source_digest: String,
        file: String,
    },
    /// Complete an on-demand project-LSP lookup against the originating review action.
    PlanDefinition {
        input: DocumentInput,
        source: crate::plan::WorkspaceDefinition,
        target: crate::plan::DefinitionLocation,
    },
    PlanSaveAnnotations {
        document: DocumentId,
        saved_source_digest: String,
        annotation: Vec<crate::plan::ReviewAnnotation>,
    },
    PlanView {
        document: DocumentId,
        view: ViewId,
        width: Option<WidthProfile>,
    },
    PlanClose {
        document: DocumentId,
    },
    Open {
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    Sync {
        document: DocumentId,
        revision: DocumentRevision,
    },
    HistoryBefore {
        document: DocumentId,
        revision: DocumentRevision,
    },
    Snapshot {
        document: DocumentId,
    },
    Input {
        input: DocumentInput,
    },
    NavigatePrompt {
        input: DocumentInput,
        previous: bool,
    },
    SelectAgent {
        document: DocumentId,
        sequence: u64,
        run_id: Option<String>,
        #[serde(default)]
        exchange_id: Option<String>,
    },
    Close {
        document: DocumentId,
    },
    Resize {
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    CloseView {
        document: DocumentId,
        view: ViewId,
    },
    OpenView {
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    ToolOpen {
        input: DocumentInput,
        document: DocumentId,
    },
    ToolDemand {
        document: DocumentId,
        revision: DocumentRevision,
    },
    ToolExport {
        document: DocumentId,
    },
}

impl forge_protocol::HostRequest for ViewRequest {
    fn method(&self) -> &'static str {
        "session.active.document"
    }
}

impl ViewRequest {
    /// Get the open transcript or tool output that this request reads or changes.
    pub(crate) fn document(&self) -> Option<&DocumentId> {
        match self {
            Self::DiffInput { input }
            | Self::Input { input }
            | Self::NavigatePrompt { input, .. }
            | Self::ToolOpen { input, .. } => Some(&input.document),
            Self::Node { request } => Some(&request.document),
            Self::Highlight { document }
            | Self::SuggestionRefresh { document, .. }
            | Self::Open { document, .. }
            | Self::Sync { document, .. }
            | Self::HistoryBefore { document, .. }
            | Self::Snapshot { document }
            | Self::SelectAgent { document, .. }
            | Self::Close { document }
            | Self::Resize { document, .. }
            | Self::CloseView { document, .. }
            | Self::OpenView { document, .. }
            | Self::ToolDemand { document, .. }
            | Self::ToolExport { document } => Some(document),
            Self::BackgroundTerminals
            | Self::Recap { .. }
            | Self::SessionName { .. }
            | Self::TerminateTerminal { .. }
            | Self::PlanOpen { .. }
            | Self::PlanAction { .. }
            | Self::PlanBody { .. }
            | Self::PlanDefinition { .. }
            | Self::PlanSaveAnnotations { .. }
            | Self::PlanView { .. }
            | Self::PlanClose { .. } => None,
        }
    }
}

impl SessionTimeline {
    pub(crate) fn apply_request(
        timeline_lock: &std::sync::Mutex<Self>,
        request: ViewRequest,
    ) -> Result<ViewReply> {
        let mut guard = match &request {
            ViewRequest::HistoryBefore { document, .. } => {
                Self::lock_for_older(timeline_lock, document)?
            }
            _ => Self::lock(timeline_lock)?,
        };
        let session = &mut *guard;
        if !matches!(
            &request,
            ViewRequest::Sync { .. } | ViewRequest::Close { .. }
        ) {
            session.flush_document()?;
        }
        let now_ms = session.clock.now_ms();
        match request {
            ViewRequest::SuggestionRefresh {
                document,
                path,
                source,
                applied,
            } => {
                let open = Transcript::document_mut(&mut session.open, &document)?;
                open.refresh_suggestions(&path, source, applied.as_ref());
                Ok(ViewReply::Empty {})
            }
            ViewRequest::DiffInput { .. } => {
                crate::error::bail!("timeline diff controls require the asynchronous service owner")
            }
            ViewRequest::Node { request } => {
                Self::update_node(timeline_lock, guard, request)?;
                Ok(ViewReply::Empty {})
            }
            ViewRequest::Highlight { .. } => {
                crate::error::bail!("syntax requires the asynchronous service owner")
            }
            ViewRequest::PlanOpen { .. }
            | ViewRequest::PlanBody { .. }
            | ViewRequest::PlanAction { .. }
            | ViewRequest::PlanDefinition { .. }
            | ViewRequest::PlanSaveAnnotations { .. }
            | ViewRequest::PlanView { .. }
            | ViewRequest::PlanClose { .. } => {
                crate::error::bail!("plan review requires the physical storage owner")
            }
            ViewRequest::OpenView {
                document,
                view,
                width,
            } => {
                let open = Transcript::document_mut(&mut session.open, &document)?;
                if open.open_view(view, width)? {
                    reflow(
                        open,
                        &session.records,
                        &session.todos,
                        now_ms,
                        session.heading_display,
                    )?;
                }
                Ok(ViewReply::Empty {})
            }
            ViewRequest::SelectAgent {
                document,
                sequence,
                run_id,
                exchange_id,
            } => {
                Self::select_agent(
                    timeline_lock,
                    guard,
                    document,
                    sequence,
                    run_id,
                    exchange_id,
                )?;
                Ok(ViewReply::Empty {})
            }
            ViewRequest::NavigatePrompt { input, previous } => {
                let open = session.validate_input(&input)?;
                let navigation = open.navigate_prompt(input, previous)?;
                Ok(ViewReply::Navigation(Box::new(navigation)))
            }
            ViewRequest::ToolOpen { input, document } => {
                document.validate()?;
                let TranscriptAction::Tool { call_id } = session.action(input)? else {
                    crate::error::bail!("transcript target is not a tool output");
                };
                let open = session
                    .open
                    .as_mut()
                    .context("session presentation is not open")?;
                let snapshot = open.open_tool_output(document, call_id)?;
                Ok(ViewReply::ToolOutput {
                    snapshot: Box::new(snapshot),
                    more: true,
                    title: format!("Tool output {call_id}"),
                })
            }
            ViewRequest::ToolDemand { document, revision } => {
                let open = session
                    .open
                    .as_mut()
                    .context("session presentation is not open")?;
                Ok(ViewReply::Demand(Box::new(
                    open.demand_tool_output(&document, revision)?,
                )))
            }
            ViewRequest::ToolExport { .. } => {
                crate::error::bail!("tool export requires the initialized session service")
            }
            ViewRequest::BackgroundTerminals
            | ViewRequest::TerminateTerminal { .. }
            | ViewRequest::Recap { .. }
            | ViewRequest::SessionName { .. } => {
                crate::error::bail!("provider operation requires the provider owner")
            }
            ViewRequest::Open {
                document,
                view,
                width,
            } => Ok(ViewReply::Open(Box::new(
                session.open(document, view, width)?,
            ))),
            ViewRequest::Sync { document, revision }
            | ViewRequest::HistoryBefore { document, revision } => Ok(ViewReply::Sync(Box::new(
                session.sync(&document, revision)?,
            ))),
            ViewRequest::Snapshot { document } => {
                let snapshot = Box::new(session.snapshot(&document)?);
                let diff_view = session
                    .open
                    .as_ref()
                    .filter(|open| open.id() == &document)
                    .map(|open| open.diff.view.committed());
                Ok(ViewReply::Snapshot {
                    snapshot,
                    diff_view,
                })
            }
            ViewRequest::Input { input } => match session.action(input)? {
                TranscriptAction::Diff { .. } => Ok(ViewReply::Diff {
                    kind: DiffTarget::Diff,
                }),
                TranscriptAction::SavedQuestion {
                    exchange_id,
                    question_set_id,
                } => {
                    let root = session
                        .open
                        .as_ref()
                        .and_then(|open| open.history.as_ref())
                        .context("question target has no saved history")?
                        .root
                        .clone();
                    let session_id = session.records.session_id.clone();
                    drop(guard);
                    let store = crate::history::ReadStore::current(&root)?;
                    let questions =
                        store.saved_question_set(&session_id, exchange_id, &question_set_id)?;
                    Ok(ViewReply::Action(Box::new(
                        TranscriptAction::HistoricalQuestions {
                            question_set_id,
                            questions,
                        },
                    )))
                }
                action => Ok(ViewReply::Action(Box::new(action))),
            },
            ViewRequest::Close { document } => {
                session.close(&document)?;
                Ok(ViewReply::Empty {})
            }
            ViewRequest::Resize {
                document,
                view,
                width,
            } => {
                let open = Transcript::document_mut(&mut session.open, &document)?;
                if open.resize_view(&view, width)? {
                    reflow(
                        open,
                        &session.records,
                        &session.todos,
                        now_ms,
                        session.heading_display,
                    )?;
                }
                Ok(ViewReply::Empty {})
            }
            ViewRequest::CloseView { document, view } => {
                let open = Transcript::document_mut(&mut session.open, &document)?;
                if open.close_view(&view) {
                    reflow(
                        open,
                        &session.records,
                        &session.todos,
                        now_ms,
                        session.heading_display,
                    )?;
                }
                Ok(ViewReply::Empty {})
            }
        }
    }

    pub fn open(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<OpenedTranscript> {
        self.open_transcript(document, view, width, None, 0)
    }

    pub(super) fn open_transcript(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        saved: Option<DocumentPage>,
        history_page_rows: usize,
    ) -> Result<OpenedTranscript> {
        self.flush_document()?;
        let now_ms = self.clock.now_ms();
        document.validate()?;
        if let Some(open) = self.open.as_mut() {
            ensure!(
                open.id() == &document,
                "session presentation is already owned by another document lifetime"
            );
            if open.open_view(view, width)? {
                reflow(
                    open,
                    &self.records,
                    &self.todos,
                    now_ms,
                    self.heading_display,
                )?;
                flush_open_document(open, &self.records, now_ms, self.heading_display)?;
            }
            return opened(
                open,
                &self.records,
                self.steering_availability.as_ref(),
                false,
            );
        }

        let mut page = saved;
        if let Some(page) = &mut page {
            exclude_live_exchanges(&self.records, page);
        }
        let timeline = self.records.view(self.heading_display, now_ms);
        let mut open = Transcript::open(
            document,
            view,
            width,
            &timeline,
            page,
            self.records.recent_response_exchanges(),
        )?;
        if let Some(history) = &mut open.history {
            history.page_rows = history_page_rows;
        }
        open.status.set_todos(&self.todos)?;
        open.status_refresh_pending = true;
        let now = Instant::now().into_std();
        if let Some(pending) = self.pending_input.take() {
            open.replace_pending_inputs(&timeline, now, Some(pending))?;
        } else {
            open.refresh_pending_inputs(&timeline, now)?;
        }
        flush_open_document(&mut open, &self.records, now_ms, self.heading_display)?;
        let reply = opened(
            &mut open,
            &self.records,
            self.steering_availability.as_ref(),
            true,
        )?;
        self.document_lifetime = Arc::default();
        self.open = Some(open);
        Ok(reply)
    }

    /// Get the retained patch chain or a replacement transcript when its revision is missing.
    pub fn sync(
        &mut self,
        document: &DocumentId,
        revision: DocumentRevision,
    ) -> Result<TranscriptSync> {
        if let Some(failure) = self.document(document)?.failure() {
            return Err(
                forge_transcript::TranscriptError::RequiresReopen(failure.to_owned()).into(),
            );
        }
        self.flush_document()?;
        let open = Transcript::document_mut(&mut self.open, document)?;
        let state = TranscriptState::read(open, &self.records, self.steering_availability.as_ref());
        let (patch, snapshot, status) = open.sync(revision)?;
        Ok(TranscriptSync {
            state,
            status,
            patch: patch.into_iter().cloned().collect(),
            snapshot,
        })
    }

    pub fn snapshot(&self, document: &DocumentId) -> Result<BufferSnapshot> {
        let open = self
            .open
            .as_ref()
            .context("session presentation is not open")?;
        if let Some(snapshot) = open.tool_output_snapshot(document) {
            Ok(snapshot)
        } else if open.status.id() == document {
            Ok(open.status.snapshot())
        } else {
            self.document(document)?
                .sections
                .document
                .snapshot()
                .map_err(crate::HarnessError::from)
        }
    }

    pub(crate) fn action(&mut self, input: DocumentInput) -> Result<TranscriptAction> {
        Ok(self.flush_for_input(&input)?.activate(&input)?)
    }

    pub(super) fn validate_input(&mut self, input: &DocumentInput) -> Result<&mut Transcript> {
        let open = self.flush_for_input(input)?;
        open.validate_input(input)?;
        Ok(open)
    }

    fn flush_for_input(&mut self, input: &DocumentInput) -> Result<&mut Transcript> {
        self.flush_document()?;
        input.validate()?;
        self.open
            .as_mut()
            .context("session presentation is not open")
    }

    pub(crate) fn close(&mut self, document: &DocumentId) -> Result<()> {
        if let Some(open) = self.open.as_mut()
            && open.close_tool_output(document)?
        {
            return Ok(());
        }
        let open = Transcript::document_mut(&mut self.open, document)?;
        open.close_tool_outputs()?;
        self.open = None;
        self.records.saved_child = None;
        Ok(())
    }

    pub(crate) fn close_all(&mut self) -> Result<()> {
        if let Some(open) = &self.open {
            self.close(&open.id().clone())?;
        }
        Ok(())
    }

    pub(crate) fn export_tool(&mut self, document: &DocumentId) -> Result<std::path::PathBuf> {
        self.open
            .as_mut()
            .context("session presentation is not open")?
            .export_tool_output(document)
            .map_err(crate::HarnessError::from)
    }

    pub(crate) fn document(&self, document: &DocumentId) -> Result<&Transcript> {
        let open = self
            .open
            .as_ref()
            .context("session presentation is not open")?;
        ensure!(
            open.id() == document,
            "transcript document identity changed"
        );
        Ok(open)
    }
}

fn suggestion_paths(open: &Transcript) -> Vec<String> {
    open.syntax
        .values()
        .filter_map(|job| job.suggestion.as_ref())
        .map(|suggestion| suggestion.edit.path.clone())
        .collect()
}

/// Select the newest exchange before checking its metrics, so older speeds cannot leak forward.
fn timeline_speed(open: &Transcript, timeline: &Records) -> Option<String> {
    let exchange = if let Some(child) = &open.selected_child {
        timeline.selected_child(child)?.exchanges().last()?
    } else {
        timeline.latest_root_exchange()?
    };
    forge_transcript::render::exchange_speed(exchange)
}

fn opened(
    open: &mut Transcript,
    records: &Records,
    steering: Option<&SteeringAvailability>,
    created: bool,
) -> Result<OpenedTranscript> {
    let (transcript, status) = open.open_snapshots()?;
    let mut state = TranscriptState::read(open, records, steering);
    if created {
        state.syntax_pending = !open.syntax.is_empty();
    }
    Ok(OpenedTranscript {
        state,
        status,
        transcript,
    })
}

pub(super) fn reflow(
    open: &mut Transcript,
    timeline: &Records,
    todos: &[forge_provider_api::Todo],
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<()> {
    let child = open
        .selected_child
        .as_ref()
        .and_then(|child| timeline.selected_child(child))
        .map(crate::session::agents::Agent::view);
    let recent = recent_response_window(open, timeline);
    let view = timeline.view(heading_display, now_ms);
    let width_changed = open.redraw(&view, child.as_ref(), recent)?;
    open.status_refresh_pending = true;
    open.status.set_todos(if open.selected_child.is_none() {
        todos
    } else {
        &[]
    })?;
    if width_changed {
        open.refresh_pending_inputs(&view, Instant::now().into_std())?;
    }
    Ok(())
}

pub(super) fn flush_open_document(
    open: &mut Transcript,
    timeline: &Records,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<()> {
    let now = Instant::now().into_std();
    if open.activity_due_in_ms(now) == Some(0) {
        open.refresh_pending_inputs(&timeline.view(heading_display, now_ms), now)?;
    }
    open.flush()?;
    if open.status_refresh_pending {
        let status = open
            .selected_child
            .is_none()
            .then(|| timeline.status())
            .flatten();
        let phase = status
            .map(|state| status::render_status(state, open.width(), now_ms, None))
            .transpose()?
            .flatten();
        open.status.set_phase(phase)?;
        open.status_refresh_pending = false;
    }
    Ok(())
}
