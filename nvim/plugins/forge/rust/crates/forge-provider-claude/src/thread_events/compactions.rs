//! Track Claude's requested and automatic context compactions.

use crate::transport::wire::stdout::{
    CompactBoundaryFrame, CompactMetadata, ResultFrame, StatusFrame,
};
use forge_provider_api::{
    AdapterActivity, Compaction, CompactionState, FailureDisposition, ProviderError,
    ProviderErrorKind, ProviderEventSink, ProviderOperation, ProviderOperationError, ProviderPhase,
    ThreadEvent, ThreadId,
};
use forge_provider_runtime::error::{now_ms, provider_failure};
use tokio::sync::{Mutex, oneshot};

/// Track each compaction until the CLI reports its terminal result.
#[derive(Default)]
pub(super) struct Compactions {
    requested: Mutex<Option<RequestedCompaction>>,
    automatic: Mutex<Option<Compaction>>,
}

impl Compactions {
    /// Reserve the manual command and its result channel before writing it.
    pub(super) async fn begin(
        &self,
        sink: ProviderEventSink,
        thread_id: &ThreadId,
        id: &str,
    ) -> Result<oneshot::Receiver<Option<Compaction>>, ProviderError> {
        let mut requested = self.requested.lock().await;
        if requested.is_some() {
            return Err(provider_failure(ProviderErrorKind::ExecutionActive));
        }
        let (ended, receiver) = oneshot::channel();
        *requested = Some(RequestedCompaction {
            sink,
            record: running_compaction(thread_id, id.to_owned(), true),
            ended: Some(ended),
        });
        Ok(receiver)
    }

    /// Check whether a manual compaction owns the binding.
    pub(super) async fn is_active(&self) -> bool {
        self.requested.lock().await.is_some()
    }

    /// Get the event sink of the running manual compaction.
    pub(super) async fn requested_sink(&self) -> Option<ProviderEventSink> {
        self.requested
            .lock()
            .await
            .as_ref()
            .map(|requested| requested.sink.clone())
    }

    /// Release the manual command after collection.
    pub(super) async fn release(&self) {
        *self.requested.lock().await = None;
    }

    /// Notify a pending manual command that the binding failed.
    pub(super) async fn binding_failed(&self) -> Result<(), CompactionWaiterClosedError> {
        if let Some(requested) = self.requested.lock().await.as_mut()
            && let Some(ended) = requested.ended.take()
            && ended.send(None).is_err()
        {
            return Err(CompactionWaiterClosedError);
        }
        Ok(())
    }

    /// Publish a manual progress update and report whether a manual command owns the frame.
    pub(super) async fn requested_status(
        &self,
        status: &StatusFrame,
    ) -> Result<bool, ProviderError> {
        let mut requested = self.requested.lock().await;
        let Some(requested) = requested.as_mut() else {
            return Ok(false);
        };
        if apply_compaction_status(&mut requested.record, status) {
            let event = AdapterActivity::Thread {
                thread_id: requested.sink.scope().thread_id().clone(),
                event: ThreadEvent::compaction_updated(requested.record.clone()),
            };
            requested.sink.activity_writer().send_wait(event).await?;
        }
        Ok(true)
    }

    /// Record a manual boundary, or leave it for an automatic compaction.
    pub(super) async fn requested_boundary(&self, boundary: &CompactBoundaryFrame) -> bool {
        let mut requested = self.requested.lock().await;
        let Some(requested) = requested.as_mut() else {
            return false;
        };
        let metadata = &boundary.compact_metadata;
        apply_compact_metadata(&mut requested.record, metadata);
        requested.record.result.context_tokens_before = metadata.pre_tokens;
        requested.record.result.context_tokens_after = metadata.post_tokens;
        true
    }

    /// Consume a manual summary, or give the text back to the automatic compaction.
    pub(super) async fn requested_summary(&self, text: String) -> Option<String> {
        let mut requested = self.requested.lock().await;
        let Some(requested) = requested.as_mut() else {
            return Some(text);
        };
        if requested.record.state == CompactionState::Running {
            requested.record.result.summary_content = Some(text);
        }
        None
    }

    /// Collect a manual compaction's terminal result when the frame names that command.
    pub(super) async fn requested_result(&self, result: &ResultFrame) -> bool {
        if result.local_command.as_deref() != Some("compact") {
            return false;
        }
        let mut requested = self.requested.lock().await;
        let Some(requested) = requested.as_mut() else {
            return false;
        };
        requested.record_result(result);
        true
    }

    /// Record an automatic status frame and return the changed record, if any.
    pub(super) async fn automatic_status(
        &self,
        thread_id: &ThreadId,
        status: &StatusFrame,
    ) -> Option<Compaction> {
        let mut automatic = self.automatic.lock().await;
        if status.status.as_deref() == Some("compacting")
            && automatic
                .as_ref()
                .is_none_or(|record| record.state != CompactionState::Running)
        {
            *automatic = Some(start_automatic(thread_id, status.uuid.as_deref()));
        }
        let record = automatic.as_mut()?;
        apply_compaction_status(record, status).then(|| record.clone())
    }

    /// Record automatic token counts, creating the record if no status frame preceded them.
    pub(super) async fn automatic_boundary(
        &self,
        thread_id: &ThreadId,
        boundary: &CompactBoundaryFrame,
    ) -> Compaction {
        let mut automatic = self.automatic.lock().await;
        if automatic
            .as_ref()
            .is_some_and(|record| record.state != CompactionState::Running)
        {
            *automatic = None;
        }
        let record =
            automatic.get_or_insert_with(|| start_automatic(thread_id, Some(&boundary.uuid)));
        let metadata = &boundary.compact_metadata;
        apply_compact_metadata(record, metadata);
        // Storage requires both context readings or neither.
        if let (Some(before), Some(after)) = (metadata.pre_tokens, metadata.post_tokens) {
            record.result.context_tokens_before = Some(before);
            record.result.context_tokens_after = Some(after);
        }
        record.clone()
    }

    /// Record text on the running automatic compaction.
    pub(super) async fn automatic_summary(&self, text: String) -> Option<Compaction> {
        let mut automatic = self.automatic.lock().await;
        let record = automatic
            .as_mut()
            .filter(|record| record.state == CompactionState::Running)?;
        record.result.summary_content = Some(text);
        Some(record.clone())
    }
}

/// Report an owner that stopped waiting before binding failure was reported.
#[derive(Debug, thiserror::Error)]
#[error("Claude compaction completion was not delivered")]
pub(super) struct CompactionWaiterClosedError;

struct RequestedCompaction {
    sink: ProviderEventSink,
    record: Compaction,
    ended: Option<oneshot::Sender<Option<Compaction>>>,
}

impl RequestedCompaction {
    fn record_result(&mut self, result: &ResultFrame) {
        if self.record.state == CompactionState::Running {
            self.record.state = if result.is_error {
                CompactionState::Failed
            } else {
                CompactionState::Completed
            };
            self.record.completed_at_ms = Some(now_ms());
        }
        // The command's output explains a failure whose status carried no words.
        if self.record.state == CompactionState::Failed
            && self.record.result.provider_explanation.is_none()
        {
            self.record.result.provider_explanation = result
                .result
                .as_deref()
                .into_iter()
                .chain(result.errors.iter().map(String::as_str))
                .find_map(compaction_explanation);
        }
        if let Some(ended) = self.ended.take() {
            let _ = ended.send(Some(self.record.clone()));
        }
    }
}

fn start_automatic(thread_id: &ThreadId, frame_uuid: Option<&str>) -> Compaction {
    let id = match frame_uuid {
        Some(uuid) => format!("claude-compaction-{uuid}"),
        None => format!("claude-compaction-{}", now_ms()),
    };
    running_compaction(thread_id, id, false)
}

fn running_compaction(thread_id: &ThreadId, id: String, manual: bool) -> Compaction {
    Compaction {
        id,
        thread_id: thread_id.as_str().into(),
        state: CompactionState::Running,
        manual,
        started_at_ms: None,
        completed_at_ms: None,
        result: Default::default(),
    }
    .with_event_time(now_ms())
}

/// Apply a compaction `status` frame to a record, reporting whether the record changed.
fn apply_compaction_status(compaction: &mut Compaction, status: &StatusFrame) -> bool {
    if let Some(metadata) = &status.compact_metadata {
        apply_compact_metadata(compaction, metadata);
        if let (Some(before), Some(after)) = (metadata.pre_tokens, metadata.post_tokens) {
            compaction.result.context_tokens_before = Some(before);
            compaction.result.context_tokens_after = Some(after);
        }
    }
    match (status.status.as_deref(), status.compact_result.as_deref()) {
        (_, Some("success")) if compaction.state == CompactionState::Running => {
            compaction.state = CompactionState::Completed;
            compaction.completed_at_ms = Some(now_ms());
            true
        }
        (_, Some(_)) if compaction.state == CompactionState::Running => {
            compaction.state = CompactionState::Failed;
            compaction.completed_at_ms = Some(now_ms());
            compaction.result.error = Some(
                ProviderOperationError::new(
                    ProviderOperation::ThreadCompact,
                    ProviderErrorKind::Unknown,
                )
                .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Unchanged),
            );
            compaction.result.provider_explanation = status
                .compact_error
                .as_deref()
                .and_then(compaction_explanation);
            true
        }
        _ => status.status.as_deref() == Some("compacting") || status.compact_metadata.is_some(),
    }
}

/// Record a `compact_boundary`'s token accounting and trigger on a compaction.
fn apply_compact_metadata(compaction: &mut Compaction, metadata: &CompactMetadata) {
    let result = &mut compaction.result;
    result.pre_compaction_tokens = metadata.pre_tokens;
    result.post_compaction_tokens = metadata.post_tokens;
    result.tokens_removed = metadata
        .pre_tokens
        .zip(metadata.post_tokens)
        .and_then(|(before, after)| before.checked_sub(after));
    compaction.manual = metadata.trigger.as_deref() != Some("auto");
}

/// Keep the CLI's words about a compaction as display text.
///
/// The transcript stores a local command's output inside `<local-command-stdout>` tags; only the
/// text between them is the CLI's answer.
fn compaction_explanation(text: &str) -> Option<forge_provider_api::SanitizedMessage> {
    let text = text.trim();
    let text = text
        .strip_prefix("<local-command-stdout>")
        .and_then(|inner| inner.strip_suffix("</local-command-stdout>"))
        .unwrap_or(text);
    forge_provider_api::SanitizedMessage::new(text.trim()).ok()
}
