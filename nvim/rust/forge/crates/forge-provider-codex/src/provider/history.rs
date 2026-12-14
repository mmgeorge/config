//! Guard history ownership, checkpoint membership, and rewind eligibility.

use super::CodexProvider;
use super::input::native_input_id;
use super::turn::collect_settled_execution;
use crate::error::failure;
use crate::transport::requests;
use forge_provider_api::{ProviderError, ProviderFailure};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_runtime::error::LockUnpoisoned;
use serde::Deserialize;

impl CodexProvider {
    /// Exclude a second writable generation until every previous live or pending native owner is collected.
    /// The shared opening mutex serializes this check with pending reservation and binding installation.
    pub(super) async fn ensure_history_available(
        &self,
        history: &forge_provider_api::ProviderSessionId,
    ) -> Result<(), ProviderError> {
        if self
            .fork_targets
            .lock()
            .await
            .values()
            .any(|fork| &fork.target == history)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if self
            .bindings
            .lock_unpoisoned()
            .values()
            .any(|session| &session.history_id() == history)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        let pending = self
            .pending
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for pending in pending {
            if pending.history.lock().await.as_ref() == Some(history) {
                return Err(failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::ResourceConflict,
                ));
            }
        }
        Ok(())
    }

    /// Retract the exact output-free cancelled input only while its native turn remains the newest boundary.
    /// Revert native history to end at the requested turn checkpoint.
    ///
    /// Codex checkpoints name the completed turn itself, so the turn after the checkpoint is the
    /// first one `thread/revert` excludes. An absent successor means history already ends at the
    /// checkpoint, which keeps a repeated request a successful no-op.
    pub(super) async fn rewind_binding(
        &self,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::ThreadRewind;
        let session = self.binding(binding).await?;
        let _admission = session.admission.lock().await;
        session.check_input_admission(OPERATION)?;
        collect_settled_execution(&session).await?;
        if session.active.lock().await.is_some() {
            return Err(failure(OPERATION, ProviderFailureKind::ExecutionActive));
        }
        let thread_id = session.history_id().as_str().to_owned();
        let rpc = session.rpc.lock().await;
        let turn_ids = |history: ThreadHistory| {
            history
                .thread
                .turns
                .into_iter()
                .filter_map(|turn| turn.id)
                .collect::<Vec<_>>()
        };
        let history = rpc
            .request::<ThreadHistory>(
                "thread/read",
                requests::ReadThread {
                    thread_id: &thread_id,
                    include_turns: true,
                },
                OPERATION,
            )
            .await?;
        let history = history.map_err(|source| {
            failure(OPERATION, ProviderFailureKind::Protocol).with_source(source)
        })?;
        let turns = turn_ids(history);
        let retained = match &request.after {
            Some(checkpoint) => match turns.iter().position(|id| id == checkpoint.as_str()) {
                Some(index) => index + 1,
                None => return Err(failure(OPERATION, ProviderFailureKind::Rejected)),
            },
            None => 0,
        };
        let Some(first_removed) = turns.get(retained) else {
            return Ok(());
        };
        // `thread/revert` cuts history where the first removed turn starts, so items injected
        // before that turn's start, such as its developer context, stay in native history; the
        // rollback note appended after verification voids them.
        crate::operation::mark_changed();
        crate::operation::check()?;
        *session.rollback.lock().await = None;
        rpc.acknowledge(
            "thread/revert",
            requests::Revert {
                thread_id: &thread_id,
                before_turn_id: first_removed,
            },
            OPERATION,
        )
        .await?;
        let history = rpc
            .request::<ThreadHistory>(
                "thread/read",
                requests::ReadThread {
                    thread_id: &thread_id,
                    include_turns: true,
                },
                OPERATION,
            )
            .await?;
        let history = history.map_err(|source| {
            failure(OPERATION, ProviderFailureKind::Protocol).with_source(source)
        })?;
        if turn_ids(history).as_slice() != &turns[..retained] {
            return Err(
                ProviderError::from(
                    ProviderFailure::new(OPERATION, ProviderFailureKind::Protocol).at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                )
                .with_source(crate::error::CodexError::ProtocolInvariant(
                        "thread/read did not confirm the requested rewind boundary",
                    )),
            );
        }
        // The rewind is complete. A runtime without injection keeps context inside each turn,
        // where the revert removed it, so only an injecting runtime needs the note; a failed
        // note leaves the rewind itself intact and is only traced.
        let note = [crate::turn_context::ROLLBACK_NOTE.to_owned()];
        let delivered = session
            .turn_context
            .lock()
            .await
            .deliver(&rpc, &session.history_id(), &note, || {})
            .await;
        if let Ok(true) = delivered {}
        Ok(())
    }
}

/// Tell a resume that failed because Codex holds nothing for the thread from every other failure.
///
/// Only this failure is answered by starting a new thread: Codex has no conversation to lose.
pub(crate) fn lacks_saved_conversation(error: &ProviderError) -> bool {
    matches!(error, ProviderError::Failure { failure, .. }
        if failure.kind() == ProviderFailureKind::SessionMissing)
}

/// Only a new thread with no possibly dispatched input may replace its unpersisted native identity.
#[derive(Clone)]
pub(super) enum NativeHistory {
    /// No input write may have occurred and this binding did not resume existing history.
    Virgin(forge_provider_api::ProviderSessionId),
    /// Existing history was resumed or input may have been attempted; acknowledgement or persistence is not implied.
    Established(forge_provider_api::ProviderSessionId),
}

impl NativeHistory {
    /// Get the exact native identity without inferring whether history was saved.
    pub(super) fn id(&self) -> &forge_provider_api::ProviderSessionId {
        match self {
            Self::Virgin(id) | Self::Established(id) => id,
        }
    }
    /// Irreversibly forbid virgin replacement once an input write may have been attempted, even without acknowledgement.
    pub(super) fn establish(&mut self) {
        if let Self::Virgin(id) = self {
            *self = Self::Established(id.clone());
        }
    }
}

#[derive(Deserialize)]
pub(super) struct ThreadHistory {
    pub(super) thread: LoggedThread,
}

#[derive(Deserialize)]
pub(super) struct LoggedThread {
    pub(super) id: Option<String>,
    pub(super) turns: Vec<LoggedTurn>,
}

#[derive(Deserialize)]
pub(super) struct LoggedTurn {
    pub(super) id: Option<String>,
    pub(super) status: Option<String>,
    pub(super) items: Option<Vec<LoggedItem>>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct LoggedItem {
    pub(super) r#type: Option<String>,
    pub(super) client_id: Option<String>,
}

/// Check that a whole-turn rollback removes exactly one identified cancelled host input.
pub(super) fn retractable_turn(
    turn: &LoggedTurn,
    request: &forge_provider_api::InputRetractRequest,
) -> bool {
    if turn.id.as_deref() != Some(request.boundary.as_str())
        || !matches!(turn.status.as_deref(), Some("interrupted" | "cancelled"))
    {
        return false;
    }
    let Some(items) = &turn.items else {
        return false;
    };
    let inputs = items
        .iter()
        .filter(|item| item.r#type.as_deref() == Some("userMessage"))
        .collect::<Vec<_>>();
    // Codex records the user message only once the turn begins sampling, so an interrupt
    // before then leaves the turn without one. The rollback authorization already proved that
    // this submission was the turn's only input, and Harness requests retraction only while
    // the turn showed no model work, so such a turn holds nothing the revert could lose.
    match inputs.as_slice() {
        [] => true,
        [input] => {
            input.client_id.as_deref()
                == Some(native_input_id(&request.submission_id, &request.attempt_id).as_str())
        }
        _ => false,
    }
}
