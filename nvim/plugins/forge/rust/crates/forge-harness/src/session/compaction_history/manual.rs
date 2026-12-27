//! Start manual compaction and save its provider result.

use crate::history::compaction as saved_compaction;
use super::*;

struct ManualCompaction {
    provider_session_id: forge_provider_api::ProviderSessionId,
    task: Option<crate::task::TaskPermit>,
    events: Arc<crate::session::provider::threads::EventQueue>,
    compaction: crate::session::provider::Compaction,
    record: CompactionRow,
}

pub(crate) struct CompactionJob {
    provider: Arc<Provider>,
    request: crate::session::provider::ProviderCompactionRequest,
    state: ManualCompaction,
}

pub struct CompactionResult {
    state: ManualCompaction,
    output: Result<crate::session::provider::Compaction, crate::session::provider::ProviderError>,
}

impl CompactionJob {
    /// Get the host-created attempt identity before moving this job into its retained worker.
    pub(crate) fn id(&self) -> &str {
        &self.state.compaction.id
    }

    pub(crate) async fn run(self) -> CompactionResult {
        use futures_util::FutureExt;
        let output = std::panic::AssertUnwindSafe(self.provider.thread_compact(self.request))
            .catch_unwind()
            .await
            .unwrap_or_else(|_| {
                Err(crate::session::provider::ProviderError::from(
                    forge_provider_api::ProviderOperationError::new(
                        forge_provider_api::ProviderOperation::ThreadCompact,
                        forge_provider_api::ProviderErrorKind::Runtime,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::ReadingResult,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                ))
            });
        CompactionResult {
            state: self.state,
            output,
        }
    }
}

/// Validate native compaction prerequisites before interrupting current exchange work.
pub(in crate::session) fn check_manual_compaction(
    session: &Session,
) -> Result<(), crate::session::command::ContextCompactionError> {
    if !session.capability.native_compact {
        return Err(crate::session::command::ContextCompactionError::Unsupported);
    }
    if session.info.provider_session_id.is_none() {
        return Err(crate::session::command::ContextCompactionError::NoThread);
    }
    Ok(())
}

/// Record an attempt and prepare its provider request.
///
/// `interrupted` names the exchange a manual compaction stopped. While that exchange still
/// runs, the attempt is recorded inside it and its stop label is released; otherwise the
/// attempt is a session-wide row.
pub(in crate::session) fn begin_manual_compaction(
    session: &mut Session,
    interrupted: Option<&crate::session::provider::ExchangeId>,
) -> Result<(CompactionJob, PendingUpdates)> {
    crate::error::ensure!(
        session.capability.native_compact,
        "current provider does not support context compaction"
    );
    let provider_session_id: forge_provider_api::ProviderSessionId = session
        .info
        .provider_session_id
        .clone()
        .context("current session has no provider thread to compact")?
        .try_into()?;
    let thread_id = crate::session::provider::ThreadIdentity::root(&session.info.id)
        .thread_id()
        .to_string();
    let now = session.clock.now_ms();
    let compaction = crate::session::provider::Compaction {
        id: Uuid::new_v4().to_string(),
        thread_id,
        state: crate::session::provider::CompactionState::Running,
        manual: true,
        started_at_ms: Some(now),
        completed_at_ms: None,
        result: crate::session::provider::CompactionResult {
            context_tokens_before: session.info.context_usage.as_ref().map(|usage| usage.used),
            ..Default::default()
        },
    };
    let request = crate::session::provider::ProviderCompactionRequest {
        id: compaction.id.clone(),
        request: crate::session::provider_request::provider_request(session, ProviderInput::from_user_text(""), PromptMode::Chat)?,
    };
    let interrupted = if let Some(id) = interrupted {
        let current = SessionTimeline::lock(&session.view.timeline)?
            .unfinished_exchange()
            .cloned();
        if let Some(exchange) = current.filter(|exchange| {
            exchange.id == id.as_str()
                && exchange.state() == crate::session::ExchangeState::Running
        }) {
            saved_compaction::open_indexed_restart(&mut session.store, &exchange, &compaction, now)?;
            Some(id.clone())
        } else {
            None
        }
    } else {
        None
    };
    let record = match interrupted {
        Some(exchange) => CompactionRow::Exchange(exchange),
        None => {
            let event_id = format!("{}:compaction:{}", session.info.id, compaction.id);
            let record = super::standalone_record(session, event_id.clone(), now, compaction.clone());
            let row_id = saved_compaction::open_session(&mut session.store, &record, &compaction)?;
            super::update_standalone_clock(session,
                &compaction.thread_id,
                StandaloneCompaction::new(&compaction, now),
            )?;
            CompactionRow::Standalone {
                row_id,
                event_id,
                display_at_ms: now,
            }
        }
    };
    let task = session.tasks.current()?.map(|task| task.permit());
    session.compactions.active = Some(ActiveCompaction {
        record: record.clone(),
        compaction: compaction.clone(),
    });
    let mut state = ManualCompaction {
        provider_session_id,
        task,
        events: session.provider_events.current(),
        compaction,
        record,
    };
    let pending_updates = (|| {
        let patch = render_manual_compaction(session, &state)?;
        crate::session::pending_updates::pending_updates(session, vec![SessionUpdate::DocumentChanged(patch)])
    })();
    let pending_updates =
        match pending_updates {
            Ok(pending_updates) => pending_updates,
            Err(error) => {
                state.compaction.state = crate::session::provider::CompactionState::Failed;
                state.compaction.completed_at_ms = Some(session.clock.now_ms());
                state.compaction.result.error =
                    Some(crate::session::provider::lifecycle_error::diagnostic(
                        forge_provider_api::ProviderOperation::TurnStart,
                        &error,
                    ));
                return match save_manual_compaction(session, &state.record, &state.compaction) {
                    Ok(()) => Err(error),
                    Err(persistence) => Err(error
                        .with_secondary(persistence.context("record failed compaction start"))),
                };
            }
        };
    Ok((
        CompactionJob {
            provider: session.provider_runtime.provider.clone(),
            request,
            state,
        },
        pending_updates,
    ))
}

/// Save the provider result before updating current context metadata.
pub(in crate::session) fn save_manual_compaction_result(
    session: &mut Session,
    result: &CompactionResult,
) -> Result<(PendingUpdates, Option<crate::error::HarnessError>)> {
    let CompactionResult { state, output } = result;
    let mut compaction = state.compaction.clone();
    compaction.completed_at_ms = Some(session.clock.now_ms());
    let evidence = match output {
        Ok(evidence) => evidence,
        Err(error) => {
            compaction.state = CompactionState::Failed;
            if let Some(message) = error.message() {
                compaction.result.provider_explanation =
                    Some(forge_provider_api::SanitizedMessage::new(message)?);
            }
            compaction.result.error =
                Some(crate::session::provider::lifecycle_error::diagnostic(
                    forge_provider_api::ProviderOperation::ThreadCompact,
                    error,
                ));
            save_manual_compaction(session, &state.record, &compaction)?;
            return finish_failed_compaction(session, state, error.clone().into());
        }
    };
    let current_task = session.tasks.current()?;
    let current_session = match &state.task {
        Some(permit) => permit.validate(current_task.as_ref()),
        None if current_task.is_none() => Ok(()),
        None => Err(crate::error::HarnessError::Rejected(
            "task changed during compaction".to_owned(),
        )),
    }
    .and_then(|()| {
        crate::error::ensure!(
            Arc::ptr_eq(&state.events, &session.provider_events.current())
                && session.info.provider_session_id.as_deref()
                    == Some(state.provider_session_id.as_str()),
            "provider thread changed during compaction"
        );
        Ok(())
    });
    if let Some(progress) = saved_manual_compaction(session, state)? {
        // Progress updates fill fields the provider's final result omits.
        compaction.result.retain_missing(progress);
    }
    let settlement = apply_compaction_evidence(&mut compaction, evidence);
    save_manual_compaction(session, &state.record, &compaction)?;
    let failure = current_session
        .err()
        .map(|error| error.context(CompactionEvidenceError::SessionChanged))
        .or_else(|| settlement.err().map(crate::error::HarnessError::from));
    if let Some(error) = failure {
        return finish_failed_compaction(session, state, error);
    }
    super::apply_compaction_context(session, &compaction)?;
    let (snapshot, patch) =
        match super::update_standalone_compaction(session, &compaction.thread_id, &compaction.id)? {
            Some(change) => change,
            None => {
                let patch = render_manual_compaction(session, state)?;
                (session.live_snapshot()?, patch)
            }
        };
    let pending_updates = crate::session::pending_updates::pending_updates(session, vec![
        SessionUpdate::DocumentChanged(patch),
        SessionUpdate::ContextCompacted {
            snapshot: Box::new(snapshot),
        },
    ])?;
    Ok((pending_updates, None))
}

fn finish_failed_compaction(
    session: &mut Session,
    state: &ManualCompaction,
    error: crate::error::HarnessError,
) -> Result<(PendingUpdates, Option<crate::error::HarnessError>)> {
    super::unconfirm_running_compactions(session)?;
    let patch = render_manual_compaction(session, state)?;
    let updates = crate::session::pending_updates::pending_updates(session, vec![SessionUpdate::DocumentChanged(patch)])?;
    Ok((updates, Some(error)))
}

/// Read fields supplied by progress events while the provider was running.
fn saved_manual_compaction(
    session: &Session,
    state: &ManualCompaction,
) -> Result<Option<crate::session::provider::CompactionResult>> {
    if let Some(active) = session
        .compactions
        .active(&state.compaction.thread_id, &state.compaction.id)
    {
        return Ok(Some(active.compaction.result.clone()));
    }
    let matches = |compaction: &crate::session::provider::Compaction| {
        compaction.id == state.compaction.id
            && compaction.thread_id == state.compaction.thread_id
    };
    Ok(match &state.record {
        CompactionRow::Standalone { event_id, .. } => session
            .store
            .load_session_event(&session.info.id, event_id)?
            .and_then(|event| match event.detail {
                SessionEventKind::Compaction { compaction } => {
                    let compaction = *compaction;
                    matches(&compaction).then_some(compaction.result)
                }
                _ => None,
            }),
        CompactionRow::Exchange(id) => saved_compaction::load_indexed_restart(&session.store, &session.info.id, id.as_str(), &state.compaction)?
            .map(|compaction| compaction.result),
    })
}

/// Write the attempt's current state to its row, replacing what notifications recorded.
fn save_manual_compaction(
    session: &mut Session,
    row: &CompactionRow,
    compaction: &Compaction,
) -> Result<()> {
    if super::save_manual_compaction_update(session, compaction, session.clock.now_ms())?
        .is_some()
    {
        return Ok(());
    }
    match row {
        CompactionRow::Standalone {
            event_id,
            display_at_ms,
            ..
        } => {
            let record =
                super::standalone_record(session, event_id.clone(), *display_at_ms, compaction.clone());
            session.store.save_session_event(&record)?;
            super::update_standalone_clock(session,
                &compaction.thread_id,
                StandaloneCompaction::new(compaction, *display_at_ms),
            )
        }
        CompactionRow::Exchange(id) => saved_compaction::merge_indexed_restart(
                &mut session.store,
                &session.info.id,
                id.as_str(),
                compaction,
                session.clock.now_ms(),
            )
            .and_then(|retained| {
                crate::error::ensure!(
                    retained,
                    "the retained compaction attempt is missing from its exchange"
                );
                Ok(())
            }),
    }
}

fn render_manual_compaction(session: &mut Session, state: &ManualCompaction) -> Result<TimelineChange> {
    match &state.record {
        CompactionRow::Standalone { .. } => {
            super::render_standalone_compaction(session, &state.compaction.thread_id, &state.compaction.id)
        }
        CompactionRow::Exchange(id) => {
            match super::refresh_restart_compaction(session, id.as_str(), None)? {
                Some(patch) => Ok(patch),
                None => crate::session::exchange::timeline_updates::reconcile_timeline(session),
            }
        }
    }
}

/// Apply a result for this thread and keep fields already reported as progress.
fn apply_compaction_evidence(
    target: &mut crate::session::provider::Compaction,
    evidence: &Compaction,
) -> Result<(), CompactionEvidenceError> {
    let before = target.result.context_tokens_before;
    let failure = if target.thread_id != evidence.thread_id {
        target.state = crate::session::provider::CompactionState::Unconfirmed;
        Some(CompactionEvidenceError::ThreadChanged)
    } else {
        target.state = evidence.state;
        let recorded = std::mem::replace(&mut target.result, evidence.result.clone());
        target.result.retain_missing(recorded);
        match target.state {
            crate::session::provider::CompactionState::Completed => None,
            crate::session::provider::CompactionState::Running
            | crate::session::provider::CompactionState::Unconfirmed => {
                target.state = crate::session::provider::CompactionState::Unconfirmed;
                Some(CompactionEvidenceError::Unconfirmed)
            }
            crate::session::provider::CompactionState::Failed => {
                Some(match target.result.provider_explanation.clone() {
                    Some(explanation) => CompactionEvidenceError::Declined { explanation },
                    None => CompactionEvidenceError::Failed {
                        kind: target
                            .result
                            .error
                            .as_ref()
                            .map_or(forge_provider_api::ProviderErrorKind::Unknown, |error| {
                                error.kind()
                            }),
                    },
                })
            }
        }
    };
    target.result.context_tokens_before = before;
    if target.state == crate::session::provider::CompactionState::Completed {
        target.result.context_tokens_after = target.result.context_tokens_after.or_else(|| {
            target
                .result
                .context_window
                .as_ref()
                .and_then(|context| context.current_tokens)
        });
    }
    if let Some(error) = failure {
        let kind = match &error {
            CompactionEvidenceError::SessionChanged | CompactionEvidenceError::ThreadChanged => {
                forge_provider_api::ProviderErrorKind::Protocol
            }
            CompactionEvidenceError::Unconfirmed => {
                forge_provider_api::ProviderErrorKind::Transport
            }
            CompactionEvidenceError::Declined { .. } => {
                forge_provider_api::ProviderErrorKind::Rejected
            }
            CompactionEvidenceError::Failed { kind } => *kind,
        };
        if target.result.error.is_none() {
            target.result.error = Some(forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::ThreadCompact,
                kind,
            ));
        }
        return Err(error);
    }
    Ok(())
}

#[cfg(test)]
mod tests;
