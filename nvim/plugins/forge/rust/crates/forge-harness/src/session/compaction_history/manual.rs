//! Start manual compaction and save its provider result.

use super::*;

/// Distinguish unconfirmed or invalid evidence from a provider-reported compaction failure.
#[derive(Clone, Debug, thiserror::Error)]
pub enum CompactionEvidenceError {
    /// The task or provider binding changed before the result returned.
    #[error("compaction task or binding authority changed")]
    SessionChanged,
    /// Evidence for another conversation cannot mutate this compaction or its session.
    #[error("compaction evidence belongs to a different conversation")]
    ThreadChanged,
    /// Returning from the native request does not establish completed context replacement.
    #[error("context compaction was not confirmed")]
    Unconfirmed,
    /// The provider declined the request in its own sanitized words.
    #[error("context was not compacted: {explanation}")]
    Declined {
        explanation: forge_provider_api::SanitizedMessage,
    },
    /// Preserve the normalized failure category without copying native error text.
    #[error("context compaction failed ({kind:?})")]
    Failed {
        kind: forge_provider_api::ProviderErrorKind,
    },
}

struct ManualCompaction {
    provider_session_id: forge_provider_api::ProviderSessionId,
    task: Option<crate::session::tasks::TaskPermit>,
    events: Arc<crate::session::provider::threads::EventQueue>,
    compaction: crate::session::provider::Compaction,
    record: CompactionRow,
}

pub(crate) struct CompactionJob {
    provider: Arc<Provider>,
    request: crate::session::provider::ProviderCompactionRequest,
    state: ManualCompaction,
}

pub(crate) struct CompactionResult {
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
                        forge_provider_api::ProviderPhase::Observation,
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

impl Session {
    /// Validate native compaction prerequisites before interrupting current exchange work.
    pub(crate) fn check_manual_compaction(
        &self,
    ) -> Result<(), crate::session::command::ContextCompactionError> {
        if !self.capability.native_compact {
            return Err(crate::session::command::ContextCompactionError::Unsupported);
        }
        if self.info.provider_session_id.is_none() {
            return Err(crate::session::command::ContextCompactionError::NoThread);
        }
        Ok(())
    }

    /// Record an attempt and prepare its provider request.
    ///
    /// `interrupted` names the exchange a manual compaction stopped. While that exchange still
    /// runs, the attempt is recorded inside it and its stop label is released; otherwise the
    /// attempt is a session-wide row.
    pub(crate) fn begin_manual_compaction(
        &mut self,
        interrupted: Option<&crate::session::provider::ExchangeId>,
    ) -> Result<(CompactionJob, PendingUpdates)> {
        crate::error::ensure!(
            self.capability.native_compact,
            "current provider does not support context compaction"
        );
        let provider_session_id: forge_provider_api::ProviderSessionId = self
            .info
            .provider_session_id
            .clone()
            .context("current session has no provider thread to compact")?
            .try_into()?;
        let thread_id = crate::session::provider::ThreadIdentity::root(&self.info.id)
            .thread_id()
            .to_string();
        let now = self.clock.now_ms();
        let compaction = crate::session::provider::Compaction {
            id: Uuid::new_v4().to_string(),
            thread_id,
            state: crate::session::provider::CompactionState::Running,
            manual: true,
            started_at_ms: Some(now),
            completed_at_ms: None,
            result: crate::session::provider::CompactionResult {
                context_tokens_before: self.info.context_usage.as_ref().map(|usage| usage.used),
                ..Default::default()
            },
        };
        let request = crate::session::provider::ProviderCompactionRequest {
            id: compaction.id.clone(),
            request: self.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
        };
        let interrupted = if let Some(id) = interrupted {
            let current = SessionTimeline::lock(&self.observer.timeline)?.unfinished_exchange().cloned();
            if let Some(exchange) = current.filter(|exchange| {
                exchange.id == id.as_str()
                    && exchange.state() == crate::session::ExchangeState::Running
            }) {
                self.store
                    .open_indexed_restart_compaction(&exchange, &compaction, now)?;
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
                let event_id = format!("{}:compaction:{}", self.info.id, compaction.id);
                let record = self.standalone_record(event_id.clone(), now, compaction.clone());
                let row_id = self
                    .store
                    .open_session_compaction(&record, &compaction)?;
                self.update_standalone_clock(&compaction.thread_id, StandaloneCompaction::new(&compaction, now))?;
                CompactionRow::Standalone { row_id, event_id, display_at_ms: now }
            }
        };
        let task = self.tasks.current()?.map(|task| task.permit());
        self.compactions.active = Some(ActiveCompaction {
            record: record.clone(),
            compaction: compaction.clone(),
        });
        let mut state = ManualCompaction {
            provider_session_id,
            task,
            events: self.observer.session_events(),
            compaction,
            record,
        };
        let pending_updates = (|| {
            let patch = self.render_manual_compaction(&state)?;
            self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])
        })();
        let pending_updates =
            match pending_updates {
                Ok(pending_updates) => pending_updates,
                Err(error) => {
                    state.compaction.state = crate::session::provider::CompactionState::Failed;
                    state.compaction.completed_at_ms = Some(self.clock.now_ms());
                    state.compaction.result.error =
                        Some(crate::session::provider::lifecycle_error::diagnostic(
                            forge_provider_api::ProviderOperation::TurnStart,
                            &error,
                        ));
                    return match self.save_manual_compaction(&state.record, &state.compaction) {
                        Ok(()) => Err(error),
                        Err(persistence) => Err(error
                            .with_secondary(persistence.context("record failed compaction start"))),
                    };
                }
            };
        Ok((
            CompactionJob {
                provider: self.provider_runtime.provider.clone(),
                request,
                state,
            },
            pending_updates,
        ))
    }

    /// Save the provider result before updating current context metadata.
    pub(crate) fn save_manual_compaction_result(
        &mut self,
        result: &CompactionResult,
    ) -> Result<(PendingUpdates, Option<crate::error::HarnessError>)> {
        let CompactionResult { state, output } = result;
        let mut compaction = state.compaction.clone();
        compaction.completed_at_ms = Some(self.clock.now_ms());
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
                self.save_manual_compaction(&state.record, &compaction)?;
                return self.finish_failed_compaction(state, error.clone().into());
            }
        };
        let current_task = self.tasks.current()?;
        let current_session = match &state.task {
            Some(permit) => permit.validate(current_task.as_ref()),
            None if current_task.is_none() => Ok(()),
            None => Err(crate::error::HarnessError::Rejected(
                "task changed during compaction".to_owned(),
            )),
        }
        .and_then(|()| {
            crate::error::ensure!(
                Arc::ptr_eq(&state.events, &self.observer.session_events())
                    && self.info.provider_session_id.as_deref()
                        == Some(state.provider_session_id.as_str()),
                "provider thread changed during compaction"
            );
            Ok(())
        });
        if let Some(progress) = self.saved_manual_compaction(state)? {
            // Progress updates fill fields the provider's final result omits.
            compaction.result.retain_missing(progress);
        }
        let settlement = apply_compaction_evidence(&mut compaction, evidence);
        self.save_manual_compaction(&state.record, &compaction)?;
        let failure = current_session
            .err()
            .map(|error| error.context(CompactionEvidenceError::SessionChanged))
            .or_else(|| settlement.err().map(crate::error::HarnessError::from));
        if let Some(error) = failure {
            return self.finish_failed_compaction(state, error);
        }
        self.apply_compaction_context(&compaction)?;
        let (snapshot, patch) = match self
            .publish_standalone_compaction(&compaction.thread_id, &compaction.id)?
        {
            Some(publication) => publication,
            None => {
                let patch = self.render_manual_compaction(state)?;
                (self.observer.publish_live(self)?, patch)
            }
        };
        let pending_updates = self.pending_updates(vec![
            SessionUpdate::DocumentChanged(patch),
            SessionUpdate::ContextCompacted {
                snapshot: Box::new(snapshot),
            },
        ])?;
        Ok((pending_updates, None))
    }

    fn finish_failed_compaction(
        &mut self,
        state: &ManualCompaction,
        error: crate::error::HarnessError,
    ) -> Result<(PendingUpdates, Option<crate::error::HarnessError>)> {
        self.unconfirm_running_compactions()?;
        let patch = self.render_manual_compaction(state)?;
        let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
        Ok((updates, Some(error)))
    }

    /// Read fields supplied by progress events while the provider was running.
    fn saved_manual_compaction(
        &self,
        state: &ManualCompaction,
    ) -> Result<Option<crate::session::provider::CompactionResult>> {
        if let Some(active) = self.compactions.active(&state.compaction.thread_id, &state.compaction.id)
        {
            return Ok(Some(active.compaction.result.clone()));
        }
        let matches = |compaction: &crate::session::provider::Compaction| {
            compaction.id == state.compaction.id
                && compaction.thread_id == state.compaction.thread_id
        };
        Ok(match &state.record {
            CompactionRow::Standalone { event_id, .. } => self
                .store
                .load_session_event(&self.info.id, event_id)?
                .and_then(|event| match event.detail {
                    SessionEventKind::Compaction { compaction } => {
                        let compaction = *compaction;
                        matches(&compaction).then_some(compaction.result)
                    }
                    _ => None,
                }),
            CompactionRow::Exchange(id) => self.store.load_indexed_restart_compaction(
                &self.info.id,
                id.as_str(),
                &state.compaction,
            )?.map(|compaction| compaction.result),
        })
    }

    /// Write the attempt's current state to its row, replacing what notifications recorded.
    fn save_manual_compaction(&mut self, row: &CompactionRow, compaction: &Compaction) -> Result<()> {
        if self
            .save_manual_compaction_update(compaction, self.clock.now_ms())?
            .is_some()
        {
            return Ok(());
        }
        match row {
            CompactionRow::Standalone { event_id, display_at_ms, .. } => {
                let record = self.standalone_record(event_id.clone(), *display_at_ms, compaction.clone());
                self.store.save_session_event(&record)?;
                self.update_standalone_clock(
                    &compaction.thread_id,
                    StandaloneCompaction::new(compaction, *display_at_ms),
                )
            }
            CompactionRow::Exchange(id) => self
                .store
                .merge_indexed_restart_compaction(
                    &self.info.id,
                    id.as_str(),
                    compaction,
                    self.clock.now_ms(),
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

    fn render_manual_compaction(&mut self, state: &ManualCompaction) -> Result<TimelineChange> {
        match &state.record {
            CompactionRow::Standalone { .. } => {
                self.render_standalone_compaction(&state.compaction.thread_id, &state.compaction.id)
            }
            CompactionRow::Exchange(id) => {
                match self.publish_restart_compaction(id.as_str(), None)? {
                    Some(patch) => Ok(patch),
                    None => self.reconcile_timeline(),
                }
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
    let failure =
        if target.thread_id != evidence.thread_id {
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
                            kind: target.result.error.as_ref().map_or(
                                forge_provider_api::ProviderErrorKind::Unknown,
                                |error| error.kind(),
                            ),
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
            CompactionEvidenceError::SessionChanged
            | CompactionEvidenceError::ThreadChanged => {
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
