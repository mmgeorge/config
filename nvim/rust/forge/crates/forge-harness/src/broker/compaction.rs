//! Own manual and automatic compaction outside the broker lock.
use super::*;
use crate::provider::{Compaction, CompactionState, ThreadOwner, TurnAddress};

/// Retain why compaction was requested and the automatic turn that authorized it.
#[derive(Clone, Debug)]
pub(crate) enum CompactionProvenance {
    Manual,
    Automatic { turn_id: String },
}

/// Select the accounting owner without changing the provider address used for persistence.
#[derive(Debug, Eq, PartialEq)]
pub(super) enum CompactionTarget {
    Running(TurnAddress),
    BetweenTurns,
    OtherOwner,
}

/// Keep the latest standalone root compaction while it can affect live status.
pub(super) struct StandaloneCompaction {
    pub(super) id: String,
    started_at_ms: Option<i64>,
    display_at_ms: i64,
}

/// Keep committed notifications for the current owned native attempt.
pub(super) struct ResidentOwnedCompaction {
    record: CompactionRecord,
    compaction: crate::provider::Compaction,
}

#[derive(Clone)]
pub(crate) struct OwnedCompaction {
    provenance: CompactionProvenance,
    provider_session_id: forge_provider_api::ProviderSessionId,
    task: Option<crate::task::TaskPermit>,
    observer: Arc<crate::provider::session_execution::SessionObservationInbox>,
    compaction: crate::provider::Compaction,
    record: CompactionRecord,
}

/// Select where one owned attempt's timeline row lives.
#[derive(Clone)]
enum CompactionRecord {
    /// A session-wide row for compaction between turns.
    Session {
        row_id: i64,
        record: SessionEventRecord,
    },
    /// A row inside the exchange the compaction stopped, which runs again afterwards.
    ///
    /// The row then sits where the turn stopped: above the output of the turn that runs again
    /// on the compacted context, and under a heading that reads `Compacting` rather than
    /// `Stopping`, because the collection that stopped the turn has finished.
    Exchange(crate::provider::ExchangeId),
}

pub(crate) struct CompactionJob {
    provider: Arc<Provider>,
    request: crate::provider::ProviderCompactionRequest,
    state: OwnedCompaction,
}

#[derive(Clone)]
pub(crate) struct CompactionResult {
    state: OwnedCompaction,
    output: Result<crate::provider::Compaction, crate::provider::ProviderError>,
}

impl CompactionJob {
    /// Retire reserved work without sending a compaction request to the provider.
    pub(crate) fn cancel(self) -> CompactionResult {
        CompactionResult {
            state: self.state,
            output: Err(ProviderError::Cancelled),
        }
    }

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
                Err(crate::provider::ProviderError::from(
                    forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::ThreadCompact,
                        forge_provider_api::ProviderFailureKind::Runtime,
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

impl HarnessBroker {
    /// Mark a started attempt unconfirmed after losing its worker without inventing successful evidence.
    pub(crate) fn owner_compaction_observation_lost(
        &mut self,
        id: &crate::exchange::command::ContextCompactionId,
    ) -> Result<PendingProviderDelivery> {
        self.compaction_observation_lost(id.as_str())
    }

    /// Persist observation loss for the original automatic native compaction identity.
    pub(crate) fn observed_compaction_observation_lost(
        &mut self,
        id: &str,
    ) -> Result<PendingProviderDelivery> {
        self.compaction_observation_lost(id)
    }

    /// Retain uncertain host observation without fabricating a native compaction update.
    fn compaction_observation_lost(&mut self, id: &str) -> Result<PendingProviderDelivery> {
        let thread = crate::provider::ThreadOwner::root(&self.session.id).thread_id();
        let session_owned =
            self.store
                .load_session_compaction(&self.session.id, thread.as_str(), id)?;
        anyhow::ensure!(
            session_owned.is_some() || self.attempt_exchange(id)?.is_some(),
            "retained compaction attempt is missing"
        );
        self.settle_running_root_compactions()?;
        let patch = match session_owned {
            Some(_) => self.reconcile_session_compaction(thread.as_str(), id)?,
            None => self.reconcile_timeline()?,
        };
        self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))
    }

    /// Mark every root-thread compaction still Running as Unconfirmed once an attempt ends
    /// without completion evidence.
    ///
    /// Native progress can reach the timeline under an identity other than the host attempt,
    /// and `SessionPhase::Compacting` follows any Running record, so settling only the host
    /// attempt would leave the status counting indefinitely.
    fn settle_running_root_compactions(&mut self) -> Result<()> {
        let root_thread = crate::provider::ThreadOwner::root(&self.session.id).thread_id();
        let now_ms = self.clock.now_ms();
        self.store.unconfirm_indexed_root_compactions(
            &self.session.id,
            root_thread.as_str(),
            now_ms,
        )?;
        if self
            .resident_owned_compaction
            .as_ref()
            .is_some_and(|resident| {
                resident.compaction.thread_id == root_thread.as_str()
                    && resident.compaction.state == crate::provider::CompactionState::Running
            })
        {
            self.resident_owned_compaction = None;
        }
        if let Some(compaction) = self.latest_standalone_compaction.as_mut() {
            compaction.started_at_ms = None;
        }
        self.observer
            .record_compaction_start(&self.session.id, None)
    }

    /// Validate native compaction prerequisites before interrupting current exchange work.
    pub(crate) fn owner_compaction_available(
        &self,
    ) -> Result<(), crate::exchange::command::ContextCompactionFailure> {
        if !self.capability.native_compact {
            return Err(crate::exchange::command::ContextCompactionFailure::Unsupported);
        }
        if self.session.provider_session_id.is_none() {
            return Err(crate::exchange::command::ContextCompactionFailure::NoConversation);
        }
        Ok(())
    }

    /// Select an automatic compaction only once for the latest native turn.
    pub(crate) fn prepare_automatic_compaction(
        &mut self,
    ) -> Result<Option<(CompactionJob, PendingProviderDelivery)>> {
        let Some(turn_id) = self.authorize_automatic_compaction()? else {
            return Ok(None);
        };
        self.prepare_owned_compaction(CompactionProvenance::Automatic { turn_id }, None)
            .map(Some)
    }

    /// Retain the once-per-turn decision before starting a native automatic compaction.
    pub(super) fn authorize_automatic_compaction(&mut self) -> Result<Option<String>> {
        let policy = &self.session.auto_compaction;
        if !policy.enabled || !self.context_usage_fresh {
            return Ok(None);
        }
        anyhow::ensure!(
            self.capability.native_compact,
            "This provider does not support automatic compaction"
        );
        policy.validate(self.session.context_usage.as_ref())?;
        if self.standalone_compaction_start().is_some() {
            return Ok(None);
        }
        if !policy.due(
            self.session.context_usage.as_ref(),
            self.capability.native_compact,
        ) {
            return Ok(None);
        }
        let Some(source) = self.automatic_compaction_source.as_ref() else {
            return Ok(None);
        };
        let turn_id = source.turn_id.clone();
        let native_compacted = source.native_compacted;
        if self.session.last_compaction_turn.as_deref() == Some(turn_id.as_str()) {
            return Ok(None);
        }
        self.store
            .save_auto_compaction_attempt(&self.session.id, &self.client_id, &turn_id)?;
        self.session.last_compaction_turn = Some(turn_id.clone());
        Ok((!native_compacted).then_some(turn_id))
    }

    /// Save the live turn and compaction facts that authorize later maintenance.
    pub(super) fn record_automatic_compaction_source(&mut self, exchange: &Exchange) {
        if exchange.session_id == self.session.id
            && let Some(turn) = exchange.turn.last()
        {
            self.automatic_compaction_source = Some(crate::storage::AutomaticCompactionSource {
                exchange_id: exchange.id.clone(),
                turn_id: turn.provider().scope.turn_id.as_str().to_owned(),
                native_compacted: exchange.compactions().any(|compaction| {
                    matches!(
                        compaction.state,
                        crate::provider::CompactionState::Running
                            | crate::provider::CompactionState::Completed
                    )
                }),
            });
        }
    }

    /// Update live root status after a standalone row commits.
    pub(super) fn record_standalone_compaction(
        &mut self,
        record: &SessionEventRecord,
    ) -> Result<()> {
        let SessionEventKind::Compaction { compaction } = &record.detail else {
            return Ok(());
        };
        if compaction.thread_id
            == crate::provider::ThreadOwner::root(&self.session.id)
                .thread_id()
                .as_str()
            && self
                .latest_standalone_compaction
                .as_ref()
                .is_none_or(|latest| {
                    latest.id == compaction.id || record.created_at_ms >= latest.display_at_ms
                })
        {
            let started_at_ms = (compaction.state == crate::provider::CompactionState::Running)
                .then_some(compaction.started_at_ms.unwrap_or(record.created_at_ms));
            self.observer
                .record_compaction_start(&self.session.id, started_at_ms)?;
            self.latest_standalone_compaction = Some(StandaloneCompaction {
                id: compaction.id.clone(),
                started_at_ms,
                display_at_ms: record.created_at_ms,
            });
        }
        Ok(())
    }

    /// Read the standalone root compaction's clock without querying saved history.
    pub(super) fn standalone_compaction_start(&self) -> Option<i64> {
        self.latest_standalone_compaction
            .as_ref()
            .and_then(|compaction| compaction.started_at_ms)
    }

    /// Capture a compaction start and its provider job under the session owner.
    ///
    /// `interrupted` names the exchange a manual compaction stopped. While that exchange still
    /// runs, the attempt is recorded inside it and its stop label is released; otherwise the
    /// attempt is a session-wide row.
    pub(crate) fn prepare_owned_compaction(
        &mut self,
        provenance: CompactionProvenance,
        interrupted: Option<&crate::provider::ExchangeId>,
    ) -> Result<(CompactionJob, PendingProviderDelivery)> {
        anyhow::ensure!(
            self.capability.native_compact,
            "current provider does not support context compaction"
        );
        let provider_session_id: forge_provider_api::ProviderSessionId = self
            .session
            .provider_session_id
            .clone()
            .context("current session has no provider conversation to compact")?
            .try_into()?;
        let thread_id = crate::provider::ThreadOwner::root(&self.session.id)
            .thread_id()
            .to_string();
        let now = self.clock.now_ms();
        let compaction = crate::provider::Compaction {
            id: Uuid::new_v4().to_string(),
            thread_id,
            state: crate::provider::CompactionState::Running,
            manual: matches!(&provenance, CompactionProvenance::Manual),
            started_at_ms: Some(now),
            completed_at_ms: None,
            result: crate::provider::CompactionResult {
                context_tokens_before: self.session.context_usage.as_ref().map(|usage| usage.used),
                ..Default::default()
            },
        };
        let request = crate::provider::ProviderCompactionRequest {
            id: compaction.id.clone(),
            request: self.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
        };
        self.trace.record(
            &self.session.id,
            "compaction.started",
            json!({
                "operation_id":compaction.id,
                "manual":compaction.manual,
                "background":self.session.background,
                "context_tokens":compaction.result.context_tokens_before,
                "context_capacity":self.session.context_usage.as_ref().map(|usage| usage.size),
                "threshold_tokens":self.session.auto_compaction.threshold_tokens,
            }),
        );
        let interrupted = if let Some(id) = interrupted {
            let presentation = self
                .presentation
                .lock()
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
            if let Some(exchange) = presentation.unfinished_exchange().filter(|exchange| {
                exchange.id == id.as_str()
                    && exchange.state() == crate::exchange::ExchangeState::Running
            }) {
                self.store
                    .open_indexed_restart_compaction(exchange, &compaction, now)?;
                Some(id.clone())
            } else {
                None
            }
        } else {
            None
        };
        let record = match interrupted {
            Some(exchange) => CompactionRecord::Exchange(exchange),
            None => {
                let record = SessionEventRecord {
                    id: format!("{}:compaction:{}", self.session.id, compaction.id),
                    session_id: self.session.id.clone(),
                    owner: crate::timeline::TimelineOwner::session(&self.session.id),
                    created_at_ms: now,
                    detail: SessionEventKind::Compaction {
                        compaction: compaction.clone().into(),
                    },
                };
                let row_id = self
                    .store
                    .open_resident_session_compaction(&record, &compaction)?;
                self.record_standalone_compaction(&record)?;
                CompactionRecord::Session { row_id, record }
            }
        };
        let task = self.task_controller.current()?.map(|task| task.permit());
        self.resident_owned_compaction = Some(ResidentOwnedCompaction {
            record: record.clone(),
            compaction: compaction.clone(),
        });
        let mut state = OwnedCompaction {
            provenance,
            provider_session_id,
            task,
            observer: self.observer.session_events(),
            compaction,
            record,
        };
        let delivery = (|| {
            let patch = self.reconcile_owned_compaction(&state)?;
            self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))
        })();
        let delivery = match delivery {
            Ok(delivery) => delivery,
            Err(error) => {
                state.compaction.state = crate::provider::CompactionState::Failed;
                state.compaction.completed_at_ms = Some(self.clock.now_ms());
                state.compaction.result.error = Some(crate::provider::lifecycle_error::diagnostic(
                    forge_provider_api::ProviderOperation::TurnStart,
                    error.as_ref(),
                ));
                return match self.save_owned_compaction(&mut state) {
                    Ok(()) => Err(error),
                    Err(persistence) => {
                        Err(error
                            .context(format!("record failed compaction start: {persistence:#}")))
                    }
                };
            }
        };
        Ok((
            CompactionJob {
                provider: self.provider.clone(),
                request,
                state,
            },
            delivery,
        ))
    }

    /// Find the exchange whose timeline holds the root-thread attempt `id`.
    fn attempt_exchange(&self, id: &str) -> Result<Option<String>> {
        self.store.exchange_compaction_owner(
            &self.session.id,
            crate::provider::ThreadOwner::root(&self.session.id)
                .thread_id()
                .as_str(),
            id,
            None,
        )
    }

    /// Read the attempt's row as notifications have left it.
    fn owned_compaction_row(
        &self,
        state: &OwnedCompaction,
    ) -> Result<Option<crate::provider::Compaction>> {
        if let Some(resident) = self
            .resident_owned_compaction
            .as_ref()
            .filter(|resident| resident.matches(&state.compaction))
        {
            return Ok(Some(resident.compaction.clone()));
        }
        let matches = |compaction: &crate::provider::Compaction| {
            compaction.id == state.compaction.id
                && compaction.thread_id == state.compaction.thread_id
        };
        Ok(match &state.record {
            CompactionRecord::Session { record, .. } => self
                .store
                .load_session_event(&self.session.id, &record.id)?
                .and_then(|event| match event.detail {
                    SessionEventKind::Compaction { compaction } => {
                        let compaction = *compaction;
                        matches(&compaction).then_some(compaction)
                    }
                    _ => None,
                }),
            CompactionRecord::Exchange(id) => self.store.load_indexed_restart_compaction(
                &self.session.id,
                id.as_str(),
                &state.compaction,
            )?,
        })
    }

    /// Write the attempt's current state to its row, replacing what notifications recorded.
    fn save_owned_compaction(&mut self, state: &mut OwnedCompaction) -> Result<()> {
        if self
            .retain_owned_compaction_progress(&state.compaction, self.clock.now_ms())?
            .is_some()
        {
            return Ok(());
        }
        match &mut state.record {
            CompactionRecord::Session { record, .. } => {
                record.detail = SessionEventKind::Compaction {
                    compaction: state.compaction.clone().into(),
                };
                self.store.save_session_event(record)?;
                self.record_standalone_compaction(record)?;
                Ok(())
            }
            CompactionRecord::Exchange(id) => self
                .store
                .merge_indexed_restart_compaction(
                    &self.session.id,
                    id.as_str(),
                    &state.compaction,
                    self.clock.now_ms(),
                )
                .and_then(|retained| {
                    anyhow::ensure!(
                        retained,
                        "the retained compaction attempt is missing from its exchange"
                    );
                    Ok(())
                }),
        }
    }

    /// Check whether a native observation targets the resident owned attempt.
    pub(super) fn owns_resident_compaction(
        &self,
        observation: &crate::provider::Compaction,
    ) -> bool {
        self.resident_owned_compaction
            .as_ref()
            .is_some_and(|resident| resident.matches(observation))
    }

    /// Commit one observation against the resident attempt before publishing it.
    pub(super) fn retain_owned_compaction_progress(
        &mut self,
        observation: &crate::provider::Compaction,
        now: i64,
    ) -> Result<Option<ExternalCompaction>> {
        let Some(resident) = self
            .resident_owned_compaction
            .as_mut()
            .filter(|resident| resident.matches(observation))
        else {
            return Ok(None);
        };
        let exchange_id = match &resident.record {
            CompactionRecord::Session { .. } => None,
            CompactionRecord::Exchange(id) => Some(id.as_str()),
        };
        resident.compaction = self.store.update_resident_compaction(
            &self.session.id,
            exchange_id,
            &resident.compaction,
            observation,
            now,
        )?;
        match &mut resident.record {
            CompactionRecord::Session { record, .. } => {
                record.detail = SessionEventKind::Compaction {
                    compaction: resident.compaction.clone().into(),
                };
                let record = record.clone();
                self.record_standalone_compaction(&record)?;
                Ok(Some(ExternalCompaction::Session {
                    thread_id: observation.thread_id.clone(),
                    operation_id: observation.id.clone(),
                }))
            }
            CompactionRecord::Exchange(exchange) => Ok(Some(
                ExternalCompaction::RestartedExchange(exchange.as_str().to_owned()),
            )),
        }
    }

    pub(super) fn publish_standalone_compaction(
        &self,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<(BrokerSnapshot, TimelinePatch)>> {
        let Some(resident) = self.resident_owned_compaction.as_ref().filter(|resident| {
            resident.compaction.thread_id == thread_id && resident.compaction.id == operation_id
        }) else {
            return Ok(None);
        };
        let CompactionRecord::Session { row_id, record } = &resident.record else {
            return Ok(None);
        };
        let snapshot = self.observer.publish_resident(self)?;
        let patch = self
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .publish_resident_compaction(
                *row_id,
                record.created_at_ms,
                &resident.compaction,
                snapshot.status.clone(),
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )?;
        Ok(Some((snapshot, patch)))
    }

    fn reconcile_owned_compaction(&mut self, state: &OwnedCompaction) -> Result<TimelinePatch> {
        match &state.record {
            CompactionRecord::Session { .. } => {
                self.reconcile_session_compaction(&state.compaction.thread_id, &state.compaction.id)
            }
            CompactionRecord::Exchange(id) => {
                match self.publish_restart_compaction(id.as_str(), None)? {
                    Some(patch) => Ok(patch),
                    None => self.reconcile_timeline(),
                }
            }
        }
    }

    /// Publish a committed restart attempt from its owning exchange.
    pub(super) fn publish_restart_compaction(
        &mut self,
        exchange_id: &str,
        foreground: Option<&mut Exchange>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(compaction) = self
            .resident_owned_compaction
            .as_ref()
            .and_then(|resident| match &resident.record {
                CompactionRecord::Exchange(id) if id.as_str() == exchange_id => {
                    Some(resident.compaction.clone())
                }
                CompactionRecord::Exchange(_) | CompactionRecord::Session { .. } => None,
            })
        else {
            return Ok(None);
        };
        if let Some(exchange) = foreground.filter(|exchange| exchange.id == exchange_id) {
            let position = exchange.observe_compaction(compaction, self.clock.now_ms());
            return self
                .publish_exchange_compaction(exchange, position)
                .map(Some);
        }
        let parked = self.exchange_runtime.as_mut().and_then(|runtime| {
            if runtime
                .waiting
                .as_ref()
                .is_some_and(|exchange| exchange.id == exchange_id)
            {
                runtime.waiting.take()
            } else {
                None
            }
        });
        let Some(mut exchange) = parked else {
            return Ok(None);
        };
        let position = exchange.observe_compaction(compaction, self.clock.now_ms());
        let publication = if exchange.collection.take().is_some() {
            self.present_admitted_interaction((*exchange).clone())
        } else {
            self.publish_exchange_compaction(&exchange, position)
        };
        self.exchange_runtime
            .as_mut()
            .expect("parked compaction retains its runtime")
            .waiting = Some(exchange);
        publication.map(Some)
    }

    /// Save terminal evidence and apply metadata only while the owner remains current.
    pub(crate) fn commit_owned_compaction(
        &mut self,
        result: CompactionResult,
    ) -> Result<(
        PendingProviderDelivery,
        Option<anyhow::Error>,
        CompactionProvenance,
    )> {
        let CompactionResult { mut state, output } = result;
        state.compaction.completed_at_ms = Some(self.clock.now_ms());
        let evidence = match output {
            Ok(evidence) => evidence,
            Err(error) => {
                state.compaction.state = crate::provider::CompactionState::Failed;
                if let Some(message) = error.message() {
                    state.compaction.result.provider_explanation =
                        Some(forge_provider_api::SanitizedMessage::new(message)?);
                }
                state.compaction.result.error = Some(crate::provider::lifecycle_error::diagnostic(
                    forge_provider_api::ProviderOperation::ThreadCompact,
                    &error,
                ));
                self.save_owned_compaction(&mut state)?;
                self.settle_running_root_compactions()?;
                let patch = self.reconcile_owned_compaction(&state)?;
                return Ok((
                    self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?,
                    Some(error.into()),
                    state.provenance,
                ));
            }
        };
        let current_task = self.task_controller.current()?;
        let authority = match &state.task {
            Some(permit) => permit.validate(current_task.as_ref()),
            None if current_task.is_none() => Ok(()),
            None => Err(anyhow::anyhow!("task changed during compaction")),
        }
        .and_then(|()| {
            anyhow::ensure!(
                Arc::ptr_eq(&state.observer, &self.observer.session_events())
                    && self.session.provider_session_id.as_deref()
                        == Some(state.provider_session_id.as_str()),
                "provider generation changed during compaction"
            );
            if let CompactionProvenance::Automatic { turn_id } = &state.provenance {
                anyhow::ensure!(
                    self.session.last_compaction_turn.as_deref() == Some(turn_id.as_str()),
                    "automatic compaction turn changed"
                );
            }
            Ok(())
        });
        if let Some(observed) = self.owned_compaction_row(&state)? {
            // Notifications applied while the request ran fill what the result omits.
            state.compaction.result.retain_missing(observed.result);
        }
        let settlement = apply_compaction_evidence(&mut state.compaction, evidence);
        self.save_owned_compaction(&mut state)?;
        let failure = authority
            .err()
            .map(|error| error.context(CompactionEvidenceError::AuthorityChanged))
            .or_else(|| settlement.err().map(anyhow::Error::from));
        if let Some(error) = failure {
            self.settle_running_root_compactions()?;
            let patch = self.reconcile_owned_compaction(&state)?;
            return Ok((
                self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?,
                Some(error),
                state.provenance,
            ));
        }
        self.apply_compaction_context(&state.compaction)?;
        let (snapshot, patch) = match self
            .publish_standalone_compaction(&state.compaction.thread_id, &state.compaction.id)?
        {
            Some(publication) => publication,
            None => {
                let patch = self.reconcile_owned_compaction(&state)?;
                (self.observer.publish_resident(self)?, patch)
            }
        };
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Effects(vec![
            AppliedProviderEvent::Timeline(patch),
            AppliedProviderEvent::Update(SessionUpdate::ContextCompacted {
                snapshot: Box::new(snapshot),
            }),
        ]))?;
        Ok((delivery, None, state.provenance))
    }
}

impl ResidentOwnedCompaction {
    fn matches(&self, observation: &crate::provider::Compaction) -> bool {
        self.compaction.id == observation.id && self.compaction.thread_id == observation.thread_id
    }
}

/// Distinguish unconfirmed or invalid evidence from a provider-reported compaction failure.
#[derive(Clone, Debug, thiserror::Error)]
pub(crate) enum CompactionEvidenceError {
    /// A completed fact is historical only after its task or binding authority changes.
    #[error("compaction task or binding authority changed")]
    AuthorityChanged,
    /// Evidence for another conversation cannot mutate this compaction or its session.
    #[error("compaction evidence belongs to a different conversation")]
    ConversationChanged,
    /// Returning from the native request does not establish completed context replacement.
    #[error("context compaction completion was not confirmed")]
    Unconfirmed,
    /// The provider declined the request in its own sanitized words.
    #[error("context was not compacted: {explanation}")]
    Declined {
        explanation: forge_provider_api::SanitizedMessage,
    },
    /// Preserve the normalized failure category without copying native error text.
    #[error("context compaction failed ({kind:?})")]
    Failed {
        kind: forge_provider_api::ProviderFailureKind,
    },
}

/// Commit a resident update before changing context so collisions leave the current turn intact.
pub(super) fn retain_root_compaction(
    broker: &mut HarnessBroker,
    exchange: &mut Exchange,
    compaction: &Compaction,
    now_ms: i64,
    address: Option<&TurnAddress>,
    root: &ThreadOwner,
) -> Result<crate::exchange::ExchangeChange> {
    let target = compaction_target(Some(exchange), address, compaction, root);
    let origin = address.filter(|address| address.scope.exchange_id.as_str() == exchange.id);
    let position = broker.retain_live_exchange_compaction(exchange, compaction, now_ms, origin)?;
    let context = ingest::thread::accepted_compaction(
        exchange,
        &mut broker.context_growth,
        compaction,
        target,
    );
    Ok(crate::exchange::ExchangeChange::Compaction { position, context })
}

/// Classify a native observation after excluding operations owned by another resident.
pub(super) fn compaction_target(
    current: Option<&Exchange>,
    address: Option<&TurnAddress>,
    compaction: &Compaction,
    root: &ThreadOwner,
) -> CompactionTarget {
    if compaction.thread_id != root.thread_id().as_str()
        || compaction.manual
        || matches!(
            compaction.state,
            CompactionState::Failed | CompactionState::Unconfirmed
        )
    {
        return CompactionTarget::OtherOwner;
    }
    let Some(exchange) = current else {
        return if address.is_none() {
            CompactionTarget::BetweenTurns
        } else {
            CompactionTarget::OtherOwner
        };
    };
    if exchange.session_id != root.session_id().as_str()
        || exchange.agent_id != root.agent_id().as_str()
        || exchange.collection.is_some()
        || exchange.cancellation_requested
        || exchange.is_finished()
    {
        return CompactionTarget::OtherOwner;
    }
    let previous = exchange
        .compactions()
        .find(|item| item.thread_id == compaction.thread_id && item.id == compaction.id);
    if previous.is_some_and(|item| item.manual || item.state != CompactionState::Running) {
        return CompactionTarget::OtherOwner;
    }
    let Some(turn) = exchange
        .turn
        .last()
        .filter(|turn| turn.state() == crate::turn::TurnState::Running)
    else {
        return if address.is_none() && previous.is_none() {
            CompactionTarget::BetweenTurns
        } else {
            CompactionTarget::OtherOwner
        };
    };
    let running = turn.provider();
    if running.thread_id.as_str() != compaction.thread_id
        || address.is_some_and(|origin| origin != running)
        || (address.is_none()
            && previous
                .and_then(|item| item.started_at_ms)
                .is_some_and(|start| start < turn.started_at_ms()))
    {
        return CompactionTarget::OtherOwner;
    }
    CompactionTarget::Running(running.clone())
}

/// Fill the display count without fabricating a provider pre-compaction measurement.
pub(super) fn fill_context_before(
    compaction: &mut Compaction,
    root: &ThreadOwner,
    measured: Option<u64>,
) {
    if compaction.state == CompactionState::Running
        && compaction.thread_id == root.thread_id().as_str()
        && compaction.result.context_tokens_before.is_none()
    {
        compaction.result.context_tokens_before = measured;
    }
}

/// Settle only the identified conversation and preserve every normalized compaction result field.
pub(super) fn apply_compaction_evidence(
    target: &mut crate::provider::Compaction,
    evidence: crate::provider::Compaction,
) -> Result<(), CompactionEvidenceError> {
    let before = target.result.context_tokens_before;
    let failure =
        if target.thread_id != evidence.thread_id {
            target.state = crate::provider::CompactionState::Unconfirmed;
            Some(CompactionEvidenceError::ConversationChanged)
        } else {
            target.state = evidence.state;
            let recorded = std::mem::replace(&mut target.result, evidence.result);
            target.result.retain_missing(recorded);
            match target.state {
                crate::provider::CompactionState::Completed => None,
                crate::provider::CompactionState::Running
                | crate::provider::CompactionState::Unconfirmed => {
                    target.state = crate::provider::CompactionState::Unconfirmed;
                    Some(CompactionEvidenceError::Unconfirmed)
                }
                crate::provider::CompactionState::Failed => {
                    Some(match target.result.provider_explanation.clone() {
                        Some(explanation) => CompactionEvidenceError::Declined { explanation },
                        None => CompactionEvidenceError::Failed {
                            kind: target.result.error.as_ref().map_or(
                                forge_provider_api::ProviderFailureKind::Unknown,
                                |error| error.kind(),
                            ),
                        },
                    })
                }
            }
        };
    target.result.context_tokens_before = before;
    if target.state == crate::provider::CompactionState::Completed {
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
            CompactionEvidenceError::AuthorityChanged
            | CompactionEvidenceError::ConversationChanged => {
                forge_provider_api::ProviderFailureKind::Protocol
            }
            CompactionEvidenceError::Unconfirmed => {
                forge_provider_api::ProviderFailureKind::Transport
            }
            CompactionEvidenceError::Declined { .. } => {
                forge_provider_api::ProviderFailureKind::Rejected
            }
            CompactionEvidenceError::Failed { kind } => *kind,
        };
        if target.result.error.is_none() {
            target.result.error = Some(forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::ThreadCompact,
                kind,
            ));
        }
        return Err(error);
    }
    Ok(())
}

impl HarnessBroker {
    /// Apply reported total context usage without replacing unrelated capability or runtime state.
    pub(super) fn apply_compaction_context(
        &mut self,
        compaction: &crate::provider::Compaction,
    ) -> Result<()> {
        if compaction.state != crate::provider::CompactionState::Completed {
            return Ok(());
        }
        // Manual and automatic jobs commit outside the active turn, even without a new meter.
        self.context_growth.invalidate();
        let Some(used) = compaction.result.context_tokens_after else {
            return Ok(());
        };
        let size = compaction
            .result
            .context_window
            .as_ref()
            .and_then(|context| context.token_limit)
            .or_else(|| {
                self.session
                    .context_usage
                    .as_ref()
                    .map(|context| context.size)
            });
        if let Some(size) = size
            && let Some(context) = ContextUsage::reported(used, size)
        {
            self.observer
                .record_context_usage(&self.session.id, Some(&context))?;
            self.session.context_usage = Some(context);
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::RunningTurn;
    use crate::exchange::metrics::context::{ContextObservation, ContextTurn};

    fn progress(root: &ThreadOwner) -> Compaction {
        Compaction {
            id: "compact".into(),
            thread_id: root.thread_id().to_string(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(50),
            completed_at_ms: None,
            result: Default::default(),
        }
    }

    fn measure_successor(broker: &mut HarnessBroker, exchange: &str, used: u64) -> Option<u64> {
        broker
            .context_growth
            .observe(
                ContextTurn {
                    exchange_id: exchange.into(),
                    turn_id: exchange.into(),
                },
                None,
                ContextObservation::Measured(used),
            )
            .before
    }

    #[tokio::test]
    async fn idle_compaction_invalidates_carry_only_for_a_new_accepted_root_operation() -> Result<()>
    {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let root = ThreadOwner::root(&broker.session.id);
        let mut update = progress(&root);
        assert_eq!(measure_successor(&mut broker, "first", 700), None);
        let mut failed = update.clone();
        failed.id = "failed".into();
        failed.state = CompactionState::Failed;
        broker.retain_external_compaction(failed, None, 50)?;
        assert_eq!(measure_successor(&mut broker, "second", 800), Some(700));
        broker.retain_external_compaction(update.clone(), None, 51)?;
        assert_eq!(measure_successor(&mut broker, "third", 100), None);
        update.state = CompactionState::Completed;
        broker.retain_external_compaction(update, None, 52)?;
        assert_eq!(measure_successor(&mut broker, "fourth", 150), Some(100));
        Ok(())
    }

    #[test]
    fn compaction_respects_the_original_address_and_operation_owner() -> Result<()> {
        let mut exchange = crate::storage::test::running_exchange("1");
        let root = ThreadOwner::root(&exchange.session_id);
        let address = crate::turn::test_support::address(&exchange, "current");
        exchange.start_turn(address.clone(), 40)?;
        let prior = crate::turn::test_support::address(&exchange, "prior");
        let mut update = progress(&root);
        let target = |address, update: &Compaction| {
            compaction_target(Some(&exchange), address, update, &root)
        };
        assert_eq!(
            target(None, &update),
            CompactionTarget::Running(address.clone())
        );
        assert_eq!(
            target(Some(&address), &update),
            CompactionTarget::Running(address.clone())
        );
        assert_eq!(
            compaction_target(None, None, &update, &root),
            CompactionTarget::BetweenTurns
        );
        update.state = CompactionState::Completed;
        assert_eq!(target(Some(&prior), &update), CompactionTarget::OtherOwner);
        assert_eq!(
            compaction_target(None, Some(&prior), &update, &root),
            CompactionTarget::OtherOwner
        );
        update.manual = true;
        assert_eq!(target(None, &update), CompactionTarget::OtherOwner);
        let mut child = progress(&ThreadOwner::root("child"));
        fill_context_before(&mut child, &root, Some(900));
        assert_eq!(child.result.context_tokens_before, None);
        assert_eq!(target(None, &child), CompactionTarget::OtherOwner);
        assert_eq!(
            compaction_target(None, None, &child, &root),
            CompactionTarget::OtherOwner
        );
        Ok(())
    }

    #[tokio::test]
    async fn compaction_accounts_only_after_commit_and_keeps_one_resident_row() -> Result<()> {
        use crate::storage::test::{
            fixture_connection, next_indexed_turn_address, seed_event_turn_request,
        };
        use forge_provider_api::{TurnEvent, turn::TurnStarted};

        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let root = ThreadOwner::root(&broker.session.id);
        let mut exchange = crate::storage::test::running_exchange("foreground");
        exchange.session_id.clone_from(&broker.session.id);
        exchange.agent_id = forge_thread_identity::primary_agent_id(&broker.session.id);
        broker
            .store
            .save_allocated_exchange_opening(&mut exchange, None, None)?;
        let address = next_indexed_turn_address(&broker.store, &exchange)?;
        seed_event_turn_request(&broker.store, &address.scope, 39)?;
        let start = crate::exchange::fixture::start(
            &mut exchange,
            &address.scope.clone().into(),
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(40)),
            },
        )?
        .context("missing turn start")?;
        assert!(
            broker
                .store
                .save_native_turn_start(&exchange, &start, &[])?
        );
        broker.context_growth.observe(
            ContextTurn {
                exchange_id: "prior".into(),
                turn_id: "prior".into(),
            },
            None,
            ContextObservation::Measured(500),
        );
        let measure = |exchange: &mut Exchange, broker: &mut HarnessBroker, used| {
            RunningTurn::current(exchange, &address.scope, &address.thread_id)
                .unwrap()
                .observe_context(
                    &mut broker.context_growth,
                    ContextObservation::Measured(used),
                )
        };
        assert!(measure(&mut exchange, &mut broker, 800).is_some());
        let mut update = progress(&root);
        fill_context_before(&mut update, &root, Some(900));
        assert_eq!(update.result.context_tokens_before, Some(900));
        assert_eq!(update.result.pre_compaction_tokens, None);

        fixture_connection(&broker.store).execute_batch(
            "CREATE TEMP TRIGGER refuse_compaction BEFORE INSERT ON compaction
             BEGIN SELECT RAISE(ABORT,'rejected compaction'); END;",
        )?;
        let error = retain_root_compaction(&mut broker, &mut exchange, &update, 50, None, &root)
            .unwrap_err();
        assert!(format!("{error:#}").contains("rejected compaction"));
        assert_eq!(exchange.compactions().count(), 0);
        assert_eq!(exchange.context_endpoints(), (Some(500), Some(800)));
        fixture_connection(&broker.store).execute_batch("DROP TRIGGER refuse_compaction")?;

        let mut failed = update.clone();
        failed.id = "failed".into();
        failed.state = CompactionState::Failed;
        retain_root_compaction(&mut broker, &mut exchange, &failed, 50, None, &root)?;
        assert_eq!(
            exchange.compactions().next().unwrap().state,
            CompactionState::Failed
        );
        assert_eq!(exchange.context_endpoints(), (Some(500), Some(800)));
        retain_root_compaction(&mut broker, &mut exchange, &update, 51, None, &root)?;
        assert_eq!(exchange.context_endpoints(), (Some(500), None));
        update.result.pre_compaction_tokens = Some(850);
        retain_root_compaction(
            &mut broker,
            &mut exchange,
            &update,
            52,
            Some(&address),
            &root,
        )?;
        update.state = CompactionState::Completed;
        retain_root_compaction(&mut broker, &mut exchange, &update, 53, None, &root)?;
        assert_eq!(
            exchange
                .compactions()
                .filter(|row| row.id == update.id)
                .count(),
            1
        );
        let estimate = forge_provider_api::context::ContextUsage::reported(90, 4000)
            .unwrap()
            .estimate();
        broker.record_context_usage(ContextUsage::from_report(&estimate))?;
        assert_eq!(broker.session.context_usage.as_ref().unwrap().used, 90);
        assert_eq!(exchange.context_endpoints(), (Some(500), None));
        assert!(measure(&mut exchange, &mut broker, 100).is_some());
        assert_eq!(exchange.context_endpoints(), (Some(500), Some(100)));
        assert_eq!(exchange.metrics.context.compacted(), Some(750));
        retain_root_compaction(&mut broker, &mut exchange, &update, 54, None, &root)?;
        assert_eq!(exchange.context_endpoints(), (Some(500), Some(100)));
        Ok(())
    }

    /// Preserve capabilities and reported context, and never convert missing completion into success.
    #[tokio::test]
    async fn compaction_preserves_capabilities_and_rejects_unconfirmed_evidence() -> Result<()> {
        use forge_buffer::{
            identity::{DocumentId, ViewId},
            width::WidthProfile,
        };
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.capability.native_compact = true;
        broker.session.native_compact = true;
        broker.session.provider_session_id = Some("context-conversation".into());
        broker.session.context_usage = ContextUsage::reported(900, 4000);
        assert_eq!(measure_successor(&mut broker, "before-manual", 900), None);
        let capability = serde_json::to_value(&broker.capability)?;
        let resolved_model = broker.session.resolved_model.clone();
        let document = DocumentId("live-compaction".into());
        {
            broker.presentation.lock().unwrap().open_with_history(
                &broker.store,
                document.clone(),
                ViewId("compaction-view".into()),
                WidthProfile::default(),
            )?;
        }
        let writer = crate::storage::writer::HistoryWriter::for_root(data.path())?;
        let reader = crate::storage::HistoryReader::current(data.path())?;
        let install = |connection: &rusqlite::Connection| -> Result<()> {
            connection.flush_prepared_statement_cache();
            connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
            Ok(())
        };
        install(crate::storage::test::fixture_connection(&broker.store))?;
        install(crate::storage::test::fixture_connection(&reader))?;
        {
            let connection = writer.connection()?;
            install(&connection)?;
        }
        let settlement = (|| -> Result<_> {
            let (job, _started) =
                broker.prepare_owned_compaction(CompactionProvenance::Manual, None)?;
            let mut completed = job.state.compaction.clone();
            completed.state = crate::provider::CompactionState::Completed;
            completed.result.context_tokens_after = Some(100);
            broker.commit_owned_compaction(CompactionResult {
                state: job.state,
                output: Ok(completed),
            })
        })();
        crate::storage::test::fixture_connection(&broker.store)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        crate::storage::test::fixture_connection(&reader)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        writer
            .connection()?
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let (_terminal, failure, _) = settlement?;
        assert!(failure.is_none());
        assert_eq!(serde_json::to_value(&broker.capability)?, capability);
        assert!(broker.session.native_compact);
        assert_eq!(broker.session.resolved_model, resolved_model);
        assert_eq!(broker.session.context_usage.as_ref().unwrap().used, 100);
        assert_eq!(measure_successor(&mut broker, "after-manual", 100), None);
        {
            let live = broker.presentation.lock().unwrap().snapshot(&document)?;
            let compacted = |snapshot: &forge_buffer::patch::BufferSnapshot| {
                snapshot
                    .block
                    .iter()
                    .filter(|block| {
                        block
                            .text
                            .rows()
                            .any(|row| row.contains("Context compacted"))
                    })
                    .map(|block| block.id.clone())
                    .collect::<Vec<_>>()
            };
            let mut reopened =
                crate::buffer::session::SessionPresentation::new(broker.session.id.clone());
            let cold = reopened
                .open_with_history(
                    &broker.store,
                    document.clone(),
                    ViewId("cold-compaction-view".into()),
                    WidthProfile::default(),
                )?
                .transcript;
            assert_eq!(compacted(&live).len(), 1);
            assert_eq!(compacted(&live), compacted(&cold));
        }
        let (job, _started) =
            broker.prepare_owned_compaction(CompactionProvenance::Manual, None)?;
        let mut unconfirmed = job.state.compaction.clone();
        unconfirmed.state = crate::provider::CompactionState::Unconfirmed;
        unconfirmed.result.context_tokens_after = Some(1);
        let (terminal, failure, _) = broker.commit_owned_compaction(CompactionResult {
            state: job.state,
            output: Ok(unconfirmed),
        })?;
        assert!(matches!(
            failure
                .as_ref()
                .and_then(|error| error.downcast_ref::<CompactionEvidenceError>()),
            Some(CompactionEvidenceError::Unconfirmed)
        ));
        assert!(
            !terminal
                .into_updates()
                .iter()
                .any(|update| matches!(update, SessionUpdate::ContextCompacted { .. }))
        );
        assert_eq!(broker.session.context_usage.as_ref().unwrap().used, 100);
        assert_eq!(serde_json::to_value(&broker.capability)?, capability);
        Ok(())
    }

    /// A compaction between turns reports that no turn waits for it, so the editor keeps a plan
    /// that waits in review labelled as in review rather than as a draft a turn may replace.
    #[tokio::test]
    async fn compaction_between_turns_holds_no_turn() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.capability.native_compact = true;
        broker.session.native_compact = true;
        broker.session.provider_session_id = Some("context-conversation".into());
        let (_job, _started) =
            broker.prepare_owned_compaction(CompactionProvenance::Manual, None)?;
        let status = broker.snapshot()?.status;
        assert!(
            matches!(
                status,
                crate::session::state_machine::SessionPhase::Compacting {
                    turn_waiting: false,
                    ..
                }
            ),
            "{status:?}"
        );
        Ok(())
    }

    /// Keep command classification independent of the explanation saved with a failed row.
    #[tokio::test]
    async fn provider_error_message_compaction_preserves_failure_and_saved_text() -> Result<()> {
        use crate::exchange::command::ContextCompactionFailure;
        use forge_provider_api::{ProviderFailure, ProviderFailureKind, ProviderOperation};

        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.capability.native_compact = true;
        broker.session.native_compact = true;
        broker.session.provider_session_id = Some("context-conversation".into());
        let facts = ProviderFailure::new(
            ProviderOperation::ThreadCompact,
            ProviderFailureKind::Unknown,
        );
        let fallback = ContextCompactionFailure::Provider {
            kind: facts.kind(),
            message: None,
        };
        for message in [Some("Résumé unavailable\nthread 42"), None] {
            let (job, _started) =
                broker.prepare_owned_compaction(CompactionProvenance::Manual, None)?;
            let id = job.state.compaction.id.clone();
            let thread = job.state.compaction.thread_id.clone();
            let (_, failure, _) = broker.commit_owned_compaction(CompactionResult {
                state: job.state,
                output: Err(ProviderError::from_failure(
                    facts,
                    message.map(str::to_owned),
                )),
            })?;
            let error = failure.context("provider failure missing")?;
            let provider = error
                .downcast_ref::<ProviderError>()
                .context("typed error missing")?;
            assert_eq!(provider.primary_failure(), Some(&facts));
            let command = ContextCompactionFailure::from_error(&error);
            assert_eq!(command.code(), "compaction_provider_failed");
            assert_eq!(
                serde_json::to_value(&command)?,
                serde_json::to_value(&fallback)?
            );
            assert_eq!(
                command.to_string(),
                match message {
                    Some(text) => format!("context compaction failed: {text}"),
                    None => "context compaction failed (Unknown)".into(),
                }
            );
            let recorded = broker
                .store
                .load_session_compaction(&broker.session.id, &thread, &id)?
                .context("compaction attempt disappeared")?;
            let SessionEventKind::Compaction { compaction } = recorded.detail else {
                anyhow::bail!("compaction evidence missing");
            };
            assert_eq!(compaction.state, crate::provider::CompactionState::Failed);
            assert_eq!(compaction.result.error, Some(facts));
            assert_eq!(
                compaction
                    .result
                    .provider_explanation
                    .as_ref()
                    .map(|text| text.as_str()),
                message
            );
        }
        Ok(())
    }

    /// A declined request keeps the provider's own words, and notifications applied while the
    /// request ran fill what its result omits.
    ///
    /// Copilot's "Nothing to compact." once reached the user as `context compaction failed
    /// (Transport)`, and a result that lacked token figures replaced the figures the
    /// provider's notifications had already reported.
    #[tokio::test]
    async fn declined_compaction_keeps_the_provider_words_and_observed_figures() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.capability.native_compact = true;
        broker.session.native_compact = true;
        broker.session.provider_session_id = Some("context-conversation".into());
        let (job, _started) =
            broker.prepare_owned_compaction(CompactionProvenance::Manual, None)?;
        let mut observed = job.state.compaction.clone();
        observed.result.model = Some("observed-model".into());
        observed.result.pre_compaction_tokens = Some(52049);
        let _ = broker.retain_external_compaction(observed, None, broker.clock.now_ms())?;
        let mut declined = job.state.compaction.clone();
        declined.state = crate::provider::CompactionState::Failed;
        declined.result.provider_explanation =
            Some(forge_provider_api::SanitizedMessage::new("Nothing to compact.").unwrap());
        let id = declined.id.clone();
        let thread = declined.thread_id.clone();
        let (_terminal, failure, _) = broker.commit_owned_compaction(CompactionResult {
            state: job.state,
            output: Ok(declined),
        })?;
        assert!(matches!(
            failure
                .as_ref()
                .and_then(|error| error.downcast_ref::<CompactionEvidenceError>()),
            Some(CompactionEvidenceError::Declined { explanation })
                if explanation.as_str() == "Nothing to compact."
        ));
        let command = crate::exchange::command::ContextCompactionFailure::from_error(
            failure.as_ref().unwrap(),
        );
        assert_eq!(command.code(), "compaction_declined");
        let recorded = broker
            .store
            .load_session_compaction(&broker.session.id, &thread, &id)?
            .context("the original compaction attempt disappeared")?;
        let SessionEventKind::Compaction { compaction } = recorded.detail else {
            anyhow::bail!("the original attempt lost its compaction evidence");
        };
        assert_eq!(compaction.id, id);
        assert_eq!(compaction.state, crate::provider::CompactionState::Failed);
        assert_eq!(compaction.result.model.as_deref(), Some("observed-model"));
        assert_eq!(compaction.result.pre_compaction_tokens, Some(52049));
        Ok(())
    }
}
