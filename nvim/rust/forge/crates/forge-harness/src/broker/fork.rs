use super::{HarnessBroker, resolve_fork_name};
use crate::exchange::HistoryDisposition;
use crate::exchange::rollback::NativeBoundary;
use crate::provider::{
    PromptMode, ProviderCapability, ProviderForkRequest, ProviderForkResult, ProviderInput,
    ProviderRequest, ProviderTimingRecord,
};
use crate::session::{
    ForkCreation, HarnessSession, ProviderForkPoint, ProviderForkState, SessionPurpose,
    SessionStore,
};

use anyhow::{Context, Result};
use forge_protocol::message::SessionEvent;
use serde_json::{Value, json};

use std::time::Instant;
use uuid::Uuid;

/// Identify the new conversation or the saved review chain that owns the fork.
#[derive(Clone, Copy)]
pub enum ForkTarget {
    Conversation,
    PlanReviewAnswer(Uuid),
}

/// Represents a durable child session plus the provider work that materializes its native fork.
pub struct ForkPreparation {
    pub child: HarnessSession,
    /// The first native attempt. Absent when the source holds no native history to copy, in which
    /// case the child is already `Ready` and opens a fresh provider conversation.
    pub provider_request: Option<ProviderForkRequest>,
    pub timing: Vec<ProviderTimingRecord>,
    pub total_duration_ms: f64,
}

/// Build one native fork attempt for a durable child.
///
/// The child is a copy of its source, so its model, access, and approval configure the target, and
/// a retry uses the settings the child holds at that time. `checkpoint_id` selects an immutable
/// history position; without it the provider copies the source's live conversation.
fn provider_fork_request(
    source_session_id: &str,
    child: &HarnessSession,
    point: &ProviderForkPoint,
    checkpoint_id: Option<String>,
) -> Result<ProviderForkRequest> {
    Ok(ProviderForkRequest {
        source: ProviderRequest {
            dispatch: forge_provider_api::submission::DispatchTracker::default(),
            execution_owner: None,
            harness_session_id: source_session_id.to_owned(),
            workspace: child.workspace.clone(),
            input: ProviderInput::from_user_text(""),
            mode: PromptMode::Chat,
            model: child.model.clone(),
            effort: child.effort.clone(),
            context_window: child.context_window.clone(),
            service_tier: child.service_tier,
            access: child.access.clone(),
            approval_mode: child.approval_mode,
            provider_session_id: point
                .provider_session_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
            submission: None,
            acknowledged_child_reports: Vec::new(),
            child_report_delivery_ids: Vec::new(),
            recovered_input: Default::default(),
            control_context: None,
            child_agent: None,
        },
        target: crate::provider::ThreadOwner::root(&child.id),
        checkpoint_id,
        checkpoint_binding: None,
        attempt_id: Uuid::new_v4().to_string(),
    })
}

impl HarnessBroker {
    /// Capture the immutable provider position a managed child can copy during a parent turn.
    pub(super) fn settled_agent_fork_point(&self) -> Result<Option<crate::agent::AgentForkPoint>> {
        let Some(provider_session_id) = &self.session.provider_session_id else {
            return Ok(None);
        };
        let exchanges = self.store.list_exchange_metadata(&self.session.id)?;
        let NativeBoundary::Checkpoint(checkpoint_id) =
            NativeBoundary::after(exchanges.iter().filter(|exchange| {
                exchange.disposition() == HistoryDisposition::Current && exchange.is_finished()
            }))
        else {
            return Ok(None);
        };
        let agent_id = Uuid::new_v4().to_string();
        let assignment = crate::provider::ThreadOwner::new(
            self.session.id.clone().into(),
            crate::provider::AgentId::new(agent_id.clone())?,
        )?;
        Ok(Some(crate::agent::AgentForkPoint {
            target: self.managed_execution_owner(&assignment),
            agent_id,
            provider_session_id: provider_session_id.clone().try_into()?,
            checkpoint_id,
        }))
    }

    /// Parse the optional exact historical boundary shared by preflight and admission.
    pub(crate) fn selected_fork_turn(params: &Value) -> Result<Option<(&str, &str)>> {
        match (params.get("exchange_id"), params.get("turn_id")) {
            (None, None) => Ok(None),
            (Some(exchange), Some(turn)) => {
                let exchange_id = exchange
                    .as_str()
                    .filter(|id| !id.is_empty())
                    .context("exchange_id must be a nonempty string")?;
                let turn_id = turn
                    .as_str()
                    .filter(|id| !id.is_empty())
                    .context("turn_id must be a nonempty string")?;
                Ok(Some((exchange_id, turn_id)))
            }
            _ => anyhow::bail!("historical fork requires both exchange_id and turn_id"),
        }
    }

    /// Admit a fork from committed source metadata and indexed boundaries.
    ///
    /// Only a live native head needs the caller's idle reservation. An older inherited
    /// checkpoint must be mapped to the selected source thread by the adapter.
    pub(crate) fn prepare_event_fork(
        store: &mut crate::storage::SqliteStore,
        configured_provider: &str,
        capability: &ProviderCapability,
        default_source: &str,
        params: &Value,
        selection: (
            ForkTarget,
            Option<&crate::command::ExecutionAdmission>,
            Option<crate::storage::InheritedForkCheckpoint<'_>>,
        ),
    ) -> Result<(ForkPreparation, Option<crate::command::ExecutionPermit>)> {
        let started = Instant::now();
        let (target, source_execution, mapped_checkpoint) = selection;
        let source_id = params
            .get("session_id")
            .and_then(Value::as_str)
            .unwrap_or(default_source);
        let source = store
            .load_session(source_id)?
            .context("source session not found")?;
        anyhow::ensure!(
            source.native_fork || (source.id == default_source && capability.native_fork),
            "native fork is unavailable for this provider session"
        );
        anyhow::ensure!(
            source.provider == configured_provider,
            "source session uses a different configured provider"
        );
        let selected_turn = Self::selected_fork_turn(params)?;
        if let Some((exchange_id, turn_id)) = selected_turn
            && capability.conversation_rewind_stops_at_compaction
        {
            let exchanges = store.list_exchange_metadata(&source.id)?;
            let exchange = exchanges
                .iter()
                .find(|exchange| exchange.id == exchange_id)
                .with_context(|| {
                    format!(
                        "exchange {exchange_id} is outside session {}'s history",
                        source.id
                    )
                })?;
            let turn = exchange
                .turn
                .iter()
                .find(|turn| turn.provider().scope.turn_id.as_str() == turn_id)
                .with_context(|| {
                    format!(
                        "turn {turn_id} is outside the visible history of exchange {exchange_id}"
                    )
                })?;
            let provider = crate::exchange::rollback::RewindProvider {
                label: &source.provider_label,
                capability,
                native_history: source.provider_session_id.is_some(),
                newest_session_compaction_ms: store.newest_session_compaction(&source.id)?,
            };
            let has_checkpoint = store.fork_checkpoint_available(exchange_id, turn_id)?;
            if let Some(reason) =
                provider.fork_turn_unavailable(&exchanges, exchange, turn, has_checkpoint)
            {
                anyhow::bail!(reason);
            }
        }
        let (purpose, target_id) = match target {
            ForkTarget::Conversation => (SessionPurpose::Conversation, Uuid::new_v4()),
            ForkTarget::PlanReviewAnswer(id) => {
                anyhow::ensure!(
                    store.load_session(&id.to_string())?.is_none(),
                    "review answer session already exists"
                );
                (SessionPurpose::PlanReviewAnswer, id)
            }
        };
        let names = store.event_fork_names(&source.workspace)?;
        let mut child = source.clone();
        child.id = target_id.to_string();
        child.primary_agent_id = HarnessSession::primary_agent_id(&child.id);
        child.purpose = purpose;
        let creation = match purpose {
            SessionPurpose::Conversation
                if params.get("aside").and_then(Value::as_bool) == Some(true) =>
            {
                ForkCreation::Aside
            }
            SessionPurpose::Conversation => ForkCreation::Fork,
            SessionPurpose::PlanReviewAnswer => ForkCreation::PlanViewThread,
        };
        child.name = resolve_fork_name(params, &source.name, &names);
        child.access = capability.resolve_access(child.access);
        child.active_task = None;
        child.context_usage = None;
        child.provider_session_id = None;
        child.provider_checkpoint_id = None;
        child.provider_fork_state = ProviderForkState::Ready;
        child.created_at_ms = crate::provider::retry::now_ms();
        child.updated_at_ms = child.created_at_ms;
        child.lease_owner = None;

        let mut idle_reservation = None;
        let child = store.event_session_fork(
            &source.id,
            &child,
            creation,
            selected_turn.map(|(exchange, turn)| {
                (
                    exchange,
                    turn,
                    capability.conversation_rewind_stops_at_compaction,
                )
            }),
            || {
                let execution = source_execution.context(
                    "the inherited native fork head requires an idle source reservation",
                )?;
                idle_reservation = Some(execution.try_acquire().map_err(|_| {
                    anyhow::anyhow!(
                        "the inherited native fork head requires an idle source reservation"
                    )
                })?);
                Ok(())
            },
            mapped_checkpoint,
        )?;
        let provider_request = match &child.provider_fork_state {
            ProviderForkState::Preparing {
                source_session_id,
                point,
            } => Some(provider_fork_request(
                source_session_id,
                &child,
                point,
                point.checkpoint_id.clone(),
            )?),
            _ => None,
        };
        let elapsed = started.elapsed().as_secs_f64() * 1000.0;
        Ok((
            ForkPreparation {
                child,
                provider_request,
                timing: vec![ProviderTimingRecord {
                    phase: "broker.persist_child".into(),
                    duration_ms: elapsed,
                }],
                total_duration_ms: elapsed,
            },
            idle_reservation,
        ))
    }

    /// Pin a committed finish for the exact turn this controller awaits.
    pub(crate) fn advance_event_fork(
        &mut self,
        source: &str,
        turn: &str,
    ) -> Result<ProviderForkState> {
        anyhow::ensure!(
            matches!(&self.session.provider_fork_state, ProviderForkState::WaitingForTurn {
                source_session_id, turn_id,
            } if source_session_id == source && turn_id == turn),
            "child no longer awaits source turn {turn}",
        );
        let committed = self.store.event_session_advance_fork(
            &self.session.id,
            &self.client_id,
            self.clock.now_ms(),
        )?;
        Ok(committed.provider_fork_state)
    }
    /// Return the provider preparation state that gates child-session provider work.
    pub fn provider_fork_state(&self) -> ProviderForkState {
        self.session.provider_fork_state.clone()
    }

    /// Install a committed event-store cutoff for the exact source turn this child awaits.
    ///
    /// The caller advances the durable row first. The returned native request uses its immutable
    /// checkpoint. An unavailable boundary updates the snapshot and produces no provider work.
    pub(crate) fn install_committed_fork_boundary(
        &mut self,
        source_session: &str,
        turn: &str,
        state: ProviderForkState,
    ) -> Result<Option<ProviderForkRequest>> {
        anyhow::ensure!(
            matches!(
                &self.session.provider_fork_state,
                ProviderForkState::WaitingForTurn { source_session_id, turn_id }
                    if source_session_id == source_session && turn_id == turn
            ),
            "child session no longer awaits source turn {turn}"
        );
        let request = match &state {
            ProviderForkState::Preparing {
                source_session_id,
                point,
            } if source_session_id == source_session => {
                let checkpoint = point
                    .checkpoint_id
                    .clone()
                    .context("settled fork has no checkpoint")?;
                Some(provider_fork_request(
                    source_session,
                    &self.session,
                    point,
                    Some(checkpoint),
                )?)
            }
            ProviderForkState::BoundaryUnavailable {
                source_session_id,
                turn_id,
                ..
            } if source_session_id == source_session && turn_id == turn => None,
            _ => anyhow::bail!("durable fork boundary disagrees with source turn {turn}"),
        };
        self.session.provider_fork_state = state;
        Ok(request)
    }

    /// Reopen a failed provider fork and build its next native attempt.
    ///
    /// The attempt reads the recorded checkpoint when the fork point has one, because the source
    /// conversation may have advanced since the child captured its inherited history. Returns
    /// `None` when the fork is already ready.
    pub fn retry_provider_fork(&mut self) -> Result<Option<ProviderForkRequest>> {
        let (source_session_id, point) = match self.session.provider_fork_state.clone() {
            ProviderForkState::Ready => return Ok(None),
            ProviderForkState::WaitingForTurn { turn_id, .. } => {
                anyhow::bail!("fork is waiting for source turn {turn_id}")
            }
            ProviderForkState::BoundaryUnavailable { message, .. } => {
                anyhow::bail!("{message}")
            }
            ProviderForkState::Preparing { .. } => {
                anyhow::bail!("provider fork preparation is already running")
            }
            ProviderForkState::Failed {
                source_session_id,
                point,
                ..
            } => (source_session_id, point),
        };
        anyhow::ensure!(
            point.checkpoint_id.is_some(),
            "inherited native fork boundary is unavailable for retry"
        );
        let request = provider_fork_request(
            &source_session_id,
            &self.session,
            &point,
            point.checkpoint_id.clone(),
        )?;
        {
            // The durable failed point already retains the authority for this attempt.
            self.session.provider_fork_state = ProviderForkState::Preparing {
                source_session_id,
                point,
            };
            return Ok(Some(request));
        }
    }

    /// Build the checkpoint attempt that follows a live-conversation attempt the provider rejected
    /// because the source started executing.
    ///
    /// Returns `None` when the pending fork point recorded no checkpoint.
    pub fn provider_fork_checkpoint_request(&self) -> Result<Option<ProviderForkRequest>> {
        let ProviderForkState::Preparing {
            source_session_id,
            point,
        } = &self.session.provider_fork_state
        else {
            anyhow::bail!("session does not have a pending provider fork")
        };
        let Some(checkpoint_id) = point.checkpoint_id.clone() else {
            return Ok(None);
        };
        provider_fork_request(source_session_id, &self.session, point, Some(checkpoint_id))
            .map(Some)
    }

    /// Redraw the status after the provider fork state changed outside an exchange.
    ///
    /// A retry that reopens a failed fork and the outcome that ends any attempt change only the
    /// session record, so nothing else refreshes the status document: the row that names the
    /// preparation would never appear for a retry, nor leave after a failed attempt.
    pub fn provider_fork_status_events(&mut self) -> Result<Vec<SessionEvent>> {
        let patch = self.reconcile_timeline()?;
        let mut events = Vec::new();
        if !patch.is_empty() {
            events.push(self.event("document_changed", patch.notification())?);
        }
        if matches!(
            self.session.provider_fork_state,
            ProviderForkState::Preparing { .. }
        ) {
            let inherited = self
                .presentation
                .lock()
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                .refresh_fork_history(&self.store)?;
            if !inherited.is_empty() {
                events.push(self.event("document_changed", inherited.notification())?);
            }
        }
        Ok(events)
    }

    /// Commit provider preparation into the durable child before queued work enters the provider.
    pub fn complete_provider_fork(
        &mut self,
        result: std::result::Result<ProviderForkResult, String>,
    ) -> Result<SessionEvent> {
        let ProviderForkState::Preparing {
            source_session_id,
            point,
        } = self.session.provider_fork_state.clone()
        else {
            anyhow::bail!("session does not have a pending provider fork")
        };
        {
            let timing = result
                .as_ref()
                .ok()
                .map(|result| result.timing.clone())
                .unwrap_or_default();
            let outcome = match &result {
                Ok(result) => Ok(result.provider_session_id.as_str()),
                Err(message) => Err(message.clone()),
            };
            let committed = self.store.event_session_settle_fork(
                &self.session.id,
                &self.client_id,
                &point,
                outcome,
                self.clock.now_ms(),
            )?;
            self.session.provider_session_id = committed.provider_session_id;
            self.session.provider_fork_state = committed.provider_fork_state;
            self.session.updated_at_ms = committed.updated_at_ms;
            return Ok(SessionEvent {
                session_id: self.session.id.clone(),
                event: if result.is_ok() {
                    "session_fork_ready"
                } else {
                    "session_fork_failed"
                }
                .into(),
                payload: json!({ "snapshot": self.snapshot()?, "timing": timing }),
            });
        }
    }
}
