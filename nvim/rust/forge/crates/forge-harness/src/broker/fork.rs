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

use crate::protocol::session::ForkSession;
use crate::error::{Context, Result};
use forge_protocol::message::SessionEvent;

use std::time::Instant;
use uuid::Uuid;

/// Identify the conversation or inline discussion that owns the fork.
#[expect(
    clippy::large_enum_variant,
    reason = "The fork hands one reservation directly to ForkCreation without a separate allocation."
)]
pub(crate) enum ForkTarget {
    Conversation,
    /// Start a read-only fork with a reserved source anchor and opening input.
    InlineDiscussion {
        id: Uuid,
        reservation: crate::storage::thread::Reservation,
    },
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
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            recovered_input: Default::default(),
            control_context: None,
            child_agent: None,
        },
        target: crate::provider::ThreadOwner::root(&child.id),
        checkpoint_id,
        attempt_id: Uuid::new_v4().to_string(),
    })
}

impl HarnessBroker {
    pub(super) fn spawn_request(&self) -> Result<ProviderRequest> {
        let mut root = self.provider_request(
            ProviderInput::from_user_text(String::new()),
            self.child_access_mode()?,
        )?;
        if root.model == "default"
            && let Some(model) = &self.session.resolved_model
        {
            root.model = model.clone();
        }
        Ok(root)
    }

    pub(super) fn validate_spawn_access(
        &self,
        spawn: &crate::agent::SpawnAgentRequest,
        selection: &crate::agent::AgentSelection,
    ) -> Result<()> {
        self.agent_provider_factory
            .validate_spawn_access(&self.spawn_request()?, spawn, selection)
    }

    /// Pin the profile and source together before releasing the foreground owner.
    pub(super) fn capture_agent_start(
        &self,
        root: &ProviderRequest,
        spawn: &crate::agent::SpawnAgentRequest,
        assigning_exchange: &str,
    ) -> Result<super::AgentPreparation> {
        use crate::agent::{AgentHistory, ProfileHistory};
        let parent = self.providers.select(&self.session.provider)?;
        let selected = self
            .agent_provider_factory
            .select_spawn(root, parent.clone(), spawn)?;
        let selection = &selected.selection;
        let failure = || {
            format!(
                "capture history for {} on {}",
                selection.profile, selection.provider
            )
        };
        let history = match selected.history {
            ProfileHistory::Fresh => AgentHistory::Fresh,
            ProfileHistory::Fork if selection.provider != parent => self
                .store
                .managed_spawn_history(&self.session.id, assigning_exchange)
                .with_context(failure)?
                .map_or(AgentHistory::Fresh, |record| {
                    AgentHistory::Handoff(Box::new(record))
                }),
            ProfileHistory::Fork if self.capability.native_fork => self
                .settled_agent_fork_point()
                .with_context(failure)?
                .map_or(AgentHistory::Fresh, AgentHistory::Native),
            ProfileHistory::Fork => AgentHistory::Fresh,
        };
        Ok(super::AgentPreparation::Spawn(selected, history))
    }

    /// Capture the immutable provider position a managed child can copy during a parent turn.
    pub(super) fn settled_agent_fork_point(&self) -> Result<Option<crate::agent::AgentForkPoint>> {
        let exchanges = self.store.list_exchange_metadata(&self.session.id)?;
        let settled = exchanges.iter().filter(|exchange| {
            exchange.disposition() == HistoryDisposition::Current && exchange.is_finished()
        });
        let (provider_session_id, checkpoint_id) = match NativeBoundary::after(settled.clone()) {
            NativeBoundary::Checkpoint(checkpoint) => {
                let Some(thread) = &self.session.provider_session_id else {
                    return Ok(None);
                };
                let Some(exchange) = settled
                    .rev()
                    .find(|exchange| exchange.native_checkpoint().is_some())
                else {
                    return Ok(None);
                };
                // A later turn without a boundary invalidates earlier pins in this exchange.
                let Some(turn) = exchange.turn.last() else {
                    return Ok(None);
                };
                let checkpoints = self.store.fork_checkpoints(
                    &self.session.id,
                    exchange,
                    &self.session.provider,
                    &self.capability,
                )?;
                if checkpoints.unavailable(turn).is_some() {
                    return Ok(None);
                }
                (thread.clone(), checkpoint)
            }
            NativeBoundary::Empty => {
                let Some(pin) = self.store.inherited_agent_checkpoint(
                    &self.session.id,
                    self.capability.conversation_rewind_stops_at_compaction,
                )?
                else {
                    return Ok(None);
                };
                pin
            }
            NativeBoundary::Unrecorded { .. } => return Ok(None),
        };
        let agent_id = Uuid::new_v4().to_string();
        let assignment = crate::provider::ThreadOwner::new(
            self.session.id.clone().into(),
            crate::provider::AgentId::new(agent_id.clone())?,
        )?;
        Ok(Some(crate::agent::AgentForkPoint {
            target: self.managed_execution_owner(&assignment),
            agent_id,
            provider_session_id: provider_session_id.try_into()?,
            checkpoint_id,
        }))
    }

    /// Parse the optional exact historical boundary shared by preflight and admission.
    pub(crate) fn selected_fork_turn(params: &ForkSession) -> Result<Option<(&str, &str)>> {
        match (params.exchange_id.as_deref(), params.turn_id.as_deref()) {
            (None, None) => Ok(None),
            (Some(exchange), Some(turn)) => {
                crate::error::ensure!(
                    !exchange.is_empty(),
                    "exchange_id must be a nonempty string"
                );
                crate::error::ensure!(!turn.is_empty(), "turn_id must be a nonempty string");
                Ok(Some((exchange, turn)))
            }
            _ => crate::error::bail!("historical fork requires both exchange_id and turn_id"),
        }
    }

    /// Admit a fork from committed source metadata and indexed boundaries.
    ///
    /// A fork of an unused native copy requires the caller's idle reservation.
    pub(crate) fn prepare_event_fork(
        store: &mut crate::storage::SqliteStore,
        configured_provider: &str,
        capability: &ProviderCapability,
        default_source: &str,
        params: &ForkSession,
        target: ForkTarget,
        source_execution: Option<&crate::command::ExecutionAdmission>,
    ) -> Result<(ForkPreparation, Option<crate::command::ExecutionPermit>)> {
        let started = Instant::now();
        let source_id = params.session_id.as_deref().unwrap_or(default_source);
        let source = store
            .load_session(source_id)?
            .context("source session not found")?;
        let native_fork =
            source.native_fork || (source.id == default_source && capability.native_fork);
        crate::error::ensure!(
            native_fork || matches!(&target, ForkTarget::InlineDiscussion { .. }),
            "native fork is unavailable for this provider session"
        );
        crate::error::ensure!(
            source.provider == configured_provider,
            "source session uses a different configured provider"
        );
        let selected_turn = Self::selected_fork_turn(params)?;
        let (purpose, target_id, creation) = match target {
            ForkTarget::Conversation => (
                SessionPurpose::Conversation,
                Uuid::new_v4(),
                if params.aside {
                    ForkCreation::Aside {
                        stops_at_compaction: capability.conversation_rewind_stops_at_compaction,
                    }
                } else {
                    ForkCreation::Fork {
                        stops_at_compaction: capability.conversation_rewind_stops_at_compaction,
                    }
                },
            ),
            ForkTarget::InlineDiscussion { id, reservation } => (
                SessionPurpose::InlineDiscussion,
                id,
                ForkCreation::InlineDiscussion {
                    reservation,
                    native_fork,
                    stops_at_compaction: capability.conversation_rewind_stops_at_compaction,
                },
            ),
        };
        let names = store.event_fork_names(&source.workspace)?;
        let mut child = source.clone();
        child.id = target_id.to_string();
        child.primary_agent_id = forge_thread_identity::primary_agent_id(&child.id);
        child.purpose = purpose;
        child.name = resolve_fork_name(params.name.as_deref(), &source.name, &names);
        if purpose == SessionPurpose::InlineDiscussion {
            child.access.write_access = crate::session::WriteScope::Off;
            child.access.writable_directory.clear();
            capability
                .validate_access(&child.access)
                .context("provider cannot enforce read-only discussion access")?;
        }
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
                // The source has completed no turn of its own, so its inherited history has no
                // checkpoint and only its idle live conversation can be copied.
                let busy = || {
                    crate::error::HarnessError::Rejected(format!(
                        "cannot fork until this chat completes its first turn; wait for it to finish"
                    ))
                };
                let execution = source_execution.ok_or_else(busy)?;
                idle_reservation = Some(execution.try_acquire().map_err(|_| busy())?);
                Ok(())
            },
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
        crate::error::ensure!(
            matches!(&self.session.provider_fork_state, ProviderForkState::WaitingForTurn {
                source_session_id, turn_id: selected_turn,
            } if source_session_id == source && selected_turn == turn),
            "child no longer awaits source turn {turn}",
        );
        let committed = self.store.event_session_advance_fork(
            &self.session.id,
            &self.client_id,
            self.clock.now_ms(),
            self.capability.conversation_rewind_stops_at_compaction,
        )?;
        Ok(committed.provider_fork_state)
    }
    /// Return the provider preparation state that gates child-session provider work.
    pub fn provider_fork_state(&self) -> ProviderForkState {
        self.session.provider_fork_state.clone()
    }

    /// Install the committed native boundary for the exact source turn this child awaits.
    ///
    /// The caller advances the durable row first. The returned native request uses its immutable
    /// checkpoint. An unavailable boundary updates the snapshot and produces no provider work.
    pub(crate) fn install_committed_fork_boundary(
        &mut self,
        source_session: &str,
        turn: &str,
        state: ProviderForkState,
    ) -> Result<Option<ProviderForkRequest>> {
        crate::error::ensure!(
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
            _ => crate::error::bail!("durable fork boundary disagrees with source turn {turn}"),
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
                crate::error::bail!("fork is waiting for source turn {turn_id}")
            }
            ProviderForkState::BoundaryUnavailable { message, .. } => {
                crate::error::bail!("{message}")
            }
            ProviderForkState::Preparing { .. } => {
                crate::error::bail!("provider fork preparation is already running")
            }
            ProviderForkState::Failed {
                source_session_id,
                point,
                ..
            } => (source_session_id, point),
        };
        crate::error::ensure!(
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
            Ok(Some(request))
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
            crate::error::bail!("session does not have a pending provider fork")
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
            events.push(self.event(
                forge_protocol::contract::SessionEventName::DocumentChanged,
                patch.notification(),
            )?);
        }
        if matches!(
            self.session.provider_fork_state,
            ProviderForkState::Preparing { .. }
        ) {
            let inherited = self
                .presentation
                .lock()
                .map_err(|_| crate::error::HarnessError::Rejected(format!("session presentation lock poisoned")))?
                .refresh_fork_history(&self.store)?;
            if !inherited.is_empty() {
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::DocumentChanged,
                    inherited.notification(),
                )?);
            }
        }
        Ok(events)
    }

    /// Commit provider preparation into the durable child before queued work enters the provider.
    pub fn complete_provider_fork(
        &mut self,
        result: std::result::Result<ProviderForkResult, String>,
    ) -> Result<SessionEvent> {
        let ProviderForkState::Preparing { point, .. } = self.session.provider_fork_state.clone()
        else {
            crate::error::bail!("session does not have a pending provider fork")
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
            #[derive(serde::Serialize)]
            struct ForkSettlement {
                snapshot: super::BrokerSnapshot,
                timing: Vec<ProviderTimingRecord>,
            }
            Ok(SessionEvent::new(
                self.session.id.clone(),
                if result.is_ok() {
                    forge_protocol::contract::SessionEventName::SessionForkReady
                } else {
                    forge_protocol::contract::SessionEventName::SessionForkFailed
                },
                ForkSettlement {
                    snapshot: self.snapshot()?,
                    timing,
                },
            )?)
        }
    }
}
