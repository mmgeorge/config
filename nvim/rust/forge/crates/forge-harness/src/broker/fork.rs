use super::{HarnessBroker, resolve_fork_name};
use crate::exchange::rollback::{NativeBoundary, RewindProvider};
use crate::exchange::{Exchange, HistoryDisposition};
use crate::provider::{
    PromptMode, ProviderCapability, ProviderForkRequest, ProviderForkResult, ProviderInput,
    ProviderRequest, ProviderTimingRecord,
};
use crate::session::{
    HarnessSession, ProviderForkPoint, ProviderForkState, SessionPurpose, SessionStore,
};
use crate::timeline::{
    SessionEventKind, SessionEventRecord, TimelineEntry, TimelineProjection, TimelineProjector,
};
use anyhow::{Context, Result};
use forge_protocol::message::SessionEvent;
use serde_json::{Value, json};
use std::collections::HashSet;
use std::path::Path;
use std::time::{Instant, SystemTime, UNIX_EPOCH};
use uuid::Uuid;

/// Selects how much of the source conversation a fork copies.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum ForkBoundary<'a> {
    /// The source provider is idle, so the fork copies its whole conversation.
    Current,
    /// The source provider is executing, so the fork stops at the last finished exchange. A native
    /// fork cannot copy a turn that still runs, and the child must not inherit an exchange that no
    /// runtime will ever settle.
    Settled,
    /// The last visible conversation section to include in the child.
    AfterExchange(&'a str),
}

fn native_fork_boundary(exchanges: &[Exchange], boundary: ForkBoundary<'_>) -> NativeBoundary {
    NativeBoundary::after(exchanges.iter().filter(|exchange| {
        exchange.disposition() == HistoryDisposition::Current
            && (boundary != ForkBoundary::Settled || exchange.is_finished())
    }))
}

/// Resolve the selected visible exchange to its stored execution record and display ordinal.
fn retained_exchange<'a>(exchanges: &'a [Exchange], id: &str) -> Result<(&'a Exchange, u64)> {
    let mut extra = 0;
    for exchange in exchanges {
        let at_end = match exchange.conversation_sections() {
            Some(mut sections) => {
                let at_end = sections
                    .next_back()
                    .is_some_and(|section| section.id() == id);
                extra += u64::try_from(sections.count())?;
                at_end
            }
            None => exchange.id == id,
        };
        if at_end {
            return Ok((exchange, exchange.ordinal + extra));
        }
    }
    anyhow::bail!("The selected exchange is no longer available as a fork boundary")
}

/// Identify the new conversation or the saved review chain that owns the fork.
#[derive(Clone, Copy)]
pub enum ForkTarget {
    Conversation,
    PlanReviewAnswer(Uuid),
}

/// Selects the role of one fork and reports the state of its source.
#[derive(Clone, Copy)]
pub struct ForkOptions<'source> {
    pub target: ForkTarget,
    /// Reports whether the source is executing a turn.
    ///
    /// `prepare_provider_fork` asks while it holds the history writer. A turn that starts later
    /// cannot commit its exchange until the writer is returned, so the answer and the history the
    /// fork copies describe the same moment. An answer taken before the writer was held could
    /// report an idle source whose next queued turn has already written its exchange.
    pub source_is_executing: &'source dyn Fn() -> bool,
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

/// Persist a child session before provider preparation so the client can open its timeline at once.
///
/// Every decision that can reject the fork precedes the first write, so a rejected fork leaves no
/// child session behind.
pub fn prepare_provider_fork(
    data_root: &Path,
    client_id: &str,
    configured_provider: &str,
    capability: &ProviderCapability,
    default_source_session_id: &str,
    params: &Value,
    options: ForkOptions<'_>,
) -> Result<ForkPreparation> {
    let fork_started = Instant::now();
    let persistence_started = Instant::now();
    let mut store = crate::storage::writer::HistoryWriter::lease_for(data_root)?;
    let boundary = if let Some(selected) = params.get("retained_exchange_id") {
        let id = selected
            .as_str()
            .filter(|id| !id.is_empty())
            .context("retained_exchange_id must be a nonempty string")?;
        ForkBoundary::AfterExchange(id)
    } else if (options.source_is_executing)() {
        ForkBoundary::Settled
    } else {
        ForkBoundary::Current
    };
    let source_session_id = params
        .get("session_id")
        .and_then(Value::as_str)
        .unwrap_or(default_source_session_id);
    let mut source = store
        .load_session(source_session_id)?
        .context("source session not found")?;
    anyhow::ensure!(
        source.native_fork || (source.id == default_source_session_id && capability.native_fork),
        "native fork is unavailable for this provider session"
    );
    anyhow::ensure!(
        source.provider == configured_provider,
        "source session uses a different configured provider"
    );
    source.access =
        forge_providers::registry::resolve(&forge_providers::registry::select(&source.provider)?)?
            .capability
            .resolve_access(source.access);

    let now_ms = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as i64;
    let plan_file = crate::plan::PlanFileStore::new(data_root, &source.workspace)?;
    let (history, native_boundary, source_inherits_provider_turn, unfinished_exchange_omitted, retained_ordinal) =
        store.read_snapshot(|| {
            let interaction = store.list_exchange(&source.id)?;
            let session_event_list = store.list_session_event(&source.id)?;
            let retained = match boundary {
                ForkBoundary::AfterExchange(id) => {
                    let (exchange, ordinal) = retained_exchange(&interaction, id)?;
                    let provider = RewindProvider {
                        label: &source.provider_label,
                        capability,
                        native_history: source.provider_session_id.is_some(),
                        newest_session_compaction_ms: RewindProvider::newest_session_compaction(
                            &session_event_list,
                        ),
                    };
                    let checkpoint = provider
                        .fork_checkpoint(&interaction, exchange)
                        .map_err(anyhow::Error::msg)?;
                    Some((exchange.id.clone(), exchange.ordinal, ordinal, checkpoint.to_owned()))
                }
                ForkBoundary::Current | ForkBoundary::Settled => None,
            };
            // An executing source keeps its unfinished exchanges: the native fork stops before them,
            // and no runtime of the child would ever settle their copies.
            let omitted_exchange_id = interaction
                .iter()
                .filter(|exchange| {
                    boundary == ForkBoundary::Settled
                        && exchange.disposition() == HistoryDisposition::Current
                        && !exchange.is_finished()
                })
                .map(|exchange| exchange.id.clone())
                .collect::<HashSet<_>>();
            let native_boundary = match &retained {
                Some((_, _, _, checkpoint)) => NativeBoundary::Checkpoint(checkpoint.clone()),
                None => native_fork_boundary(&interaction, boundary),
            };
            let plan_list = store.list_plan(&source.id)?;
            let agent_run_list = store
                .list_agent_run(&source.id)?
                .into_iter()
                .filter(|agent| !agent.is_primary())
                .collect::<Vec<_>>();
            let mut agent_exchange_list = Vec::new();
            for agent in &agent_run_list {
                agent_exchange_list.extend(store.list_agent_exchange(&agent.id)?);
            }
            let retired = TimelineProjector::retired_exchange_ids(
                interaction.iter().chain(&agent_exchange_list),
            );
            let timeline = TimelineProjector::build(TimelineProjection {
                interaction_list: interaction,
                plan_list: &plan_list,
                lifecycle_list: store.list_plan_lifecycle(&source.id)?,
                execution_list: store.list_plan_execution(&source.id)?,
                deviation_list: store.list_plan_deviation(&source.id)?,
                audit_list: store.list_plan_audit(&source.id)?,
                resolution_list: store.list_plan_resolution(&source.id)?,
                agent_run_list,
                agent_exchange_list,
                session_event_list,
                plan_file: &plan_file,
            })?;
            let mut timeline = TimelineProjector::with_history(
                timeline,
                crate::checks::CheckSupervisor::history_for_store(
                    &store,
                    &crate::storage::state::directory(data_root)
                        .join(&source.id)
                        .join("checks"),
                    &source.id,
                )?,
                &retired,
            )?;
            // The projector nests the events, checks, and agents an exchange owns inside its entry,
            // so removing the entry removes everything that belongs to the unfinished exchange.
            timeline.retain(|entry| {
                !matches!(entry, TimelineEntry::Exchange { id, .. } if omitted_exchange_id.contains(id))
            });
            if let Some((id, execution_ordinal, _, _)) = &retained {
                let cutoff = timeline
                    .iter()
                    .position(|entry| matches!(entry, TimelineEntry::Exchange { id: entry_id, .. } if entry_id == id))
                    .context("The selected exchange is missing from the source timeline")?;
                // Exchange ordinals break ties when display entries share an opening timestamp.
                let mut index = 0;
                timeline.retain(|entry| {
                    let keep = match entry {
                        TimelineEntry::Exchange { exchange, .. } => exchange.ordinal <= *execution_ordinal,
                        _ => index < cutoff,
                    };
                    index += 1;
                    keep
                });
            }
            let timeline = store.with_fork_history(&source.id, timeline, &plan_file)?;
            // A fork child's native conversation holds the turns its own fork copied, and those reach
            // this timeline only as inherited entries, never through the child's exchange list.
            let source_inherits_provider_turn = timeline.iter().any(|entry| {
                matches!(
                    entry,
                    TimelineEntry::Inherited { entry, .. }
                        if matches!(
                            &**entry,
                            TimelineEntry::Exchange { exchange, .. }
                                if exchange.disposition() == HistoryDisposition::Current
                                    && (exchange.native_checkpoint().is_some()
                                        || !exchange.turn.is_empty())
                        )
                )
            });
            let history = timeline
                .into_iter()
                .map(|entry| match entry {
                    TimelineEntry::Inherited { .. } => entry,
                    _ => TimelineEntry::Inherited {
                        captured_at_ms: now_ms,
                        entry: Box::new(entry),
                    },
                })
                .collect::<Vec<_>>();
            Ok((
                history,
                native_boundary,
                source_inherits_provider_turn,
                !omitted_exchange_id.is_empty(),
                retained.map(|(_, _, ordinal, _)| ordinal),
            ))
        })?;

    let recorded_checkpoint_id = match &native_boundary {
        NativeBoundary::Checkpoint(checkpoint) => Some(checkpoint.clone()),
        NativeBoundary::Unrecorded { .. } | NativeBoundary::Empty => None,
    };
    // A settled fork must name an immutable position, because the live conversation is moving.
    let copies_native_history = match (boundary, &native_boundary) {
        (ForkBoundary::AfterExchange(_), NativeBoundary::Checkpoint(_)) => true,
        (ForkBoundary::AfterExchange(_), _) => {
            anyhow::bail!("The selected exchange has no recorded provider checkpoint")
        }
        // A provider writes a conversation when its first turn runs, so a source that neither ran
        // nor inherited a turn has none to copy: the Claude CLI and the Codex app-server both
        // reject that fork. The child opens fresh provider history, which is the same conversation.
        (_, NativeBoundary::Empty) if !source_inherits_provider_turn => false,
        (ForkBoundary::Current, _) => true,
        (ForkBoundary::Settled, NativeBoundary::Checkpoint(_)) => {
            anyhow::ensure!(
                source.provider_session_id.is_some(),
                "cannot fork while the session is running: it holds no provider conversation to copy. Fork again when its turn finishes"
            );
            true
        }
        (ForkBoundary::Settled, NativeBoundary::Unrecorded { .. }) => anyhow::bail!(
            "cannot fork while the session is running: its last finished exchange recorded no provider checkpoint. Fork again when its turn finishes"
        ),
        // A fork that inherited provider turns holds them in its native conversation, and records
        // no checkpoint of its own until its first turn finishes.
        (ForkBoundary::Settled, NativeBoundary::Empty) => anyhow::bail!(
            "cannot fork a forked session during its first turn. Fork again when that turn finishes"
        ),
    };
    let fork_point = if copies_native_history {
        ProviderForkPoint {
            provider_session_id: source.provider_session_id.clone(),
            checkpoint_id: recorded_checkpoint_id,
        }
    } else {
        ProviderForkPoint::default()
    };

    let (purpose, id) = match options.target {
        ForkTarget::Conversation => (SessionPurpose::Conversation, Uuid::new_v4()),
        ForkTarget::PlanReviewAnswer(id) => {
            anyhow::ensure!(
                store.load_session(&id.to_string())?.is_none(),
                "review answer session already exists"
            );
            (SessionPurpose::PlanReviewAnswer, id)
        }
    };
    let target_session_id = id.to_string();
    let existing_name_set = store
        .list_session(Some(&source.workspace))?
        .into_iter()
        .map(|session| session.name)
        .collect::<HashSet<_>>();
    let mut child = source.clone();
    child.purpose = purpose;
    child.aside = match purpose {
        // `aside` opens an aside of the source. Without it the child keeps the source's own
        // marker, so a fork of an aside still reaches the aside's origin.
        SessionPurpose::Conversation
            if params.get("aside").and_then(Value::as_bool) == Some(true) =>
        {
            Some(crate::session::AsideOrigin {
                session_id: source.id.clone(),
                session_name: source.name.clone(),
            })
        }
        SessionPurpose::Conversation => source.aside.clone(),
        SessionPurpose::PlanReviewAnswer => None,
    };
    child.id.clone_from(&target_session_id);
    child.primary_agent_id = HarnessSession::primary_agent_id(&target_session_id);
    child.name = resolve_fork_name(params, &source.name, &existing_name_set);
    child.provider_session_id = None;
    child.provider_checkpoint_id = None;
    if retained_ordinal.is_some() {
        child.context_usage = None;
    }
    child.provider_fork_state = if copies_native_history {
        ProviderForkState::Preparing {
            source_session_id: source.id.clone(),
            point: fork_point.clone(),
        }
    } else {
        // The child opens a fresh provider conversation, which the source's usage does not
        // describe.
        child.context_usage = None;
        ProviderForkState::Ready
    };
    child.approval_mode = source.approval_mode;

    child.active_task = None;
    child.created_at_ms = now_ms;
    child.updated_at_ms = now_ms;
    child.lease_owner = Some(client_id.to_owned());
    // A settled fork reads the checkpoint. An idle source's live conversation is the more exact
    // boundary, and the recorded checkpoint stays in the fork point for a later attempt.
    let provider_request = copies_native_history
        .then(|| {
            provider_fork_request(
                &source.id,
                &child,
                &fork_point,
                match boundary {
                    ForkBoundary::Current => None,
                    ForkBoundary::Settled | ForkBoundary::AfterExchange(_) => {
                        fork_point.checkpoint_id.clone()
                    }
                },
            )
        })
        .transpose()?;
    crate::settings::SettingsStore::open(data_root)?.fork_session(&source.id, &child.id)?;
    store.save_fork_history(
        &child,
        &history,
        &SessionEventRecord {
            id: Uuid::new_v4().to_string(),
            session_id: child.id.clone(),
            owner: crate::timeline::TimelineOwner::session(&child.id),
            created_at_ms: now_ms,
            detail: SessionEventKind::Forked {
                source_session_id: source.id.clone(),
                source_session_name: source.name.clone(),
                unfinished_exchange_omitted,
                retained_ordinal,
            },
        },
    )?;

    let timing = vec![ProviderTimingRecord {
        phase: "broker.persist_child".into(),
        duration_ms: persistence_started.elapsed().as_secs_f64() * 1000.0,
    }];
    Ok(ForkPreparation {
        child,
        provider_request,
        timing,
        total_duration_ms: fork_started.elapsed().as_secs_f64() * 1000.0,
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
            native_fork_boundary(&exchanges, ForkBoundary::Settled)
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

    /// Select the fork route matching the broker's validated history schema.
    pub(crate) fn uses_event_forks(&self) -> bool {
        self.store.uses_event_history()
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
        let exchange = params
            .get("retained_exchange_id")
            .map(|selected| {
                selected
                    .as_str()
                    .filter(|id| !id.is_empty())
                    .context("retained_exchange_id must be a nonempty string")
            })
            .transpose()?;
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
        child.aside = match purpose {
            SessionPurpose::Conversation
                if params.get("aside").and_then(Value::as_bool) == Some(true) =>
            {
                Some(crate::session::AsideOrigin {
                    session_id: source.id.clone(),
                    session_name: source.name.clone(),
                })
            }
            SessionPurpose::Conversation => source.aside.clone(),
            SessionPurpose::PlanReviewAnswer => None,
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
            exchange,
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
            !self.uses_event_forks() || point.checkpoint_id.is_some(),
            "inherited native fork boundary is unavailable for retry"
        );
        let request = provider_fork_request(
            &source_session_id,
            &self.session,
            &point,
            point.checkpoint_id.clone(),
        )?;
        if self.uses_event_forks() {
            // The durable failed point already retains the authority for this attempt.
            self.session.provider_fork_state = ProviderForkState::Preparing {
                source_session_id,
                point,
            };
            return Ok(Some(request));
        }
        let failed = std::mem::replace(
            &mut self.session.provider_fork_state,
            ProviderForkState::Preparing {
                source_session_id,
                point,
            },
        );
        self.session.updated_at_ms = self.clock.now_ms();
        if let Err(error) = self.save_session() {
            self.session.provider_fork_state = failed;
            return Err(error);
        }
        Ok(Some(request))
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
        if patch.is_empty() {
            return Ok(Vec::new());
        }
        Ok(vec![self.event("document_changed", patch.notification())?])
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
        if self.uses_event_forks() {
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
        let (event, timing) = match result {
            Ok(result) => {
                self.session.provider_session_id = Some(result.provider_session_id.into());
                self.session.provider_fork_state = ProviderForkState::Ready;
                ("session_fork_ready", result.timing)
            }
            Err(message) => {
                self.session.provider_fork_state = ProviderForkState::Failed {
                    source_session_id,
                    point,
                    message,
                };
                ("session_fork_failed", Vec::new())
            }
        };
        self.session.updated_at_ms = self.clock.now_ms();
        self.save_session()?;
        Ok(SessionEvent {
            session_id: self.session.id.clone(),
            event: event.into(),
            payload: json!({ "snapshot": self.snapshot()?, "timing": timing }),
        })
    }
}
