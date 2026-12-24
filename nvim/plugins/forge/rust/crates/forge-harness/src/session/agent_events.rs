//! Route provider child events to the delegating exchange and transcript.
use super::{Session, SessionTimeline, SessionUpdate};
use crate::error::{Context, Result, ensure};
use crate::history::SettledChild;
use crate::session::Exchange;
use crate::session::agents::{Agent, AgentAvailability, AgentDestination, AgentKey, AgentState, ChildHistoryKey};
use crate::session::provider::{HarnessEvent, InvocationScope, ThreadScope};
use forge_exchange::agent::{ChildSummary, aggregate_child_summaries};
use forge_provider_api::{BindingId, ProviderEvent, ThreadId};
use std::collections::{HashMap, HashSet};
use std::sync::{Arc, MutexGuard};

/// Route child events within the original provider binding, including after a restart.
#[derive(Default)]
pub(super) struct ChildRoutes {
    origins: HashMap<AgentKey, i64>,
    threads: HashMap<BindingId, HashMap<ThreadId, ChildHistoryKey>>,
    private_items: HashSet<(
        BindingId,
        ThreadId,
        forge_provider_api::TurnId,
        forge_provider_api::ItemId,
    )>,
    retired: HashSet<BindingId>,
}

impl ChildRoutes {
    /// Select the children to save with the parent exchange.
    pub(super) fn settled_children(
        &self,
        children: Vec<(Arc<Agent>, ChildSummary)>,
    ) -> Result<Vec<SettledChild>> {
        let mut settled = Vec::new();
        for (agent, summary) in children {
            let key = agent.key();
            if self.retired.contains(key.binding_id()) {
                continue;
            }
            let parent_key = agent
                .parent_agent_id()
                .map(|id| AgentKey::new(key.binding_id().clone(), id.clone()))
                .filter(|candidate| self.origins.contains_key(candidate))
                .map(|candidate| candidate.history_key().0);
            let origin_turn_id = match self.origins.get(key).copied() {
                Some(origin) => origin,
                None => forge_history::identity::row_id(agent.parent_scope().turn_id.as_str())?,
            };
            settled.push(SettledChild {
                agent,
                summary,
                parent_key,
                origin_turn_id,
            });
        }
        // Persist parent agents before nested children and keep deterministic order.
        settled.sort_by(|left, right| {
            (left.parent_key.is_some(), left.summary.started, &left.summary.key)
                .cmp(&(right.parent_key.is_some(), right.summary.started, &right.summary.key))
        });
        Ok(settled)
    }

    /// Resolve a child key using only the originally associated thread.
    fn child_key(&self, binding: &BindingId, thread: &ThreadId) -> Option<&ChildHistoryKey> {
        self.threads.get(binding)?.get(thread)
    }

    /// Exclude the entire raw reasoning stream before any client-visible snapshot is assembled.
    fn private_item(&mut self, binding: &BindingId, event: &ProviderEvent) -> bool {
        use forge_provider_api::{ItemEvent, ItemStart, ReasoningKind};
        let ProviderEvent::Item {
            thread_id,
            turn_id,
            item_id,
            event,
            ..
        } = event
        else {
            return false;
        };
        let key = (
            binding.clone(),
            thread_id.clone(),
            turn_id.clone(),
            item_id.clone(),
        );
        if matches!(event, ItemEvent::Started(ItemStart::Reasoning(start)) if start.kind == ReasoningKind::Full)
        {
            self.private_items.insert(key);
            return true;
        }
        self.private_items.contains(&key)
    }
}

impl Session {
    /// List destinations for the active bindings directly from their child records.
    pub(super) fn child_destinations(&self) -> Result<Vec<AgentDestination>> {
        let origins = &self.child_routes.origins;
        if origins.is_empty() {
            return Ok(Vec::new());
        }
        let timeline = SessionTimeline::lock(&self.observer.timeline)?;
        Ok(timeline.agent_records().values()
            .filter(|agent| origins.contains_key(agent.key()))
            .map(|agent| agent.destination())
            .collect())
    }

    /// Update parent totals from the same child records that settlement will save.
    pub(super) fn prepare_child_settlement(
        &self,
        parent: &mut Exchange,
    ) -> Result<Vec<SettledChild>> {
        let children = self.child_summaries(&parent.id)?;
        self.apply_exchange_totals(parent, &children)?;
        self.child_routes.settled_children(children)
    }

    /// Snapshot the exchange's children before measuring their work outside the timeline lock.
    pub(super) fn child_summaries(
        &self,
        exchange: &str,
    ) -> Result<Vec<(Arc<Agent>, ChildSummary)>> {
        let children: Vec<_> = SessionTimeline::lock(&self.observer.timeline)?
            .agent_records()
            .values()
            .filter(|agent| agent.parent_scope().exchange_id.as_str() == exchange)
            .cloned()
            .collect();
        Ok(children
            .into_iter()
            .map(|agent| {
                let summary = agent.summary();
                (agent, summary)
            })
            .collect())
    }

    /// Record child activity and question outcomes on the settling exchange.
    pub(super) fn apply_exchange_totals(
        &self,
        parent: &mut Exchange,
        children: &[(Arc<Agent>, ChildSummary)],
    ) -> Result<()> {
        let runtime = self.observer.session_cache.runtime()?;
        parent.metrics.question_counts =
            Some(self.observer.questions.decision_counts(parent, runtime.active_plan()));
        if children.is_empty() {
            return Ok(());
        }
        // Retired binding activity still counts toward its parent's totals.
        let (totals, _, closed, incomplete) =
            aggregate_child_summaries(children.iter().map(|(_, summary)| summary));
        parent.metrics.agent_totals = Some(Box::new(totals));
        parent.metrics.agent_closed_count = Some(closed);
        parent.metrics.agent_incomplete_count = Some(incomplete);
        parent.metrics.agent_revision = parent.metrics.agent_revision.saturating_add(1);
        parent.metrics.agent_has_plan_edits =
            children.iter().any(|(_, summary)| summary.has_plan_edits);
        Ok(())
    }

    /// Freeze live child clocks when the foreground exchange ends.
    pub(super) fn retire_foreground_children(
        &mut self,
        exchange: &str,
    ) -> Result<Vec<super::SessionEvent>> {
        let keys = SessionTimeline::lock(&self.observer.timeline)?
            .agent_records()
            .values()
            .filter(|record| {
                record.parent_scope().exchange_id.as_str() == exchange
                    && record.availability()
                        == AgentAvailability::Available
                    && (!matches!(
                        record.state(),
                        AgentState::Finished(_)
                    ) || record.exchanges().iter().any(|turn| !turn.is_finished()))
            })
            .map(|record| record.key().clone())
            .collect::<Vec<_>>();
        let mut events = Vec::new();
        for key in keys {
            let updates = self.retire_child(&key)?;
            events.extend(self.observation_events(updates)?);
        }
        Ok(events)
    }

    /// Apply one child event without mutating the foreground turn or task.
    pub(super) fn apply_child_event(
        &mut self,
        event: &HarnessEvent,
    ) -> Result<Vec<SessionUpdate>> {
        ensure!(
            event.scope().thread().session_id().as_str() == self.info.id,
            "provider event crosses original session ownership"
        );
        let now_ms = event.event_time_ms(self.clock.now_ms());
        match event {
            HarnessEvent::Native {
                source,
                scope,
                event: provider_event,
            } => {
                if self.child_routes.retired.contains(&source.binding_id)
                    || self
                        .child_routes
                        .private_item(&source.binding_id, provider_event)
                {
                    return Ok(Vec::new());
                }
                if let ProviderEvent::Provider { event: connection_event } = provider_event.as_ref() {
                    let mut updates = if matches!(
                        connection_event,
                        forge_provider_api::ProviderConnectionEvent::Unavailable(_)
                    ) {
                        self.retire_child_binding(&source.binding_id)?
                    } else {
                        Vec::new()
                    };
                    if let Some(update) = SessionUpdate::from_observation(event) {
                        updates.push(update);
                    }
                    return Ok(updates);
                }
                self.apply_native_child(source, scope, provider_event, now_ms)
            }
            HarnessEvent::Host { scope, event: host_event } => {
                let Some(update) = SessionUpdate::from_observation(event) else {
                    return Ok(Vec::new());
                };
                let Some(invocation) = scope.invocation() else {
                    return Ok(vec![update]);
                };
                let child = self.provider_runtime.provider.child_scope(invocation)?;
                ensure!(
                    child.turn() == invocation,
                    "native host event changed invocation"
                );
                let Some(history) = self
                    .child_routes
                    .child_key(child.binding_id(), scope.thread_id())
                    .cloned()
                else {
                    return Ok(vec![update]);
                };
                let timeline = self.observer.timeline.clone();
                let mut timeline = SessionTimeline::lock(&timeline)?;
                let Some(record) = timeline.agent_records_mut().get_mut(&history) else {
                    return Ok(vec![update]);
                };
                if !Arc::make_mut(record).record_approval(scope, host_event, now_ms)? {
                    return Ok(vec![update]);
                }
                let mut updates = self.publish_child_content(timeline, &history, None)?;
                updates.insert(0, update);
                Ok(updates)
            }
        }
    }

    /// Record a native child's host file edit in memory for display.
    pub(super) fn apply_child_file_change(
        &mut self,
        binding: &BindingId,
        scope: &InvocationScope,
        change: &crate::session::tools::lsp::HostFileChange,
    ) -> Result<Vec<SessionUpdate>> {
        ensure!(
            scope == &change.scope && scope.thread().session_id().as_str() == self.info.id,
            "native child file change belongs to another session"
        );
        let history = self
            .child_routes
            .child_key(binding, scope.thread_id())
            .cloned()
            .context("native file change has no registered child")?;
        let timeline = self.observer.timeline.clone();
        let mut timeline = SessionTimeline::lock(&timeline)?;
        let record = timeline
            .agent_records_mut()
            .get_mut(&history)
            .context("native file change has no registered child")?;
        Arc::make_mut(record).record_file_change(change)?;
        let updates = self.publish_child_content(timeline, &history, None)?;
        self.observe_host_edit(change);
        change.recorded()?;
        Ok(updates)
    }

    fn apply_native_child(
        &mut self,
        source: &crate::session::provider::NativeEventSource,
        scope: &crate::session::provider::EventScope,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> Result<Vec<SessionUpdate>> {
        let timeline = self.observer.timeline.clone();
        let mut timeline = SessionTimeline::lock(&timeline)?;
        let history = match event {
            ProviderEvent::Agent {
                event: forge_provider_api::agent::AgentEvent::Interaction(_),
                ..
            } => return Ok(Vec::new()),
            ProviderEvent::Agent { agent_id, event: lifecycle } => {
                let key = AgentKey::new(source.binding_id.clone(), agent_id.clone());
                let history = key.history_key();
                if let Some(thread) = agent_event_thread_id(lifecycle) {
                    self.require_child_thread(&source.binding_id, thread, &history)?;
                }
                if !timeline.agent_records().contains_key(&history) {
                    return self.register_child(
                        timeline, key, history, source, scope, event, now_ms,
                    );
                }
                history
            }
            ProviderEvent::Thread { thread_id, .. }
            | ProviderEvent::Turn { thread_id, .. }
            | ProviderEvent::Item { thread_id, .. } => {
                let Some(history) = self.child_routes.child_key(&source.binding_id, thread_id).cloned()
                else {
                    return Ok(Vec::new());
                };
                history
            }
            ProviderEvent::Provider { .. } => unreachable!("provider events handled by caller"),
        };
        let Some(record) = timeline.agent_records().get(&history) else {
            return Ok(Vec::new());
        };
        if !has_live_parent(&timeline, record.parent_scope()) {
            return Ok(Vec::new());
        }
        let previous = matches!(event, ProviderEvent::Agent { .. })
            .then(|| AgentDisplay::of(record));
        let record = Arc::make_mut(timeline.agent_records_mut()
            .get_mut(&history).expect("registered child"));
        let change = match record.update(source, scope, event, now_ms) {
            Ok(Some(change)) => change,
            Ok(None) => return Ok(Vec::new()),
            Err(_) => return Ok(child_mismatch_diagnostic(scope, record.key().agent_id())),
        };
        if let Some(previous) = previous {
            self.publish_child_metadata(timeline, &history, Some(previous), Some(change))
        } else {
            self.publish_child_content(timeline, &history, Some(&change))
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn register_child(
        &mut self,
        mut timeline: MutexGuard<'_, SessionTimeline>,
        key: AgentKey,
        history: ChildHistoryKey,
        source: &crate::session::provider::NativeEventSource,
        scope: &crate::session::provider::EventScope,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> Result<Vec<SessionUpdate>> {
        let ProviderEvent::Agent {
            event: agent_event, ..
        } = event
        else {
            return Ok(Vec::new());
        };
        let parent = scope
            .invocation()
            .context("native agent requires a parent turn")?;
        if !has_live_parent(&timeline, parent) {
            return Ok(Vec::new());
        }
        let mut agent = Agent::registered(key, parent.clone(), agent_event, now_ms)?;
        let change = match agent.update(source, scope, event, now_ms) {
            Ok(Some(change)) => change,
            Ok(None) => return Ok(Vec::new()),
            Err(_) => return Ok(child_mismatch_diagnostic(scope, agent.key().agent_id())),
        };
        timeline
            .agent_records_mut()
            .insert(history.clone(), Arc::new(agent));
        let result = self.publish_child_metadata(timeline, &history, None, Some(change));
        if result.is_err() {
            SessionTimeline::lock(&self.observer.timeline)?
                .agent_records_mut()
                .remove(&history);
        }
        result
    }

    fn retire_child_binding(
        &mut self,
        binding: &BindingId,
    ) -> Result<Vec<SessionUpdate>> {
        let keys = SessionTimeline::lock(&self.observer.timeline)?
            .agent_records()
            .values()
            .filter(|record| record.key().binding_id() == binding)
            .map(|record| record.key().clone())
            .collect::<Vec<_>>();
        let mut updates = Vec::new();
        for key in keys {
            updates.extend(self.retire_child(&key)?);
        }
        self.child_routes.retired.insert(binding.clone());
        self.child_routes.threads.remove(binding);
        self.child_routes
            .origins
            .retain(|key, _| key.binding_id() != binding);
        self.child_routes
            .private_items
            .retain(|(generation, _, _, _)| generation != binding);
        Ok(updates)
    }

    fn retire_child(&mut self, key: &AgentKey) -> Result<Vec<SessionUpdate>> {
        let timeline = self.observer.timeline.clone();
        let mut timeline = SessionTimeline::lock(&timeline)?;
        let history = key.history_key();
        let Some(record) = timeline.agent_records_mut().get_mut(&history) else {
            return Ok(Vec::new());
        };
        let previous = AgentDisplay::of(record);
        Arc::make_mut(record).retire();
        self.publish_child_metadata(timeline, &history, Some(previous), None)
    }

    fn require_child_thread(
        &self,
        binding: &BindingId,
        thread: &ThreadId,
        history: &ChildHistoryKey,
    ) -> Result<()> {
        ensure!(
            self.child_routes.child_key(binding, thread)
                .is_none_or(|child| child == history),
            "native child thread is already bound"
        );
        Ok(())
    }

    /// Apply a child event received while the session is idle.
    pub(super) fn apply_idle_child_event(
        &mut self,
        event: &HarnessEvent,
    ) -> Result<Vec<super::SessionEvent>> {
        let updates = self.apply_child_event(event)?;
        self.observation_events(updates)
    }

    /// Publish an in-place child change after updating its routing and summary facts.
    fn publish_child_metadata(
        &mut self,
        timeline: MutexGuard<'_, SessionTimeline>,
        history: &ChildHistoryKey,
        previous: Option<AgentDisplay>,
        change: Option<crate::session::ExchangeChange>,
    ) -> Result<Vec<SessionUpdate>> {
        let agent = timeline
            .agent_records()
            .get(history)
            .context("native child record missing")?;
        let key = agent.key();
        if let Some(thread) = agent.thread_id() {
            self.require_child_thread(key.binding_id(), thread, history)?;
        }
        let parent = agent
            .parent_agent_id()
            .map(|id| AgentKey::new(key.binding_id().clone(), id.clone()));
        let origin = match parent
            .as_ref()
            .and_then(|parent| self.child_routes.origins.get(parent))
        {
            Some(origin) => *origin,
            None => forge_history::identity::row_id(agent.parent_scope().turn_id.as_str())?,
        };
        self.child_routes.origins.insert(key.clone(), origin);

        let changed = previous.as_ref().is_none_or(|previous| {
            previous.state != agent.state()
                || previous.availability != agent.availability()
                || previous.label != agent.label()
        });
        let thread_unchanged = previous
            .as_ref()
            .is_some_and(|previous| previous.thread_id.as_ref() == agent.thread_id());
        if !thread_unchanged && let Some(thread) = agent.thread_id() {
            self.child_routes.threads
                .entry(key.binding_id().clone())
                .or_default()
                .insert(thread.clone(), history.clone());
        }
        let change = change.as_ref().filter(|_| !changed && thread_unchanged);
        let mut updates = self.publish_child_content(timeline, history, change)?;
        if changed {
            let snapshot = self.observer.agent_snapshot(self)?;
            updates.insert(0, SessionUpdate::Agent { snapshot });
        }
        Ok(updates)
    }

    fn publish_child_content(
        &mut self,
        mut timeline: MutexGuard<'_, SessionTimeline>,
        history: &ChildHistoryKey,
        change: Option<&crate::session::ExchangeChange>,
    ) -> Result<Vec<SessionUpdate>> {
        let update = timeline.publish_child(history, change)?;
        if let Some(change @ crate::session::ExchangeChange::Tool(
            crate::session::ToolEdit::Lifecycle(edit),
        )) = change {
            let agent = Arc::clone(&timeline.agent_records()[history]);
            drop(timeline);
            if let Some(exchange) = agent.exchange_for_turn(&edit.call.turn) {
                self.observe_edit(exchange, change);
            }
        }
        Ok(update.into_iter().map(SessionUpdate::DocumentChanged).collect())
    }
}

fn has_live_parent(timeline: &SessionTimeline, parent: &InvocationScope) -> bool {
    timeline
        .exchange(parent.exchange_id.as_str())
        .is_some_and(|exchange| !exchange.is_finished())
}

struct AgentDisplay {
    thread_id: Option<ThreadId>,
    state: AgentState,
    availability: AgentAvailability,
    label: String,
}

impl AgentDisplay {
    fn of(agent: &Agent) -> Self {
        Self {
            thread_id: agent.thread_id().cloned(),
            state: agent.state(),
            availability: agent.availability(),
            label: agent.label().to_owned(),
        }
    }
}

fn agent_event_thread_id(event: &forge_provider_api::agent::AgentEvent) -> Option<&ThreadId> {
    use forge_provider_api::agent::{AgentEvent, AgentLifecycleEvent};
    match event {
        AgentEvent::ThreadResolved { thread_id } => Some(thread_id),
        AgentEvent::Interaction(_) => None,
        AgentEvent::Lifecycle { event } => match event {
            AgentLifecycleEvent::Started { agent, .. }
            | AgentLifecycleEvent::Updated { agent, .. }
            | AgentLifecycleEvent::Finished { agent, .. } => agent.thread_id.as_ref(),
        },
    }
}

fn child_mismatch_diagnostic(
    scope: &crate::session::provider::EventScope,
    agent_id: &forge_provider_api::agent::AgentId,
) -> Vec<SessionUpdate> {
    vec![SessionUpdate::Diagnostic {
        diagnostic: super::updates::DiagnosticView {
            kind: forge_provider_api::ProviderErrorKind::Protocol,
            severity: super::updates::DiagnosticSeverity::Warning,
            message: forge_provider_api::SanitizedMessage::new(
                "A child event did not match its registered turn. Its timeline may be incomplete.",
            )
            .expect("child diagnostic is nonempty"),
            scope: scope.clone(),
            native_scope: forge_provider_api::WarningScope::Agent {
                agent_id: agent_id.clone(),
            },
        },
    }]
}

/// A lifecycle event can name a child even when the provider sends it on the root thread.
pub(super) fn is_lifecycle(event: &HarnessEvent) -> bool {
    matches!(event, HarnessEvent::Native { event, .. } if matches!(event.as_ref(),
        ProviderEvent::Agent {
            event: forge_provider_api::agent::AgentEvent::ThreadResolved { .. }
                | forge_provider_api::agent::AgentEvent::Lifecycle { .. },
            ..
        }
    ))
}
