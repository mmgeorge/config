//! Attach observations to the delegating exchange without acquiring child execution authority.
use super::{AppliedProviderEvent, SessionState, SessionUpdate};
use crate::error::{Context, Result, ensure};
use crate::session::agents::{ObservedAgent, ObservedAgentKey};
use crate::session::provider::{HarnessEvent, InvocationScope, ScopeOwner};
use forge_provider_api::{BindingId, ProviderEvent, ThreadId, TurnEvent};
use std::collections::{HashMap, HashSet};

/// Keep the native generation in every lookup, including late observations after a restart.
#[derive(Default)]
pub(super) struct ObservedChildren {
    summaries:
        HashMap<String, HashMap<ObservedAgentKey, crate::session::agents::summary::ChildSummary>>,
    origins: HashMap<ObservedAgentKey, i64>,
    records: HashMap<ObservedAgentKey, ObservedAgent>,
    threads: HashMap<(BindingId, ThreadId), ObservedAgentKey>,
    private_items: HashSet<(
        BindingId,
        ThreadId,
        forge_provider_api::TurnId,
        forge_provider_api::ItemId,
    )>,
    retired: HashSet<BindingId>,
}

impl ObservedChildren {
    /// Collect all in-memory observed children belonging to `exchange_id` for batched settlement.
    pub(super) fn settled_children(
        &self,
        exchange_id: &str,
    ) -> Result<Vec<crate::history::SettledObservedChild<'_>>> {
        let mut items = Vec::new();
        for (key, agent) in &self.records {
            if agent.parent_scope().exchange_id.as_str() != exchange_id {
                continue;
            }
            let summary = self
                .summaries
                .get(exchange_id)
                .and_then(|rows| rows.get(key))
                .cloned()
                .unwrap_or_else(|| crate::session::agents::summary::ChildSummary::observed(agent));
            let parent_key = agent
                .parent_agent_id()
                .map(|id| ObservedAgentKey::new(key.binding_id().clone(), id.clone()))
                .filter(|candidate| self.records.contains_key(candidate))
                .map(|candidate| candidate.history_key().to_owned());
            let origin_turn_id = match self.origins.get(key).copied() {
                Some(origin) => origin,
                None => forge_history::identity::row_id(agent.parent_scope().turn_id.as_str())?,
            };
            items.push(crate::history::SettledObservedChild {
                agent,
                summary,
                parent_key,
                origin_turn_id,
            });
        }
        // Persist parent agents before nested children and keep deterministic order.
        items.sort_by(|left, right| {
            let left_nested = left.parent_key.is_some();
            let right_nested = right.parent_key.is_some();
            left_nested
                .cmp(&right_nested)
                .then_with(|| left.summary.started.cmp(&right.summary.started))
                .then_with(|| left.summary.key.cmp(&right.summary.key))
        });
        Ok(items)
    }

    pub(super) fn apply_totals(&self, parent: &mut crate::session::Exchange) {
        let Some(rows) = self.summaries.get(&parent.id) else {
            return;
        };
        let children = rows.values().cloned().collect::<Vec<_>>();
        let (totals, _, closed, incomplete) = crate::session::agents::summary::aggregate(&children);
        parent.metrics.agent_totals = Some(Box::new(totals));
        parent.metrics.agent_closed_count = Some(closed);
        parent.metrics.agent_incomplete_count = Some(incomplete);
        parent.metrics.agent_revision = parent.metrics.agent_revision.saturating_add(1);
        parent.metrics.agent_has_plan_edits = rows.values().any(|summary| summary.has_plan_edits);
    }

    pub(super) fn timelines(&self) -> Vec<super::ObservedTimeline> {
        self.records
            .values()
            .map(super::ObservedTimeline::from)
            .collect()
    }

    /// Resolve a child key using only the originally associated thread.
    fn child_key(&self, binding: &BindingId, thread: &ThreadId) -> Option<ObservedAgentKey> {
        self.threads
            .get(&(binding.clone(), thread.clone()))
            .cloned()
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

impl SessionState {
    /// Foreground observation ends with its owner. This neither releases a
    /// provider lease nor claims that an unobserved writer stopped.
    pub(super) fn retire_foreground_observations(
        &mut self,
        exchange: &str,
    ) -> Result<Vec<super::SessionEvent>> {
        // A terminal lifecycle summary can precede the last child turn event.
        // Freeze any partial turn too, preserving the reported outcome.
        let unfinished = self
            .observed_children
            .records
            .iter()
            .filter(|(_, agent)| {
                agent.parent_scope().exchange_id.as_str() == exchange
                    && agent.availability()
                        == crate::session::agents::ObservedAgentAvailability::Available
                    && (!matches!(
                        agent.state(),
                        crate::session::agents::ObservedAgentState::Finished(_)
                    ) || agent.exchanges().iter().any(|turn| !turn.is_finished()))
            })
            .map(|(key, _)| key.clone())
            .collect::<Vec<_>>();
        let mut events = Vec::new();
        for key in unfinished {
            let Some(agent) = self.observed_children.records.get_mut(&key) else {
                continue;
            };
            let previous = Some(ObservedSnapshot::of(agent));
            agent.retire();
            let effect = self.publish_observed_child(&key, previous, true, None, None, None)?;
            events.extend(self.observation_events(effect)?);
        }
        Ok(events)
    }

    /// Route child observations independently of root turn and task state.
    pub(super) fn apply_observed_child(
        &mut self,
        observation: &HarnessEvent,
    ) -> Result<AppliedProviderEvent> {
        crate::error::ensure!(
            observation.scope().owner().session_id().as_str() == self.session.id,
            "provider event crosses original session ownership"
        );
        let now_ms = observation.observed_at_ms(self.clock.now_ms());
        match observation {
            HarnessEvent::Native {
                source,
                scope,
                event,
            } => {
                if self.observed_children.retired.contains(&source.binding_id)
                    || self
                        .observed_children
                        .private_item(&source.binding_id, event)
                {
                    return Ok(AppliedProviderEvent::None);
                }
                let (key, previous) = match event.as_ref() {
                    ProviderEvent::Provider { event } => {
                        let mut effects = Vec::new();
                        if matches!(
                            event,
                            forge_provider_api::ProviderConnectionEvent::Unavailable(_)
                        ) {
                            let keys = self
                                .observed_children
                                .records
                                .keys()
                                .filter(|key| key.binding_id() == &source.binding_id)
                                .cloned()
                                .collect::<Vec<_>>();
                            for key in keys {
                                let Some(record) = self.observed_children.records.get_mut(&key)
                                else {
                                    continue;
                                };
                                let previous = Some(ObservedSnapshot::of(record));
                                record.retire();
                                effects.push(self.publish_observed_child(
                                    &key, previous, true, None, None, None,
                                )?);
                            }
                            self.observed_children
                                .retired
                                .insert(source.binding_id.clone());
                            self.observed_children
                                .threads
                                .retain(|(binding, _), _| binding != &source.binding_id);
                            self.observed_children
                                .records
                                .retain(|key, _| key.binding_id() != &source.binding_id);
                            self.observed_children
                                .private_items
                                .retain(|(binding, _, _, _)| binding != &source.binding_id);
                        }
                        if let Some(update) = SessionUpdate::from_observation(observation) {
                            effects.push(AppliedProviderEvent::Update(update));
                        }
                        return Ok(AppliedProviderEvent::Effects(effects));
                    }
                    ProviderEvent::Agent {
                        event: forge_provider_api::agent::AgentEvent::Interaction(_),
                        ..
                    } => return Ok(AppliedProviderEvent::None),
                    ProviderEvent::Agent {
                        agent_id,
                        event: agent_event,
                    } => {
                        let key =
                            ObservedAgentKey::new(source.binding_id.clone(), agent_id.clone());
                        if let Some(thread) = agent_event_thread_id(agent_event) {
                            ensure!(
                                self.observed_children
                                    .threads
                                    .get(&(source.binding_id.clone(), thread.clone()))
                                    .is_none_or(|owner| owner == &key),
                                "native child thread is already bound"
                            );
                        }
                        if let Some(record) = self.observed_children.records.get(&key) {
                            (key, Some(ObservedSnapshot::of(record)))
                        } else {
                            let parent = scope
                                .invocation()
                                .context("native agent requires a parent turn")?;
                            if !Self::has_live_observed_parent(&self.presentation, parent)? {
                                return Ok(AppliedProviderEvent::None);
                            }
                            let mut agent = ObservedAgent::registered(
                                key.clone(),
                                parent.clone(),
                                agent_event,
                                now_ms,
                            )?;
                            let change = match agent.observe(source, scope, event, now_ms) {
                                Ok(Some(change)) => change,
                                Ok(None) => return Ok(AppliedProviderEvent::None),
                                Err(_) => return Ok(child_mismatch_diagnostic(scope, agent_id)),
                            };
                            let durable = is_durable_child_event(event.as_ref(), &change, &agent);
                            self.observed_children.records.insert(key.clone(), agent);
                            return match self.publish_observed_child(
                                &key,
                                None,
                                durable,
                                Some(change),
                                Some(event.as_ref()),
                                None,
                            ) {
                                Ok(effect) => Ok(effect),
                                Err(error) => {
                                    self.observed_children.records.remove(&key);
                                    Err(error)
                                }
                            };
                        }
                    }
                    ProviderEvent::Thread { thread_id, .. }
                    | ProviderEvent::Turn { thread_id, .. }
                    | ProviderEvent::Item { thread_id, .. } => {
                        let Some(key) = self
                            .observed_children
                            .child_key(&source.binding_id, thread_id)
                        else {
                            return Ok(AppliedProviderEvent::None);
                        };
                        let Some(record) = self.observed_children.records.get(&key) else {
                            return Ok(AppliedProviderEvent::None);
                        };
                        (key, Some(ObservedSnapshot::of(record)))
                    }
                };
                let Some(record) = self.observed_children.records.get_mut(&key) else {
                    return Ok(AppliedProviderEvent::None);
                };
                if !Self::has_live_observed_parent(&self.presentation, record.parent_scope())? {
                    return Ok(AppliedProviderEvent::None);
                }
                let change = match record.observe(source, scope, event, now_ms) {
                    Ok(Some(change)) => change,
                    Ok(None) => return Ok(AppliedProviderEvent::None),
                    Err(_) => {
                        // Validation failed before mutating the record. Keep the prior state intact.
                        return Ok(child_mismatch_diagnostic(scope, key.agent_id()));
                    }
                };
                let durable = is_durable_child_event(event.as_ref(), &change, record);
                self.publish_observed_child(
                    &key,
                    previous,
                    durable,
                    Some(change),
                    Some(event.as_ref()),
                    None,
                )
            }
            HarnessEvent::Host { scope, event } => {
                let Some(update) = SessionUpdate::from_observation(observation) else {
                    return Ok(AppliedProviderEvent::None);
                };
                let Some(invocation) = scope.invocation() else {
                    return Ok(AppliedProviderEvent::Update(update));
                };
                let proof = self.provider_runtime.provider.observed_scope(invocation)?;
                ensure!(
                    proof.turn() == invocation,
                    "native host event changed invocation"
                );
                let Some(key) = self
                    .observed_children
                    .child_key(proof.binding_id(), &scope.owner().thread_id())
                else {
                    return Ok(AppliedProviderEvent::Update(update));
                };
                let Some(record) = self.observed_children.records.get_mut(&key) else {
                    return Ok(AppliedProviderEvent::Update(update));
                };
                let previous = Some(ObservedSnapshot::of(record));
                if !record.observe_host(scope, event, now_ms)? {
                    return Ok(AppliedProviderEvent::Update(update));
                }
                Ok(AppliedProviderEvent::Effects(vec![
                    AppliedProviderEvent::Update(update),
                    self.publish_observed_child(
                        &key,
                        previous,
                        true,
                        None,
                        None,
                        Some(invocation.turn_id()?),
                    )?,
                ]))
            }
        }
    }

    /// Record a native child's host file edit in memory for display.
    pub(super) fn apply_observed_file_change(
        &mut self,
        binding: &BindingId,
        scope: &InvocationScope,
        change: &crate::session::tools::lsp::HostFileChange,
    ) -> Result<AppliedProviderEvent> {
        ensure!(
            scope == &change.scope && scope.owner().session_id().as_str() == self.session.id,
            "native file effect crosses session ownership"
        );
        let key = self
            .observed_children
            .child_key(binding, &scope.owner().thread_id())
            .context("native file effect has no child owner")?;
        let record = self
            .observed_children
            .records
            .get_mut(&key)
            .context("native file effect has no child owner")?;
        let previous = Some(ObservedSnapshot::of(record));
        record.observe_change(change)?;
        let applied =
            self.publish_observed_child(&key, previous, false, None, None, Some(scope.turn_id()?))?;
        self.observe_host_edit(change);
        change.recorded()?;
        Ok(applied)
    }

    /// Publish a provider-level observation received while the session is idle.
    pub(super) fn observe_child_session_event(
        &mut self,
        observation: &HarnessEvent,
    ) -> Result<Vec<super::SessionEvent>> {
        let effect = self.apply_observed_child(observation)?;
        self.observation_events(effect)
    }

    /// The session owner publishes these updates directly, even when a
    /// foreground forwarder is installed and its fallback event list is empty.
    fn observation_events(&self, effect: AppliedProviderEvent) -> Result<Vec<super::SessionEvent>> {
        self.prepare_provider_delivery(effect)?
            .into_updates()
            .iter()
            .map(|update| {
                Ok(super::publication::encode_session_event(
                    &self.session.id,
                    update,
                )?)
            })
            .collect()
    }

    /// Check that the parent still has an open presentation before updating child observations.
    fn has_live_observed_parent(
        presentation: &std::sync::Mutex<super::SessionPresentation>,
        parent: &InvocationScope,
    ) -> Result<bool> {
        let presentation = presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        Ok(presentation
            .resident_exchange(parent.exchange_id.as_str())
            .is_some_and(|exchange| !exchange.is_finished()))
    }

    /// Publish an updated in-place child record to live presentation without mid-exchange SQLite I/O.
    ///
    /// Observed child rows are persisted once in the parent exchange's batched settlement transaction.
    /// Late events arriving after the parent exchange settles are dropped cleanly.
    fn publish_observed_child(
        &mut self,
        key: &ObservedAgentKey,
        previous: Option<ObservedSnapshot>,
        _durable: bool,
        change: Option<crate::session::ExchangeChange>,
        event: Option<&ProviderEvent>,
        _effect: Option<forge_provider_api::TurnId>,
    ) -> Result<AppliedProviderEvent> {
        let agent = self
            .observed_children
            .records
            .get(key)
            .context("observed native child record missing")?;
        if let Some(thread) = agent.thread_id() {
            let address = (key.binding_id().clone(), thread.clone());
            ensure!(
                self.observed_children
                    .threads
                    .get(&address)
                    .is_none_or(|owner| owner == key),
                "native child thread is already bound"
            );
        }
        let scope_exchange_id = agent.parent_scope().exchange_id.as_str().to_owned();
        let summary = crate::session::agents::summary::ChildSummary::observed(agent);
        let changed_summary = self
            .observed_children
            .summaries
            .get(&scope_exchange_id)
            .and_then(|rows| rows.get(key))
            != Some(&summary);
        let parent = agent
            .parent_agent_id()
            .map(|id| ObservedAgentKey::new(key.binding_id().clone(), id.clone()))
            .filter(|candidate| self.observed_children.origins.contains_key(candidate));
        let origin = match parent.as_ref() {
            Some(parent) => self.observed_children.origins[parent],
            None => forge_history::identity::row_id(agent.parent_scope().turn_id.as_str())?,
        };
        self.observed_children.origins.insert(key.clone(), origin);
        if changed_summary {
            self.observed_children
                .summaries
                .entry(scope_exchange_id.clone())
                .or_default()
                .insert(key.clone(), summary);
        }
        let file_change_edit = change.as_ref().is_some_and(|change| {
            let crate::session::ExchangeChange::Tool(crate::session::ToolEdit::Lifecycle(edit)) =
                change
            else {
                return false;
            };
            agent.exchanges().iter().any(|exchange| {
                exchange.has_turn(&edit.call.turn)
                    && exchange
                        .tool_history_record(&edit.call)
                        .is_some_and(|(_, tool, _)| tool.kind == "file_change")
            })
        });
        if let Some(thread) = agent.thread_id() {
            self.observed_children
                .threads
                .insert((key.binding_id().clone(), thread.clone()), key.clone());
        }
        let changed = previous.as_ref().is_none_or(|previous| {
            previous.state != agent.state()
                || previous.availability != agent.availability()
                || previous.label != agent.label()
        });
        let thread_unchanged = previous
            .as_ref()
            .is_some_and(|previous| previous.thread_id.as_ref() == agent.thread_id());
        if file_change_edit
            && let Some(change) = change.as_ref()
            && let Some(record) = self.observed_children.records.remove(key)
        {
            if let crate::session::ExchangeChange::Tool(crate::session::ToolEdit::Lifecycle(edit)) =
                change
                && let Some(exchange) = record
                    .exchanges()
                    .iter()
                    .find(|exchange| exchange.has_turn(&edit.call.turn))
            {
                self.observe_edit(exchange, change);
            }
            self.observed_children.records.insert(key.clone(), record);
        }
        if !changed
            && !changed_summary
            && thread_unchanged
            && matches!(change, Some(crate::session::ExchangeChange::Unchanged))
        {
            return Ok(AppliedProviderEvent::None);
        }
        let agent = self
            .observed_children
            .records
            .get(key)
            .context("observed native child record missing")?;
        let turn_change = match (
            change,
            event.and_then(crate::history::history_observed::turn_id),
        ) {
            (Some(change), Some(turn)) => Some((turn.clone(), change)),
            _ => None,
        };
        let patch = {
            let mut presentation = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
            presentation.publish_observed_child(agent, turn_change)?
        };
        let mut effects = Vec::new();
        if changed {
            let snapshot = self.observer.agent_snapshot(self)?;
            effects.push(AppliedProviderEvent::Update(SessionUpdate::Agent {
                snapshot,
            }));
        }
        if !patch.is_empty() {
            effects.push(AppliedProviderEvent::Timeline(patch.into_change()));
        }
        Ok(match effects.len() {
            0 => AppliedProviderEvent::None,
            1 => effects.pop().expect("single effect"),
            _ => AppliedProviderEvent::Effects(effects),
        })
    }
}

struct ObservedSnapshot {
    thread_id: Option<ThreadId>,
    state: crate::session::agents::ObservedAgentState,
    availability: crate::session::agents::ObservedAgentAvailability,
    label: String,
}

impl ObservedSnapshot {
    fn of(agent: &ObservedAgent) -> Self {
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
        AgentEvent::ConversationResolved { thread_id } => Some(thread_id),
        AgentEvent::Interaction(_) => None,
        AgentEvent::Lifecycle { event } => match event {
            AgentLifecycleEvent::Started { agent, .. }
            | AgentLifecycleEvent::Updated { agent, .. }
            | AgentLifecycleEvent::Finished { agent, .. } => agent.thread_id.as_ref(),
        },
    }
}

fn is_durable_child_event(
    event: &ProviderEvent,
    change: &crate::session::ExchangeChange,
    agent: &ObservedAgent,
) -> bool {
    matches!(
        event,
        ProviderEvent::Agent { .. }
            | ProviderEvent::Turn {
                event: TurnEvent::Started(_) | TurnEvent::Completed(_),
                ..
            }
            | ProviderEvent::Item {
                event: forge_provider_api::ItemEvent::Started(_)
                    | forge_provider_api::ItemEvent::Completed(_),
                ..
            }
    ) || matches!(change, crate::session::ExchangeChange::Usage(_))
        && crate::history::history_observed::turn_id(event)
            .and_then(|turn| agent.observed_turn(turn))
            .is_some_and(|turn| turn.is_finished())
}

fn child_mismatch_diagnostic(
    scope: &crate::session::provider::EventScope,
    agent_id: &forge_provider_api::agent::AgentId,
) -> AppliedProviderEvent {
    AppliedProviderEvent::Update(SessionUpdate::Diagnostic {
        diagnostic: super::publication::DiagnosticView {
            kind: forge_provider_api::ProviderFailureKind::Protocol,
            severity: super::publication::DiagnosticSeverity::Warning,
            message: forge_provider_api::SanitizedMessage::new(
                "A child event did not match its registered turn. Its timeline may be incomplete.",
            )
            .expect("child diagnostic is nonempty"),
            scope: scope.clone(),
            native_scope: forge_provider_api::WarningScope::Agent {
                agent_id: agent_id.clone(),
            },
        },
    })
}

/// Recognize lifecycle events addressed to the parent as well as child-scoped calls.
pub(super) fn is_child(event: &HarnessEvent) -> bool {
    !event.scope().owner().is_root()
        || matches!(event,
        HarnessEvent::Native { event, .. } if matches!(event.as_ref(), ProviderEvent::Agent {
            event: forge_provider_api::agent::AgentEvent::ConversationResolved { .. }
                | forge_provider_api::agent::AgentEvent::Lifecycle { .. },
            ..
        }))
}
