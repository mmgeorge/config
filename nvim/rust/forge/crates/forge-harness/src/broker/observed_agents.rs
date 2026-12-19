//! Attach observations to the delegating exchange without acquiring child execution authority.
use super::{AppliedProviderEvent, HarnessBroker, SessionUpdate};
use crate::agent::{ObservedAgent, ObservedAgentKey};
use crate::error::{Context, Result, ensure};
use crate::provider::{HarnessEvent, ScopeOwner, InvocationScope};
use forge_provider_api::{BindingId, ProviderEvent, ThreadId, TurnEvent};
use std::collections::{HashMap, HashSet};

/// Keep the native generation in every lookup, including late observations after a restart.
#[derive(Default)]
pub(super) struct ObservedChildren {
    records: HashMap<ObservedAgentKey, ObservedAgent>,
    threads: HashMap<(BindingId, ThreadId), ObservedAgentKey>,
    private_items: HashSet<(BindingId, ThreadId, forge_provider_api::TurnId, forge_provider_api::ItemId)>,
    retired: HashSet<BindingId>,
}

impl ObservedChildren {
    pub(super) fn timelines(&self) -> Vec<super::ObservedTimeline> {
        self.records.values().map(super::ObservedTimeline::from).collect()
    }

    /// Resolve a callback using only the originally associated thread.
    fn child(&self, binding: &BindingId, thread: &ThreadId) -> Option<&ObservedAgent> {
        let key = self.threads.get(&(binding.clone(), thread.clone()))?;
        self.records.get(key)
    }

    /// Exclude the entire raw reasoning stream before any client-visible snapshot is assembled.
    fn private_item(&mut self, binding: &BindingId, event: &ProviderEvent) -> bool {
        use forge_provider_api::{ItemEvent, ItemStart, ReasoningKind};
        let ProviderEvent::Item { thread_id, turn_id, item_id, event, .. } = event else {
            return false;
        };
        let key = (binding.clone(), thread_id.clone(), turn_id.clone(), item_id.clone());
        if matches!(event, ItemEvent::Started(ItemStart::Reasoning(start)) if start.kind == ReasoningKind::Full) {
            self.private_items.insert(key);
            return true;
        }
        self.private_items.contains(&key)
    }
}

impl HarnessBroker {
    /// Foreground observation ends with its owner. This neither releases a
    /// provider lease nor claims that an unobserved writer stopped.
    pub(super) fn retire_foreground_observations(
        &mut self,
        exchange: &str,
    ) -> Result<Vec<super::SessionEvent>> {
        // A terminal lifecycle summary can precede the last child turn event.
        // Freeze any partial turn too, preserving the reported outcome.
        let unfinished = self.observed_children.records.values()
            .filter(|agent| agent.parent_scope().exchange_id.as_str() == exchange
                && agent.availability() == crate::agent::ObservedAgentAvailability::Available
                && (!matches!(agent.state(), crate::agent::ObservedAgentState::Finished(_))
                    || agent.exchanges().iter().any(|turn| !turn.is_finished())))
            .cloned().collect::<Vec<_>>();
        let mut events = Vec::new();
        for mut agent in unfinished {
            agent.retire();
            let effect = self.publish_observed_child(agent, true, None)?;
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
            HarnessEvent::Native { source, scope, event } => {
                if self.observed_children.retired.contains(&source.binding_id)
                    || self.observed_children.private_item(&source.binding_id, event) {
                    return Ok(AppliedProviderEvent::None);
                }
                let mut agent = match event.as_ref() {
                    ProviderEvent::Provider { event } => {
                        let mut effects = Vec::new();
                        if matches!(event, forge_provider_api::ProviderConnectionEvent::Unavailable(_)) {
                            let records = self.observed_children.records.values()
                                .filter(|child| child.key().binding_id() == &source.binding_id)
                                .cloned().collect::<Vec<_>>();
                            for mut record in records {
                                record.retire();
                                effects.push(self.publish_observed_child(record, true, None)?);
                            }
                            self.observed_children.retired.insert(source.binding_id.clone());
                            self.observed_children.threads.retain(|(binding, _), _| binding != &source.binding_id);
                            self.observed_children.records.retain(|key, _| key.binding_id() != &source.binding_id);
                            self.observed_children.private_items.retain(|(binding, _, _, _)| binding != &source.binding_id);
                        }
                        if let Some(update) = SessionUpdate::from_observation(observation) {
                            effects.push(AppliedProviderEvent::Update(update));
                        }
                        return Ok(AppliedProviderEvent::Effects(effects));
                    }
                    ProviderEvent::Agent { agent_id, event } => {
                        let key = ObservedAgentKey::new(source.binding_id.clone(), agent_id.clone());
                        match self.observed_children.records.get(&key) {
                            Some(record) => record.clone(),
                            None => ObservedAgent::registered(
                                key, scope.invocation().context("native agent requires a parent turn")?.clone(),
                                event, now_ms,
                            )?,
                        }
                    }
                    ProviderEvent::Thread { thread_id, .. }
                    | ProviderEvent::Turn { thread_id, .. }
                    | ProviderEvent::Item { thread_id, .. } => {
                        let Some(record) = self.observed_children.child(&source.binding_id, thread_id)
                            else { return Ok(AppliedProviderEvent::None) };
                        record.clone()
                    }
                };
                let change = match agent.observe(source, scope, event, now_ms) {
                    Ok(Some(change)) => change,
                    Ok(None) => return Ok(AppliedProviderEvent::None),
                    Err(_) => {
                        // Only the staged child changed. Keep the last committed snapshot intact.
                        return Ok(AppliedProviderEvent::Update(SessionUpdate::Diagnostic {
                            diagnostic: super::publication::DiagnosticView {
                                kind: forge_provider_api::ProviderFailureKind::Protocol,
                                severity: super::publication::DiagnosticSeverity::Warning,
                                message: forge_provider_api::SanitizedMessage::new(
                                    "A child event did not match its registered turn. Its timeline may be incomplete.",
                                ).expect("child diagnostic is nonempty"),
                                scope: scope.clone(),
                                native_scope: forge_provider_api::WarningScope::Agent {
                                    agent_id: agent.key().agent_id().clone(),
                                },
                            },
                        }));
                    }
                };
                let durable = matches!(event.as_ref(), ProviderEvent::Agent { .. }
                    | ProviderEvent::Turn { event: TurnEvent::Completed(_), .. }
                    | ProviderEvent::Item { event: forge_provider_api::ItemEvent::Completed(_), .. });
                self.publish_observed_child(agent, durable, Some(&change))
            }
            HarnessEvent::Host { scope, event } => {
                let Some(update) = SessionUpdate::from_observation(observation) else {
                    return Ok(AppliedProviderEvent::None);
                };
                let Some(invocation) = scope.invocation() else {
                    return Ok(AppliedProviderEvent::Update(update));
                };
                let proof = self.provider.observed_scope(invocation)?;
                ensure!(proof.turn() == invocation, "native host event changed invocation");
                let Some(mut record) = self.observed_children.child(proof.binding_id(), &scope.owner().thread_id()).cloned()
                    else { return Ok(AppliedProviderEvent::Update(update)) };
                if !record.observe_host(scope, event, now_ms)? {
                    return Ok(AppliedProviderEvent::Update(update));
                }
                Ok(AppliedProviderEvent::Effects(vec![
                    AppliedProviderEvent::Update(update),
                    self.publish_observed_child(record, true, None)?,
                ]))
            }
        }
    }

    /// Acknowledge a native child's physical edit only after its history is durable.
    pub(super) fn apply_observed_file_change(
        &mut self,
        binding: &BindingId,
        scope: &InvocationScope,
        change: &crate::tools::lsp::HostFileChange,
    ) -> Result<AppliedProviderEvent> {
        ensure!(scope == &change.scope && scope.owner().session_id().as_str() == self.session.id,
            "native file effect crosses session ownership");
        let mut agent = self.observed_children.child(binding, &scope.owner().thread_id())
            .context("native file effect has no child owner")?.clone();
        agent.observe_change(change)?;
        let applied = self.publish_observed_child(agent, true, None)?;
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
        self.prepare_provider_delivery(effect)?.into_updates().iter()
            .map(|update| Ok(super::publication::encode_session_event(&self.session.id, update)?))
            .collect()
    }

    /// Commit display facts before publishing them to the live timeline.
    fn publish_observed_child(
        &mut self,
        agent: ObservedAgent,
        durable: bool,
        change: Option<&crate::exchange::ExchangeChange>,
    ) -> Result<AppliedProviderEvent> {
        let key = agent.key().clone();
        if let Some(thread) = agent.thread_id() {
            let address = (key.binding_id().clone(), thread.clone());
            ensure!(self.observed_children.threads.get(&address).is_none_or(|owner| owner == &key),
                "native child thread is already bound");
        }
        if durable {
            self.store.save_observed_child(&agent)?;
        }
        if let Some(change) = change
            && let crate::exchange::ExchangeChange::Tool(crate::exchange::ToolEdit::Lifecycle(edit)) = change
            && let Some(exchange) = agent.exchanges().iter().find(|exchange| exchange.has_turn(&edit.call.turn))
        {
            self.observe_edit(exchange, change);
        }
        if let Some(thread) = agent.thread_id() {
            self.observed_children.threads.insert((key.binding_id().clone(), thread.clone()), key.clone());
        }
        let parent_id = agent.parent_scope().exchange_id.as_str();
        let patch = {
            let mut presentation = self.presentation.lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
            if durable && presentation.resident_exchange(parent_id).is_none() {
                drop(presentation);
                self.refresh_indexed_exchange(parent_id)?
            } else {
                presentation.publish_observed_child(&agent)?
            }
        };
        let changed = self.observed_children.records.get(&key)
            .is_none_or(|previous| previous.state() != agent.state()
                || previous.availability() != agent.availability()
                || previous.label() != agent.label());
        self.observed_children.records.insert(key, agent);
        if changed {
            let snapshot = self.observer.agent_snapshot(self)?;
            return Ok(AppliedProviderEvent::Effects(vec![
                AppliedProviderEvent::Update(SessionUpdate::Agent { snapshot }),
                AppliedProviderEvent::Timeline(patch),
            ]));
        }
        Ok(AppliedProviderEvent::Timeline(patch))
    }
}

/// Recognize lifecycle events addressed to the parent as well as child-scoped calls.
pub(super) fn is_child(event: &HarnessEvent) -> bool {
    !event.scope().owner().is_root() || matches!(event,
        HarnessEvent::Native { event, .. } if matches!(event.as_ref(), ProviderEvent::Agent { .. }))
}
