//! Apply provider events to the active exchange or to the session between turns.

use super::*;
use crate::session::ExchangeChange;
use forge_provider_api::TurnEvent;

mod accepted_input;
pub(super) mod context_usage;
mod turn;
mod turn_inputs;

pub(super) struct ExchangeEventContext<'a> {
    store: &'a mut HistoryStore,
    submissions: &'a std::sync::Arc<crate::session::provider::submission::SubmissionStore>,
    terminal_policy: crate::session::TerminalCompactionPolicy,
    submission: Option<Arc<crate::session::provider::submission::Submission>>,
    pending: &'a crate::history::pending_messages::PendingInputs,
    pending_message_ids: &'a [String],
    access_label: Option<&'a str>,
    pending_checks: Vec<String>,
    event_time_ms: i64,
    activity_at: std::time::Instant,
}

impl Session {
    /// Apply a root event after the caller has matched its thread and exchange.
    pub(super) fn apply_provider_event(
        &mut self,
        interaction: &mut ActiveExchange,
        provider_event: HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
        pending_message_ids: &[String],
    ) -> Result<Vec<SessionUpdate>> {
        match &provider_event {
            HarnessEvent::Native {
                source,
                scope,
                event,
            } => match event.as_ref() {
                ProviderEvent::Provider {
                    event: forge_provider_api::ProviderConnectionEvent::Unavailable(_),
                } => self.apply_child_event(&provider_event),
                ProviderEvent::Thread {
                    event: forge_provider_api::ThreadEvent::CompactionUpdated { .. },
                    thread_id,
                } => {
                    if self.provider_runtime.provider.binding_source_status(
                        &source.binding_id,
                        &scope.thread(),
                        Some(thread_id),
                    )? == crate::session::provider::NativeBindingStatus::RetiredKnown
                    {
                        return Ok(Vec::new());
                    }
                    let patch = self.apply_running_compaction(interaction, provider_event)?;
                    Ok(patch.into_iter()
                        .map(SessionUpdate::DocumentChanged)
                        .collect())
                }
                ProviderEvent::Provider { .. } | ProviderEvent::Thread { .. } => {
                    Ok(self.apply_thread_update(&provider_event)?.into_iter().collect())
                }
                ProviderEvent::Turn { .. }
                | ProviderEvent::Agent { .. }
                | ProviderEvent::Item { .. } => self.apply_exchange_content(
                    interaction,
                    provider_event,
                    receipt,
                    pending_message_ids,
                ),
            },
            HarnessEvent::Host { scope, event } => match event {
                HostEvent::CapabilitiesNegotiated { .. } => {
                    Ok(self.apply_thread_update(&provider_event)?.into_iter().collect())
                }
                HostEvent::DirectoryAccessGranted(grant) => {
                    Ok(vec![self.apply_directory_access(&grant.grant)?])
                }
                HostEvent::PermissionApproval {
                    approval_source,
                    event,
                } => self.update_approval(interaction, scope, *approval_source, event),
                HostEvent::RetryUpdated { thread_id, turn_id, event } => {
                    let Some(invocation) = scope.invocation() else {
                        return Ok(Vec::new());
                    };
                    if !interaction.record().owns_scope(scope) {
                        return Ok(Vec::new());
                    }
                    let address = forge_provider_api::TurnAddress {
                        scope: invocation.clone(),
                        thread_id: thread_id.clone(),
                        turn_id: turn_id.clone(),
                    };
                    self.apply_provider_retry(interaction, &address, event)
                }
                HostEvent::SkillRead { .. } | HostEvent::Failure { .. } => {
                    self.apply_exchange_content(interaction, provider_event, None, &[])
                }
            },
        }
    }

    /// Apply a turn or item event once and update the attached transcript under the same lock.
    pub(in crate::session) fn apply_exchange_content(
        &mut self,
        active: &mut ActiveExchange,
        provider_event: HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
        pending_message_ids: &[String],
    ) -> Result<Vec<SessionUpdate>> {
        let interaction = active.record();
        // The provider may retry before the first answer establishes native turn start.
        if let HarnessEvent::Native { scope, event, .. } = &provider_event
            && let ProviderEvent::Turn {
                event: TurnEvent::Status(message),
                ..
            } = event.as_ref()
            && let Some(invocation) = scope.invocation()
            && invocation.exchange_id.as_str() == interaction.id
            && !interaction.has_invocation(invocation)
        {
            return Ok(vec![SessionUpdate::TurnStatus {
                message: message.clone(),
            }]);
        }
        let turn = provider_event.turn();
        if let Some(address) = &turn
            && !interaction.has_turn(address)
        {
            let is_starting_root_turn = address.scope.exchange_id.as_str() == interaction.id
                && matches!(
                    &provider_event,
                    HarnessEvent::Native { event, .. }
                        if matches!(
                            event.as_ref(),
                            ProviderEvent::Turn {
                                event: forge_provider_api::TurnEvent::Started(_),
                                ..
                            }
                        )
                );
            if !is_starting_root_turn {
                tracing::debug!(
                    session_id = %self.info.id,
                    exchange_id = %address.scope.exchange_id.as_str(),
                    turn_id = %address.scope.turn_id.as_str(),
                    "dropping late native event outside active root turn"
                );
                return Ok(Vec::new());
            }
        }
        let previous_source_count = interaction.source_node_count();
        let timeline_lock = Arc::clone(&self.view.timeline);
        let context = self.exchange_event_context(
            interaction,
            &provider_event,
            receipt,
            pending_message_ids,
            active.access_label,
        )?;
        let mut timeline = SessionTimeline::lock(&timeline_lock)?;
        let mut change = match turn.as_ref() {
            Some(turn) => active.update(&mut timeline, |record| context.apply(record, turn, &provider_event))?,
            None => ExchangeChange::Unchanged,
        };
        self.record_edit(active.record(), &change);
        let update = active.update_turn_status(&provider_event)
            .or_else(|| SessionUpdate::from_provider_event(&provider_event));
        if matches!(change, ExchangeChange::Unchanged) {
            return Ok(update.into_iter().collect());
        }
        if active.can_restore_prompt
            && matches!(&provider_event, HarnessEvent::Native { event, .. }
                if matches!(event.as_ref(), ProviderEvent::Item { .. }))
        {
            // Only a user message from this turn accounts for its input.
            active.can_restore_prompt = match &change {
                ExchangeChange::Message(message) => {
                    message.message(active.record()).is_some_and(|message| {
                        message.kind() == forge_exchange::turn::MessageKind::User
                    })
                }
                ExchangeChange::Tool(_) => false,
                _ => true,
            };
        }
        let interaction = active.record();
        let consumed = match &mut change {
            ExchangeChange::Message(message) => message.consumed.take(),
            _ => None,
        };
        // An editor that opens between a tool append and its patch would see the bytes twice.
        let streaming = match &change {
            ExchangeChange::Message(message) => !message.inputs_changed(),
            ExchangeChange::Tool(_) | ExchangeChange::Usage { .. } => true,
            _ => false,
        };
        if streaming {
            let patch = timeline.update(interaction, change, None)?;
            drop(timeline);
            return self.content_updates(active, patch, update, consumed);
        }
        drop(timeline);

        if matches!(change, ExchangeChange::Started { .. }) {
            self.context_growth
                .start_exchange_turn(&interaction.id, &interaction.turn);
        }
        let runtime_update = self.update_turn_model(interaction, &provider_event)?;
        let refresh = matches!(change, ExchangeChange::Started { resumed_steering: true })
            || matches!(change, ExchangeChange::Terminal(_))
                && interaction.source_node_count() != previous_source_count;
        let patch = if refresh {
            Some(self.refresh_live_exchange(active)?)
        } else {
            let phase = if matches!(change, ExchangeChange::Metadata(_)) {
                None
            } else {
                Some(self.exchange_status(Some(interaction))?)
            };
            SessionTimeline::lock(&timeline_lock)?.update(interaction, change, phase.as_ref())?
        };
        let mut updates = self.content_updates(active, patch, update, consumed)?;
        if let Some(update) = runtime_update {
            updates.insert(0, update);
        }
        Ok(updates)
    }

    fn update_turn_model(
        &mut self,
        interaction: &Exchange,
        provider_event: &HarnessEvent,
    ) -> Result<Option<SessionUpdate>> {
        let HarnessEvent::Native { scope, event, .. } = provider_event else {
            return Ok(None);
        };
        let ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: TurnEvent::Started(_) | TurnEvent::ModelResolved(_),
        } = event.as_ref() else {
            return Ok(None);
        };
        let Some(turn) = interaction.turn.last().filter(|turn| {
            scope.thread().is_root()
                && &turn.provider().thread_id == thread_id
                && &turn.provider().turn_id == turn_id
        }) else {
            return Ok(None);
        };
        // A started turn can report its model later. Keep the last confirmation until then.
        let model = turn.resolved_model()
            .map(|model| model.model_id.as_str().to_owned())
            .or_else(|| self.info.resolved_model.clone());
        self.retain_resolved_model(model.clone())?;
        Ok(Some(SessionUpdate::Runtime {
            session_id: self.info.id.clone(),
            runtime: crate::session::provider::ProviderRuntimeInfo {
                provider: self.info.provider.clone(),
                model,
            },
        }))
    }

    /// Send status before the transcript wake, and report input consumption afterwards.
    pub(in crate::session) fn content_updates(
        &self,
        active: &mut ActiveExchange,
        patch: Option<TimelineChange>,
        update: Option<SessionUpdate>,
        consumed: Option<Box<crate::session::ExchangeInput>>,
    ) -> Result<Vec<SessionUpdate>> {
        let timeline = match patch {
            Some(patch) => patch,
            None => self.update_shared_exchange(active.shared_mut())?,
        };
        let mut updates = Vec::new();
        updates.extend(update);
        if !timeline.is_empty() {
            updates.push(SessionUpdate::DocumentChanged(timeline));
        }
        if let Some(prompt) = consumed {
            updates.push(SessionUpdate::TimelineNode { prompt: Some(prompt) });
        }
        Ok(updates)
    }

    /// Snapshot work owed to this parent before its prose can enter the answer slot.
    fn pending_response_checks(
        &self,
        exchange: &Exchange,
        event: &ProviderEvent,
    ) -> Result<Vec<String>> {
        use forge_provider_api::{
            AgentMessageRole, ItemEvent, ItemStart, MessageClassification, MessageItemEvent,
        };
        if !matches!(
            event,
            ProviderEvent::Item {
                event: ItemEvent::Started(ItemStart::AgentMessage(_))
                    | ItemEvent::Message {
                        event: MessageItemEvent::Classified(MessageClassification::Known(
                            AgentMessageRole::Response
                        ))
                    },
                ..
            }
        ) {
            return Ok(Vec::new());
        }
        self.view.check_runner.pending_exchange_checks(exchange)
    }

    /// Resolve pending checks and the original submission before locking the timeline.
    pub(in crate::session) fn exchange_event_context<'a>(
        &'a mut self,
        exchange: &Exchange,
        provider_event: &HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
        pending_message_ids: &'a [String],
        access_label: Option<&'a str>,
    ) -> Result<ExchangeEventContext<'a>> {
        let pending_checks = match provider_event {
            HarnessEvent::Native { event, .. } => self.pending_response_checks(exchange, event)?,
            HarnessEvent::Host { .. } => Vec::new(),
        };
        let submission = if matches!(provider_event, HarnessEvent::Native { event, .. }
            if matches!(event.as_ref(), ProviderEvent::Turn { event: TurnEvent::Started(_), .. }))
        {
            receipt
                .map(|id| self.submission_store.submission(id.as_str()))
                .transpose()?
        } else {
            None
        };
        Ok(ExchangeEventContext {
            terminal_policy: self.terminal_policy(provider_event),
            store: &mut self.store,
            submissions: &self.submission_store,
            submission,
            pending: &self.view.input.pending,
            pending_message_ids,
            access_label,
            pending_checks,
            event_time_ms: self.clock.now_ms(),
            activity_at: std::time::Instant::now(),
        })
    }

    fn terminal_policy(
        &self,
        provider_event: &HarnessEvent,
    ) -> crate::session::TerminalCompactionPolicy {
        if self.capability.compaction.background {
            crate::session::TerminalCompactionPolicy::Preserve
        } else {
            crate::session::TerminalCompactionPolicy::UnconfirmThread {
                failed_at_ms: provider_event.event_time_ms(self.clock.now_ms()),
            }
        }
    }
}

impl ExchangeEventContext<'_> {
    /// Apply an provider_event to the exchange owning its invocation.
    pub(in crate::session) fn apply(
        self,
        record: &mut Exchange,
        address: &forge_provider_api::TurnAddress,
        provider_event: &HarnessEvent,
    ) -> Result<ExchangeChange> {
        let mut target = record.edit(&address.scope)?;
        let now = self.event_time_ms;
        let activity = self.activity_at;
        let pending = self.pending;
        let event = match provider_event {
            HarnessEvent::Host {
                event: HostEvent::SkillRead { read, .. },
                ..
            } => {
                return Ok(target.apply_read(
                    address,
                    forge_exchange::ReadEvidence::Skills(read),
                    now,
                )?);
            }
            HarnessEvent::Host { .. } => return Ok(ExchangeChange::Unchanged),
            HarnessEvent::Native { event, .. } => event.as_ref(),
        };
        let change = match event {
            ProviderEvent::Item { event, item_id, .. } => {
                if crate::session::tool_event(event) {
                    target.apply_tool(
                        &forge_exchange::turn::ToolAddress {
                            turn: address.clone(),
                            item_id: item_id.clone(),
                        },
                        event,
                        now,
                    )?
                } else {
                    target.apply_message(
                        address,
                        item_id,
                        event,
                        now,
                        self.pending_checks,
                        |source, edit| {
                            turn_inputs::confirm_message_input(
                                self.store, source, edit, self.pending, self.submissions,
                            )
                        },
                    )?
                }
            }
            ProviderEvent::Turn { event, .. } => turn::apply(&mut target, self, address, event)?,
            ProviderEvent::Agent {
                agent_id,
                event: forge_provider_api::agent::AgentEvent::Interaction(interaction),
            } => return Ok(target.apply_agent_interaction(address, agent_id, interaction, now)?),
            ProviderEvent::Provider { .. }
            | ProviderEvent::Thread { .. }
            | ProviderEvent::Agent { .. } => {
                return Ok(ExchangeChange::Unchanged);
            }
        };
        if let ExchangeChange::Tool(edit) = &change {
            confirm_tool_inputs(pending, record, edit);
        }
        if !matches!(
            change,
            ExchangeChange::Unchanged | ExchangeChange::Terminal(_)
        ) {
            record.record_model_activity(address, event, activity);
        }
        Ok(change)
    }
}

fn confirm_tool_inputs(
    pending_messages: &crate::history::pending_messages::PendingInputs,
    exchange: &Exchange,
    edit: &crate::session::ToolEdit,
) {
    let crate::session::ToolEdit::Lifecycle(update) = edit else {
        return;
    };
    if let Some((_, _, execution)) = exchange.tool_history_record(&update.call)
        && matches!(
            execution.outcome.as_ref(),
            Some(forge_provider_api::ToolOutcome::Succeeded)
        )
    {
        pending_messages.confirm_tool(
            update.call.turn.scope.turn_id.as_str(),
            update.call.item_id.as_str(),
        );
    }
}

impl Session {
    /// Apply provider metadata identically during and between turns. Only the active binding
    /// can change capabilities. A known retired thread cannot replace the resume ID.
    fn apply_thread_update(&mut self, provider_event: &HarnessEvent) -> Result<Option<SessionUpdate>> {
        use crate::session::provider::NativeBindingStatus;
        use forge_provider_api::{ProviderConnectionEvent, ThreadEvent};

        match provider_event {
            HarnessEvent::Host {
                scope,
                event: HostEvent::CapabilitiesNegotiated {
                    binding_id, manifest, history, skill_overrides,
                },
            } => {
                return self.apply_negotiated_capabilities(
                    scope, binding_id, manifest, history.as_ref(), skill_overrides,
                );
            }
            HarnessEvent::Native { source, scope, event } => match event.as_ref() {
                ProviderEvent::Provider { event: ProviderConnectionEvent::CapabilitiesChanged(manifest) } => {
                    let status = self.provider_runtime.provider.binding_source_status(
                        &source.binding_id, &scope.thread(), None,
                    )?;
                    if status == NativeBindingStatus::Active {
                        self.apply_effective_capabilities(manifest.clone())?;
                    }
                    return Ok(None);
                }
                ProviderEvent::Thread { thread_id, event: ThreadEvent::IdentityResolved(id) } => {
                    let thread = scope.thread();
                    let status = self.provider_runtime.provider.binding_source_status(
                        &source.binding_id, &thread, Some(thread_id),
                    )?;
                    if status != NativeBindingStatus::RetiredKnown {
                        self.retain_session_identity(&thread, id)?;
                    }
                    return Ok(None);
                }
                ProviderEvent::Thread { thread_id, event: ThreadEvent::ContextUsage(usage) } => {
                    let (update, _) = context_usage::apply_context_report(
                        self, &source.binding_id, scope, None, thread_id, usage,
                    )?;
                    return Ok(update);
                }
                _ => {}
            },
            HarnessEvent::Host { .. } => {}
        }
        Ok(SessionUpdate::from_provider_event(provider_event))
    }

    /// Save one newly granted directory and publish the updated permissions.
    fn apply_directory_access(
        &mut self,
        grant: &crate::session::approvals::directory::DirectoryGrant,
    ) -> Result<SessionUpdate> {
        use crate::session::approvals::directory::DirectoryOperation;
        let directories = match grant.operation {
            DirectoryOperation::Read => &mut self.info.access.readable_directory,
            DirectoryOperation::Write => &mut self.info.access.writable_directory,
        };
        if !directories.contains(&grant.path) {
            directories.push(grant.path.clone());
        }
        self.save_session()?;
        Ok(SessionUpdate::SessionChanged {
            snapshot: Box::new(self.snapshot()?),
        })
    }

    /// Discard negotiated capabilities after the previous provider thread closes.
    pub(crate) fn clear_effective_capabilities(&mut self) -> Result<()> {
        let capability = self
            .provider_runtime
            .provider
            .descriptor()
            .capability
            .clone();
        let mut published = self
            .view
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("provider_event metadata lock poisoned"))?;
        published.capability = capability.clone();
        published.manifest = None;
        self.capability = capability;
        self.latest_manifest = None;
        Ok(())
    }

    /// Apply capabilities only for the current root thread. A child or a previous binding
    /// must never change saved fork or compaction support.
    fn apply_negotiated_capabilities(
        &mut self,
        scope: &forge_provider_api::EventScope,
        binding_id: &forge_provider_api::BindingId,
        manifest: &forge_provider_api::CapabilityManifest,
        history: Option<&forge_provider_api::ProviderSessionId>,
        skill_overrides: &[String],
    ) -> Result<Option<SessionUpdate>> {
        let thread = scope.thread();
        if thread == crate::session::provider::ThreadIdentity::root(&self.info.id)
            && self.provider_runtime.provider.binding_source_status(
                binding_id,
                &thread,
                None,
            )? == crate::session::provider::NativeBindingStatus::Active
        {
            self.apply_effective_capabilities(manifest.clone())?;
            self.name
                .update_provider_thread(&self.info.id, Some((&self.provider_runtime.provider, binding_id)));
            // Some providers report their native resume ID only when the thread opens.
            if let Some(history) = history
                && self.info.provider_session_id.as_deref() != Some(history.as_str())
            {
                self.retain_session_identity(&thread, history)?;
            }
            let warnings = skill_overrides
                .iter()
                .filter(|message| self.reported_skill_overrides.insert((*message).clone()))
                .map(String::as_str)
                .collect::<Vec<_>>();
            if !warnings.is_empty() {
                return Ok(Some(self.resource_warning(warnings.join("\n"))));
            }
        }
        Ok(None)
    }

    /// Apply a new manifest before the next input or settings change.
    fn apply_effective_capabilities(
        &mut self,
        manifest: forge_provider_api::CapabilityManifest,
    ) -> Result<()> {
        use forge_provider_api::capability::{CapabilityId, Support};
        crate::error::ensure!(
            manifest.provider == self.provider_runtime.provider.descriptor().kind,
            "capability snapshot crosses provider ownership"
        );
        if self
            .latest_manifest
            .as_ref()
            .is_some_and(|current| current.effective_revision > manifest.effective_revision)
        {
            return Ok(());
        }
        let supports = |id| {
            manifest.capability.iter().any(|capability| {
                capability.id == id
                    && matches!(
                        capability.support,
                        Support::Supported | Support::Limited { .. }
                    )
            })
        };
        let mut capability = self.capability.clone();
        capability.native_fork = supports(CapabilityId::NativeFork);
        capability.live_fork = supports(CapabilityId::LiveFork);
        capability.native_compact = supports(CapabilityId::NativeCompact);
        capability.native_steer = supports(CapabilityId::NativeSteer);
        capability.native_turn_rollback = supports(CapabilityId::NativeTurnRollback);
        capability.native_thread_rewind = supports(CapabilityId::NativeThreadRewind);
        capability.model_selection = supports(CapabilityId::ModelSelection);
        capability.effort_selection = supports(CapabilityId::EffortSelection);
        capability.fast_mode = supports(CapabilityId::FastMode);
        capability.ultrafast_mode = supports(CapabilityId::UltrafastMode);
        capability.os_sandbox = supports(CapabilityId::OsSandbox);
        capability.background_terminals = supports(CapabilityId::BackgroundTerminals);
        capability.permission_control = supports(CapabilityId::PermissionCallbacks);
        capability.compaction.lifecycle = supports(CapabilityId::CompactionLifecycle);
        capability.compaction.background = supports(CapabilityId::BackgroundCompaction);
        capability.compaction.summary = supports(CapabilityId::CompactionSummary);
        capability.compaction.metrics = supports(CapabilityId::CompactionMetrics);
        capability.catalog.skill = supports(CapabilityId::SkillCatalog);
        capability.catalog.mcp = supports(CapabilityId::McpCatalog);
        let native_flags_changed = self.info.native_fork != capability.native_fork
            || self.info.native_compact != capability.native_compact;
        let committed = (native_flags_changed && !self.is_provisional())
            .then(|| {
                self.store.save_session_native_capabilities(
                    &self.info.id,
                    &self.client_id,
                    &capability,
                    self.clock.now_ms(),
                )
            })
            .transpose()?;
        let mut published = self
            .view
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("provider_event metadata lock poisoned"))?;
        published.capability = capability.clone();
        published.manifest = Some(manifest.clone());
        if let Some((name, updated_at_ms)) = committed {
            self.info.name = name;
            self.info.updated_at_ms = updated_at_ms;
        }
        self.info.native_fork = capability.native_fork;
        self.info.native_compact = capability.native_compact;
        self.capability = capability;
        self.latest_manifest = Some(manifest);
        drop(published);
        self.view.session_cache.changed.notify_one();
        Ok(())
    }

    /// Update the retry schedule on the live record and refresh its status.
    fn apply_provider_retry(
        &mut self,
        active: &mut ActiveExchange,
        address: &forge_provider_api::TurnAddress,
        event: &provider::RetryEvent,
    ) -> Result<Vec<SessionUpdate>> {
        let changed = active.update(&mut *SessionTimeline::lock(&self.view.timeline)?, |exchange| {
            if exchange.state() != ExchangeState::Running || !exchange.has_turn(address) {
                return Ok(false);
            }
            let retry = match event {
                provider::RetryEvent::Scheduled(retry) => Some(retry),
                provider::RetryEvent::Cleared => None,
            };
            let elapsed = exchange.metrics.elapsed_ms;
            exchange.metrics.record_elapsed(exchange.elapsed(self.clock.now_ms()));
            let changed = exchange.provider_retry.as_ref() != retry;
            if changed {
                exchange.provider_retry = retry.cloned();
            }
            Ok(changed || elapsed != exchange.metrics.elapsed_ms)
        })?;
        if !changed {
            return Ok(Vec::new());
        }
        let patch = self.update_exchange_status(active.record())?;
        Ok(vec![SessionUpdate::DocumentChanged(patch)])
    }

    /// Apply a scoped approval once, then stage its update and document update.
    fn update_approval(
        &mut self,
        interaction: &mut ActiveExchange,
        scope: &crate::session::provider::EventScope,
        approval_source: crate::session::provider::ApprovalSource,
        update: &PermissionApprovalEvent,
    ) -> Result<Vec<SessionUpdate>> {
        if update.is_requested()
            && !self.view.approvals.has_pending_request(
                update.request_id().as_str(),
                scope,
                approval_source,
            )?
        {
            return Ok(Vec::new());
        }

        let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
        let activity_changed = interaction.update(&mut timeline, |exchange| {
            let previous = (exchange.clock, exchange.metrics.awaiting_approval());
            if !exchange.record_approval(scope, update, self.clock.now_ms())? {
                return Ok(None);
            }
            let activity_changed = previous != (exchange.clock, exchange.metrics.awaiting_approval());
            Ok(Some(activity_changed))
        })?;
        let Some(activity_changed) = activity_changed else {
            return Ok(Vec::new());
        };

        let exchange = interaction.record();
        let status = self.exchange_status(Some(exchange))?;
        let patch = timeline.update_approval(exchange, update, activity_changed, &status)?;
        drop(timeline);
        let patch = match patch {
            Some(patch) => patch,
            None => self.reconcile_timeline()?,
        };
        Ok(vec![
            SessionUpdate::Approval {
                thread: scope.thread(),
                approval_source,
                update: Box::new(update.clone()),
            },
            SessionUpdate::DocumentChanged(patch),
        ])
    }

    /// Drain pending provider events in order when no turn is processing them.
    pub(crate) fn drain_session_events(&mut self) -> Result<Vec<SessionEvent>> {
        let queue = self.provider_events.current();
        // The active turn drains its own events and leaves any remainder for the session.
        if queue.call_claimed() {
            return Ok(Vec::new());
        }
        let mut updates = Vec::new();
        for provider_event in queue.drain()? {
            updates.extend(self.apply_session_event(provider_event)?);
        }
        Ok(updates)
    }

    /// Handle a queued event between turns.
    pub(crate) fn apply_session_event(
        &mut self,
        provider_event: QueueItem,
    ) -> Result<Vec<SessionEvent>> {
        let provider_event = match provider_event {
            QueueItem::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                let applied = self.apply_child_file_change(&binding_id, &scope, &change)?;
                return self.editor_events(applied);
            }
            QueueItem::Event(event) => event,
            QueueItem::InputAccepted(input) => {
                let Some(patch) = self.accept_late_input(&input)? else {
                    return Ok(Vec::new());
                };
                return self.editor_events(vec![SessionUpdate::DocumentChanged(patch)]);
            }
        };

        let thread = provider_event.scope().thread();
        crate::error::ensure!(
            thread.session_id().as_str() == self.info.id,
            "provider event belongs to another session"
        );
        let unavailable = matches!(
            &provider_event,
            HarnessEvent::Native { event, .. }
                if matches!(event.as_ref(), ProviderEvent::Provider {
                    event: forge_provider_api::ProviderConnectionEvent::Unavailable(_)
                })
        );
        if !thread.is_root() || agent_events::is_lifecycle(&provider_event) || unavailable {
            return self.apply_idle_child_event(&provider_event);
        }
        let now_ms = provider_event.event_time_ms(self.clock.now_ms());
        if let HarnessEvent::Native { scope, event, .. } = &provider_event
            && let ProviderEvent::Item { event, .. } = event.as_ref()
            && crate::session::tool_event(event)
            && let Some(invocation) = scope.invocation()
            && let Some(exchange) = self.waiting_exchange()?
                .filter(|exchange| exchange.has_invocation(invocation))
        {
            let applied = self.update_waiting_exchange(exchange, |session, active| {
                session.apply_provider_event(active, provider_event, None, &[])
            })?;
            return self.editor_events(applied);
        }
        if let HarnessEvent::Native {
            source,
            scope,
            event,
        } = &provider_event
        {
            let event = event.as_ref();
            match event {
                ProviderEvent::Thread {
                    event: forge_provider_api::ThreadEvent::CompactionUpdated { .. },
                    thread_id,
                } => {
                    if self.provider_runtime.provider.binding_source_status(
                        &source.binding_id,
                        &scope.thread(),
                        Some(thread_id),
                    )? == crate::session::provider::NativeBindingStatus::RetiredKnown
                    {
                        return Ok(Vec::new());
                    }
                    return self.apply_idle_compaction(provider_event, now_ms);
                }
                ProviderEvent::Provider { .. }
                | ProviderEvent::Thread { .. }
                | ProviderEvent::Agent { .. } => return self.idle_provider_events(&provider_event),
                ProviderEvent::Turn { .. } | ProviderEvent::Item { .. } => {}
            }
        }
        if let Some(address) = provider_event.turn() {
            if let Some(active) = self.exchange.as_mut().filter(|active| active.stopped())
                && address.scope.exchange_id == active.exchange_id
                && let HarnessEvent::Native { event, .. } = &provider_event
                && let ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(completed),
                    ..
                } = event.as_ref()
                && let Ok(Some(terminal)) =
                    active.record().prepare_terminal_turn(&address, completed, now_ms)
            {
                active.record_mut().apply_terminal_turn(&terminal);
                return Ok(Vec::new());
            }
            tracing::debug!(
                session_id = %self.info.id,
                exchange_id = %address.scope.exchange_id.as_str(),
                turn_id = %address.scope.turn_id.as_str(),
                "dropping post-settlement native turn or item event"
            );
            return Ok(Vec::new());
        }
        self.idle_provider_events(&provider_event)
    }

    fn idle_provider_events(&mut self, provider_event: &HarnessEvent) -> Result<Vec<SessionEvent>> {
        Ok(match self.apply_thread_update(provider_event)? {
            Some(update) => vec![self.event(
                forge_protocol::contract::SessionEventName::ProviderEvent,
                &update,
            )?],
            None => Vec::new(),
        })
    }
}

impl ActiveExchange {
    fn update_turn_status(
        &mut self,
        event: &HarnessEvent,
    ) -> Option<SessionUpdate> {
        use forge_provider_api::{FinishedItem, ItemEvent, ItemStart};
        let HarnessEvent::Native { event, scope, .. } = event else {
            return None;
        };
        // Background output from an earlier turn must not clear the current pause.
        let turn = self.record().turn.last()?;
        if scope.invocation()? != &turn.provider().scope {
            return None;
        }
        let next = match event.as_ref() {
            ProviderEvent::Turn {
                event: TurnEvent::Status(message),
                ..
            } if turn.state() == forge_exchange::turn::TurnState::Running => message.as_ref(),
            ProviderEvent::Turn {
                event: TurnEvent::Completed(_),
                ..
            } => None,
            ProviderEvent::Item {
                event:
                    ItemEvent::Started(ItemStart::UserMessage(_))
                    | ItemEvent::Completed(FinishedItem::UserMessage(_)),
                ..
            } => return None,
            ProviderEvent::Item { .. } => None,
            _ => return None,
        };
        if self.turn_status.as_ref() == next {
            return None;
        }
        self.turn_status = next.cloned();
        Some(SessionUpdate::TurnStatus {
            message: next.cloned(),
        })
    }
}
