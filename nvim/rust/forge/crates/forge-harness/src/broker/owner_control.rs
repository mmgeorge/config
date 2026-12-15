//! Prepare lifecycle decisions applied only by the session exchange owner.

use super::execution::cancellation;
use super::*;
use crate::exchange::command::CancellationOutcome;

/// Capture a child provider and any previously retained cleanup obligation.
pub(crate) struct ChildStopTarget {
    pub(crate) owner: crate::provider::ThreadOwner,
    execution_owner: crate::provider::ThreadOwner,
    provider: Arc<Provider>,
    registry: Option<Arc<crate::provider::session_execution::SessionExecutionRegistry>>,
    pub(crate) retry_task: Option<String>,
}

impl ChildStopTarget {
    /// Terminate only this child's binding and retry any outstanding private cleanup.
    pub(crate) async fn terminate(
        &self,
        permissions: &crate::provider::approval::PermissionCoordinator,
    ) -> (Result<(), ProviderError>, Result<(), ProviderError>) {
        let (native, approvals) = tokio::join!(
            async {
                if self.retry_task.is_some() {
                    if let Some(registry) = &self.registry {
                        registry.terminate(&self.execution_owner).await?;
                    } else {
                        self.provider
                            .session_terminate_owner(&self.execution_owner)
                            .await?;
                    }
                    self.provider.shutdown().await?;
                } else {
                    if let Some(registry) = &self.registry
                        && let Some(engine) = registry.existing_owner(&self.execution_owner)?
                    {
                        engine.begin_forced_stop();
                    }
                    self.provider
                        .session_terminate_native(&self.execution_owner)
                        .await?;
                }
                Ok(())
            },
            permissions.cancel_owner(&self.execution_owner, None)
        );
        let approvals = approvals.map_err(|error| {
            crate::provider::lifecycle_error::classify(
                forge_provider_api::ProviderOperation::ThreadClose,
                error,
            )
        });
        (native, approvals)
    }
}

/// Capture the root exchange selected when an owner control command begins.
pub(crate) struct ExchangeControlView {
    /// Current nonterminal exchange, if one exists.
    pub(crate) selection: Option<ExchangeControlSelection>,
    /// Latest normalized invocation selected from the same accepted observation prefix.
    pub(crate) steering_scope: Option<crate::provider::InvocationScope>,
    /// A parked exchange still owns a complete check result that can outlive this process.
    pub(crate) waiting_for_deliverables: bool,
    /// Committed observation updates awaiting outbound publication.
    pub(crate) events: Vec<SessionEvent>,
}

/// Capture exchange identity and continuation authority before collection parks active work.
#[derive(Clone)]
pub(crate) struct ExchangeControlSelection {
    id: crate::provider::ExchangeId,
    continuation: ContinuationAuthority,
}

impl ExchangeControlSelection {
    /// Get the exact exchange whose resources collection must settle.
    pub(crate) fn id(&self) -> &crate::provider::ExchangeId {
        &self.id
    }

    /// Consume authorization captured before collection; an already-paused exchange stays paused.
    pub(crate) fn into_continuation(self) -> Option<crate::provider::ExchangeId> {
        match self.continuation {
            ContinuationAuthority::Resume => Some(self.id),
            ContinuationAuthority::Preserve => None,
        }
    }
}

#[derive(Clone)]
enum ContinuationAuthority {
    Resume,
    Preserve,
}

impl HarnessBroker {
    /// Capture queued input and committed configuration without borrowing an earlier foreground's context.
    /// Native admission seals any later task or question overrides into the same receipt.
    pub(crate) fn input_submission_request(
        &self,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderRequest> {
        let input = if !self.session.background {
            input.with_open_questions(self.questions.snapshot()?.prompt_questions())
        } else {
            input
        };
        Ok(ProviderRequest {
            dispatch: forge_provider_api::submission::DispatchTracker::default(),
            execution_owner: None,
            harness_session_id: self.session.id.clone(),
            workspace: self.session.workspace.clone(),
            input,
            mode: if self.session.background {
                PromptMode::Background
            } else {
                mode
            },
            model: self.session.model.clone(),
            effort: self.session.effort.clone(),
            context_window: self.session.context_window.clone(),
            service_tier: self.session.service_tier,
            access: self.session.access.clone(),
            approval_mode: self.session.approval_mode,
            provider_session_id: self
                .session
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
        })
    }

    /// Record the exact command/revision before provider settings application begins.
    pub(crate) fn owner_begin_configuration_application(
        &self,
        command: &crate::exchange::command::CommandId,
        revision: u64,
    ) -> Result<()> {
        crate::settings::SettingsStore::open(&self.data_root)?.begin_application(
            &self.session.id,
            command.as_str(),
            revision,
        )
    }

    /// Publish committed configuration and derive continuation only from the collected exchange.
    pub(crate) fn owner_finish_configuration(
        &mut self,
        command: Option<&crate::exchange::command::CommandId>,
        target: Option<&crate::provider::ExchangeId>,
        policy_baseline: Option<&super::configuration::PolicyBaseline>,
    ) -> Result<super::configuration::PermissionConfigurationResult> {
        // The continuation says only why the turn runs again; `restarted_turn_input` gives it the
        // input the stopped turn was given. A permission change names the policy transition;
        // other settings resume generically.
        let resume = match target {
            Some(target) if self.owner_resume_selected(target)? => Some(policy_baseline.map_or_else(
                || "Continue the interrupted request using the committed session configuration and completed tool results. Do not repeat completed actions.".to_owned(),
                |baseline| baseline.resume_notice(self.session.access.abbreviation(), self.session.approval_mode),
            )),
            Some(_) | None => None,
        };
        let snapshot = self.snapshot()?;
        let thought_patch = {
            let mut presentation = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
            presentation.set_heading_display(
                forge_transcript::heading::HeadingDisplay::from_settings(
                    snapshot.show_token_usage,
                    snapshot.show_context_growth,
                ),
            )?;
            presentation.set_status_thoughts(
                self.observer
                    .status_thoughts
                    .load(std::sync::atomic::Ordering::Relaxed),
            )?
        };
        let delivery =
            self.prepare_provider_delivery(super::AppliedProviderEvent::Effects(vec![
                super::AppliedProviderEvent::Timeline(thought_patch),
                super::AppliedProviderEvent::Update(
                    super::publication::SessionUpdate::Configuration {
                        snapshot: Box::new(snapshot),
                        operation_id: command.map(|command| command.as_str().to_owned()),
                        catalog: Box::new(self.provider_catalog_request()?),
                    },
                ),
            ]))?;
        Ok(super::configuration::PermissionConfigurationResult { delivery, resume })
    }

    /// Build the replacement from input retained by the current exchange owner.
    pub(crate) fn restarted_turn_input(
        &mut self,
        exchange: &Exchange,
        continuation: String,
        selected: Option<&[crate::exchange::command::InputId]>,
    ) -> Result<ProviderInput> {
        let last_turn = exchange.turn.last().map(|turn| &turn.provider().scope);
        let retained = self
            .exchange_runtime
            .as_ref()
            .and_then(|runtime| runtime.last_turn_input.as_ref())
            .filter(|(scope, _)| {
                scope.exchange_id.as_str() == exchange.id
                    && last_turn.is_none_or(|last| last == scope)
            });
        let mut input = if let Some((_, input)) = retained {
            input.clone()
        } else if last_turn.is_some() {
            crate::error::bail!("selected turn has no collected input under the current owner");
        } else {
            let input = ProviderInput::from_user_text(format!(
                "{continuation}\n\nOriginal request: {}",
                exchange.prompt
            ));
            return self.with_restart_steering(exchange, input, selected);
        };
        input.push_notice(forge_provider_api::forge::Notice::TurnRestarted {
            reason: continuation,
        });
        self.with_restart_steering(exchange, input, selected)
    }

    /// Carry outstanding steers in the next model request without readmitting user messages.
    pub(super) fn with_restart_steering(
        &self,
        exchange: &Exchange,
        mut input: ProviderInput,
        selected: Option<&[crate::exchange::command::InputId]>,
    ) -> Result<ProviderInput> {
        let mut steering = Vec::new();
        let mut attachments = Vec::new();
        let mut rows: Vec<_> = exchange
            .node_list
            .iter()
            .filter_map(|node| match node {
                ExchangeNode::ExchangeInput { prompt } => Some(prompt),
                _ => None,
            })
            .collect();
        // Strip the attachments of previously carried steers before selecting the
        // current set. Equal files in the base input still belong to that input.
        let mut previous = Vec::new();
        for id in input.turn().restarted_steering_ids() {
            let row = rows
                .iter()
                .find(|row| row.id == id)
                .context("missing previous steering row")?;
            previous.extend_from_slice(row.restart_attachments());
        }
        attachments.extend_from_slice(
            input
                .attachments()
                .strip_suffix(previous.as_slice())
                .context("previous steering attachments changed")?,
        );
        if let Some(ids) = selected {
            rows.retain(|row| ids.iter().any(|id| id.as_str() == row.id));
            rows.sort_by_key(|row| ids.iter().position(|id| id.as_str() == row.id));
        }
        for prompt in rows {
            if (prompt.submission_id.is_none() && prompt.adopted_attachments.is_none())
                || prompt.consumption.is_consumed()
                || !matches!(
                    &prompt.intent,
                    crate::exchange::InputIntent::User {
                        content: crate::input::UserInputContent::UserText { .. }
                    }
                )
            {
                continue;
            }
            attachments.extend_from_slice(prompt.restart_attachments());
            steering.push((prompt.id.clone(), prompt.text.clone()));
        }
        input.set_restarted_steering(steering);
        Ok(input.with_attachments(attachments))
    }

    /// Capture current control scope after applying the accepted observation prefix.
    pub(crate) fn owner_control_view(&mut self) -> Result<ExchangeControlView> {
        let events = self.drain_session_events()?;
        let current = self.owner_current_exchange()?;
        let waiting_for_deliverables = match &current {
            Some(exchange) if exchange.is_waiting() => {
                self.exchange_has_outstanding_deliverables(&exchange.id)?
            }
            _ => false,
        };
        Ok(ExchangeControlView {
            steering_scope: current
                .as_ref()
                .filter(|_| !waiting_for_deliverables)
                .and_then(|exchange| exchange.turn.last())
                .map(|turn| turn.provider().scope.clone()),
            waiting_for_deliverables,
            selection: current.map(|exchange| ExchangeControlSelection {
                continuation: match exchange.activity() {
                    crate::exchange::ExchangeActivity::Paused
                    | crate::exchange::ExchangeActivity::Settled => ContinuationAuthority::Preserve,
                    crate::exchange::ExchangeActivity::Active
                    | crate::exchange::ExchangeActivity::AwaitingApproval
                    | crate::exchange::ExchangeActivity::AwaitingInput
                    | crate::exchange::ExchangeActivity::WaitingForAgent
                    | crate::exchange::ExchangeActivity::Compacting { .. } => {
                        ContinuationAuthority::Resume
                    }
                },
                id: exchange.id.into(),
            }),
            events,
        })
    }

    /// Apply positive collection evidence without inventing an additional native terminal event.
    pub(crate) fn owner_collection_completed(
        &mut self,
        target: Option<&crate::provider::ExchangeId>,
        collection: Option<crate::exchange::ExchangeCollection>,
    ) -> Result<Vec<SessionEvent>> {
        let events = self.drain_session_events()?;
        if let Some(target) = target
            && !self.exchange_retracted(target)
            && let Some(selected) = self.owner_live_exchange(target.as_str())?
            && selected.collection.is_some()
        {
            self.publish_collection_transition(selected, collection)?;
        }
        Ok(events)
    }

    /// Cancel local/waiting work after foreground and native collection have settled.
    /// Preserve terminal history if natural completion won before this transition.
    ///
    /// Only a task with a turn to stop pauses; see [`interrupt_pauses`].
    pub(crate) fn owner_cancel_local(
        &mut self,
        target: Option<&crate::provider::ExchangeId>,
    ) -> Result<(Option<PriorFinalization>, Vec<SessionEvent>)> {
        let mut events = self.drain_session_events()?;
        if let Some(task) = self.task_controller.current()?
            && interrupt_pauses(task.status())
        {
            self.task_controller.change(
                &mut self.store,
                Some(&task.revision),
                crate::task::TaskChange::Pause,
                self.clock.now_ms(),
            )?;
            events.push(self.event(
                forge_protocol::contract::SessionEventName::SessionChanged,
                SessionChanged {
                    snapshot: &self.observer.publish_resident(self)?,
                },
            )?);
            // With no exchange to settle, nothing else republishes the live status, and the
            // hand-off it predicted, such as the `Working` that reads until a reserved check run
            // starts, would outlast the pause. An exchange still open republishes it as it settles.
            events.extend(self.owner_refresh_idle_status()?);
        }
        let Some(target) = target else {
            return Ok((None, events));
        };
        let Some(mut exchange) = self.owner_live_exchange(target.as_str())? else {
            return Ok((None, events));
        };
        cancellation::validate_target(self.owner_current_exchange()?.as_ref(), &exchange)?;
        self.retire_stopped_questions(Some(&exchange.id))?;
        exchange.set_awaiting_input(false);
        match exchange.state() {
            ExchangeState::Queued => {
                exchange.finish(
                    crate::exchange::ExchangeOutcome::Cancelled,
                    self.clock.now_ms(),
                )?;
                {
                    self.store.save_event_exchange_close(&exchange)?;
                }
                self.save_session_completion_metadata()?;
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::ExchangeComplete,
                    ExchangeStatus {
                        id: &exchange.id,
                        state: exchange.state(),
                    },
                )?);
                {
                    self.publish_indexed_settlement(exchange, &mut events)?;
                }
                Ok((None, events))
            }
            ExchangeState::Running => {
                let outcome = crate::exchange::ExchangeOutcome::Cancelled;
                let now = self.clock.now_ms();
                {
                    self.persist_finalization_entry(&mut exchange, outcome, now)?;
                }
                Ok((Some(self.retain_prior_finalization(exchange)), events))
            }
            ExchangeState::Finalizing => {
                Ok((Some(self.retain_prior_finalization(exchange)), events))
            }
            ExchangeState::Complete
            | ExchangeState::Failed
            | ExchangeState::Cancelled
            | ExchangeState::Interrupted => {
                unreachable!("terminal cancellation targets were preserved before transition")
            }
        }
    }

    /// Drain session evidence once and recheck the driver's resident turn at acquisition.
    pub(crate) fn pending_restart_steering(
        &mut self,
        scope: &crate::provider::InvocationScope,
        exchange: &Exchange,
        queue: &crate::input::SessionInputQueue,
        inputs: &[crate::exchange::command::InputId],
    ) -> Result<(bool, Vec<SessionEvent>)> {
        let events = self.drain_session_events()?;
        let pending = cancellation::pending_steering(exchange, scope, &queue.snapshot()?, inputs);
        Ok((pending, events))
    }

    /// Publish the transfer only after history and the queue have committed together.
    pub(crate) fn adopt_restart_steering(
        &mut self,
        scope: &crate::provider::InvocationScope,
        queue: &crate::input::SessionInputQueue,
        operation: &crate::exchange::command::CommandId,
        inputs: &[crate::exchange::command::InputId],
    ) -> Result<Vec<SessionEvent>> {
        let mut events = self.drain_session_events()?;
        let parked = self
            .exchange_runtime
            .as_mut()
            .and_then(|runtime| runtime.waiting.as_deref_mut())
            .context("missing interrupted exchange")?;
        cancellation::validate_restart(parked, scope)?;
        let source_start = parked.source_node_count();
        let update = queue.transfer_restart_steering(operation.as_str(), parked, inputs)?;
        if let Some(error) = &update.error {
            crate::error::bail!("{error}");
        }
        let parked = self
            .exchange_runtime
            .as_ref()
            .and_then(|runtime| runtime.waiting.as_deref())
            .expect("steering transfer retains the exchange");
        let status = self.live_interaction_status(Some(parked))?;
        let projected = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .publish_parked_steering(
                scope,
                parked,
                source_start,
                &status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )?;
        let patch = match projected {
            Some(patch) => patch,
            None => self.reconcile_committed_live_interaction(parked)?,
        };
        events.push(self.event(
            forge_protocol::contract::SessionEventName::InputChanged,
            update,
        )?);
        if !patch.is_empty() {
            events.push(self.event(
                forge_protocol::contract::SessionEventName::DocumentChanged,
                patch.notification(),
            )?);
        }
        Ok(events)
    }

    /// Commit explicit cancellation before collecting the retired invocation.
    pub(crate) fn owner_commit_stop(
        &mut self,
        foreground: Option<&Exchange>,
        restored_input: Option<&str>,
        unrecorded_provider_work: bool,
        observe_pending: bool,
    ) -> Result<(CancellationOutcome, Vec<SessionEvent>)> {
        let mut events = if observe_pending {
            self.drain_session_events()?
        } else {
            Vec::new()
        };

        let resident = match foreground {
            Some(foreground) => Some(foreground.clone()),
            None => self.owner_current_exchange()?,
        };
        let outcome = if let Some(mut exchange) = resident {
            let exchange_id = exchange.id.clone();
            let pending_message_ids = self.pending.pending_steer_ids(&exchange.id);
            let inbox = self.pending.clone();
            let check_runner = self.check_runner.clone();
            let outcome = if restored_input.is_some()
                && exchange.input_message_id.as_deref() == restored_input
            {
                check_runner.commit_exchange_stop(&exchange_id, &inbox, || {
                    self.store.retract_resident_exchange(
                        &mut exchange,
                        self.clock.now_ms(),
                        &pending_message_ids,
                    )
                })?;
                self.interrupt_chat_questions(&exchange.id)?;
                self.release_retracted_prompt_name(&exchange)?;
                self.retracted_exchange_id = Some(exchange.id.clone());
                self.publish_live_retraction(exchange, &mut events)?;
                CancellationOutcome::Retracted {
                    exchange: exchange_id.clone().into(),
                }
            } else if exchange.is_output_free_continuation() {
                check_runner.commit_exchange_stop(&exchange_id, &inbox, || {
                    self.store.retract_resident_exchange(
                        &mut exchange,
                        self.clock.now_ms(),
                        &pending_message_ids,
                    )
                })?;
                self.interrupt_chat_questions(&exchange.id)?;
                self.retracted_exchange_id = Some(exchange.id.clone());
                self.publish_live_retraction(exchange, &mut events)?;
                CancellationOutcome::Cancelled {
                    exchange: exchange_id.clone().into(),
                }
            } else {
                exchange.cancellation_requested = true;
                exchange.stop_unrecorded_provider_work = unrecorded_provider_work;
                let defer_close = (exchange.checkpoint_before.is_some()
                    && exchange.checkpoint_after.is_none())
                    || self
                        .require_settled_resident_descendants(&exchange)
                        .is_err();
                if !defer_close {
                    self.prepare_agent_totals(&mut exchange)?;
                }
                exchange.commit_stop(self.clock.now_ms(), |stopped, edits| {
                    check_runner.commit_exchange_stop(&exchange_id, &inbox, || {
                        self.store.save_event_stopped_exchange(
                            stopped,
                            edits,
                            &pending_message_ids,
                            defer_close,
                        )
                    })
                })?;
                self.interrupt_chat_questions(&exchange.id)?;
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::ExchangeComplete,
                    ExchangeStatus {
                        id: &exchange.id,
                        state: exchange.state(),
                    },
                )?);
                if defer_close {
                    self.stopped_exchange = Some(Box::new(exchange.clone()));
                } else {
                    self.remember_following_usage(&exchange);
                }
                let patch = self.present_admitted_interaction(exchange)?;
                if !patch.is_empty() {
                    events.push(self.event(
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        patch.notification(),
                    )?);
                }
                CancellationOutcome::Cancelled {
                    exchange: exchange_id.clone().into(),
                }
            };
            self.review_approval_reject(&exchange_id, "planning exchange was stopped")?;
            if self
                .exchange_runtime
                .as_ref()
                .is_some_and(|runtime| runtime.exchange_id == exchange_id)
            {
                self.exchange_runtime.take();
            }
            outcome
        } else {
            CancellationOutcome::Stopped
        };
        Ok((outcome, events))
    }

    fn publish_live_retraction(
        &self,
        exchange: Exchange,
        events: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        let patch = self.present_live_retraction(exchange)?;
        if !patch.is_empty() {
            events.push(self.event(
                forge_protocol::contract::SessionEventName::DocumentChanged,
                patch.notification(),
            )?);
        }
        Ok(())
    }

    pub(super) fn present_live_retraction(&self, exchange: Exchange) -> Result<TimelinePatch> {
        let status = self.live_interaction_status(None)?;
        let id = exchange.id.clone();
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .retract_owned_exchange(
                exchange,
                status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )?;
        self.observer
            .admission
            .acknowledge_task_notice_projection(&id)?;
        Ok(patch)
    }

    /// Revoke queued child tasks and freeze active child history.
    pub(crate) fn owner_stop_children(&mut self) -> Result<()> {
        use crate::agent::AgentSource;

        let targets = self.agent_coordinator.snapshot(None);
        self.agent_coordinator.signal_user_interrupt_all();
        for (agent, _) in targets {
            self.owner_mark_child_stopped(&agent.id)?;
            for task in self
                .agent_coordinator
                .interrupt(&agent.id, AgentSource::User)?
            {
                self.persist_queued_cancellation(
                    &agent,
                    task,
                    QueuedTaskCancellation::Interrupted {
                        by: AgentSource::User,
                    },
                )?;
            }
        }
        Ok(())
    }

    /// Freeze a selected child's active exchange before its worker finishes collection.
    pub(crate) fn owner_mark_child_stopped(&mut self, agent: &str) -> Result<()> {
        let Some(task) = self.agent_coordinator.active_task_id(agent) else {
            return Ok(());
        };
        if let Some(runtime) = self.child_exchange_runtime_by_agent.get_mut(agent)
            && runtime.exchange.id == task
        {
            if !runtime.exchange.is_finished() {
                let now_ms = self.clock.now_ms();
                self.store.save_resident_stop_cause(
                    agent,
                    &task,
                    runtime.exchange.elapsed(now_ms),
                )?;
                runtime.exchange.cancellation_requested = true;
                runtime.exchange.pause(now_ms);
            }
        } else if self
            .agent_coordinator
            .task_handle(&task)
            .is_some_and(|task| {
                matches!(task.state, ExchangeState::Queued | ExchangeState::Running)
            })
        {
            self.store.save_resident_stop_cause(agent, &task, 0)?;
        }
        Ok(())
    }

    /// Capture every owned child provider before a stop's durable writes can fail.
    pub(crate) fn owner_stop_child_targets(&self) -> Result<Vec<ChildStopTarget>> {
        self.child_provider_by_agent
            .iter()
            .map(|(agent, provider)| {
                let owner = crate::provider::ThreadOwner::new(
                    self.session.id.clone().into(),
                    crate::provider::AgentId::new(agent.clone())?,
                )?;
                let execution_owner = self.managed_execution_owner(&owner);
                Ok(ChildStopTarget {
                    owner,
                    execution_owner,
                    provider: provider.clone(),
                    registry: self.child_execution_by_agent.get(agent).cloned(),
                    retry_task: self
                        .agent_coordinator
                        .cleanup_task(agent)
                        .map(|task| task.id),
                })
            })
            .collect()
    }

    /// Release only a previously failed child cleanup that this Stop collected.
    pub(crate) fn owner_release_stopped_child(
        &mut self,
        owner: &crate::provider::ThreadOwner,
        expected_task: &str,
    ) -> Result<()> {
        let agent_id = owner.agent_id().as_str();
        if let Some(task) = self.agent_coordinator.cleanup_task(agent_id)
            && task.id == expected_task
        {
            let agent = self.agent_coordinator.resolve(agent_id)?;
            self.release_child_cleanup(agent, task)?;
        }
        Ok(())
    }

    /// Commit an explicit task pause with the task's existing replay receipt.
    pub(crate) fn owner_commit_task_pause(
        &mut self,
        id: &crate::exchange::command::CommandId,
        command: &crate::exchange::command::TaskCommand,
        task: &crate::task::Task,
        events: &mut Vec<SessionEvent>,
    ) -> Result<crate::exchange::command::TaskCommandOutcome> {
        let outcome = self.task_controller.apply_owner_command(
            &mut self.store,
            id,
            command,
            &task.permit(),
            self.clock.now_ms(),
            None,
        )?;
        events.push(self.event(
            forge_protocol::contract::SessionEventName::SessionChanged,
            SessionChanged {
                snapshot: &self.observer.publish_resident(self)?,
            },
        )?);
        events.extend(self.owner_refresh_idle_status()?);
        Ok(outcome)
    }

    /// Read the selected exchange's committed cancellation result without retargeting.
    pub(crate) fn owner_cancellation_outcome(
        &self,
        target: Option<&crate::provider::ExchangeId>,
    ) -> Result<CancellationOutcome> {
        let Some(target) = target else {
            return Ok(CancellationOutcome::NoWork);
        };
        if self.exchange_retracted(target) {
            return Ok(CancellationOutcome::Retracted {
                exchange: target.clone(),
            });
        }
        let presentation = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        let exchange = presentation
            .resident_exchange(target.as_str())
            .context("cancelled exchange left the owner projection")?;
        if exchange.state() == ExchangeState::Cancelled {
            return Ok(CancellationOutcome::Cancelled {
                exchange: target.clone(),
            });
        }
        crate::error::ensure!(
            exchange.is_finished(),
            "cancellation has not settled its selected exchange"
        );
        Ok(CancellationOutcome::NoWork)
    }

    /// Get whether confirmed output-free retraction, rather than lost history, removed the exchange.
    fn exchange_retracted(&self, exchange: &crate::provider::ExchangeId) -> bool {
        self.retracted_exchange_id.as_deref() == Some(exchange.as_str())
    }

    /// Get whether a collected exchange remains finalizing with no task left to resume it.
    pub(crate) fn owner_has_orphaned_finalization(&self) -> Result<bool> {
        Ok(self.task_controller.current()?.is_none()
            && self
                .owner_current_exchange()?
                .is_some_and(|exchange| exchange.state() == ExchangeState::Finalizing))
    }

    /// Clear the stop label from a parked exchange once the command that stopped it commits.
    fn owner_release_parked_collection(&mut self) -> Result<Vec<SessionEvent>> {
        let Some(exchange) = self
            .owner_current_exchange()?
            .filter(|exchange| exchange.is_waiting() && exchange.collection.is_some())
        else {
            return Ok(Vec::new());
        };
        let patch = self.publish_collection_transition(exchange, None)?;
        Ok(if patch.is_empty() {
            Vec::new()
        } else {
            vec![self.event(
                forge_protocol::contract::SessionEventName::DocumentChanged,
                patch.notification(),
            )?]
        })
    }

    fn publish_collection_transition(
        &mut self,
        mut exchange: Exchange,
        collection: Option<crate::exchange::ExchangeCollection>,
    ) -> Result<crate::timeline::stream::TimelinePatch> {
        exchange.collection = collection;
        if let Some(parked) = self
            .exchange_runtime
            .as_mut()
            .and_then(|runtime| runtime.waiting.as_deref_mut())
            && parked.id == exchange.id
        {
            parked.collection = collection;
        }
        let status = self.live_interaction_status(Some(&exchange))?;
        let status_thoughts = self
            .observer
            .status_thoughts
            .load(std::sync::atomic::Ordering::Relaxed);
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .pause_exchange_clock(&exchange, exchange.clock, &status, status_thoughts)?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.present_admitted_interaction(exchange),
        }
    }

    /// Close the exchange that task-control collection parked once no task remains to resume it.
    ///
    /// Task controls collect through reconfiguration, which parks the selected exchange and
    /// relies on the next admission to close it. A committed control that leaves no current
    /// task schedules no such admission, so the parked exchange would otherwise stay running.
    ///
    /// A control that keeps its task, such as a pause, instead releases the stop label the
    /// collection left on the parked exchange, so it reads as paused only once the control has
    /// committed rather than between the collection and the commit.
    pub(crate) fn owner_close_orphaned_parked_exchange(&mut self) -> Result<Vec<SessionEvent>> {
        if self.task_controller.current()?.is_some() {
            return self.owner_release_parked_collection();
        }
        let Some(exchange) = self.owner_current_exchange()?.filter(Exchange::is_waiting) else {
            return Ok(Vec::new());
        };
        self.owner_close_parked(exchange, super::ParkedClosure::Cleared)
    }

    /// Settle the exchange that a failed command's collection parked, which nothing will run again.
    ///
    /// A configuration change or task control that stops a turn parks its exchange with the stop's
    /// label for the turn that runs again once the command commits. When the command fails after
    /// that, no continuation is scheduled, so the exchange ends failed with `reason` instead of
    /// resting on `Stopping` until the next interrupt. Call this only once no turn, queued turn,
    /// command, or stop collection remains to own the exchange.
    pub(crate) fn owner_fail_parked_exchange(
        &mut self,
        reason: &str,
        target: Option<&crate::provider::ExchangeId>,
    ) -> Result<Vec<SessionEvent>> {
        let Some(mut exchange) = self.owner_current_exchange()?.filter(|exchange| {
            exchange.is_waiting()
                && target.map_or(exchange.collection.is_some(), |id| {
                    id.as_str() == exchange.id
                })
        }) else {
            return Ok(Vec::new());
        };
        if target.is_some() && self.exchange_has_outstanding_deliverables(&exchange.id)? {
            return self.owner_release_parked_collection();
        }
        exchange.collection = None;
        exchange.finalization_error = Some(reason.to_owned());
        self.owner_close_parked(exchange, super::ParkedClosure::StopFailed)
    }

    /// Close one parked exchange for `closure` and publish what the closure changed.
    fn owner_close_parked(
        &mut self,
        mut exchange: Exchange,
        closure: super::ParkedClosure,
    ) -> Result<Vec<SessionEvent>> {
        self.retire_stopped_questions(Some(&exchange.id))?;
        exchange.set_awaiting_input(false);
        self.observer
            .admission
            .project_task_notices(&mut exchange)?;
        let disposition =
            self.close_parked_exchange(&mut exchange, closure, self.clock.now_ms())?;
        self.save_session_completion_metadata()?;
        let mut events = Vec::new();
        if disposition == super::ParkedDisposition::Removed {
            self.publish_live_retraction(exchange, &mut events)?;
            return Ok(events);
        }
        let finished = exchange.is_finished();
        if self
            .exchange_runtime
            .as_ref()
            .is_some_and(|runtime| runtime.exchange_id == exchange.id)
        {
            if finished {
                self.exchange_runtime.take();
            } else if let Some(runtime) = self.exchange_runtime.as_mut() {
                runtime.waiting = Some(Box::new(exchange.clone()));
            }
        }
        events.push(self.event(
            if finished {
                forge_protocol::contract::SessionEventName::ExchangeComplete
            } else {
                forge_protocol::contract::SessionEventName::ExchangeUpdated
            },
            ExchangeStatus {
                id: &exchange.id,
                state: exchange.state(),
            },
        )?);
        self.publish_indexed_settlement(exchange, &mut events)?;
        Ok(events)
    }

    /// Revalidate a selected parked exchange without silently continuing a different request.
    pub(crate) fn owner_resume_selected(
        &self,
        target: &crate::provider::ExchangeId,
    ) -> Result<bool> {
        let Some(selected) = self.owner_live_exchange(target.as_str())? else {
            return Ok(false);
        };
        crate::error::ensure!(
            self.owner_current_exchange()?
                .is_some_and(|current| current.id == selected.id)
                && self
                    .presentation
                    .lock()
                    .map_err(|_| crate::HarnessError::Poisoned(
                        "session presentation lock poisoned"
                    ))?
                    .permits_parked_resume(&selected.id),
            "parked exchange changed before reconfiguration dispatch"
        );
        Ok(true)
    }

    /// Re-project the status after a committed queue change while no exchange runs.
    ///
    /// Between turns the status shows the next queued turn as already `Working`
    /// (`hand_off_phase`). An input command, such as an edit reservation or a removal, can
    /// withdraw that message without any exchange event, and the status would keep predicting
    /// a turn that never starts. A running exchange owns the status, so nothing changes then.
    pub(crate) fn owner_refresh_idle_status(&mut self) -> Result<Vec<SessionEvent>> {
        if self.owner_current_exchange()?.is_some() {
            return Ok(Vec::new());
        }
        let patch = self.publish_idle_status()?;
        if patch.is_empty() {
            return Ok(Vec::new());
        }
        Ok(vec![self.event(
            forge_protocol::contract::SessionEventName::DocumentChanged,
            patch.notification(),
        )?])
    }

    /// Capture the unfinished exchange before collecting work for a task mutation.
    pub(crate) fn owner_task_outcome_notice(
        &self,
    ) -> Result<Option<crate::timeline::TimelineOwner>> {
        Ok(self
            .owner_current_exchange()?
            .as_ref()
            .map(crate::timeline::TimelineOwner::exchange))
    }

    /// Select active root work ahead of a newer input awaiting delivery.
    pub(super) fn owner_current_exchange(&self) -> Result<Option<Exchange>> {
        if let Some(parked) = self
            .exchange_runtime
            .as_ref()
            .and_then(|runtime| runtime.waiting.as_deref())
            && !parked.is_finished()
        {
            return Ok(Some(parked.clone()));
        }
        Ok(self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .unfinished_exchange()
            .cloned())
    }

    pub(crate) fn owner_background_interrupt_scope(
        &self,
    ) -> Result<Option<crate::provider::InvocationScope>> {
        if let Some(parked) = self
            .exchange_runtime
            .as_ref()
            .and_then(|runtime| runtime.waiting.as_deref())
        {
            return Ok(parked.background_interrupt_scope().cloned());
        }
        Ok(self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .unfinished_exchange()
            .and_then(Exchange::background_interrupt_scope)
            .cloned())
    }

    /// Get the resident finalizing exchange without decoding saved history.
    pub(super) fn owner_finalizing_exchange(&self) -> Result<Option<Exchange>> {
        if let Some(parked) = self
            .exchange_runtime
            .as_ref()
            .and_then(|runtime| runtime.waiting.as_deref())
            && parked.state() == ExchangeState::Finalizing
        {
            return Ok(Some(parked.clone()));
        }
        Ok(self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .finalizing_exchange()
            .cloned())
    }

    /// Read the addressed live state without reopening a saved exchange.
    pub(super) fn owner_live_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        if let Some(parked) = self
            .exchange_runtime
            .as_ref()
            .and_then(|runtime| runtime.waiting.as_deref())
            && parked.id == id
            && !parked.is_finished()
        {
            return Ok(Some(parked.clone()));
        }
        Ok(self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .live_exchange(id)
            .filter(|exchange| exchange.session_id == self.session.id)
            .cloned())
    }
}

/// Report whether cancelling or shutting down pauses a task in this status.
///
/// An interrupt stops a task's admitted or pending attempt, and a repeated interrupt keeps a paused
/// task paused. A task that waits for the user's answer or plan review, or is blocked on a recorded
/// constraint, has no turn to stop, so pausing it would only turn `plan · review` into
/// `plan · review · paused` and demand an explicit resume before the review could proceed, both
/// after a stray `Ctrl-C` and across every host restart.
pub(crate) fn interrupt_pauses(status: crate::task::TaskStatus) -> bool {
    use crate::task::TaskStatus;
    match status {
        TaskStatus::Ready | TaskStatus::Running | TaskStatus::Stopping | TaskStatus::Paused => true,
        TaskStatus::Waiting
        | TaskStatus::Blocked
        | TaskStatus::Completed
        | TaskStatus::Cancelled
        | TaskStatus::Failed => false,
    }
}
