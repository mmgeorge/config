//! Transfer admitted provider work and every scoped resource to the foreground driver.

use super::foreground_dispatch::{ForegroundProviderContext, StagedInteraction};
use super::*;
use crate::storage::pending_messages::PendingSource;

impl HarnessBroker {
    /// Get the still-resident exchange whose provider turn is waiting for a continuation.
    pub(crate) fn parked_exchange_id(&self) -> Option<&str> {
        self.exchange_runtime
            .as_ref()?
            .parked
            .as_ref()
            .map(|exchange| exchange.id.as_str())
    }

    /// Start one prepared native submission with owned observation, tools, and task provenance.
    pub(crate) fn construct_foreground_transaction(
        &mut self,
        staged_interaction: &mut Option<StagedInteraction>,
        engine: Arc<crate::provider::session_execution::SessionExecution>,
    ) -> Result<ForegroundTransaction> {
        anyhow::ensure!(
            self.pending_host_settlement.is_none(),
            "prior host settlement is still pending"
        );
        let staged = staged_interaction
            .as_ref()
            .context("staged interaction is missing")?;
        let mode = staged.mode;
        let ForegroundProviderContext {
            mut request,
            repository_lease,
            inspection_lease,
            lsp_lease,
            task_permit,
            execution_id: dispatched_execution_id,
            entry_id,
        } = self.prepare_foreground_provider_context(staged)?;
        if let Some(prepared_execution) = staged.prepared_execution.as_ref() {
            anyhow::ensure!(
                Arc::ptr_eq(prepared_execution, &engine),
                "prepared continuation execution owner changed"
            );
        }
        let (live_host_sender, live_host_receiver) =
            crate::provider::LiveHostEffectSender::channel();
        if let Some(context) = request.control_context.as_mut() {
            context.live_host_effects = Some(live_host_sender);
        }
        let sent_input = staged.submission.record()?.input_message_id;
        if let Some(id) = &sent_input
            && self.pending.contains(id)
        {
            request.pending_message_ids.push(id.clone());
        }
        for id in request.input.turn().restarted_steering_ids() {
            if self.pending.contains(id)
                && !request.pending_message_ids.iter().any(|sent| sent == id)
            {
                request.pending_message_ids.push(id.to_owned());
            }
        }
        if staged.exchange.turn.is_empty() {
            self.include_pending_input(&mut request, sent_input.as_deref())?;
        } else if matches!(
            request.input.turn().kind(),
            forge_provider_api::forge::TurnKind::ChildResults
        ) || request.input.turn().notices().iter().any(|notice| {
            matches!(
                notice,
                forge_provider_api::forge::Notice::TurnRestarted { .. }
            )
        }) {
            for (id, input) in self.pending_child_reports(&staged.exchange.id)? {
                if request.pending_message_ids.contains(&id) {
                    continue;
                }
                let reports = input
                    .turn()
                    .child_results()
                    .iter()
                    .filter(|report| {
                        !request
                            .input
                            .turn()
                            .child_results()
                            .iter()
                            .any(|carried| carried.task_id == report.task_id)
                    })
                    .cloned()
                    .collect::<Vec<_>>();
                request.input.push_child_results(reports);
                request.pending_message_ids.push(id);
            }
        }
        let prompt_id = match (request.input.authored_prompt_id(), sent_input.as_deref()) {
            (Some(id), _) => Some(id),
            (None, Some(input_id)) => self.authored_prompt_id(input_id)?,
            (None, None) => None,
        };
        let scope = self.store.admit_provider_scope(
            &request,
            self.provider.descriptor().kind.as_str(),
            crate::provider::ExchangeId::from(staged.exchange.id.as_str()),
            prompt_id,
            self.clock.now_ms(),
        )?;

        // Every scoped callback must share the same owner-confirmed revision handle,
        // including scopes captured before the provider bridge clones this context.
        if let Some(context) = &mut request.control_context {
            context.bind_task_authority_progress();
        }
        // Acquire all fallible tool scopes before transferring the exchange runtime or dispatching.
        let (agent_scope, agent_lease) = crate::agent::AgentToolScope::new(
            scope.owner().clone(),
            staged.exchange.id.clone(),
            self.agent_coordinator.clone(),
        )?;
        agent_scope.bind_task_authority(
            request
                .control_context
                .as_ref()
                .and_then(crate::tools::TaskAuthority::capture),
        )?;
        if let Some(context) = &mut request.control_context {
            context.agent = Some(agent_scope);
        }
        let task_authority = request
            .control_context
            .as_ref()
            .and_then(crate::tools::TaskAuthority::capture);
        repository_lease.bind_authority(task_authority.clone())?;
        inspection_lease.bind_authority(task_authority.clone())?;
        lsp_lease.bind_authority(task_authority.clone())?;
        let (events, stream) = crate::provider::events::channel(scope.clone());
        // The session's own value, which its edits update; a change to the defaults reaches
        // only sessions created afterwards.
        let tool_timeout = self.session.tool_timeout;
        let watchdog = Arc::new(
            crate::provider::tool_timeout::ToolWatchdog::new(tool_timeout)?
                .for_turn_mode(staged.mode),
        );
        if let Some(context) = request.control_context.as_mut() {
            context.tool_watchdog = Some(watchdog.clone());
        }
        let session_events = self.observer.session_events();
        let inbox_claim = Some(session_events.claim_for_foreground());
        session_events.watch_tools(&scope, &watchdog)?;
        session_events.start_tool_monitor(
            scope.clone(),
            watchdog.clone(),
            self.provider.clone(),
        )?;
        let provider_event_sink = events.with_observer(session_events.clone());
        let (execution_sender, execution_receiver) = tokio::sync::mpsc::channel(1);
        let execution = self
            .current_execution()?
            .filter(|execution| execution.state == PlanExecutionState::Active);
        if request.mode == PromptMode::ExecutePlan
            && let (Some(context), Some(execution)) =
                (&mut request.control_context, execution.as_ref())
        {
            context.execution = Some(crate::plan::execution::ExecutionControlSender {
                task_controller: self.task_controller.clone(),
                task_permit: context
                    .task_permit
                    .clone()
                    .context("execution callback has no dispatched task permit")?,
                execution_id: execution.id.clone(),
                generation: execution.generation,
                sender: execution_sender,
            });
        }
        let (check_scope, check_lease) = crate::checks::CheckToolScope::open(
            self.check_runner.clone(),
            crate::checks::CheckAuthority {
                task_authority: task_authority.clone(),
                task_id: self.task_controller.current()?.map(|task| {
                    task.entry
                        .as_ref()
                        .map(|entry| entry.id.as_str())
                        .unwrap_or(task.revision.as_str())
                        .to_owned()
                }),
                shell: self.session.shell,
                mode: request.mode,
                permission: self.session.approval_mode,
                permissions: self.permission_coordinator.clone(),
                scope: scope.clone(),
                authorization_sink: provider_event_sink.clone(),
                // Check setup edits the project's checks in its own exchange; the session's
                // check editing setting stays as the user chose it.
                editing: if staged.exchange.check_setup.is_some() {
                    Arc::new(AtomicBool::new(true))
                } else {
                    self.observer.check_editing.clone()
                },
                operations: crate::checks::model_check_operations(
                    staged.exchange.check_setup.is_some(),
                    self.agent_coordinator.active_count(),
                ),
                agent: self.agent_coordinator.clone(),
                cancelled: self.turn_cancellation.subscribe(),
                sink: self.event_sink.clone(),
            },
        );
        if let Some(context) = &mut request.control_context {
            context.checks = Some(check_scope);
            if staged.exchange.check_setup.is_some() && request.mode == PromptMode::Chat {
                context.resolved_question_digest_set.clear();
                context.has_active_elicitation = staged.exchange.elicitation().is_some();
            }
        }

        // Install host settlement ownership before native callbacks can be dispatched.
        let submission = request
            .submission
            .as_ref()
            .context("prepared foreground has no input receipt")?;
        if staged.resumed_user_steer {
            // A steer sent between turns uses the same addressed acceptance as a
            // steer deferred by the previous invocation. Native start consumes it.
            submission.bind_steering_fallback(submission.record()?.attempt_id, scope.clone())?;
        }
        engine.reserve_invocation(scope.clone(), submission.clone())?;
        let active = self
            .parent_input
            .activate(Some(provider_event_sink.clone()))?;
        let settlement = Arc::new(crate::provider::session_execution::SettlementCell::default());
        let native = ForegroundWait::start(
            stream,
            ProviderSubmission {
                request: request.clone(),
                engine: engine.clone(),
                sink: provider_event_sink.clone(),
                trace: self.trace.clone(),
                store: self.submission_store.clone(),
                continuation: None,
                settlement: settlement.clone(),
                retry: Default::default(),
            }
            .run(),
            self.turn_cancellation.capture(),
            watchdog,
        )?;
        let mut state = self.begin_owned_foreground(
            staged_interaction,
            scope,
            request.pending_message_ids.clone().into(),
        )?;
        if let Some(runtime) = state.runtime.as_mut() {
            runtime.last_turn_input = Some((state.scope.clone(), request.input.clone()));
        }
        self.pending_host_settlement = Some(settlement.clone());
        // Prior-turn usage remains useful for display but cannot authorize maintenance
        // for a new submission until that submission reports fresh context usage.
        self.context_usage_fresh = false;
        let mut scan_interval = tokio::time::interval_at(
            tokio::time::Instant::now() + std::time::Duration::from_secs(5),
            std::time::Duration::from_secs(5),
        );
        scan_interval.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        let mut agent_revision = self.agent_coordinator.subscribe();
        agent_revision.mark_changed();
        Ok(ForegroundTransaction {
            live_host_receiver,
            live_host: None,
            state,
            request,
            mode,
            settlement,
            continuation_count: 0,
            dispatched_task_permit: task_permit,
            dispatched_execution_id,
            dispatched_entry_id: entry_id,
            _repository_lease: repository_lease,
            _inspection_lease: inspection_lease,
            _lsp_lease: lsp_lease,
            native,
            native_open: true,
            collection: None,
            provider_event_sink,
            engine,
            steering: ProviderSteering {
                active,
                deferred: std::collections::VecDeque::new(),
                pending_deliveries: Arc::new(SteeringDeliveries::default()),
                refresh_readiness: false,
            },
            agent_revision,
            agent_foreground_claim: Some(self.agent_coordinator.claim_foreground()),
            question_changes: self.questions.changed.subscribe(),
            execution_receiver,
            pending_execution_phase: None,
            task_authority,
            agent_command_active: false,
            pending_agent_launch: std::collections::VecDeque::new(),
            pending_agent_reply: None,
            user_publication: None,
            session_events,
            delivery_sink: self.event_sink.clone(),
            scan_interval,
            execution_id: execution.as_ref().map(|execution| execution.id.clone()),
            question_enabled: !self.question_discussion,
            question_stop_pending: false,
            question_override: None,
            pending_native_ready: None,
            native_ready_parked: false,
            native_ready_awaits_children: false,
            collection_met_parked_result: false,
            retraction_boundary: None,
            withdrawn_input: None,
            scan_enabled: execution.is_some(),
            execution_open: true,
            _agent_lease: agent_lease,
            _check_lease: check_lease,
            pending_session_observations: std::collections::VecDeque::new(),
            inbox_claim,
            observation_publication_in_flight: false,
            finalization: None,
            failure_cleanup_active: false,
            failure_inbox_open: false,
            failure_child_collection: false,
            failure: None,
            failure_secondary: Vec::new(),
        })
    }

    /// Include the owner's earlier owed inputs in the opening of a new exchange.
    fn include_pending_input(
        &self,
        request: &mut ProviderRequest,
        opening_id: Option<&str>,
    ) -> Result<()> {
        let mut earlier = Vec::new();
        for pending in self.pending.snapshot() {
            if opening_id == Some(pending.id.as_str())
                || request.pending_message_ids.contains(&pending.id)
                || self.pending.awaits_tool_confirmation(&pending.id)
            {
                continue;
            }
            let payload = pending.decode()?;
            if matches!(
                &payload,
                crate::storage::pending_messages::PendingPayload::ManagedMessage(_)
            ) {
                continue;
            }
            let (input, source) = payload.into_input_and_source()?;
            // Only the replacement request carrying these exact steer IDs may send them.
            if matches!(source, PendingSource::Steering { .. }) {
                continue;
            }
            if let PendingSource::Question(question) = source {
                if let Some(task_id) = question.task_id
                    && self
                        .task_controller
                        .current()?
                        .as_ref()
                        .is_none_or(|task| task.id.as_str() != task_id)
                {
                    continue;
                }
                let replies = match input.turn().kind() {
                    forge_provider_api::forge::TurnKind::QuestionResponse { response } => {
                        std::slice::from_ref(response)
                    }
                    forge_provider_api::forge::TurnKind::QuestionBatch { responses } => {
                        responses.as_slice()
                    }
                    _ => {
                        anyhow::bail!("pending question reply has a different provider input kind")
                    }
                };
                if replies.iter().any(|reply| {
                    crate::question::QuestionId::try_from(reply.question_id.clone())
                        .is_ok_and(|id| self.questions.has_live_wait(&id))
                }) {
                    continue;
                }
            }
            request.pending_message_ids.push(pending.id.clone());
            earlier.push(input);
        }
        request.pending_inputs = earlier.into();
        Ok(())
    }

    /// Read child results assigned to this resident exchange from its committed inbox.
    pub(super) fn pending_child_reports(
        &self,
        exchange_id: &str,
    ) -> Result<Vec<(String, ProviderInput)>> {
        let mut reports = Vec::new();
        for pending in self.pending.snapshot() {
            let payload = pending.decode()?;
            if matches!(
                &payload,
                crate::storage::pending_messages::PendingPayload::ManagedMessage(_)
            ) {
                continue;
            }
            let (input, source) = payload.into_input_and_source()?;
            if let PendingSource::ChildReport {
                assigning_exchange_id,
            } = source
                && assigning_exchange_id == exchange_id
            {
                reports.push((pending.id.clone(), input));
            }
        }
        Ok(reports)
    }
}
