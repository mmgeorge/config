use super::*;

impl HarnessBroker {
    /// Validate and apply a child observation before staging its publication.
    pub(in crate::broker) fn apply_managed_agent_observation(
        &mut self,
        owner: crate::provider::ThreadOwner,
        task_id: &str,
        access_label: Option<&str>,
        observation: OwnerObservation,
        _events: &mut Vec<SessionEvent>,
    ) -> Result<AppliedProviderEvent> {
        let execution_owner = self.managed_execution_owner(&owner);
        let stopped_native = matches!(
            &observation,
            OwnerObservation::Event(HarnessEvent::Native { .. })
        ) && self
            .agent_coordinator
            .interruption(owner.agent_id().as_str(), task_id)
            .is_some()
            && self
                .child_exchange_runtime_by_agent
                .get(owner.agent_id().as_str())
                .is_some_and(|runtime| {
                    runtime.exchange.id == task_id && runtime.exchange.cancellation_requested
                });
        if stopped_native {
            let collects_turn = matches!(&observation, OwnerObservation::Event(HarnessEvent::Native { event, .. })
                    if matches!(event.as_ref(), ProviderEvent::Turn { event: forge_provider_api::TurnEvent::Completed(_), .. }));
            let resolves_identity = matches!(&observation, OwnerObservation::Event(HarnessEvent::Native { event, .. })
                if matches!(event.as_ref(), ProviderEvent::Thread { event: forge_provider_api::ThreadEvent::IdentityResolved(_), .. }));
            if !collects_turn && !resolves_identity {
                return Ok(AppliedProviderEvent::None);
            }
        }
        let observation = match observation {
            OwnerObservation::HostFileChange { scope, change, .. } => {
                if scope.owner() == execution_owner {
                    crate::error::ensure!(
                        scope == change.scope && scope.exchange_id.as_str() == task_id,
                        "managed host file effect crosses original assignment"
                    );
                    let runtime = self
                        .child_exchange_runtime_by_agent
                        .get_mut(owner.agent_id().as_str())
                        .context("managed file effect has no running assignment")?;
                    runtime
                        .exchange
                        .commit_host_file_change(&change, |exchange, edit| {
                            self.store.save_managed_host_file_change(
                                exchange,
                                edit,
                                self.clock.now_ms(),
                            )
                        })?;
                    self.observe_host_edit(&change);
                    change.recorded()?;
                    return Ok(AppliedProviderEvent::None);
                }
                crate::error::bail!("native child file effect has no managed assignment");
            }
            OwnerObservation::Event(event) => event,
            OwnerObservation::InputAcceptance {
                scope,
                receipt,
                presentation,
            } => {
                crate::error::ensure!(
                    scope.owner() == execution_owner && scope.exchange_id.as_str() == task_id,
                    "child receipt crosses original task"
                );
                if !receipt.record()?.belongs_to_queue() {
                    // The accepted task instruction is already the child exchange's opening.
                    receipt.mark_input_presented();
                    return Ok(AppliedProviderEvent::None);
                }
                let mut runtime = self
                    .child_exchange_runtime_by_agent
                    .remove(owner.agent_id().as_str())
                    .context("child receipt has no resident exchange")?;
                if runtime.exchange.id != task_id {
                    self.child_exchange_runtime_by_agent
                        .insert(owner.agent_id().to_string(), runtime);
                    crate::error::bail!("child receipt cannot mutate a newer task");
                }
                let applied = Self::apply_durable_input_acceptance(
                    &mut self.store,
                    &self.questions,
                    &mut runtime.exchange,
                    &scope,
                    &receipt,
                    &presentation,
                    self.clock.now_ms(),
                );
                self.child_exchange_runtime_by_agent
                    .insert(owner.agent_id().to_string(), runtime);
                applied?;
                return self.prepare_agent_state();
            }
        };

        crate::error::ensure!(
            *owner.session_id() == crate::provider::SessionId::from(self.session.id.as_str())
                && !owner.is_root(),
            "child event crosses execution ownership"
        );
        if matches!(&observation, HarnessEvent::Native { event, .. }
            if matches!(event.as_ref(), ProviderEvent::Agent { .. }))
            || observation.scope().owner() != execution_owner
        {
            return Ok(AppliedProviderEvent::None);
        }
        let scope = observation.scope();
        if let HarnessEvent::Native { event, .. } = &observation {
            match event.as_ref() {
                ProviderEvent::Thread { thread_id, .. }
                | ProviderEvent::Turn { thread_id, .. }
                | ProviderEvent::Item { thread_id, .. } => {
                    crate::error::ensure!(
                        thread_id == &execution_owner.thread_id(),
                        "child native thread crosses original owner"
                    );
                }
                ProviderEvent::Provider { .. } | ProviderEvent::Agent { .. } => {}
            }
        }
        // A binding can open before a turn exists. Its history belongs to the child even
        // when the assignment fails or the provider has already collected the turn.
        let identity = match &observation {
            HarnessEvent::Host {
                event:
                    HostEvent::CapabilitiesNegotiated {
                        binding_id,
                        history: Some(id),
                        ..
                    },
                ..
            } => Some((binding_id, forge_provider_api::EventSequence::default(), id)),
            HarnessEvent::Native { source, event, .. } => match event.as_ref() {
                ProviderEvent::Thread {
                    event: forge_provider_api::ThreadEvent::IdentityResolved(id),
                    ..
                } => Some((&source.binding_id, source.sequence, id)),
                _ => None,
            },
            _ => None,
        };
        if let Some((binding, sequence, identity)) = identity {
            let task = self
                .agent_coordinator
                .task(task_id)
                .context("child identity has no admitted task")?;
            crate::error::ensure!(
                task.agent_id == owner.agent_id().as_str()
                    && scope
                        .invocation()
                        .is_none_or(|turn| turn.exchange_id.as_str() == task_id),
                "child identity crosses original task"
            );
            if task.completed_at_ms.is_some() {
                return Ok(AppliedProviderEvent::None);
            }
            let runtime = self
                .child_exchange_runtime_by_agent
                .get_mut(&task.agent_id)
                .filter(|runtime| runtime.exchange.id == task.id)
                .context("child identity has no resident assignment")?;
            if let Some((original, latest)) = &runtime.identity_source
                && (original != binding || *latest >= sequence)
            {
                return Ok(AppliedProviderEvent::None);
            }
            if let Some(provider) = self.child_provider_by_agent.get(&task.agent_id) {
                // Each assignment owns a separate bridge. Its ordered queue can outlive
                // shutdown, so validate provenance even for an already retired binding.
                provider.binding_source_status(binding, &execution_owner, None)?;
            }
            let mut agent = self.agent_coordinator.resolve(&task.agent_id)?;
            if agent.provider_thread_id.as_deref() != Some(identity.as_str()) {
                agent.provider_thread_id = Some(identity.to_string());
                self.store
                    .save_owned_agent_identity(&agent, &self.client_id)?;
                self.agent_registry.insert(agent.clone());
                self.agent_coordinator.retain(agent, task)?;
            }
            runtime.identity_source = Some((binding.clone(), sequence));
            return Ok(AppliedProviderEvent::None);
        }
        if scope.invocation().is_none() {
            return Ok(match &observation {
                HarnessEvent::Native { event, .. }
                    if matches!(
                        event.as_ref(),
                        ProviderEvent::Thread {
                            event: forge_provider_api::ThreadEvent::TerminalsUpdated(Ok(_)),
                            ..
                        }
                    ) =>
                {
                    AppliedProviderEvent::None
                }
                HarnessEvent::Native { .. } | HarnessEvent::Host { .. } => {
                    SessionUpdate::from_observation(&observation)
                        .map_or(AppliedProviderEvent::None, AppliedProviderEvent::Update)
                }
            });
        }
        let invocation = scope
            .invocation()
            .context("child event requires original invocation")?;
        crate::error::ensure!(
            invocation.exchange_id == forge_provider_api::ExchangeId::from(task_id),
            "child event crosses original task"
        );
        let mut task = self
            .agent_coordinator
            .task(task_id)
            .context("child event has no admitted task")?;
        crate::error::ensure!(
            task.agent_id == owner.agent_id().as_str(),
            "child task has another owner"
        );
        if task.completed_at_ms.is_some() {
            return Ok(AppliedProviderEvent::None);
        }
        let offered = if matches!(&observation, HarnessEvent::Native { event, .. }
            if matches!(event.as_ref(), ProviderEvent::Turn { event:
                forge_provider_api::TurnEvent::Started(_) | forge_provider_api::TurnEvent::Completed(_), .. }))
        {
            let cached = self
                .child_exchange_runtime_by_agent
                .get(owner.agent_id().as_str())
                .and_then(|runtime| runtime.pending_offer.as_ref())
                .filter(|(scope, _)| scope == invocation);
            if let Some((_, ids)) = cached {
                Some(Arc::clone(ids))
            } else if let Some(registry) =
                self.child_execution_by_agent.get(owner.agent_id().as_str())
            {
                registry
                    .existing_owner(&execution_owner)?
                    .map(|engine| engine.pending_message_ids(invocation))
                    .transpose()?
            } else {
                None
            }
        } else {
            None
        };
        let mut runtime = self
            .child_exchange_runtime_by_agent
            .remove(owner.agent_id().as_str())
            .context("child observation has no resident exchange")?;
        // The owner must regain the record even when a write or coordinator update fails.
        let result = (|| -> Result<_> {
            crate::error::ensure!(
                runtime.exchange.id == task_id,
                "late child event cannot update a newer task"
            );
            let mut pending_message_ids = Vec::new();
            if let Some(offered) = offered {
                pending_message_ids.extend(
                    offered
                        .iter()
                        .filter(|id| runtime.pending.contains(id))
                        .cloned(),
                );
                runtime.pending_offer = Some((invocation.clone(), offered));
            }
            let mut retry_update = None;
            let mut approval_update = None;
            let change = match &observation {
                HarnessEvent::Host {
                    event: HostEvent::RetryUpdated { .. },
                    ..
                } => {
                    retry_update =
                        self.observe_provider_retry(&mut runtime.exchange, &observation)?;
                    if retry_update.is_none() {
                        return Ok(None);
                    }
                    ExchangeChange::Unchanged
                }
                HarnessEvent::Host {
                    scope,
                    event:
                        HostEvent::PermissionApproval {
                            execution_kind,
                            event,
                        },
                } => {
                    if event.is_requested()
                        && !self.permission_coordinator.has_pending_request(
                            event.request_id().as_str(),
                            scope,
                            *execution_kind,
                        )?
                    {
                        return Ok(None);
                    }
                    let Some(previous) = runtime.exchange.commit_approval_observation(
                        scope,
                        event,
                        self.clock.now_ms(),
                        |staged, previous| {
                            self.store
                                .save_approval_observation(staged, event, previous)
                        },
                    )?
                    else {
                        return Ok(None);
                    };
                    approval_update = Some((event, previous));
                    ExchangeChange::Unchanged
                }
                HarnessEvent::Native { .. } | HarnessEvent::Host { .. } => {
                    let change = ingest(
                        runtime.exchange.edit(invocation)?,
                        IngestionContext {
                            terminal_policy: self.terminal_policy(&observation),
                            writer: &self.history_writer,
                            store: &mut self.store,
                            start: TurnStartInputs::Child,
                            pending_message_ids: &pending_message_ids,
                            access_label,
                            dependencies: forge_exchange::ResponseDependencies::default(),
                            observed_at_ms: self.clock.now_ms(),
                            activity_at: std::time::Instant::now(),
                        },
                        &observation,
                    )?;
                    if stopped_native || matches!(change, ExchangeChange::Unchanged) {
                        return Ok(None);
                    }
                    self.observe_edit(&runtime.exchange, &change);
                    change
                }
            };
            let task_was_running = task.state == ExchangeState::Running
                && runtime.exchange.state() == ExchangeState::Running;
            if task.state == ExchangeState::Queued {
                task.state = ExchangeState::Running;
            }
            if runtime.background_settled.is_some()
                && !runtime.exchange.has_running_background_terminals()
                && let Some(ready) = runtime.background_settled.take()
            {
                let _ = ready.send(Ok(()));
            }
            task.last_activity_at_ms = Some(
                task.last_activity_at_ms
                    .unwrap_or(i64::MIN)
                    .max(self.clock.now_ms()),
            );
            self.agent_coordinator.retain(
                self.agent_coordinator.resolve(owner.agent_id().as_str())?,
                task,
            )?;
            Ok(Some((
                task_was_running,
                change,
                retry_update,
                approval_update,
            )))
        })();
        self.child_exchange_runtime_by_agent
            .insert(owner.agent_id().to_string(), runtime);
        let Some((task_was_running, change, retry_update, approval_update)) = result? else {
            self.agent_coordinator.notify_activity();
            // A rejected or duplicate host transition has no notification to deliver.
            return Ok(
                if stopped_native
                    || matches!(&observation, HarnessEvent::Host { .. })
                    || matches!(&observation, HarnessEvent::Native { event, .. }
                    if matches!(event.as_ref(), ProviderEvent::Turn { event: TurnEvent::Completed(_), .. }))
                {
                    AppliedProviderEvent::None
                } else {
                    SessionUpdate::from_observation(&observation)
                        .map_or(AppliedProviderEvent::None, AppliedProviderEvent::Update)
                },
            );
        };
        // A cancelled child's observations still arrive in order ahead of its completion: the
        // backlog it produced before the interrupt reached it shares the channel. Each is saved
        // above, so the child's transcript keeps what it did, but publishing each one rebuilt the
        // agent snapshot, kept the cancelled child's tool count rising, and held its settlement
        // back for as long as the backlog took to apply. The completion publishes the final state.
        if self
            .agent_coordinator
            .interruption(owner.agent_id().as_str(), task_id)
            .is_some()
        {
            self.agent_coordinator.notify_activity();
            return Ok(AppliedProviderEvent::None);
        }
        let mut effects = Vec::new();
        if let Some(update) = SessionUpdate::from_observation(&observation) {
            effects.push(AppliedProviderEvent::Update(update));
        }
        // Children can report observations several times faster than the whole agent snapshot
        // can be rebuilt and published, so publishing it for each one let the broker fall behind
        // without bound: a child whose native turn had ended still read as running many seconds
        // later. While another child command waits, the snapshot is deferred to that command or
        // to the drain's end, which publishes only the latest state.
        if self.agent_coordinator.has_queued_commands() {
            self.agent_coordinator.defer_agent_publication();
        } else {
            // Only an already-published running task can advance by an item patch. A
            // deferred snapshot may include unrelated state, so publish it before returning
            // to item updates.
            let patch =
                if task_was_running && !self.agent_coordinator.take_deferred_agent_publication() {
                    let exchange =
                        &self.child_exchange_runtime_by_agent[owner.agent_id().as_str()].exchange;
                    if let Some((address, previous)) = &retry_update {
                        self.presentation
                            .lock()
                            .map_err(|_| {
                                crate::HarnessError::Poisoned("session presentation lock poisoned")
                            })?
                            .update_provider_retry(exchange, address, previous.as_ref(), None)?
                    } else if let Some((event, previous)) = &approval_update {
                        self.presentation
                            .lock()
                            .map_err(|_| {
                                crate::HarnessError::Poisoned("session presentation lock poisoned")
                            })?
                            .update_approval_observation(exchange, event, previous, None)?
                    } else {
                        publication::project_change(
                            self,
                            exchange,
                            change,
                            publication::ProjectionTarget::Child,
                        )?
                    }
                } else {
                    None
                };
            effects.push(match patch {
                Some(patch) => AppliedProviderEvent::Timeline(patch),
                None => self.prepare_agent_state()?,
            });
        }
        self.agent_coordinator.notify_activity();
        Ok(AppliedProviderEvent::Effects(effects))
    }
}
