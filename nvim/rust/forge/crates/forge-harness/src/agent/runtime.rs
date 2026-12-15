use crate::provider::ScopeOwner;
use std::{future::Future, sync::Arc};

use crate::error::{Context, Result};
use tokio::sync::watch;

use super::{AgentCommand, AgentCommandSender};
use crate::provider::session_execution::OwnerObservation;
use crate::provider::{HarnessEvent, Provider, ProviderCompletion, ProviderRequest, ThreadOwner};

/// Runs one child turn without retaining a broker, storage, or presentation lock.
pub struct AgentRuntime {
    pub provider: Arc<Provider>,
    pub(crate) execution_registry:
        Arc<crate::provider::session_execution::SessionExecutionRegistry>,
    /// Applies the root session's deadline to each child tool and shell invocation.
    pub(crate) tool_timeout: crate::session::InputTimeout,
    /// Shared diagnostics for provider retry attempts and cancellation.
    pub(crate) trace: Arc<forge_trace::TraceStore>,
    /// Persistent submission journal shared by the child execution owner.
    pub(crate) submission_store: Arc<crate::provider::submission::SubmissionStore>,
    /// Shares timeout feedback without crossing child conversation ownership.
    pub permission: Arc<crate::provider::approval::PermissionCoordinator>,
    pub request: ProviderRequest,
    /// Owner of the assigning coordinator's task and workspace reservation.
    pub(crate) assignment_owner: ThreadOwner,
    pub task_id: String,
    pub cancellation: watch::Receiver<bool>,
    pub(crate) coordinator: Arc<crate::agent::AgentCoordinator>,
    pub sender: AgentCommandSender,
    pub(crate) lsp_lease: Option<crate::tools::lsp::LspLease>,
}

impl AgentRuntime {
    /// Always join the registry, even when the adapter reports a shutdown error.
    async fn collect_child(&self) -> Result<()> {
        let fence = self.execution_registry.begin_orderly_shutdown().await;
        let native = self.provider.shutdown().await;
        let registry = self.execution_registry.close().await;
        crate::HarnessError::collect_failures([
            fence.context("execution shutdown fence"),
            native.context("provider shutdown"),
            registry.context("execution collection"),
        ])
    }

    /// Forward owned observations through shutdown before reporting the child's completion.
    ///
    /// Every admitted task reports exactly one completion. A task that ends before repository
    /// admission acquired no provider resources and completes with nothing to collect. After
    /// admission, the runtime retains cleanup state until owner retirement and adapter shutdown
    /// both succeed. Assignment failures and cleanup diagnostics remain separately reportable.
    pub async fn run(mut self) -> Result<()> {
        let owner = self.request.owner()?;
        crate::error::ensure!(
            !self.assignment_owner.is_root()
                && (owner == self.assignment_owner
                    || owner == ThreadOwner::root(self.assignment_owner.agent_id().as_str())),
            "child runtime crosses assignment ownership"
        );
        let access = super::repository_access(&self.request.access);
        let repository = match self
            .sender
            .repository_admit(
                &self.assignment_owner,
                &self.task_id,
                self.trace.root(),
                std::path::Path::new(&self.request.workspace),
                access,
                self.cancellation.clone(),
            )
            .await
        {
            Ok(repository) => repository,
            Err(error) => {
                drop(self.lsp_lease.take());
                let output = if *self.cancellation.borrow() {
                    Err(
                        crate::error::HarnessError::from(crate::broker::TurnCancelled)
                            .context("child assignment cancelled before repository admission"),
                    )
                } else {
                    Err(error.context("child repository admission failed"))
                };
                return self
                    .sender
                    .send(AgentCommand::Completed {
                        owner: self.assignment_owner.clone(),
                        task_id: self.task_id.clone(),
                        output: Box::new(output),
                        host_file_changes: Vec::new(),
                        cleanup_error: None,
                    })
                    .await;
            }
        };
        let context = self
            .request
            .control_context
            .get_or_insert_with(|| crate::tools::ControlTurnContext::inactive(self.request.mode));
        context.repository_access = Some(repository.scope());
        context.repository_process = Some(repository.process_owner());
        // Subscribe before dispatch so retained child observations keep their original owner.
        let physical_changes = self
            .request
            .control_context
            .as_ref()
            .map(|context| context.provider_completion.clone());
        let mut events = ChildObservation {
            stream: None,
            owner: owner.clone(),
            native_outcome: None,
            saw_background: false,
        };
        // Retain the engine through collection, as the dispatch loop's owner did before.
        let mut retained_engine = None;
        let mut output: Result<ProviderCompletion> = 'execution: {
            let engine = match self.execution_registry.owner(owner.clone()).await {
                Ok(engine) => engine,
                Err(error) => break 'execution Err(error.into()),
            };
            retained_engine = Some(engine.clone());
            let (session_sink, event_stream) = match engine.session_observer().await {
                Ok(observer) => observer,
                Err(error) => break 'execution Err(error.into()),
            };
            events.stream = Some(event_stream);
            let watchdog = match crate::provider::tool_timeout::ToolWatchdog::new(self.tool_timeout)
            {
                Ok(watchdog) => Arc::new(watchdog),
                Err(error) => break 'execution Err(error),
            };
            let mut request = self.request.clone();
            let mut cancelled = *self.cancellation.borrow();
            let retry_admission =
                crate::provider::retry::RetryAdmission::new(self.cancellation.clone());
            // Run foreground work while consuming the owner's single ordered stream.
            loop {
                if request.submission.is_none() {
                    request.submission = Some(
                        match self
                            .submission_store
                            .prepare(&request, self.provider.descriptor().kind.clone())
                        {
                            Ok(submission) => submission,
                            Err(error) => break 'execution Err(error),
                        },
                    );
                }
                let scope = {
                    let root = self.trace.root().to_owned();
                    let request = request.clone();
                    let provider = self.provider.descriptor().kind.to_string();
                    let exchange_id = crate::provider::ExchangeId::from(self.task_id.as_str());
                    match tokio::task::spawn_blocking(move || {
                        crate::storage::SqliteStore::admit_provider_successor(
                            &root,
                            request,
                            provider,
                            exchange_id,
                            crate::provider::retry::now_ms(),
                        )
                    })
                    .await
                    .context("admit child provider turn")
                    .and_then(|scope| scope)
                    {
                        Ok(scope) => scope,
                        Err(error) => break 'execution Err(error),
                    }
                };
                let event_sink = match session_sink.invocation_sink(&scope) {
                    Ok(sink) => sink.with_observer(watchdog.clone()),
                    Err(error) => break 'execution Err(error.into()),
                };
                let mut observation_failure = None;
                let mut result = async {
            let prompt = crate::provider::retry::execute_cancellable(engine.as_ref(), request.clone(), event_sink.clone(), &self.trace, &self.submission_store, retry_admission.clone());
            tokio::pin!(prompt);
            loop {
                if cancelled {break Err(crate::error::HarnessError::Rejected("child assignment interrupted before dispatch".to_owned()));}
                tokio::select! {
                    biased;
                    expired = watchdog.expired() => {
                        let expired = expired?.context("tool watchdog ended during child execution")?;
                        self.publish(&owner, OwnerObservation::Event(HarnessEvent::Host {
                            scope: expired.address.turn.scope.clone().into(),
                            event: crate::provider::HostEvent::Failure {
                                failure: forge_provider_api::ProviderFailure::new(forge_provider_api::ProviderOperation::TurnStart,
                                    forge_provider_api::ProviderFailureKind::Timeout),
                                message: forge_provider_api::SanitizedMessage::new("Tool execution timed out").expect("static diagnostic is nonempty"),
                            },
                        })).await?;
                        retry_admission.close();
                        engine.close_admission();
                        let collected = collect_interrupted_attempt(
                            engine.as_ref(), retry_admission.current_scope().unwrap_or_else(|| scope.clone()), prompt.as_mut(),
                        );
                        let (settled, observation_error) = events.forward_until(&self, &owner,
                            tokio::time::timeout(std::time::Duration::from_secs(30), collected)).await;
                        let mut failure = Err(expired.into());
                        if let Err(error) = settled.context("timed-out child did not settle within 30 seconds").and_then(|result| result)
                            && !matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_)) {
                            preserve_child_failure(&mut failure, error);
                        }
                        if let Some(error) = observation_error { preserve_child_failure(&mut failure, error); }
                        break failure;
                    }
                    changed = self.cancellation.changed() => {
                        changed.context("child cancellation owner closed")?;
                        if *self.cancellation.borrow_and_update() {
                            cancelled = true;
                            retry_admission.close();
                            if self.coordinator.interruption(self.assignment_owner.agent_id().as_str(), &self.task_id)
                                == Some(crate::agent::AgentSource::User)
                            {
                                engine.begin_forced_stop();
                                self.provider.session_terminate_native(&owner).await?;
                                break Err(crate::broker::TurnCancelled.into());
                            }
                            engine.close_admission();
                            // Keep the original readiness waiter alive until its interrupted native turn is settled.
                            let collected = collect_interrupted_attempt(
                                engine.as_ref(), retry_admission.current_scope().unwrap_or_else(|| scope.clone()), prompt.as_mut(),
                            );
                            let (settled, observation_error) = events.forward_until(
                                &self, &owner,
                                tokio::time::timeout(std::time::Duration::from_secs(30), collected),
                            ).await;
                            let mut settled = settled
                                .context("child interruption did not settle within 30 seconds")
                                .and_then(|result| result);
                            if let Some(error) = observation_error {
                                preserve_child_failure(&mut settled, error);
                            }
                            break settled;
                        }
                    }
                    event = events.next(), if events.is_open() => {
                        match event {
                            Ok(Some(event)) => {
                                if let OwnerObservation::Event(event) = &event { watchdog.observe(event)?; }
                                self.publish(&owner, event).await?;
                            }
                            Ok(None) => {}
                            Err(observation) => {
                                // The driver fences the stream before returning the native error
                                // and collection report to the original readiness waiter.
                                observation_failure = Some(observation);
                            }
                        }
                    }
                    output = &mut prompt, if !cancelled => break output,
                    else => break Err(crate::error::HarnessError::Rejected("child assignment interrupted before dispatch".to_owned())),
                }
            }
          }.await;
                if let Some(error) = observation_failure {
                    preserve_child_failure(&mut result, error);
                }
                cancelled |= result.as_ref().is_err_and(|error| {
                    matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_))
                });
                if cancelled || result.is_err() {
                    let mut result = result;
                    if let Some(submission) = &request.submission
                        && let Err(error) = submission.cancel()
                    {
                        preserve_child_failure(&mut result, error);
                    }
                    break 'execution result;
                }
                if let Err(error) = events.drain(&self, &owner).await {
                    break 'execution Err(error);
                }
                if !events.native_outcome.is_some_and(
                    forge_provider_api::turn::TurnOutcome::permits_automatic_continuation,
                ) {
                    break 'execution result;
                }
                let feedback = match self.permission.take_timeout_feedback(&owner) {
                    Ok(Some(feedback)) => feedback,
                    Ok(None) => break 'execution result,
                    Err(error) => break 'execution Err(error),
                };
                if let Ok(output) = &result
                    && output.provider_session_id.is_some()
                {
                    request.provider_session_id = output.provider_session_id.clone();
                }
                events.native_outcome = None;
                // The same typed kind a root session uses, so the child receives the fixed
                // timeout preface rather than bare feedback that reads as user text.
                request.input = crate::provider::ProviderInput::kind(
                    forge_provider_api::forge::TurnKind::PermissionTimeout {
                        feedback: feedback.feedback(),
                    },
                );
                if let Some(context) = request.control_context.as_mut() {
                    context.handoff = None;
                }
                request.submission = None;
                request.recovered_input = Default::default();
                request.pending_message_ids.clear();
            }
        };
        if output.is_ok()
            && events.saw_background
            && let Err(error) = self
                .wait_for_background_terminals(&owner, &mut events)
                .await
        {
            preserve_child_failure(&mut output, error);
        }
        drop(self.lsp_lease.take());
        // Read identity already published by open or the ordered binding stream.
        let retained = self.provider.retained_session_id(&owner).await;
        if let Err(error) = events.drain(&self, &owner).await {
            preserve_child_failure(&mut output, error);
        }
        // Settle native work and publish its final observations before child completion.
        let mut initial_failure = None;
        let cleanup = tokio::time::timeout(std::time::Duration::from_secs(30), async {
            let (collection, observation_error) = events
                .forward_until(&self, &owner, async {
                    let Err(first) = self.collect_child().await else {
                        return None;
                    };
                    initial_failure = Some(first);
                    // Termination targets only the failed worker. A joined driver can
                    // still report an observation failure after releasing its binding.
                    let termination =
                        match self.execution_registry.terminate_confirmed(&owner).await {
                            Ok(diagnostic) => {
                                if let Some(error) = diagnostic {
                                    retain_observation_failure(&mut initial_failure, error.into());
                                }
                                Ok(())
                            }
                            Err(error) => Err(crate::HarnessError::from(error)
                                .context("Forced child termination failed")),
                        };
                    crate::HarnessError::collect_failures([termination, self.collect_child().await])
                        .err()
                })
                .await;
            let drain_error = events.drain(&self, &owner).await.err();
            (collection, observation_error, drain_error)
        })
        .await;
        let cleanup_error = match cleanup {
            Ok((retained, observation_error, drain_error)) => {
                if let Some(error) = observation_error {
                    preserve_child_failure(&mut output, error);
                }
                if let Some(error) = drain_error {
                    preserve_child_failure(&mut output, error);
                }
                match (initial_failure, retained) {
                    (Some(first), Some(retry)) => {
                        if output.is_ok() {
                            output = Err(crate::HarnessError::ChildShutdownUnconfirmed);
                        }
                        Some(
                            first
                                .context("Initial attempt")
                                .with_secondary(retry.context("Retry"))
                                .context("Child shutdown is still unconfirmed after retry."),
                        )
                    }
                    (Some(first), None) => {
                        preserve_child_failure(
                            &mut output,
                            first.context("Initial child shutdown failed"),
                        );
                        None
                    }
                    (None, _) => None,
                }
            }
            Err(elapsed) => {
                if output.is_ok() {
                    output = Err(crate::HarnessError::ChildShutdownUnconfirmed);
                }
                let timeout =
                    crate::HarnessError::from(elapsed).context("Child cleanup exceeded 30 seconds");
                Some(match initial_failure {
                    Some(first) => first.context("Initial attempt").with_secondary(timeout),
                    None => timeout,
                })
            }
        };
        let output = output.map(|mut output: ProviderCompletion| {
            if output.provider_session_id.is_none() {
                output.provider_session_id = retained;
            }
            output
        });
        let delivered = self
            .sender
            .send(AgentCommand::Completed {
                owner: self.assignment_owner.clone(),
                task_id: self.task_id.clone(),
                output: Box::new(output),
                host_file_changes: physical_changes
                    .map_or_else(Vec::new, |slot| slot.collected_file_changes()),
                cleanup_error,
            })
            .await;
        drop(retained_engine);
        delivered
    }

    /// Keep the ordered child stream moving until its broker commits terminal exits or Stop wins.
    async fn wait_for_background_terminals(
        &self,
        owner: &ThreadOwner,
        events: &mut ChildObservation,
    ) -> Result<()> {
        let mut cancelled = self.cancellation.clone();
        let (ready, settled) = tokio::sync::oneshot::channel();
        self.sender
            .send(AgentCommand::AwaitBackgroundTerminals {
                owner: self.assignment_owner.clone(),
                task_id: self.task_id.clone(),
                ready,
            })
            .await?;
        let stopped = async { cancelled.wait_for(|stopped| *stopped).await.map(|_| ()) };
        tokio::pin!(settled);
        tokio::pin!(stopped);
        loop {
            tokio::select! {
                biased;
                stop = &mut stopped => {
                    stop.context("child cancellation owner closed")?;
                    return Err(crate::broker::TurnCancelled.into());
                }
                result = &mut settled => return result.context("child background owner closed")?,
                event = events.next() => {
                    let event = event?.context("child background observation stream closed")?;
                    self.publish(owner, event).await?;
                }
            }
        }
    }

    async fn publish(&self, owner: &ThreadOwner, event: OwnerObservation) -> Result<()> {
        let event_scope = event.scope();
        let native_child = matches!(
            &event,
            OwnerObservation::Event(HarnessEvent::Native { .. })
                | OwnerObservation::HostFileChange { .. }
        ) && event_scope.owner().session_id() == owner.session_id();
        crate::error::ensure!(
            event_scope.owner() == *owner || native_child,
            "provider event crosses child execution ownership"
        );
        crate::error::ensure!(
            event
                .scope()
                .invocation()
                .is_none_or(|scope| scope.exchange_id
                    == forge_provider_api::ExchangeId::from(self.task_id.as_str())),
            "provider event crosses child task ownership"
        );
        self.sender
            .send(AgentCommand::Event {
                owner: self.assignment_owner.clone(),
                task_id: self.task_id.clone(),
                access_label: Some(self.request.access.abbreviation()),
                event: Box::new(event),
            })
            .await
    }
}

/// Collect only an actually dispatched attempt; closed retry admission cannot start a later one.
async fn collect_interrupted_attempt<Attempt>(
    engine: &crate::provider::session_execution::SessionExecution,
    scope: crate::provider::InvocationScope,
    attempt: std::pin::Pin<&mut Attempt>,
) -> Result<ProviderCompletion>
where
    Attempt: Future<Output = Result<ProviderCompletion>>,
{
    engine.cancel_exchange(scope).await?;
    attempt.await
}

/// Keep the original child failure while retaining later observation failures as context.
fn preserve_child_failure(
    output: &mut Result<ProviderCompletion>,
    additional: crate::error::HarnessError,
) {
    let prior = std::mem::replace(
        output,
        Err(crate::error::HarnessError::Rejected(
            "child failure is being recorded".to_owned(),
        )),
    );
    let mut failure = prior.err();
    retain_observation_failure(&mut failure, additional);
    *output = Err(failure.expect("child failure was retained"));
}

/// Preserve the first failure's classification while retaining subsequent diagnostics.
fn retain_observation_failure(
    failure: &mut Option<crate::error::HarnessError>,
    additional: crate::error::HarnessError,
) {
    *failure = Some(match failure.take() {
        Some(original) => original.with_secondary(additional.context("Additional child failure")),
        None => additional,
    });
}

/// Preserve invocation ordering while draining observations owned by the same child session.
struct ChildObservation {
    stream: Option<crate::provider::events::HarnessEventStream>,
    owner: ThreadOwner,
    native_outcome: Option<forge_provider_api::turn::TurnOutcome>,
    saw_background: bool,
}

impl ChildObservation {
    /// Track this child's native completion and whether it needs a background exit barrier.
    fn observe(&mut self, observation: &OwnerObservation) {
        if let OwnerObservation::Event(HarnessEvent::Native {
            scope,
            event: boxed_native_event,
            ..
        }) = observation
            && scope.owner() == self.owner
        {
            match boxed_native_event.as_ref() {
                forge_provider_api::ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(completed),
                    ..
                } => self.native_outcome = Some(completed.result().outcome()),
                forge_provider_api::ProviderEvent::Item {
                    event:
                        forge_provider_api::ItemEvent::Tool {
                            event: forge_provider_api::ToolItemEvent::Backgrounded,
                        },
                    ..
                } => self.saw_background = true,
                _ => {}
            }
        }
    }

    /// Identify whether the owner stream can still produce an observation.
    fn is_open(&self) -> bool {
        self.stream.is_some()
    }

    /// Receive foreground and retained events in the engine's delivery order.
    async fn next(&mut self) -> Result<Option<OwnerObservation>> {
        let Some(stream) = self.stream.as_mut() else {
            return Ok(None);
        };
        match stream.recv().await {
            Ok(Some(event)) => {
                self.observe(&event);
                Ok(Some(event))
            }
            Ok(None) => {
                self.stream = None;
                Ok(None)
            }
            Err(error) => {
                self.stream = None;
                Err(child_delivery_error(error))
            }
        }
    }

    /// Keep bounded provider channels moving while a lifecycle operation waits for completion.
    async fn forward_until<Operation: Future>(
        &mut self,
        runtime: &AgentRuntime,
        owner: &ThreadOwner,
        operation: Operation,
    ) -> (Operation::Output, Option<crate::error::HarnessError>) {
        tokio::pin!(operation);
        let mut failure = None;
        loop {
            tokio::select! {
                biased;
                result = &mut operation => return (result, failure),
                event = self.next(), if self.is_open() => {
                    match event {
                        Ok(Some(event)) => {
                            if let Err(error) = runtime.publish(owner, event).await {
                                retain_observation_failure(&mut failure, error);
                            }
                        }
                        Ok(None) => {},
                        Err(error) => retain_observation_failure(&mut failure, error),
                    }
                }
            }
        }
    }

    /// Publish every queued final observation after its producer has finished shutdown.
    async fn drain(&mut self, runtime: &AgentRuntime, owner: &ThreadOwner) -> Result<()> {
        let mut failure = None;
        while let Some(stream) = self.stream.as_mut() {
            match stream.try_recv() {
                Ok(event) => {
                    self.observe(&event);
                    if let Err(error) = runtime.publish(owner, event).await {
                        retain_observation_failure(&mut failure, error);
                    }
                }
                Err(crate::provider::events::EventDeliveryError::Empty) => break,
                Err(crate::provider::events::EventDeliveryError::Closed) => {
                    self.stream = None;
                    break;
                }
                Err(error) => {
                    self.stream = None;
                    retain_observation_failure(&mut failure, child_delivery_error(error));
                    break;
                }
            }
        }
        match failure {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }
}

/// Preserve observation failures as provider errors across the child event boundary.
fn child_delivery_error(
    error: crate::provider::events::EventDeliveryError,
) -> crate::error::HarnessError {
    match error {
        crate::provider::events::EventDeliveryError::Observation(failure) => {
            crate::provider::ProviderError::Observation(failure).into()
        }
        error => error.into(),
    }
}
