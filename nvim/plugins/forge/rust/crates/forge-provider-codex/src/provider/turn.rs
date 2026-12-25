//! Read native turn results and collect invocation resources.

use super::background::start_background_reader;
use super::callback::handle_native_request;
use super::interrupt::{interrupt_native, interrupt_turn, record_interrupt_attempt};
use super::session::{CodexBinding, RollbackAuthorization};
use super::terminal::stop_background_commands;
use crate::error::{combine_errors, failure};
use crate::events::decode::OptionalField;
use crate::transport::protocol::NativeMessage;
use async_trait::async_trait;
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::session::PromptRequest;
use forge_provider_api::{AdapterActivity, ProviderError, ProviderOperationError};
use serde::Deserialize;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::{Mutex, mpsc};

/// Keep a validated native turn identifier private to the Codex transport boundary.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(super) struct NativeTurnId(String);

impl NativeTurnId {
    /// Create a native identity without allowing an empty protocol correlation target.
    pub(super) fn new(value: impl Into<String>) -> Result<Self, ProviderError> {
        let value = value.into();
        if value.trim().is_empty() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Protocol,
            ));
        }
        Ok(Self(value))
    }
    /// Get the native spelling only when addressing its owning protocol transport.
    pub(super) fn as_str(&self) -> &str {
        &self.0
    }
}

/// Retain native protocol correlation independently of published host identities.
pub(super) struct NativeTurnAddress {
    pub(super) thread_id: String,
    pub(super) turn_id: NativeTurnId,
}

/// Preserve collected canonical evidence for repeated exact-scope interruption.
#[derive(Clone)]
pub(super) struct CollectedInvocation {
    pub(super) address: forge_provider_api::TurnAddress,
    pub(super) completed: forge_provider_api::CompletedTurn,
    pub(super) watermark: forge_provider_api::EventSequence,
}

/// Keep one native response and its cleanup behind the common retained turn runner.
pub(super) struct CodexTurnDriver {
    pub(super) session: Arc<CodexBinding>,
    pub(super) started_at_ms: i64,
    pub(super) early_events: Mutex<Option<crate::transport::rpc::ThreadEventBuffer>>,
    pub(super) native_confirmation: Option<forge_provider_api::ResolvedModel>,
    pub(super) admission_model: Option<forge_provider_api::ResolvedModel>,
    pub(super) invalid_model: bool,
    pub(super) request: Arc<PromptRequest>,
    pub(super) address: forge_provider_api::TurnAddress,
    pub(super) native_address: NativeTurnAddress,
    pub(super) submissions: Arc<Mutex<Vec<forge_provider_api::CoveredInput>>>,
    pub(super) cancel: Mutex<Option<mpsc::UnboundedReceiver<()>>>,
    pub(super) initial_messages: Mutex<Option<Vec<NativeMessage>>>,
    pub(super) cleanup_errors: Arc<Mutex<Vec<ProviderError>>>,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for CodexTurnDriver {
    /// Observe the acknowledged native turn and retain its unique terminal outcome.
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        let _early_events = self.early_events.lock().await.take();
        start
            .publish_started_with_id(
                self.started_at_ms,
                forge_provider_api::TurnId::new(self.native_address.turn_id.as_str())?,
            )
            .await?;
        let instructions = self
            .session
            .normalization
            .lock()
            .await
            .instructions
            .initial(&self.address, &self.session.workspace);
        for instruction in instructions {
            publish_event(&self.session, instruction).await?;
        }
        if let Some(model) = &self.native_confirmation {
            let event = self
                .session
                .normalization
                .lock()
                .await
                .resolve_model(&self.address, model.clone());
            if let Some(event) = event {
                publish_event(&self.session, event).await?;
            }
        }
        if let Some(model) = &self.admission_model {
            let event = self
                .session
                .normalization
                .lock()
                .await
                .resolve_model(&self.address, model.clone());
            if let Some(event) = event {
                publish_event(&self.session, event).await?;
            }
        }
        if self.invalid_model {
            publish_event(
                &self.session,
                crate::events::normalization::invalid_event_warning(
                    &self.address,
                    "Codex reported an invalid model ID in the turn admission.",
                ),
            )
            .await?;
        }
        let cancel =
            self.cancel.lock().await.take().ok_or_else(|| {
                failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
            })?;
        let initial =
            self.initial_messages.lock().await.take().ok_or_else(|| {
                failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
            })?;
        self.read_until_turn_end(cancel, initial).await
    }
    /// Signal the original invocation without touching a successor's native resources.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        let active = self.session.active.lock().await;
        if let Some(active) = active
            .as_ref()
            .filter(|active| active.scope == self.address.scope)
            && active.turn_updates.borrow().is_some()
        {
            active.cancel.send(()).map_err(|source| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderErrorKind::Transport,
                )
                .with_source(source)
            })?;
        }
        Ok(())
    }
    /// Transfer certified background event intake after turn callbacks have joined.
    async fn collect(&self) -> Result<(), ProviderError> {
        if self.session.forced.load(Ordering::Acquire) {
            return combine_errors(std::mem::take(&mut *self.cleanup_errors.lock().await));
        }
        if self
            .session
            .normalization
            .lock()
            .await
            .has_unresolved_commands(&self.address)
        {
            self.session.fenced.store(true, Ordering::Release);
            let error = ProviderError::from(
                ProviderOperationError::new(
                    ProviderOperation::TurnInterrupt,
                    ProviderErrorKind::Runtime,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            );
            let mut retained = self.session.close_failure.lock().await;
            if retained.is_none() {
                *retained = Some(error.clone());
            }
            return Err(error);
        }
        combine_errors(std::mem::take(&mut *self.cleanup_errors.lock().await))?;
        if self.session.rpc.lock().await.transport_lost() {
            return Ok(());
        }
        if let Some(start) = start_background_reader(&self.session).await? {
            let _ = start.send(());
        }
        Ok(())
    }
}

/// Join the exact native worker and publish collection evidence once after its terminal observations.
pub(super) async fn collect_invocation(
    session: Arc<CodexBinding>,
    scope: forge_provider_api::InvocationScope,
    task: Arc<forge_provider_runtime::turn_runner::RetainedTurn>,
) -> Result<(), ProviderError> {
    let result = task.join().await;
    let _settlement = session.settlement_lock.lock().await;
    if let Some(retained) = session.settlements.lock().await.get(&scope) {
        return collection_result(
            &session,
            retained.as_ref().map(|_| ()).map_err(Clone::clone),
        );
    }
    let result = result.map(|completed| CollectedInvocation {
        address: forge_provider_api::TurnAddress {
            scope: scope.clone(),
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id.clone(),
        },
        completed,
        watermark: session.sink.watermark(),
    });
    if result.is_err() {
        session.fenced.store(true, Ordering::Release);
    }
    session
        .settlements
        .lock()
        .await
        .insert(scope.clone(), result.clone());
    // The control socket needs the exact native turn ID until it can interrupt
    // the writer that survived a disconnected turn reader.
    if result.is_err() && session.rpc.lock().await.transport_lost() {
        return collection_result(&session, result.map(|_| ()));
    }
    let mut active = session.active.lock().await;
    if active
        .as_ref()
        .is_some_and(|execution| execution.scope == scope)
    {
        active.take();
    }
    collection_result(&session, result.map(|_| ()))
}

fn collection_result(
    session: &CodexBinding,
    result: Result<(), ProviderError>,
) -> Result<(), ProviderError> {
    if session.forced.load(Ordering::Acquire)
        && result
            .as_ref()
            .is_err_and(|error| error.is_clean_cancellation())
    {
        return Ok(());
    }
    result
}

/// Collect replaced transports without dropping resources whose cleanup failed.
pub(super) async fn collect_retired(session: &CodexBinding) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    let mut rpcs = session.retired_rpcs.lock().await;
    let mut retained_rpcs = Vec::new();
    for rpc in rpcs.drain(..) {
        if let Err(error) = rpc.close().await {
            errors.push(error);
            retained_rpcs.push(rpc);
        }
    }
    *rpcs = retained_rpcs;
    combine_errors(errors)
}

#[derive(Deserialize, Default)]
#[serde(rename_all = "camelCase")]
pub(super) struct NoticeParameters<'a> {
    pub(super) thread_id: Option<&'a str>,
    pub(super) turn_id: Option<&'a str>,
    pub(super) item_id: Option<&'a str>,
    #[serde(borrow)]
    turn: Option<NoticeTurn<'a>>,
}

#[derive(Deserialize)]
struct NoticeTurn<'a> {
    id: Option<&'a str>,
}

impl<'a> NoticeParameters<'a> {
    pub(super) fn turn_id(&self) -> Option<&'a str> {
        self.turn.as_ref().and_then(|turn| turn.id).or(self.turn_id)
    }
}

#[derive(Deserialize)]
struct TurnEndParameters<'a> {
    #[serde(borrow)]
    turn: Option<TurnEndFields<'a>>,
    #[serde(borrow)]
    error: Option<OptionalField<crate::events::retry::Failure<'a>>>,
}

#[derive(Deserialize)]
struct TurnEndFields<'a> {
    #[serde(borrow)]
    error: Option<OptionalField<crate::events::retry::Failure<'a>>>,
}

#[derive(Default)]
struct TurnErrorDetails {
    message: Option<String>,
    category: Option<forge_provider_api::retry::RetryCategory>,
}

impl TurnEndParameters<'_> {
    fn error_details(self) -> TurnErrorDetails {
        let error = self
            .turn
            .map_or(self.error, |turn| turn.error)
            .and_then(OptionalField::known);
        TurnErrorDetails {
            message: error
                .as_ref()
                .and_then(|error| error.message.text())
                .map(str::to_owned),
            category: error
                .as_ref()
                .and_then(crate::events::retry::transient_category),
        }
    }
}

/// Collect the terminal result without cancelling a native turn that is still running.
pub(super) async fn collect_settled_execution(
    session: &Arc<CodexBinding>,
) -> Result<(), ProviderError> {
    let retained = {
        let active = session.active.lock().await;
        active.as_ref().and_then(|execution| {
            execution
                .task
                .as_ref()
                .filter(|task| task.is_finished() || execution.turn_updates.borrow().is_none())
                .map(|task| (execution.scope.clone(), task.clone()))
        })
    };
    if let Some((scope, task)) = retained {
        collect_invocation(session.clone(), scope, task).await?;
    }
    Ok(())
}

pub(super) async fn collect_finished_execution(
    session: &Arc<CodexBinding>,
) -> Result<(), ProviderError> {
    let retained = {
        let active = session.active.lock().await;
        active.as_ref().and_then(|execution| {
            execution
                .task
                .as_ref()
                .filter(|task| task.is_finished())
                .map(|task| (execution.scope.clone(), task.clone()))
        })
    };
    if let Some((scope, task)) = retained {
        collect_invocation(session.clone(), scope, task).await?;
    }
    Ok(())
}

impl CodexTurnDriver {
    /// Read the native turn through its terminal and cleanup boundaries.
    async fn read_until_turn_end(
        &self,
        mut cancel: mpsc::UnboundedReceiver<()>,
        initial_messages: Vec<NativeMessage>,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        let session = &self.session;
        let request = &self.request;
        let address = &self.address;
        let native_address = &self.native_address;
        let mut cancelled = false;
        // Codex acknowledges `turn/start` before its thread state registers the active turn and
        // rejects an interrupt in that window with "no active turn to interrupt". The driver
        // retries such a rejected interrupt once the root `turn/started` notification arrives.
        let mut parent_started = false;
        let mut retry_interrupt_on_start = false;
        let mut native_cleanup_failed = false;
        let mut cleanup_errors = Vec::new();
        let mut descendants = crate::events::descendants::DescendantTracker::default();
        let mut children = super::children::Children::default();
        let native_agents = session.native_agents.load(Ordering::Acquire);
        if native_agents {
            children.threads = std::mem::take(&mut *session.child_threads.lock().await);
        }
        let mut parent_terminal = None::<TurnErrorDetails>;
        let mut root_result = None;
        let mut active_parent_turn = Some(native_address.turn_id.clone());
        let mut queued = std::mem::take(&mut *session.pending_messages.lock().await);
        queued.extend(initial_messages);
        let result = loop {
            if active_parent_turn.is_none()
                && children.settled()
                && (!native_agents || queued.is_empty())
                && let Some(terminal) = parent_terminal.take()
            {
                if children.unlinked() {
                    publish_event(session, crate::events::normalization::invalid_event_warning(
                        address, "Codex child activity omitted because no matching launch arrived before Main completed.",
                    )).await?;
                }
                if native_agents {
                    *session.child_threads.lock().await = children.into_threads();
                }
                break terminal;
            }
            let native = if let Some(message) = queued.pop_front() {
                Ok(message)
            } else {
                tokio::select! {
                    signal = cancel.recv(), if !cancelled => {
                        if signal.is_some() {
                            cancelled = true;
                            children.stop_role_reads();
                            let mut errors = Vec::new();
                            record_interrupt_attempt(interrupt_native(session, &native_address.thread_id, active_parent_turn.as_ref(), &descendants).await, &mut retry_interrupt_on_start, &mut errors);
                            if !errors.is_empty() { native_cleanup_failed = true; cleanup_errors.extend(errors); }
                        }
                        continue;
                    }
                    reply = children.role_reply(), if native_agents && !cancelled => {
                        children.apply_role_reply(reply).await?;
                        continue;
                    }
                    message = async { session.rpc.lock().await.receive().await } => message,
                }
            };
            let mut message = match native {
                Ok(message) => message,
                Err(error) => {
                    if session.runtime.report_exit().await {
                        return Err(ProviderError::Interrupted);
                    }
                    if session.rpc.lock().await.transport_lost() {
                        return Err(close_lost_socket(session, error).await);
                    }
                    return Err(fail_turn_reader(
                        session,
                        "Codex app-server receive during active turn",
                        native_address,
                        &descendants,
                        error,
                        forge_provider_api::ExecutionError::new(forge_provider_api::ExecutionErrorKind::TransportDisconnected),
                    )
                    .await);
                }
            };
            session.mcp_context.lock().await.normalize(&mut message);
            let method = (!message.method.is_empty()).then_some(message.method.as_str());
            let id = message.id.clone();
            let params = NoticeParameters::deserialize(&message.params).unwrap_or_default();
            if native_agents && id.is_none()
                && let (Some(thread), Some(turn)) = (params.thread_id, params.turn_id())
                && children.mismatched_turn(thread, turn)
            {
                publish_event(session, crate::events::normalization::invalid_event_warning(
                    address, "Codex child event named a different turn on an active child thread. Skipped the event.",
                )).await?;
                continue;
            }
            if native_agents && method == Some("thread/started") && id.is_none() {
                children.thread_started(&message, &native_address.thread_id).await?;
                continue;
            }
            if method.is_some_and(|method| method.eq_ignore_ascii_case("error"))
                && params.thread_id.is_none_or(|id| id == native_address.thread_id)
            {
                let result = async {
                    let events = session
                        .normalization
                        .lock()
                        .await
                        .normalize_retained(&message, &session.workspace)
                        .map_err(crate::events::normalization::decode_failure)?
                        .unwrap_or_default();
                    for event in events {
                        publish_event(session, event).await?;
                    }
                    Ok::<(), ProviderError>(())
                }
                .await;
                if let Err(error) = result {
                    return Err(fail_turn_reader(
                        session,
                        "Codex retained activity delivery",
                        native_address,
                        &descendants,
                        error,
                        forge_provider_api::ExecutionError::InvalidRequiredEvent,
                    )
                    .await);
                }
                continue;
            }
            if id.is_none()
                && let Ok(event_address) = crate::events::decode::NativeAddress::deserialize(&message.params)
            {
                let mut warnings = Vec::new();
                let mut lifecycle = match crate::events::decode::agent_lifecycle_list(
                    &message,
                    &message.method,
                    &event_address,
                    &mut warnings,
                ) {
                    Ok(events) => events,
                    Err(_) if native_agents => {
                        warnings.push("Codex collaboration item could not be decoded. Skipped child attribution for this item.");
                        Vec::new()
                    }
                    Err(_) => Vec::new(),
                };
                if native_agents && !lifecycle.is_empty() {
                    session.normalization.lock().await.replay_sensitive = true;
                    let rpc = session.rpc.lock().await;
                    children.link(
                        &rpc,
                        native_address,
                        &request.scope,
                        &params,
                        &mut lifecycle,
                        &mut queued,
                        &mut warnings,
                    );
                }
                if native_agents {
                    for event in children.interactions(native_address, address, &params, &event_address, &message) {
                        publish_event(session, event).await?;
                    }
                }
                if native_agents && !warnings.is_empty()
                    && let (Some(sender), Some(turn)) = (params.thread_id, params.turn_id())
                {
                    use crate::events::normalization::invalid_event_warning;
                    for detail in warnings {
                        if sender == native_address.thread_id && turn == native_address.turn_id.as_str() {
                            publish_event(session, invalid_event_warning(address, detail)).await?;
                        } else if let Some(child) = children.caller(sender, turn) {
                            child.agent.writer().send_wait(invalid_event_warning(child.agent.address(), detail)).await?;
                        }
                    }
                }
                descendants.record_lifecycle(
                    &message.method,
                    &event_address,
                    lifecycle,
                    &native_address.thread_id,
                );
            }
            session.approval_context.update_proposals(&message);
            if method.is_some()
                && let Some(callback_id) = id
            {
                if cancelled || session.is_fenced() {
                    session
                        .rpc
                        .lock()
                        .await
                        .reject_request(&callback_id)
                        .await?;
                    continue;
                }
                let request_thread = params.thread_id;
                let child = request_thread
                    .zip(params.turn_id())
                    .and_then(|(thread, turn)| children.caller(thread, turn));
                if request_thread.is_some_and(|thread| thread != native_address.thread_id)
                    && child.is_none()
                {
                    session
                        .rpc
                        .lock()
                        .await
                        .reject_request(&callback_id)
                        .await?;
                    continue;
                }

                let callback_stage = match method {
                    Some("item/tool/call") => "Codex dynamic tool callback",
                    Some("item/commandExecution/requestApproval") => "Codex command approval callback",
                    Some("item/fileChange/requestApproval") => "Codex file change approval callback",
                    Some("item/permissions/requestApproval") => "Codex permissions approval callback",
                    Some("mcpServer/elicitation/request") => "Codex MCP elicitation callback",
                    _ => "Codex app-server request handling",
                };
                let handled = tokio::select! {
                    biased;
                    signal = cancel.recv(), if !cancelled => {
                        if signal.is_some() {
                            cancelled = true;
                            let mut errors = Vec::new();
                            if let Err(error) = session.rpc.lock().await.reject_request(&callback_id).await { errors.push(error); }
                            record_interrupt_attempt(interrupt_native(session, &native_address.thread_id, active_parent_turn.as_ref(), &descendants).await, &mut retry_interrupt_on_start, &mut errors);
                            if !errors.is_empty() { native_cleanup_failed = true; cleanup_errors.extend(errors); }
                        }
                        Ok(())
                    }
                    handled = handle_native_request(session, request, message, child) => handled,
                };
                if cancelled {
                    children.stop_role_reads();
                }
                if let Err(error) = handled {
                    return Err(fail_turn_reader(
                        session,
                        callback_stage,
                        native_address,
                        &descendants,
                        error,
                        forge_provider_api::lifecycle::ExecutionError::InvalidRequiredEvent,
                    )
                    .await);
                }
                continue;
            }
            let terminal = if params.thread_id == Some(native_address.thread_id.as_str())
                && method == Some("turn/completed")
                && params.turn_id().map(NativeTurnId::new).transpose()? == active_parent_turn
            {
                Some(
                    TurnEndParameters::deserialize(&message.params)
                        .map(TurnEndParameters::error_details)
                        .map_err(|source| {
                            failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
                                .with_source(source)
                        })?,
                )
            } else {
                None
            };
            if let Some(thread_id) = params.thread_id
                && thread_id != native_address.thread_id
            {
                if native_agents {
                    let unsupported = session.normalization.lock().await.normalize_unsupported(&message);
                    if let Some(warning) = unsupported {
                        if let Some(warning) = warning {
                            publish_event(session, warning).await?;
                        }
                        continue;
                    }
                    if method == Some("turn/completed") && !cancelled
                        && active_parent_turn.is_some() && queued.is_empty()
                    {
                        match children.recover_reply(session, thread_id, &message, &mut queued, &mut cancel).await {
                            Ok(true) => {
                                cancelled = true;
                                children.stop_role_reads();
                                let mut errors = Vec::new();
                                record_interrupt_attempt(
                                    interrupt_native(session, &native_address.thread_id, active_parent_turn.as_ref(), &descendants).await,
                                    &mut retry_interrupt_on_start, &mut errors,
                                );
                                if !errors.is_empty() {
                                    native_cleanup_failed = true;
                                    cleanup_errors.extend(errors);
                                }
                            }
                            Ok(false) => {}
                            Err(error) => return Err(fail_turn_reader(
                                session, "Codex child completion reply recovery", native_address, &descendants, error,
                                forge_provider_api::ExecutionError::InvalidRequiredEvent,
                            ).await),
                        }
                    }
                    if let Err(error) = children.route_event(session, thread_id, &message).await {
                        return Err(fail_turn_reader(
                            session, "Codex child turn observation", native_address, &descendants, error,
                            forge_provider_api::ExecutionError::InvalidRequiredEvent,
                        ).await);
                    }
                    if cancelled && method == Some("turn/started")
                        && let Some(turn) = params.turn_id()
                        && children.caller(thread_id, turn).is_some()
                        && let Err(error) = interrupt_turn(session, thread_id, turn, "late_child").await
                    {
                        native_cleanup_failed = true;
                        cleanup_errors.push(error);
                    }
                }
                continue;
            }
            match method {
                Some("turn/started") => {
                    if let Some(turn_id) = params.turn_id() {
                        if turn_id != native_address.turn_id.as_str() {
                            return Err(fail_turn_reader(
                                session,
                                "Codex turn/started reported a different root turn",
                                native_address,
                                &descendants,
                                failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol),
                                forge_provider_api::lifecycle::ExecutionError::UnexpectedExecution,
                            )
                            .await);
                        }
                        active_parent_turn = Some(NativeTurnId::new(turn_id)?);
                        if let Some(execution) = session.active.lock().await.as_mut() {
                            execution.native_turn_id = turn_id.to_owned();
                            execution
                                .turn_updates
                                .send_replace(Some(turn_id.to_owned()));
                        }
                        parent_started = true;
                    }
                }
                Some("turn/completed") => {
                    let completed_id = params.turn_id().map(NativeTurnId::new).transpose()?;
                    if active_parent_turn.is_some() && active_parent_turn == completed_id {
                        active_parent_turn = None;
                    }
                }
                _ => {}
            }
            // Codex announces `turn/started` slightly before the turn accepts interrupts, so a
            // rejected interrupt is retried on each later root notification until it is delivered
            // or the turn completes on its own.
            if parent_started
                && active_parent_turn.is_some()
                && std::mem::take(&mut retry_interrupt_on_start)
            {
                let mut errors = Vec::new();
                record_interrupt_attempt(
                    interrupt_native(
                        session,
                        &native_address.thread_id,
                        active_parent_turn.as_ref(),
                        &descendants,
                    )
                    .await,
                    &mut retry_interrupt_on_start,
                    &mut errors,
                );
                if !errors.is_empty() {
                    native_cleanup_failed = true;
                    cleanup_errors.extend(errors);
                }
            }
            let mut normalization = session.normalization.lock().await;
            let output = match normalization.normalize(&message, &session.workspace) {
                Ok(events) => events,
                Err(error) => {
                    drop(normalization);
                    return Err(fail_turn_reader(
                        session,
                        "Codex root event normalization",
                        native_address,
                        &descendants,
                        crate::events::normalization::decode_failure(error),
                        forge_provider_api::lifecycle::ExecutionError::InvalidRequiredEvent,
                    )
                    .await);
                }
            };
            if let Some(outcome) = normalization.terminal_evidence(address) {
                root_result = Some(outcome);
            }
            drop(normalization);
            for event in output {
                if let Err(error) = publish_event(session, event).await {
                    return Err(fail_turn_reader(
                        session,
                        "Codex root event publication",
                        native_address,
                        &descendants,
                        error,
                        forge_provider_api::lifecycle::ExecutionError::EventStreamClosed,
                    )
                    .await);
                }
            }
            if let Some(terminal) = terminal {
                parent_terminal.get_or_insert(terminal);
            }
        };

        session.finish_first_turn();
        session
            .pending_messages
            .lock()
            .await
            .extend(queued);
        if let Some(execution) = session.active.lock().await.as_mut() {
            execution.turn_updates.send_replace(None);
        }

        let covered_inputs = self.submissions.lock().await.clone();
        let (native_outcome, completed_at_ms) = match root_result {
            Some(outcome) => outcome,
            None => {
                return Err(fail_turn_reader(
                    session,
                    "Codex turn/completed lacked terminal evidence",
                    native_address,
                    &descendants,
                    crate::events::normalization::protocol_error(
                        "Codex turn/completed lacked terminal evidence",
                    ),
                    forge_provider_api::lifecycle::ExecutionError::InvalidRequiredEvent,
                )
                .await);
            }
        };
        let native_outcome = match native_outcome {
            forge_provider_api::turn::TurnOutcome::Failed { error, retry: _ } => {
                let category = result.category;
                let replay_sensitive = session.normalization.lock().await.replay_sensitive;
                let permitted = category.filter(|_| !replay_sensitive);
                let retry = match permitted {
                    Some(_) => forge_provider_api::turn::RetryDecision::Allowed { retry_after: None },
                    None => forge_provider_api::turn::RetryDecision::NotAllowed,
                };
                forge_provider_api::turn::TurnOutcome::Failed { error, retry }
            }
            outcome @ (forge_provider_api::turn::TurnOutcome::Completed { .. }
            | forge_provider_api::turn::TurnOutcome::Interrupted
            | forge_provider_api::turn::TurnOutcome::Unknown) => outcome,
        };
        if cancelled
            && matches!(
                native_outcome,
                forge_provider_api::turn::TurnOutcome::Interrupted
            )
            && covered_inputs.as_slice()
                == [forge_provider_api::CoveredInput::new(
                    request.submission_id.clone(),
                    request.attempt_id.clone(),
                )]
            && !native_cleanup_failed
        {
            *session.rollback.lock().await = Some(RollbackAuthorization {
                thread_id: native_address.thread_id.clone(),
                scope: request.scope.clone(),
                turn_id: native_address.turn_id.clone(),
                submission_id: request.submission_id.clone(),
                attempt_id: request.attempt_id.clone(),
            });
        }
        if native_cleanup_failed {
            self.cleanup_errors.lock().await.extend(cleanup_errors);
        }
        forge_provider_api::TurnResult::new(
            native_outcome,
            completed_at_ms,
            None,
            covered_inputs,
            session.normalization.lock().await.final_usage(address),
            Some(
                forge_provider_api::CheckpointId::new(native_address.turn_id.as_str()).map_err(
                    |source| {
                        failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
                            .with_source(source)
                    },
                )?,
            ),
        )
        .map(|turn| turn.with_failure_message(result.message))
        .map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(source)
        })
    }
}

async fn close_lost_socket(session: &CodexBinding, cause: ProviderError) -> ProviderError {
    if let Some(execution) = session.active.lock().await.as_ref() {
        execution.turn_updates.send_replace(None);
    }
    let failure = forge_provider_api::ExecutionError::new(
        forge_provider_api::ExecutionErrorKind::TransportDisconnected,
    )
    .at_provider_stage("Codex binding socket disconnected", &cause);
    let error = super::background::invalidate_after_reader_failure(session, cause, failure).await;
    ProviderError::Interrupted.with_source(error)
}

async fn fail_turn_reader(
    session: &CodexBinding,
    stage: &'static str,
    native_address: &NativeTurnAddress,
    descendants: &crate::events::descendants::DescendantTracker,
    primary: ProviderError,
    failure_kind: forge_provider_api::lifecycle::ExecutionError,
) -> ProviderError {
    if session.forced.load(Ordering::Acquire)
        && matches!(
            &primary,
            ProviderError::Failure { failure, .. }
                if matches!(failure.kind(), ProviderErrorKind::Transport | ProviderErrorKind::BindingClosed)
        )
    {
        // Forced termination closes this turn's connection. Retain the disconnect as
        // context for cancellation so later shutdowns don't replay it as a cleanup failure.
        return ProviderError::Cancelled.with_source(primary);
    }
    let failure_kind = failure_kind.at_provider_stage(stage, &primary);
    let mut errors = vec![primary];
    let mut active_turns = descendants.active_turns();
    active_turns.push((
        native_address.thread_id.clone(),
        Some(native_address.turn_id.as_str().to_owned()),
    ));
    for (thread_id, turn_id) in active_turns {
        if let Some(turn_id) = turn_id
            && let Err(error) = interrupt_turn(session, &thread_id, &turn_id, "observation_loss").await
        {
            errors.push(error);
        }
    }
    if let Err(error) = stop_background_commands(session).await {
        errors.push(error);
    }

    session.fenced.store(true, Ordering::Release);
    if let Some(execution) = session.active.lock().await.as_mut() {
        execution.turn_updates.send_replace(None);
    }
    session
        .sink
        .fail(events::EventSendError::Execution(failure_kind));
    combine_errors(errors).expect_err("observation loss always preserves a primary failure")
}

/// Deliver restricted activity through the writer retained for the exact original object owner.
pub(super) async fn publish_event(
    session: &CodexBinding,
    event: AdapterActivity,
) -> Result<(), ProviderError> {
    let writer = session.sink.activity_writer();
    let address = session.normalization.lock().await.activity_address(&event);
    let writer = match address {
        Some(address) => writer.register_child_turn(address)?,
        None => writer,
    };
    writer.send_wait(event).await.map_err(ProviderError::from)
}
