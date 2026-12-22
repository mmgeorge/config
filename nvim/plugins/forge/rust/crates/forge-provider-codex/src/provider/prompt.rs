//! Prepare a new turn and retain its owner through native admission.

use super::CodexProvider;
use super::background::{
    invalidate_background_observer, start_background_reader, stop_background_reader,
};
use super::callback::handle_native_request;
use super::configure::{resolve_model, validate_model_selection};
use super::input::{
    fence_unobserved_acceptance, joined, native_input_id, record_receipt_failure, user_text,
};
use super::recovery::delivery_token;
use super::session::{
    ActiveExecution, AdmittingInput, CodexBinding, TurnReply, TurnReplyModel, resolve_native_model,
};
use super::turn::{
    CodexTurnDriver, NativeTurnAddress, NativeTurnId, NoticeParameters, collect_finished_execution,
    collect_invocation,
};
use crate::error::{combine_primary, failure};
use crate::security::CodexSecurity;
use crate::transport::protocol::NativeMessage;
use crate::transport::requests;
use crate::transport::rpc::PendingRequest;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::input::PromptInput;
use forge_provider_api::session::{BindingId, InputAcceptance, PromptRequest};
use forge_provider_runtime::error::{LockUnpoisoned, now_ms};
use serde::Deserialize;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::{Mutex, mpsc, watch};

impl CodexProvider {
    pub(super) async fn submit(
        &self,
        binding: &BindingId,
        request: PromptRequest,
        operation_id: String,
        pending: &forge_provider_runtime::pending_input::PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        let session = self.binding(binding).await?;
        session.check_input_admission(ProviderOperation::TurnStart)?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        if session.stream.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if request.scope.thread_id != session.owner
            || request.receipt.id() != &request.submission_id
            || request.receipt.attempt_id()? != request.attempt_id
            || !request.dispatch.matches(
                binding,
                &request.scope,
                &request.submission_id,
                &request.attempt_id,
            )
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        validate_model_selection(&request.configuration.model)?;
        let security = CodexSecurity::new(&request.configuration.access)?;
        if session.isolated
            && (!request.tools.is_empty()
                || request.tool_endpoint.is_some()
                || !matches!(
                    request.input.kind(),
                    forge_provider_api::forge::TurnKind::Background {
                        input: PromptInput::Text(_)
                    } | forge_provider_api::forge::TurnKind::UserMessage {
                        input: PromptInput::Text(_)
                    }
                )
                || !request.recovered_inputs.is_empty())
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Policy,
            ));
        }
        let _admission = tokio::select! {
            biased;
            () = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart).expect_err("preparation cancellation is sticky")),
            admission = session.admission.lock() => admission,
        };
        pending.check_admission(ProviderOperation::TurnStart)?;
        crate::operation::check()?;
        session.check_input_admission(ProviderOperation::TurnStart)?;
        collect_finished_execution(&session).await?;
        let mut active = session.active.lock().await;
        if active.is_some() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let admitting = Arc::new(AdmittingInput {
            scope: request.scope.clone(),
            operation_id,
            native_may_exist: AtomicBool::new(false),
            cancel: AtomicBool::new(false),
            done: watch::channel(false).0,
        });
        *session.admitting.lock().await = Some(admitting.clone());
        pending.registered();
        stop_background_reader(&session).await?;
        tokio::select! {
            biased;
            () = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart).expect_err("preparation cancellation is sticky")),
            result = request.turn_control.before_send(&request.scope) => result?,
        }
        session
            .normalization
            .lock()
            .await
            .bind(Some(request.scope.clone()));
        session.rollback.lock().await.take();
        // Codex carries `<permissions>`, `<instructions>`, and `<task>` in one developer message;
        // the turn's data elements start the user input, followed by the user's own words.
        let blocks = request.blocks(forge_provider_api::forge::ContextChannel::DeveloperMessage);
        let current = joined([blocks.user.clone(), user_text(&request.input)]);
        let recovered = request
            .recovered_inputs
            .iter()
            .map(|recovered| (&recovered.input, user_text(&recovered.input)));
        let prompt = forge_provider_api::input::recovered_text(&current, recovered);
        let attachments = request
            .recovered_inputs
            .iter()
            .flat_map(|recovered| recovered.attachments.iter())
            .chain(request.attachments.iter());
        let mut native_input = crate::attachments::input(prompt, attachments);
        for recovered in &request.recovered_inputs {
            if let Some(PromptInput::Skill { name, .. }) = recovered.input.user_input() {
                let rpc = session.rpc.lock().await;
                let resources = session.resources.lock().await;
                let path = unless_cancelled(
                    pending,
                    resources.skill_path(&rpc, &session.workspace, name),
                )
                .await?;
                native_input.push(crate::attachments::Input::Skill {
                    name: name.to_owned(),
                    path,
                });
            }
        }
        if let Some(PromptInput::Skill { name, .. }) = request.input.user_input() {
            let rpc = session.rpc.lock().await;
            let resources = session.resources.lock().await;
            let path = unless_cancelled(
                pending,
                resources.skill_path(&rpc, &session.workspace, name),
            )
            .await?;
            native_input.push(crate::attachments::Input::Skill {
                name: name.to_owned(),
                path,
            });
        }
        let rpc = session.rpc.lock().await;
        let model = unless_cancelled(
            pending,
            resolve_model(
                &rpc,
                &request.configuration.model,
                ProviderOperation::TurnStart,
            ),
        )
        .await?;
        drop(rpc);
        // Harness tracks which standing sections the conversation already accepted, so the
        // developer message is empty when nothing changed and the input has no instructions.
        let developer = Some(blocks.lead)
            .filter(|block| !block.is_empty())
            .into_iter()
            .collect::<Vec<_>>();
        let thread_id = session.history_id();
        let rpc = session.rpc.lock().await;
        let mut turn_context = session.turn_context.lock().await;
        let injected = unless_cancelled(
            pending,
            turn_context.deliver(&rpc, &thread_id, &developer, || {
                // An injection persists native history, so the thread can no longer be
                // replaced as unused even if the turn never starts.
                session.history.lock_unpoisoned().establish();
            }),
        )
        .await?;
        drop(turn_context);
        drop(rpc);
        if !injected {
            // Without developer injection, the instruction block starts the user input instead.
            native_input.insert(
                0,
                crate::attachments::Input::Text {
                    text: developer.concat(),
                },
            );
        }
        let native_agents = session.native_agents.load(Ordering::Acquire);
        if native_agents && !model.supports_v2 {
            return Err(failure(ProviderOperation::TurnStart, ProviderFailureKind::Policy));
        }
        let params = requests::StartTurn::new(
            thread_id.as_str(),
            native_input,
            native_input_id(&request.submission_id, &request.attempt_id),
            &model,
            &session.system_instructions,
            security.turn(&session.workspace, session.isolated, session.background),
            native_agents,
        );
        let native_confirmation = session
            .native_confirmation
            .lock()
            .await
            .as_ref()
            .filter(|confirmation| confirmation.model_id.as_str() == model.model)
            .cloned();
        let token = delivery_token(
            &session,
            &request.submission_id,
            &request.attempt_id,
            ProviderOperation::TurnStart,
        )?;
        if let Err(error) = request.receipt.clone().record_sending(Some(token)).await {
            return Err(record_receipt_failure(request.receipt.clone(), error).await);
        }
        if let Err(error) = pending.check_admission(ProviderOperation::TurnStart) {
            request
                .receipt
                .clone()
                .record_rejected(error.clone())
                .await?;
            return Err(error);
        }
        session.history.lock_unpoisoned().establish();
        admitting.native_may_exist.store(true, Ordering::Release);
        let route_candidates = session.rpc.lock().await.route_candidates();
        let pending_request = match session
            .rpc
            .lock()
            .await
            .send_request("turn/start", params)
            .await
        {
            Ok(pending_request) => pending_request,
            Err(error) => {
                if matches!(&error, ProviderError::Failure { failure, .. } if failure.phase() == forge_provider_api::ProviderPhase::Admission && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
                {
                    admitting.native_may_exist.store(false, Ordering::Release);
                    request
                        .receipt
                        .clone()
                        .record_rejected(error.clone())
                        .await?;
                    return Err(ProviderError::PreparationFailed(Box::new(error)));
                }
                return Err(record_receipt_failure(request.receipt.clone(), error).await);
            }
        };
        request.dispatch.confirm();
        let request = Arc::new(request);
        let NativeAdmission {
            turn_id,
            initial_messages,
            model: admission_model,
            invalid_model,
            started_at_ms: native_started_at_ms,
        } = match await_admission(&session, &request, pending_request).await {
            Ok(admitted) => admitted,
            Err(error) => {
                if matches!(&error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::Rejected && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
                {
                    admitting.native_may_exist.store(false, Ordering::Release);
                    request
                        .receipt
                        .clone()
                        .record_rejected(error.clone())
                        .await?;
                    return Err(ProviderError::PreparationFailed(Box::new(error)));
                }
                return Err(record_receipt_failure(request.receipt.clone(), error).await);
            }
        };
        let accepted_token = match delivery_token(
            &session,
            &request.submission_id,
            &request.attempt_id,
            ProviderOperation::TurnStart,
        ) {
            Ok(token) => token,
            Err(error) => {
                return Err(fence_unobserved_acceptance(
                    &session,
                    &request,
                    Some(turn_id.as_str()),
                    error,
                )
                .await);
            }
        };
        if let Err(error) = request
            .receipt
            .clone()
            .record_accepted(Some(accepted_token))
            .await
        {
            let error = record_receipt_failure(request.receipt.clone(), error).await;
            return Err(fence_unobserved_acceptance(
                &session,
                &request,
                Some(turn_id.as_str()),
                error,
            )
            .await);
        }
        let native_address = NativeTurnAddress {
            thread_id: session.history_id().as_str().to_owned(),
            turn_id: NativeTurnId::new(turn_id.clone())?,
        };
        session.rpc.lock().await.bind_turn(&native_address.thread_id, native_address.turn_id.as_str());
        let address = match session.normalization.lock().await.admit_turn(
            &native_address.thread_id,
            native_address.turn_id.as_str(),
            &request.scope,
        ) {
            Ok(address) => address,
            Err(error) => {
                return Err(fence_unobserved_acceptance(
                    &session,
                    &request,
                    Some(turn_id.as_str()),
                    error,
                )
                .await);
            }
        };
        let (cancel, receiver) = mpsc::unbounded_channel();
        if admitting.cancel.load(Ordering::Acquire) || session.is_fenced() {
            let _ = cancel.send(());
        }
        let (turn_updates, _) = watch::channel(Some(turn_id.clone()));
        let submissions = Arc::new(Mutex::new(request.input_coverage()));
        let cleanup_errors = Arc::new(Mutex::new(Vec::new()));
        let active_execution = ActiveExecution {
            scope: request.scope.clone(),
            native_turn_id: turn_id,
            turn_updates,
            submissions: submissions.clone(),
            request: request.clone(),
            cancel,
            task: None,
            cleanup_errors: cleanup_errors.clone(),
        };
        *active = Some(active_execution);
        let accepted_submission_id = request.submission_id.clone();
        let dispatched = request.dispatch.clone();
        let task = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
            Arc::new(CodexTurnDriver {
                session: session.clone(),
                started_at_ms: native_started_at_ms,
                route_candidates: Mutex::new(route_candidates),
                native_confirmation,
                admission_model,
                invalid_model,
                request,
                address: address.clone(),
                native_address,
                submissions,
                cancel: Mutex::new(Some(receiver)),
                initial_messages: Mutex::new(Some(initial_messages)),
                cleanup_errors,
            }),
            session.sink.clone(),
            address,
        )?);
        active.as_mut().expect("active execution was inserted").task = Some(task.clone());
        let collector_session = session.clone();
        let collector_scope = active
            .as_ref()
            .expect("active execution was inserted")
            .scope
            .clone();
        let started = task.clone();
        drop(active);
        let collector = tokio::spawn(async move {
            collect_invocation(collector_session, collector_scope, task).await
        });
        session.collectors.lock().await.push(
            forge_provider_runtime::retained_task::RetainedTask::new(
                ProviderOperation::TurnStart,
                collector,
            ),
        );
        started.started().await?;
        dispatched.confirm();
        Ok(InputAcceptance {
            submission_id: accepted_submission_id,
        })
    }

    /// Complete pending-admission bookkeeping even if every observer has stopped awaiting input acceptance.
    pub(super) async fn submit_input(
        &self,
        binding: &BindingId,
        request: PromptRequest,
        pending: forge_provider_runtime::pending_input::PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        let scope = request.scope.clone();
        let operation_id = crate::operation::current()
            .expect("input submission has an operation owner")
            .context
            .id()
            .as_str()
            .to_owned();
        let mut result = self
            .submit(binding, request, operation_id.clone(), &pending)
            .await;
        drop(pending);
        if let Ok(session) = self.binding(binding).await {
            let mut admitting = session.admitting.lock().await;
            if admitting
                .as_ref()
                .is_some_and(|admitting| admitting.operation_id == operation_id)
            {
                if let Err(error) = &result {
                    let native_may_exist = admitting.as_ref().is_some_and(|admitting| {
                        admitting.native_may_exist.load(Ordering::Acquire)
                    });
                    if native_may_exist {
                        session.fenced.store(true, Ordering::Release);
                        session
                            .settlements
                            .lock()
                            .await
                            .entry(scope.clone())
                            .or_insert_with(|| Err(error.clone()));
                    } else if !session.is_fenced() {
                        // No native invocation was installed. Restore observation of prior
                        // background work before publishing no-future-registration to cancel.
                        let restored = match start_background_reader(&session).await {
                            Ok(Some(start)) => start.send(()).map_err(|_| {
                                failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
                                    .with_source(crate::error::CodexError::ProtocolInvariant(
                                        "background reader start receiver was dropped",
                                    ))
                            }),
                            Ok(None) => Ok(()),
                            Err(error) => Err(error),
                        };
                        if let Err(restore_error) = restored {
                            let restore_error = invalidate_background_observer(
                                &session,
                                restore_error,
                                forge_provider_api::ExecutionFault::CompletionUnconfirmed,
                            )
                            .await;
                            result = Err(combine_primary(error.clone(), restore_error));
                        }
                    }
                }
                if let Some(admitting) = admitting.take() {
                    admitting.done.send_replace(true);
                }
            }
        }
        // Native observation can notice interruption and finish before the retained
        // supervisor selects its interruption hook. This worker still owns collection
        // of a dispatched attempt whose native turn identity never became available.
        let interrupted = crate::operation::current().is_some_and(|native| {
            native.changed()
                && native
                    .context
                    .check_admission(ProviderOperation::TurnStart)
                    .is_err()
        });
        if result.is_err() && interrupted {
            let cleanup =
                crate::operation::cleanup(self.collect_interrupted_input(binding, &scope)).await;
            return match (result, cleanup) {
                (Err(primary), Err(secondary)) => Err(combine_primary(primary, secondary)),
                (result, Ok(())) => result,
                (Ok(_), Err(error)) => Err(error),
            };
        }
        result
    }
}

/// Await one turn-start preparation request unless the input's cancellation arrives first.
///
/// Before `turn/start`, preparation asks the runtime for its model list, resolves skill paths,
/// and injects the turn's context items. A loaded runtime can take many seconds to answer, and
/// `cancel_invocation` waits for the preparing input to finish, so an unraced request held a
/// cancelled turn's stop until the runtime answered. No `turn/start` has been written while these
/// run, so abandoning the reply leaves no native turn; the runtime's late answer finds no waiter.
/// An injection that may still land has already marked the thread's history as established.
async fn unless_cancelled<Output>(
    pending: &forge_provider_runtime::pending_input::PendingInput,
    request: impl std::future::Future<Output = Result<Output, ProviderError>>,
) -> Result<Output, ProviderError> {
    tokio::select! {
        biased;
        () = pending.cancelled() => Err(pending
            .check_admission(ProviderOperation::TurnStart)
            .expect_err("preparation cancellation is sticky")),
        result = request => result,
    }
}

/// Preserve positively observed start identity and model metadata independently of receipt persistence.
struct NativeAdmission {
    turn_id: String,
    initial_messages: Vec<NativeMessage>,
    model: Option<forge_provider_api::ResolvedModel>,
    invalid_model: bool,
    started_at_ms: i64,
}

/// Observe exact native admission without making cancellation depend on its RPC acknowledgement.
async fn await_admission(
    session: &CodexBinding,
    request: &Arc<PromptRequest>,
    pending: PendingRequest,
) -> Result<NativeAdmission, ProviderError> {
    let rpc = session.rpc.lock().await.shared();
    let request_id = pending.id;
    let response = rpc.wait_response::<TurnReply>(pending, ProviderOperation::TurnStart);
    tokio::pin!(response);
    let thread_id = session.history_id();
    let mut initial_messages = Vec::new();
    loop {
        tokio::select! {
            result = &mut response => {
                let result = result?;
                let result = result.map_err(|source| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source))?;
                let (nested_id, nested_model) = result.turn.map(|turn| (turn.id, turn.model)).unwrap_or_default();
                let turn_id = result.turn_id.or(nested_id).filter(|id| !id.is_empty()).ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
                let (model, invalid_model) = admitted_model([nested_model, result.model]);
                return Ok(NativeAdmission { turn_id, initial_messages, model, invalid_model, started_at_ms: now_ms() });
            }
            message = rpc.receive() => {
                let message = message?;
                let method = Some(message.method.as_str());
                let id = message.id.as_ref();
                if method == Some("account/chatgptAuthTokens/refresh") && id.is_some() {
                    handle_native_request(session, request, message, None).await?;
                    continue;
                }
                let params = NoticeParameters::deserialize(&message.params).unwrap_or_default();
                let turn_id = if method == Some("turn/started")
                    && params.thread_id == Some(thread_id.as_str()) {
                    params.turn_id().filter(|id| !id.is_empty()).map(str::to_owned)
                } else { None };
                initial_messages.push(message);
                if let Some(turn_id) = turn_id {
                    // Admission owns a previously settled slot and its sole ordered reader. The preceding
                    // invocation's start precedes its consumed terminal; no successor or goal scheduler
                    // can create another start while this exact attempt owns the admission mutex.
                    rpc.abandon_response(request_id).await;
                    return Ok(NativeAdmission { turn_id, initial_messages, model: None, invalid_model: false, started_at_ms: now_ms() });
                }
            }
        }
    }
}

fn admitted_model(
    models: [TurnReplyModel; 2],
) -> (Option<forge_provider_api::ResolvedModel>, bool) {
    let mut invalid = false;
    for model in models {
        match model {
            TurnReplyModel::Absent => {}
            TurnReplyModel::Null => break,
            TurnReplyModel::Model(model) => {
                match resolve_native_model(Some(&model), ProviderOperation::TurnStart) {
                    Ok(model) => return (model, invalid),
                    Err(_) => invalid = true,
                }
            }
            TurnReplyModel::Invalid(_) => invalid = true,
        }
    }
    (None, invalid)
}
