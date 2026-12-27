//! Apply turn wakes for the session loop.

use super::super::editor_updates::send_updates;
use super::super::*;
use super::super::cleanup::StoppedTurn;
use crate::session::checkpoint_settlement::FinalCheckpointJob;
use crate::session::provider::ProviderError;
use crate::session::updates::SessionUpdate;
use crate::session::turn_interrupt::TurnInterrupt;

/// Report whether the provider received the prompt.
pub(in crate::session::run) fn record_send(runner: &mut SessionLoop, id: uuid::Uuid) {
    let Some(input) = runner.running_input.as_mut().filter(|input| input.id == id) else {
        return;
    };
    input.mark_send_reported();
    match input.send_result() {
        Some(Ok(_)) => report_confirmed_send(runner),
        Some(Err(_)) => {
            if let Some(command) = runner.command.as_mut() {
                command.input_send_unconfirmed(id);
            }
        }
        None => {}
    }
}

/// Tell the waiting input and command once the provider has the prompt.
pub(in crate::session::run) fn report_confirmed_send(runner: &mut SessionLoop) {
    let Some(input) = &runner.running_input else {
        return;
    };
    let Some(Ok(confirmation)) = input.send_result() else {
        return;
    };
    if let Some(prompt) = runner.inputs.prompt.as_mut() {
        prompt.confirm_input_send(input.id);
    }
    if let Some(command) = runner.command.as_mut() {
        command.confirm_input_send(input.id, &confirmation);
    }
}

/// Apply a provider event or send the next editor update.
pub(in crate::session::run) async fn handle(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    wake: ExchangeWake,
) {
    let event = match wake {
        // Committed output can outlive its input during failure collection.
        ExchangeWake::Update(update) => {
            send_updates(&mut runner.queue.commands, [*update], &env.services, step).await;
            return;
        }
        ExchangeWake::Event(event) => *event,
    };
    report_confirmed_send(runner);
    let Some(input) = runner.running_input.as_mut() else {
        if let ExchangeEvent::ToolCallback(request) = event {
            request.reject(ProviderError::MutationUnconfirmed);
        }
        return;
    };
    let SessionContext { live, session_id, services, .. } = env;
    let progress = match runner.inputs.submissions.record_acceptance(services) {
        Ok(()) => {
            input
                .update(env, event, runner.queue.commands.storage_unavailable())
                .await
        }
        Err(error) => {
            services.provider_slot.close();
            runner.queue.commands.retention_failed(session_id, step);
            match event {
                ExchangeEvent::ToolCallback(request) => {
                    request.reject(
                        ProviderError::MutationUnconfirmed,
                    );
                }
                event => input.keep_unapplied(event),
            }
            Err(error.into())
        }
    };
    let (error, end) = match progress {
        Ok(ExchangeProgress::Waiting) => return,
        Ok(ExchangeProgress::Finished(result)) => return finish_turn(runner, env, step, result).await,
        Ok(ExchangeProgress::Failed(error, action)) => {
            (error, InputEnd::Closed(action))
        }
        Err(error) => {
            let live = live.lock().await;
            let target = input
                .request
                .as_ref()
                .and_then(|request| request.interrupt_target());
            let interrupt = TurnInterrupt::select(target, None, &live, services);
            (error, InputEnd::Unhandled(interrupt))
        }
    };
    collect_failed_turn(runner, env, error, end);
}

/// Publish committed settings before releasing the provider for the next turn.
async fn finish_turn(runner: &mut SessionLoop, env: &SessionContext, step: u64, result: Box<ExchangeResult>) {
    let services = &env.services;
    let input = runner
        .running_input
        .take()
        .expect("active input produced settlement");
    // A turn that settles before its handoff began never reached the
    // provider. Its failure is the cause the waiting command reports.
    let unsent = !input.prompt_started();
    let RunningInput {
        id,
        provider_permit,
        ..
    } = input;
    let catalog = env.live.lock().await.provider_session_settings();
    let outcome = match catalog {
        Ok(catalog) => {
            services.provider.publish(catalog).await;
            Ok(result)
        }
        Err(error) => {
            services.provider_slot.close();
            Err(error)
        }
    };
    drop(provider_permit);
    if let Some(command) = runner.command.as_mut() {
        let refusal = match &outcome {
            _ if !unsent => None,
            Err(error) => Some(format!("{error:#}")),
            Ok(result) => result
                .response
                .as_ref()
                .err()
                .map(ToString::to_string),
        };
        match refusal {
            Some(cause) => command.input_send_refused(id, cause),
            None => command.input_send_unconfirmed(id),
        }
    }
    resolve_turn(&mut runner.inputs, id, outcome, env, step);
    // Readiness answers Waiting while provider work is active, so input
    // requeued during this turn needs a wake once the turn releases execution.
    services.view.input.changed.notify_one();
}

fn collect_failed_turn(runner: &mut SessionLoop, env: &SessionContext, error: crate::HarnessError, end: InputEnd) {
    let input = runner.running_input.take().expect("active input produced this failure");
    if let Some(command) = runner.command.as_mut() {
        if input.prompt_started() {
            command.input_send_unconfirmed(input.id);
        } else {
            command.input_send_refused(input.id, format!("{error:#}"));
        }
    }
    runner.provider.begin_stop(&env.services);
    runner.cleanup.turns.spawn(finish_ended_input(
        Some(input), error, end, env.services.view.approvals.clone(), env.session_id.clone(),
    ));
}

/// Settle the matching input, or publish the remaining updates of an independent turn.
fn resolve_turn(
    inputs: &mut Inputs,
    id: uuid::Uuid,
    outcome: Result<Box<ExchangeResult>>,
    env: &SessionContext,
    step: u64,
) {
    if let Some(prompt) = &mut inputs.prompt
        && prompt.turn_id() == Some(id)
    {
        prompt.complete_turn(outcome);
        return;
    }
    if let Ok(result) = outcome
        && let Err(error) = env.services.editor.send_batch(result.events)
    {
        tracing::warn!(session = %env.session_id, step, %error, "failed to send final editor events");
    }
}

/// Release the reserved provider slot and report why the queued turn cannot start.
pub(in crate::session::run) fn reject_queued_turn(runner: &mut SessionLoop, reason: &str, env: &SessionContext, step: u64) {
    let Some(turn) = runner.queued_turn.take() else {
        return;
    };
    tracing::debug!(session = %env.session_id, step, %turn.id, reason, "rejecting queued prompt");
    resolve_turn(&mut runner.inputs, turn.id, Err(crate::HarnessError::Rejected(reason.to_owned())), env, step);
}

/// Apply the collected result of a failed turn.
pub(in crate::session::run) async fn finish_ended_turn(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    ended: Result<EndedInput, tokio::task::JoinError>,
) {
    let mut ended = match ended {
        Ok(ended) => ended,
        Err(error) => return lost_cleanup(runner, env, step, error),
    };
    // A failed editor send can leave committed settings in the remainder of the batch.
    let mut updates = std::mem::take(&mut ended.updates).into_iter();
    send_updates(&mut runner.queue.commands, updates.by_ref(), &env.services, step).await;
    if let Some(catalog) = updates.rev().find_map(|update| match update {
        SessionUpdate::Configuration { catalog, .. } => Some(catalog),
        _ => None,
    }) {
        env.services.provider.publish(*catalog).await;
    }
    let mut finalization = None;
    if let Some(stop) = &mut ended.stop {
        match advance_stopped_close(env, ended.input.as_mut(), stop).await {
            Ok(Some(job)) => {
                // Keep taking commands while Git captures the cancelled exchange.
                runner.cleanup.turns.spawn(async move {
                    ended.stop.as_mut().expect("closing a stopped turn").closing_capture = Some(job.run().await);
                    ended
                });
                return;
            }
            Ok(None) => {}
            Err(error) => {
                finalization = Some(error.context("finish stopped exchange"));
                ended.action = RecoveryAction::Block(BlockReason::Storage);
            }
        }
    }
    settle_failed_turn(runner, env, step, ended, finalization);
}

fn settle_failed_turn(runner: &mut SessionLoop, env: &SessionContext, step: u64, ended: EndedInput, finalization: Option<crate::HarnessError>) {
    let session_id = &env.session_id;
    let EndedInput { action, input, original, cleanup, stop, .. } = ended;
    let action = action.settled(cleanup.as_ref().err(), finalization.as_slice());
    if let Some(stop) = &stop {
        if stop.retired {
            publish_retirement(env, step, &cleanup);
        }
        if matches!(action, RecoveryAction::Block(_)) {
            report_stop_failure(&env.services, &cleanup, finalization.as_ref());
        }
    }
    let mut error = match cleanup {
        Ok(()) => original,
        Err(error) => original.with_secondary(error),
    };
    if let Some(failure) = finalization {
        // Stop may have already acknowledged the caller before collection.
        tracing::error!(session_id, step, error = %format_args!("{failure:#}"), "stopped work finalization failed");
        error = error.with_secondary(failure);
    }
    if action == RecoveryAction::ReplaceSession {
        tracing::warn!(session_id, step, error = %format_args!("{error:#}"), "request failure requires session replacement");
    }
    let failed = if let Some(input) = input {
        resolve_turn(&mut runner.inputs, input.id, Err(error), env, step);
        FailedWork::Turn(Box::new(input))
    } else {
        FailedWork::Unknown
    };
    if let Some(stop) = stop {
        if let Some((code, reason)) = stop.failure {
            tracing::warn!(session_id, step, cause = code, "reject prompts waiting on failed interruption");
            reject_queued_turn(runner, &reason, env, step);
        }
        if !stop.retired && action == RecoveryAction::Keep {
            env.services.cancellation.arm();
        }
    }
    handlers::restart::recover_after_failure(runner, env, step, failed, action);
}

/// Losing the collection result also loses proof that tool changes were saved.
fn lost_cleanup(runner: &mut SessionLoop, env: &SessionContext, step: u64, error: tokio::task::JoinError) {
    let session_id = &env.session_id;
    tracing::error!(session_id, step, %error, "request collection worker failed");
    if let Some(prompt) = &mut runner.inputs.prompt
        && let Some(id) = prompt.turn_id()
        && runner.queued_turn.as_ref().is_none_or(|turn| turn.id != id)
        && runner.running_input.as_ref().is_none_or(|turn| turn.id != id)
    {
        prompt.complete_turn(Err(error.into()));
    }
    handlers::restart::recover_after_failure(
        runner,
        env,
        step,
        FailedWork::Unknown,
        RecoveryAction::Block(BlockReason::Host),
    );
}

/// Apply a stopped exchange's late events and return its closing capture, or save that capture.
async fn advance_stopped_close(
    env: &SessionContext,
    input: Option<&mut RunningInput>,
    stop: &mut StoppedTurn,
) -> Result<Option<FinalCheckpointJob>> {
    let mut live = env.live.lock().await;
    let (events, job) = match stop.closing_capture.take() {
        Some(capture) => (crate::session::checkpoint_settlement::finish_stopped_close(&mut live, capture)?, Ok(None)),
        None => {
            let request = input.and_then(|input| input.request.as_mut());
            let events = crate::session::stop::drain_stopped_events(&mut live, request)?;
            (events, crate::session::checkpoint_settlement::prepare_stopped_checkpoint(&live))
        }
    };
    drop(live);
    if let Err(error) = env.services.editor.send_batch(events) {
        tracing::warn!(session = %env.session_id, %error, "could not send stopped exchange updates");
    }
    job
}

fn publish_retirement(env: &SessionContext, step: u64, cleanup: &Result<(), ProviderError>) {
    let SessionContext { session_id, services, .. } = env;
    let event = match cleanup {
        Ok(()) => SessionUpdate::Terminals {
            inventory: forge_provider_api::terminal::TerminalInventory::complete(
                Vec::new(),
            ),
        }
        .editor_update(session_id)
        .expect("terminal event is serializable"),
        Err(error) => forge_protocol::message::SessionEvent::new(
            session_id.clone(),
            forge_protocol::contract::SessionEventName::ProviderEvent,
            crate::session::event::ProviderDiagnostic {
                code: Some("stop_cleanup_failed"),
                text: &format!(
                    "Forge could not confirm cleanup of stopped work. {error}"
                ),
                data: None,
            },
        )
        .expect("provider diagnostic is serializable")
        .into(),
    };
    if let Err(error) = services.editor.send(event) {
        tracing::warn!(session_id, step, %error, "publish stopped cleanup result");
    }
}

fn report_stop_failure(services: &SessionServices, cleanup: &Result<(), ProviderError>, finalization: Option<&crate::HarnessError>) {
        let failures = cleanup
            .as_ref()
            .err()
            .map(|error| format!("{error:#}"))
            .into_iter()
            .chain(finalization.iter().map(|error| format!("{error:#}")))
            .collect::<Vec<_>>();
        if !failures.is_empty() {
            services.editor.stop_interrupt(
                services.view.session_id(),
                "stop_host_cleanup_failed",
                &format!(
                    "Forge could not finish host cleanup after Stop. {}",
                    failures.join(". ")
                ),
                Some(crate::session::event::Severity::Error),
            );
        }
}
