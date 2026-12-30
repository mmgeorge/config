//! Handle queued requests and provider events before advancing session work.

use {
  super::*,
  crate::{
    plan_answer::{PlanAnswerReceipt, PlanQuestionAnswerError, PlanQuestionAnswerRequest},
    session::{
      provider_lifecycle::ProviderLifecycleError,
      question_event::{QuestionEventError, QuestionRequest, QuestionTool},
      questions::{QuestionEvent, QuestionToolAdmission},
    },
  },
};

/// Handle one queue entry before the session schedules more work.
pub(super) async fn handle_event(
  runner: &mut SessionLoop,
  event: SessionEvent,
  env: &SessionState,
  step: u64,
) {
  let session = env.session_id();
  match event {
    SessionEvent::Control(control) => control.apply(&mut runner.live),
    SessionEvent::Question(request) => handle_question_request(runner, request, env, step),
    SessionEvent::CommandStorageFailed(reason) => {
      tracing::error!(session, step, ?reason, "command storage failed");
      runner.commands.retention_failed(session, step);
    },
    SessionEvent::Command { request, reply } => {
      let active_command = runner
        .command
        .as_mut()
        .and_then(|command| command.command_for_retry(&request.id));
      let stop_target = if matches!(&request.command, Command::CancelExchange(cancel) if cancel.steering.is_empty())
      {
        runner
          .running_input
          .as_ref()
          .map(|turn| crate::session::command_queue::StopTargetId {
            operation_id: turn.id,
            invocation: turn
              .request
              .as_ref()
              .and_then(|request| request.invocation_scope().ok().flatten()),
          })
      }
      else {
        None
      };
      runner
        .commands
        .admit(&request.id, stop_target, reply, active_command, session, step);
    },
    SessionEvent::RecoverListener { queue, reply } => {
      // A failed owner never reopens execution, so a recovery would restart the
      // provider for nothing and leave the caller waiting on it; report the
      // cause.
      if let Some(reason) = runner.provider.failure_reason() {
        let _ = reply.send(Err(
          crate::session::provider_lifecycle::ProviderLifecycleError::SessionUnavailable(
            reason.to_owned(),
          ),
        ));
        return;
      }
      runner
        .provider
        .restart
        .request(queue, &env.provider.events.current(), reply);
    },
    SessionEvent::ProviderInitialized { initialized, reply } => {
      let settings = if runner.commands.storage_unavailable() {
        Err(ProviderLifecycleError::StateUnavailable)
      }
      else {
        initialized.and_then(|initialized| {
          initialized.apply(&mut runner.live)?;
          runner.live
            .provider_session_settings()
            .map_err(|_| ProviderLifecycleError::StateUnavailable)
        })
      };
      let result = match settings {
        Ok(settings) => {
          env.provider.publish(settings).await;
          Ok(())
        },
        Err(error) => {
          if matches!(error, ProviderLifecycleError::StateUnavailable) {
            runner.provider.fail(env, SESSION_FAILED);
          }
          Err(error)
        },
      };
      let _ = reply.send(result);
    },
    SessionEvent::Reconnect(request) => {
      if runner.reconnect_requests.len() >= SESSION_QUEUE_CAPACITY {
        let _ = request.completion.send(Err(crate::session::ReconnectError::QueueFull));
      }
      else {
        runner.reconnect_requests.push_back(request);
      }
    },
    #[cfg(test)]
    SessionEvent::Status { id, reply } => {
      let _ = reply.send(Ok(runner.commands.record(&id)));
    },
    SessionEvent::Close => {
      for request in runner.reconnect_requests.drain(..) {
        let _ = request.completion.send(Err(crate::session::ReconnectError::SessionClosed));
      }
      runner.questions.waits.close();
      runner.receiver.close();
      runner.commands.close(session, step);
    },
  }
}

/// Apply provider events that arrived while no turn was reading them.
pub(super) fn apply_provider_events(
  runner: &mut SessionLoop,
  env: &SessionState,
  ready: Result<()>,
) {
  let session_id = env.session_id();
  let queue = env.provider.events.current();
  let applied = ready
    .and_then(|()| Ok(runner.inputs.submissions.record_acceptance(env)?))
    .and_then(|()| crate::session::provider_events::drain_session_events(&mut runner.live))
    .and_then(|events| Ok(env.output.send_batch(events)?));
  // A closed queue gets no more events, and a failed one would fail again at
  // once.
  if queue.is_closed() || applied.is_err() {
    runner.provider.finished_events = Some(queue);
  }
  if let Err(error) = applied {
    let message = format!("Could not read provider events: {}", error.display_message());
    tracing::warn!(session_id, %error, "could not apply provider events");
    if let Err(error) = env
      .output
      .send(crate::session::event::provider_error(session_id, &message, None))
    {
      tracing::warn!(session_id, %error, "could not report the provider event failure");
    }
  }
}

fn handle_question_request(
  runner: &mut SessionLoop,
  request: QuestionRequest,
  env: &SessionState,
  step: u64,
) {
  let session = env.session_id();
  match request {
    QuestionRequest::AnswerPlan { answer, reply } => {
      if runner.commands.storage_unavailable() {
        let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
        return;
      }
      let operation = answer.operation_id();
      let result = answer_plan_question(&mut runner.questions, env, &answer);
      let code = result.as_ref().err().map(QuestionEventError::code);
      let reply_sent = reply.send(result).is_ok();
      tracing::debug!(
        session,
        step,
        ?operation,
        ?code,
        reply_sent,
        "plan question answer resolved"
      );
    },
    QuestionRequest::Change { change, reply } => {
      if runner.commands.storage_unavailable() {
        let _ = reply.send(Err(QuestionEventError::AdmissionClosed));
        return;
      }
      let questions = &env.questions;
      if let Err(error) = runner.questions.waits.update(questions)
        && error.error().requires_storage_fence()
      {
        runner.commands.retention_failed(session, step);
        env.provider_slot.close();
      }
      let result = change.apply(env, QuestionToolAdmission::Closed);
      if result.is_ok() {
        runner.questions.inputs.request();
        env.inputs.changed.notify_one();
        let _ = crate::session::question_input::refresh_question_rows(env);
      }
      let _ = reply.send(result);
    },
    QuestionRequest::Tool(tool) => {
      if matches!(&tool, QuestionTool::Change { .. }) && runner.commands.storage_unavailable()
      {
        tool.reject();
        return;
      }
      runner.questions.queue_tool(tool);
    },
  }
}

/// Save the answer once before waking input and notifying the editor.
fn answer_plan_question(
  questions: &mut QuestionWork,
  env: &SessionState,
  request: &PlanQuestionAnswerRequest,
) -> std::result::Result<PlanAnswerReceipt, QuestionEventError> {
  let session_id = env.session_id();
  let mut store =
    crate::history::writer::HistoryWriter::lease_for(&env.data_root).map_err(|error| {
      QuestionEventError::PlanAnswer(PlanQuestionAnswerError::State(error))
    })?;
  let result = env
    .output
    .ordered_mutation(QuestionEventError::AdmissionClosed, || {
      crate::history::question::commit_question_answer(
        &mut store,
        session_id,
        request,
        &crate::session::question_event::prepare_plan_answer_prompt,
      )
      .map_err(QuestionEventError::PlanAnswer)
    })?;
  env.output
    .questions_changed(QuestionEvent::Answered { operation_id: request.operation_id(), receipt: &result })
    .map_err(QuestionEventError::State)?;
  drop(store);
  questions.inputs.request();
  env.inputs.changed.notify_one();
  Ok(result)
}
