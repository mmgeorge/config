//! Open or continue an exchange with the input accepted by its provider turn.

use super::*;
use crate::session::provider::{
    ThreadIdentity,
    submission::{SubmissionRecord, SubmissionStatus},
};
use forge_provider_api::{QuestionReply, SubmissionId, forge::TurnKind};

/// Record the new or resumed exchange before sending the next turn.
pub(super) fn admit_exchange(
    session: &mut Session,
    text: &str,
    mode: PromptMode,
    target: TurnTarget<'_>,
    input: &ProviderInput,
    submission: &crate::session::provider::submission::Submission,
) -> Result<(Arc<Exchange>, Vec<SessionUpdate>)> {
    let mut updates = Vec::new();
    let opening = match target {
        TurnTarget::Open(admission) => Some(admission),
        _ => None,
    };
    let (mut exchange, previous) = match target {
        TurnTarget::Open(admission) => {
            let exchange = open_exchange(session,
                admission,
                text,
                input,
                mode,
                submission.record()?.as_ref(),
                &mut updates,
            )?;
            (Arc::new(exchange), None)
        }
        _ => resume_exchange(session, target, input, mode, submission)?,
    };
    let patch = match (opening, previous) {
        (Some(admission), _)
            if mode == PromptMode::Chat
                && admission.check_scope_id.is_none()
                && admission.plan_event_id.is_none() =>
        {
            let status = session.view.exchange_status(Some(&exchange))?;
            SessionTimeline::lock(&session.view.timeline)?.admit_root_exchange(
                Arc::clone(&exchange),
                &status,
                session.view.status_thoughts.load(Ordering::Relaxed),
            )?
        }
        (None, Some(previous)) => {
            let restarted = input
                .turn()
                .restarted_steering_ids()
                .map(str::to_owned)
                .collect();
            Some(apply_turn_input(session, &previous, &mut exchange, restarted)?)
        }
        _ => None,
    };
    let patch = match patch {
        Some(patch) => patch,
        None => super::timeline_updates::update_shared_exchange(session, &mut exchange)?,
    };
    updates.push(SessionUpdate::DocumentChanged(patch));
    if mode == PromptMode::Plan || opening.is_some_and(|value| value.plan_event_id.is_some()) {
        updates.push(SessionUpdate::DocumentChanged(super::timeline_updates::reconcile_timeline(session)?));
    }
    let snapshot = session.snapshot_and_cache_metadata(
        crate::session::view::SnapshotSource::Opening(&exchange),
    )?;
    updates.push(SessionUpdate::SessionChanged {
        snapshot: Box::new(snapshot),
    });
    Ok((exchange, updates))
}

fn open_exchange(
    session: &mut Session,
    admission: &ExchangeAdmission,
    text: &str,
    input: &ProviderInput,
    mode: PromptMode,
    receipt: &crate::session::provider::submission::SubmissionRecord,
    updates: &mut Vec<SessionUpdate>,
) -> Result<Exchange> {
    let opening = match &admission.opening {
        crate::session::ExchangeOpening::User { .. } => {
            let content = session.view.questions.input_content(input.turn(), text)?;
            crate::session::ExchangeOpening::User { content }
        }
        opening => opening.clone(),
    };
    let mut exchange =
        new_exchange(session, &admission.prompt, opening, session.clock.now_ms(), updates)?;
    exchange
        .input_message_id
        .clone_from(&receipt.input_message_id);
    let access = crate::session::provider_request::prompt_access(session, session.info.access.clone());
    exchange.opening_access_label = Some(access.abbreviation().to_owned());
    exchange.check_setup =
        admission.check_setup || mode == PromptMode::Chat && crate::session::project_checks::continued_check_setup(session)?;
    exchange
        .check_scope_id
        .clone_from(&admission.check_scope_id);
    let prompt = match exchange.input_message_id.as_deref() {
        Some(id) if receipt.belongs_to_queue() => prompt_id(session, id)?,
        _ => None,
    };
    session.store.save_allocated_exchange_opening(
        &mut exchange,
        prompt,
        admission.plan_event_id.as_deref(),
    )?;
    exchange.metrics.live_edits = Some(Default::default());
    Ok(exchange)
}

fn resume_exchange(
    session: &mut Session,
    target: TurnTarget<'_>,
    input: &ProviderInput,
    mode: PromptMode,
    submission: &crate::session::provider::submission::Submission,
) -> Result<(Arc<Exchange>, Option<Arc<Exchange>>)> {
    let receipt = submission.record()?;
    let now_ms = session.clock.now_ms();
    let answer = match target {
        TurnTarget::Answer(question) => Some(question),
        _ => None,
    };
    let selected = !matches!(target, TurnTarget::Current);
    let delivers_result = matches!(
        input.turn().kind(),
        forge_provider_api::forge::TurnKind::CheckResult { .. }
    );
    let mut exchange = match target {
        TurnTarget::Open(_) => unreachable!("new exchanges use open_exchange"),
        TurnTarget::Resume(id) if delivers_result => super::open_exchange::waiting_exchange(session)?
            .filter(|exchange| exchange.id == id.as_str())
            .context("result delivery lost its exchange")?,
        _ => super::open_exchange::current_exchange(session)?
            .filter(|exchange| match target {
                TurnTarget::Resume(id) => exchange.id == id.as_str(),
                TurnTarget::Answer(question) => exchange.id == question.exchange_id,
                _ => true,
            })
            .context("follow-up has no exchange")?,
    };
    let discussion = selected
        && matches!(
            input.turn().kind(),
            forge_provider_api::forge::TurnKind::PendingQuestions {
                scope: forge_provider_api::forge::PendingScope::Chat,
                ..
            }
        );
    // Keep the previous record until the receipt commits. A question discussion or
    // answer needs a full refresh that also brings in answers from the question store.
    let previous = (!discussion && answer.is_none()).then(|| Arc::clone(&exchange));
    let record = Arc::make_mut(&mut exchange);
    let steering = selected
        && !delivers_result
        && receipt.belongs_to_queue()
        && receipt.input_message_id.is_some();
    if delivers_result || steering {
        crate::error::ensure!(
            selected
                && record.session_id == session.info.id
                && record.is_waiting()
                && record.disposition() == crate::session::HistoryDisposition::Current,
            "result delivery or steering requires its original waiting exchange"
        );
        if steering {
            crate::error::ensure!(
                super::open_exchange::exchange_awaiting_checks(session)?
                    .is_some_and(|id| id.as_str() == record.id),
                "steering lost its exchange waiting for check results"
            );
        }
    }
    if let Some(answer) = answer {
        record.continue_required_question(answer, now_ms)?;
    } else {
        crate::error::ensure!(
            mode == PromptMode::Chat || (selected && record.is_waiting()),
            "retained exchange admission has no recorded resume"
        );
        record.resume(now_ms)?;
        if !delivers_result
            && !steering
            && let Some(id) = &receipt.input_message_id
        {
            record.input_message_id = Some(id.clone());
        }
    }
    record.approval_mode = Some(session.info.approval_mode);
    for id in input.turn().restarted_steering_ids() {
        record.bind_restarted_steering(id, submission.receipt_id().clone())?;
    }
    validate_and_save_resume(session, record, answer, submission.receipt_id(), &receipt)?;
    Ok((exchange, previous))
}

fn validate_and_save_resume(
    session: &mut Session,
    exchange: &Exchange,
    answer: Option<&forge_exchange::question::QuestionRecord>,
    receipt: &SubmissionId,
    submission: &SubmissionRecord,
) -> Result<()> {
    use forge_exchange::{ExchangeState, HistoryDisposition};

    if answer.is_none() {
        crate::error::ensure!(
            exchange.state() == ExchangeState::Running,
            "addressed resume requires an open exchange"
        );
        if let Some(failure) = session.store.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
    }
    crate::error::ensure!(
        exchange.state() == ExchangeState::Running
            && exchange.disposition() == HistoryDisposition::Current
            && !exchange.cancellation_requested,
        "resume lost its live exchange owner"
    );
    if let Some(answer) = answer {
        session.store.check_required_answer_resume(
            &exchange.session_id,
            &exchange.id,
            answer,
            prepared_question_reply(exchange, receipt, submission)?,
        )?;
    }
    crate::history::session_cache::update_exchange_cache(&session.store, exchange)
}

/// Get the saved authored prompt of the exact live input being admitted.
pub(super) fn prompt_id(
    session: &Session,
    input_id: &str,
) -> Result<Option<crate::history::PromptId>> {
    Ok(session
        .view
        .input
        .snapshot()?
        .messages
        .iter()
        .find(|message| message.id.as_str() == input_id)
        .and_then(crate::session::input::InputMessage::prompt_id))
}

/// Append accepted input in place when the transcript still shows the original exchange.
fn apply_turn_input(
    session: &Session,
    previous: &Arc<Exchange>,
    exchange: &mut Arc<Exchange>,
    restarted: Vec<String>,
) -> Result<TimelineChange> {
    let status = session.view.exchange_status(Some(exchange))?;
    let patch = SessionTimeline::lock(&session.view.timeline)?
        .append_turn_input(previous, exchange, restarted, &status)?;
    match patch {
        Some(patch) => Ok(patch),
        None => super::timeline_updates::update_shared_exchange(session, exchange),
    }
}

/// Build the replacement from input retained by the current exchange owner.
pub(super) fn restarted_turn_input(
    session: &mut Session,
    exchange: &Exchange,
    reason: String,
    selected: Option<&[crate::session::command::InputId]>,
) -> Result<ProviderInput> {
    let last_turn = exchange.turn.last().map(|turn| &turn.provider().scope);
    let retained = session
        .exchange
        .as_ref()
        .and_then(|active| active.last_turn_input.as_ref())
        .filter(|(scope, _)| {
            scope.exchange_id.as_str() == exchange.id
                && last_turn.is_none_or(|last| last == scope)
        });
    let mut input = if let Some((_, input)) = retained {
        input.clone()
    } else if last_turn.is_some() {
        crate::error::bail!("the exchange no longer has the selected turn's input");
    } else {
        let input = ProviderInput::from_user_text(format!(
            "{reason}\n\nOriginal request: {}",
            exchange.prompt
        ));
        return with_restart_steering(exchange, input, selected);
    };
    input.push_notice(forge_provider_api::forge::Notice::TurnRestarted { reason });
    with_restart_steering(exchange, input, selected)
}

/// Carry outstanding steers in the next model request without readmitting user messages.
fn with_restart_steering(
    exchange: &Exchange,
    mut input: ProviderInput,
    selected: Option<&[crate::session::command::InputId]>,
) -> Result<ProviderInput> {
    let mut steering = Vec::new();
    let mut attachments = Vec::new();
    let mut rows: Vec<_> = exchange.input_nodes().collect();
    // Strip the attachments of previously carried steers before selecting the
    // current set. Equal files in the base input still belong to that input.
    let mut previous = Vec::new();
    for id in input.turn().restarted_steering_ids() {
        let row = exchange
            .input_node(id)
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
            || !prompt.is_user_text()
        {
            continue;
        }
        attachments.extend_from_slice(prompt.restart_attachments());
        steering.push((prompt.id.clone(), prompt.text.clone()));
    }
    input.set_restarted_steering(steering);
    Ok(input.with_attachments(attachments))
}

/// Apply queued provider events before checking whether the selected inputs can restart.
pub(in crate::session) fn pending_restart_steering(
    session: &mut Session,
    scope: &crate::session::provider::InvocationScope,
    exchange: &Exchange,
    queue: &crate::session::input::SessionInputQueue,
    inputs: &[crate::session::command::InputId],
) -> Result<(bool, Vec<EditorUpdate>)> {
    let events = crate::session::provider_events::drain_session_events(session)?;
    let snapshot = queue.snapshot()?;
    let pending = exchange.state() == ExchangeState::Running
        && exchange.turn.last().is_some_and(|turn| {
            &turn.provider().scope == scope
                && turn.state() == forge_exchange::turn::TurnState::Running
        })
        && crate::session::input::pending_for_restart(scope, exchange, &snapshot, inputs);
    Ok((pending, events))
}

/// Move the selected inputs to the interrupted exchange before updating the editor.
pub(in crate::session) fn adopt_restart_steering(
    session: &mut Session,
    scope: &crate::session::provider::InvocationScope,
    queue: &crate::session::input::SessionInputQueue,
    operation: &crate::session::command::CommandId,
    inputs: &[crate::session::command::InputId],
) -> Result<Vec<EditorUpdate>> {
    let mut events = crate::session::provider_events::drain_session_events(session)?;
    let previous = super::open_exchange::waiting_exchange(session)?
        .context("missing interrupted exchange")?;
    crate::error::ensure!(
        previous.id == scope.exchange_id.as_str()
            && previous.is_waiting()
            && previous
                .turn
                .last()
                .is_some_and(|turn| &turn.provider().scope == scope),
        "the interrupted prompt no longer belongs to this exchange"
    );
    let mut exchange = Arc::clone(&previous);
    let update = queue.transfer_restart_steering(
        operation.as_str(),
        Arc::make_mut(&mut exchange),
        inputs,
    )?;
    if let Some(error) = &update.error {
        crate::error::bail!("{error}");
    }
    let patch = apply_turn_input(session, &previous, &mut exchange, Vec::new());
    if patch.is_err() {
        super::timeline_updates::retain_exchange(session, &mut ActiveExchange::new(exchange))?;
    }
    let patch = patch?;
    events.push(session.event(
        forge_protocol::contract::SessionEventName::InputChanged,
        update,
    )?);
    events.extend(patch.into_update());
    Ok(events)
}

fn prepared_question_reply<'a>(
    exchange: &Exchange,
    receipt: &SubmissionId,
    submission: &'a SubmissionRecord,
) -> Result<&'a QuestionReply> {
    crate::error::ensure!(
        receipt.as_str() == submission.id
            && submission.send_state == SubmissionStatus::Prepared
            && submission.request.thread()? == ThreadIdentity::root(&exchange.session_id)
            && exchange
                .turn
                .iter()
                .all(|turn| turn.state() != forge_exchange::turn::TurnState::Running),
        "the follow-up changed or the preceding turn is still active"
    );
    match submission.request.input.turn().kind() {
        TurnKind::QuestionResponse { response } => Some(response),
        TurnKind::QuestionBatch { responses } => responses.first(),
        _ => None,
    }
    .context("the follow-up is missing its required answer")
}

/// Close any superseded work and carry its usage into a new exchange.
pub(super) fn new_exchange(
    session: &mut Session,
    text: &str,
    opening: crate::session::ExchangeOpening,
    now_ms: i64,
    updates: &mut Vec<SessionUpdate>,
) -> Result<Exchange> {
    let current = super::open_exchange::current_exchange(session)?
        .filter(|exchange| exchange.state() == ExchangeState::Running);
    // Cancelled checks no longer block the next exchange.
    if let Some(previous) = &current {
        crate::session::stop::retire_superseded_check_results(session, previous)?;
    }
    crate::error::ensure!(
        super::open_exchange::exchange_awaiting_checks(session)?.is_none(),
        "the current exchange is waiting for check results"
    );
    let metrics = if let Some(previous) = current {
        let mut previous = Arc::unwrap_or_clone(previous);
        let metrics = crate::session::ExchangeMetrics::following(&previous.metrics);
        let outcome = previous.outcome_when_replaced();
        let removed = crate::session::stop::finish_or_remove_exchange(session, &mut previous, outcome, now_ms)?;
        let patch = if removed {
            crate::session::stop::hide_exchange(session, &previous)?
        } else {
            super::timeline_updates::update_live_exchange(session, previous)?
        };
        updates.push(SessionUpdate::DocumentChanged(patch));
        metrics
    } else {
        session.following_usage.as_ref().map_or_else(
            crate::session::ExchangeMetrics::default,
            |(_, baseline)| {
                crate::session::ExchangeMetrics::from_usage_baseline(baseline.clone())
            },
        )
    };
    Ok(Exchange {
        finalization_error: None,
        collection: None,
        cancellation_requested: false,
        stop_unrecorded_provider_work: false,
        check_scope_id: None,
        input_message_id: None,
        provider_retry: None,
        agent_id: session.info.primary_agent_id.clone(),
        id: String::new(),
        session_id: session.info.id.clone(),
        ordinal: 0,
        prompt: text.to_owned(),
        opening,
        opening_access_label: None,
        approval_mode: Some(session.info.approval_mode),
        phase: crate::session::ExchangePhase::Running,
        checkpoint_before: None,
        checkpoint_after: None,
        checkpoint_diff_text: None,
        provider_checkpoint_id: None,
        approval_resolution: Vec::new(),
        host_file_changes: Vec::new(),
        check_setup: false,
        turn: Vec::new(),
        turn_by_invocation: Default::default(),
        created_at_ms: now_ms,
        tool_counter: Default::default(),
        content_index: Default::default(),
        entry: Default::default(),
        node_list: Default::default(),
        metrics,
        comment: Vec::new(),
        closed_input_consumption: Vec::new(),

        awaiting_input: false,
        clock: crate::session::ExchangeClock::Running {
            elapsed_ms: 0,
            started_at_ms: now_ms,
        },
    })
}
