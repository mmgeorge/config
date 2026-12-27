//! Route native callbacks and normalize the ordered Claude stdout stream.

pub(super) mod children;
pub(super) mod decode;

use self::decode::{
    append_text, classify_pending, complete_blocks, finish_tool, record_message_usage,
    remember_input, result_outcome, tool_progress,
};
use super::{OutputCount, ThreadEvents, TurnEnd, TurnProgress};
use crate::transport::wire::content::{ContentBlock, Usage, UserContent};
use crate::transport::wire::stdout::{
    AssistantFrame, NativeNotice, ResultFrame, StatusFrame, StdoutFrame, StreamDelta, StreamEvent,
    SystemFrame, UserFrame,
};
use forge_provider_api::{
    AdapterActivity, AgentMessageRole, ProviderError, ProviderErrorKind,
    ProviderNoticeSeverity, SanitizedMessage, TurnAddress, TurnMetadataEvent, TurnUsageReport, identity, lifecycle,
    turn, usage,
};
use forge_provider_runtime::error::{now_ms, provider_failure};

pub(super) async fn handle_frame(thread: &ThreadEvents, frame: StdoutFrame) -> Result<(), ProviderError> {
    match frame {
        StdoutFrame::StreamEvent(frame)
            if frame.parent_tool_use_id.is_none() && frame.agent_id.is_none() =>
        {
            stream_event(thread, frame.event).await
        }
        StdoutFrame::Assistant(frame)
            if frame.parent_tool_use_id.is_none() && frame.agent_id.is_none() =>
        {
            assistant(thread, frame).await
        }
        StdoutFrame::User(frame)
            if frame.parent_tool_use_id.is_none() && frame.agent_id.is_none() =>
        {
            user(thread, frame).await
        }
        StdoutFrame::Assistant(frame) => children::assistant(thread, frame).await,
        StdoutFrame::User(frame) => children::user(thread, frame).await,
        StdoutFrame::StreamEvent(frame) => children::stream(thread, frame).await,
        StdoutFrame::Result(result) => handle_result(thread, result).await,
        StdoutFrame::System(system) => handle_system(thread, system).await,
        StdoutFrame::CommandLifecycle(lifecycle) => thread.command_lifecycle(lifecycle).await,
        StdoutFrame::Notice { title, frame } => advisory(thread, title, frame).await,
        StdoutFrame::Compaction(status) => compaction_status(thread, status).await,
        StdoutFrame::ToolProgress(progress) => {
            let Some(elapsed) = progress.elapsed_time_seconds else {
                return Ok(());
            };
            let text = format!("Running for {elapsed} seconds");
            let Some(id) = progress
                .tool_use_id
                .as_deref()
                .filter(|id| !id.trim().is_empty())
            else {
                tracing::warn!("Claude tool progress omitted its tool ID");
                return Ok(());
            };
            report_tool_progress(thread, id, text).await
        }
        StdoutFrame::ToolSummary(summary) => {
            let Some(text) = summary.summary else {
                return Ok(());
            };
            for id in summary.preceding_tool_use_ids {
                report_tool_progress(thread, &id, text.clone()).await?;
            }
            Ok(())
        }
        StdoutFrame::Recognized | StdoutFrame::RateLimit(_) => Ok(()),
        StdoutFrame::Unknown { kind, .. } => thread.unsupported(&kind).await,
        StdoutFrame::ControlRequest(_)
        | StdoutFrame::ControlResponse(_)
        | StdoutFrame::ControlCancelRequest { .. } => Ok(()),
    }
}

async fn stream_event(thread: &ThreadEvents, event: StreamEvent) -> Result<(), ProviderError> {
    let received_at = std::time::Instant::now();
    let Some(address) = thread.active_address().await else {
        return Ok(());
    };
    // Prose streamed while a steer waits for the CLI is never the final answer: the steer
    // joins the next model step or starts another CLI turn within this Forge turn.
    let steering = thread.steering_waits().await;
    let events = {
        let mut decoder = thread.decoder.lock().await;
        match event {
            StreamEvent::MessageStart { message_id, usage } => {
                decoder.native_timing_incomplete |=
                    decoder.native_message_open || decoder.native_wait_started.is_some();
                decoder.native_message_open = true;
                if let Some(usage) = &usage {
                    record_message_usage(
                        &mut decoder,
                        &message_id,
                        usage,
                        OutputCount::Provisional,
                    );
                }
                decoder.current_api_message = Some(message_id);
                Vec::new()
            }
            StreamEvent::ContentBlockDelta { index, delta } => {
                let Some(message) = decoder.current_api_message.clone() else {
                    return Ok(());
                };
                match delta {
                    StreamDelta::Text(text) => {
                        let mut events =
                            append_text(&mut decoder, &address, &message, index, false, text)?;
                        if steering {
                            events.extend(classify_pending(
                                &mut decoder,
                                &address,
                                AgentMessageRole::Commentary,
                            ));
                        }
                        events
                    }
                    StreamDelta::Thinking(text) => {
                        append_text(&mut decoder, &address, &message, index, true, text)?
                    }
                    StreamDelta::InputJson(text) => {
                        remember_input(&mut decoder, message, index, text);
                        Vec::new()
                    }
                }
            }
            StreamEvent::MessageDelta { stop_reason, usage } => {
                if let Some(reason) = stop_reason.as_deref() {
                    decoder.native_timing_incomplete |= !decoder.native_message_open;
                    decoder.native_message_open = false;
                    decoder.native_message_completed = true;
                    if decoder.tools.values().any(|tool| !tool.finished) {
                        if reason == "tool_use" {
                            decoder.native_wait_started = Some(received_at);
                        } else {
                            decoder.native_timing_incomplete = true;
                        }
                    }
                }
                if let (Some(message), Some(usage)) =
                    (decoder.current_api_message.clone(), &usage)
                {
                    // The API ends every message it finished with a stop reason. The CLI
                    // closes an abandoned stream with its own `message_delta`, which copies
                    // the partial message's null stop reason and its start count.
                    let count = if stop_reason.is_some() {
                        OutputCount::Final
                    } else {
                        OutputCount::Provisional
                    };
                    record_message_usage(&mut decoder, &message, usage, count);
                }
                // Text in an API message that stopped to call a tool precedes that call. A
                // message that ended the model's turn is its reply, known here rather than
                // at the result the CLI sends after its post-turn work; other stop reasons
                // leave the role to the turn's end. A waiting steer starts another CLI
                // turn after this one, so the message that ended this one is commentary.
                match stop_reason.as_deref() {
                    Some("tool_use") => {
                        classify_pending(&mut decoder, &address, AgentMessageRole::Commentary)
                    }
                    Some("end_turn") if steering => {
                        classify_pending(&mut decoder, &address, AgentMessageRole::Commentary)
                    }
                    Some("end_turn") => {
                        classify_pending(&mut decoder, &address, AgentMessageRole::Response)
                    }
                    _ => Vec::new(),
                }
            }
            StreamEvent::Other => Vec::new(),
        }
    };
    if !events.is_empty() {
        thread.publish_started_steering().await?;
    }
    for event in events {
        thread.emit(event).await?;
    }
    Ok(())
}

async fn assistant(thread: &ThreadEvents, frame: AssistantFrame) -> Result<(), ProviderError> {
    let Some(address) = thread.active_address().await else {
        return Ok(());
    };
    if let Some(error) = frame.error.as_deref() {
        thread.decoder.lock().await.last_result = None;
        record_assistant_error(thread, error).await;
    }
    let message_id = frame.message.id;
    let events = {
        let mut decoder = thread.decoder.lock().await;
        if let Some(uuid) = &frame.uuid {
            decoder.checkpoint = Some(uuid.clone());
            decoder.unanswered_input = false;
        }
        if decoder.current_api_message.is_none() {
            decoder.current_api_message = Some(message_id.clone());
        }
        if let Some(usage) = &frame.message.usage {
            record_message_usage(&mut decoder, &message_id, usage, OutputCount::Provisional);
        }
        complete_blocks(&mut decoder, &address, &message_id, frame.message.content)?
    };
    if !events.is_empty() {
        thread.publish_started_steering().await?;
    }
    for event in events {
        thread.emit(event).await?;
    }
    Ok(())
}

async fn record_assistant_error(thread: &ThreadEvents, error: &str) {
    let _ = thread
        .notice(&format!("Claude Code reported an API error: {error}"))
        .await;
}

async fn user(thread: &ThreadEvents, frame: UserFrame) -> Result<(), ProviderError> {
    let received_at = std::time::Instant::now();
    let blocks = match frame.message.content {
        UserContent::Text(text) => {
            if !text.starts_with("<local-command") {
                if let Some(text) = thread.compactions.requested_summary(text).await
                    && let Some(record) = thread.compactions.automatic_summary(text).await
                {
                    thread.publish_native_compaction(record).await?;
                }
            }
            return Ok(());
        }
        UserContent::Blocks(blocks) => blocks,
    };
    let Some((address, turn_progress)) = thread.gate.active.read().await.as_ref().map(|active| {
        (
            active.address.clone(),
            if active.interrupting {
                TurnProgress::Interrupting
            } else {
                TurnProgress::Running
            },
        )
    }) else {
        return Ok(());
    };
    let mut events = Vec::new();
    // Claude supplies one metadata object per frame. A batch cannot prove its owner.
    let mut results = blocks.iter().filter_map(|block| match block {
        ContentBlock::ToolResult(result) => Some(result),
        _ => None,
    });
    if let (Some(result), None) = (results.next(), results.next())
        && !frame.is_replay
        && !frame.is_synthetic
    {
        children::tool_result(thread, result, frame.tool_use_result.as_ref()).await?;
    }
    {
        let mut decoder = thread.decoder.lock().await;
        for block in blocks {
            let ContentBlock::ToolResult(result) = block else {
                continue;
            };
            if let Some(uuid) = &frame.uuid {
                decoder.checkpoint = Some(uuid.clone());
            }
            events.extend(finish_tool(
                &mut decoder,
                &address,
                turn_progress,
                result,
                frame.tool_use_result.as_ref(),
            ));
        }
        if decoder.tools.values().all(|tool| tool.finished)
            && let Some(started_at) = decoder.native_wait_started.take()
        {
            decoder.native_tool_waits.push((started_at, received_at));
        }
    }
    for event in events {
        thread.emit(event).await?;
    }
    Ok(())
}

async fn handle_system(thread: &ThreadEvents, system: SystemFrame) -> Result<(), ProviderError> {
    match system {
        SystemFrame::Init(_) => Ok(()),
        SystemFrame::Status(status) => compaction_status(thread, status).await,
        SystemFrame::CompactBoundary(boundary) => {
            if !thread.compactions.requested_boundary(&boundary).await
                && let Some((thread_id, _)) = thread.compaction_scope().await
            {
                let record = thread
                    .compactions
                    .automatic_boundary(&thread_id, &boundary)
                    .await;
                thread.publish_native_compaction(record).await?;
            }
            Ok(())
        }
        SystemFrame::TaskStarted(task) => {
            if !children::task_started(thread, &task).await? && task.is_backgrounded == Some(true)
            {
                thread.notice(
                    "Claude Code started a background task, which Forge does not track",
                )
                .await?;
            }
            Ok(())
        }
        SystemFrame::TaskNotification(task) => children::notification(thread, task).await,
        SystemFrame::TaskProgress(task) => children::progress(thread, task).await,
        SystemFrame::AgentsKilled(frame) => children::killed(thread, &frame.agent_ids).await,
        SystemFrame::Notice { title, frame } => advisory(thread, title, frame).await,
        SystemFrame::ApiRetry(retry) => {
            let attempt = match (retry.attempt, retry.max_retries) {
                (Some(attempt), Some(maximum)) => format!(" ({attempt}/{maximum})"),
                _ => String::new(),
            };
            let Some(address) = thread.active_address().await else {
                return Ok(());
            };
            let message = SanitizedMessage::new(format!("Retrying API request{attempt}..."))
                .map_err(|error| {
                    provider_failure(ProviderErrorKind::Protocol).with_source(error)
                })?;
            thread.emit(AdapterActivity::Turn {
                thread_id: address.thread_id,
                turn_id: address.turn_id,
                event: TurnMetadataEvent::Status(Some(message)),
            })
            .await
        }
        SystemFrame::Informational(info) => {
            if matches!(info.level.as_deref(), Some("warning" | "notice")) {
                thread.notice(&info.content).await
            } else {
                Ok(())
            }
        }
        SystemFrame::Notification(notification) => thread.notice(&notification.text).await,
        SystemFrame::Unknown { subtype, .. } => {
            thread.unsupported(&format!("system/{subtype}")).await
        }
        SystemFrame::Recognized => Ok(()),
    }
}

async fn advisory(thread: &ThreadEvents, title: &str, frame: NativeNotice) -> Result<(), ProviderError> {
    let severity = match title {
        "Turn effort changed" | "Permission check status" => ProviderNoticeSeverity::Info,
        _ => ProviderNoticeSeverity::Warning,
    };
    let category = match title {
        "Permission denied" | "Permission check status" | "Retrying permission request" => {
            ProviderErrorKind::Authorization
        }
        "API error" => ProviderErrorKind::Runtime,
        _ => ProviderErrorKind::Unknown,
    };
    let model_change = frame
        .original_model
        .zip(frame.fallback_model)
        .map(|(original, fallback)| format!("{original} → {fallback}"));
    let permission = frame
        .tool_name
        .zip(frame.decision_reason)
        .map(|(tool, reason)| format!("{tool}: {reason}"));
    let detail = frame
        .message
        .or(frame.text)
        .or(frame.content)
        .or(frame.error)
        .or(model_change)
        .or(permission);
    let text = match detail.filter(|detail| !detail.trim().is_empty()) {
        Some(detail) => format!("Claude Code: {title}: {detail}"),
        None => format!("Claude Code: {title}"),
    };
    thread.native_notice(&text, severity, category).await
}

async fn compaction_status(thread: &ThreadEvents, status: StatusFrame) -> Result<(), ProviderError> {
    if !thread.compactions.requested_status(&status).await?
        && let Some((thread_id, _)) = thread.compaction_scope().await
        && let Some(record) = thread.compactions.automatic_status(&thread_id, &status).await
    {
        thread.publish_native_compaction(record).await?;
    }
    Ok(())
}

async fn report_tool_progress(thread: &ThreadEvents, id: &str, text: String) -> Result<(), ProviderError> {
    if let Some(address) = thread.active_address().await {
        let event = tool_progress(&mut *thread.decoder.lock().await, &address, id, &text);
        if let Some(event) = event {
            return thread.emit(event).await;
        }
    }
    children::tool_progress(thread, id, &text).await
}

async fn handle_result(thread: &ThreadEvents, result: ResultFrame) -> Result<(), ProviderError> {
    if thread.compactions.requested_result(&result).await {
        return Ok(());
    }
    let active = thread
        .gate
        .active
        .read()
        .await
        .as_ref()
        .map(|active| (active.address.clone(), active.interrupting));
    let Some((address, interrupting)) = active else {
        if result.unsolicited() {
            return Err(ProviderError::Execution(
                lifecycle::ExecutionError::ResultUnconfirmed,
            ));
        }
        return Ok(());
    };
    let streamed_usage = std::mem::take(&mut thread.decoder.lock().await.message_usage);
    // A turn the CLI did not finish successfully may have cut off its last message, whether
    // the adapter interrupted it or the CLI ended it for a reason the adapter does not know.
    let interrupted = result.interrupted();
    let unfinished = interrupted || interrupting || result.subtype != "success";
    // A message cut off before its final output count leaves the turn's output unknown
    // rather than understated. An aborted result that carries usage sums the same start
    // counts, so the rule applies to its output as well; its input figures stand. Without
    // any retained message nothing shows that the result's output count is final.
    let output_known =
        !streamed_usage.is_empty() && streamed_usage.iter().all(|message| message.output_final);
    let usage = match result.usage {
        Some(mut usage) if !usage.is_empty() => {
            if unfinished && !output_known {
                usage.output_tokens = None;
            }
            Some(usage)
        }
        // An aborted result that counts nothing leaves the messages' own reports to supply
        // the figures, or none when no message reported any.
        _ if unfinished => streamed_usage
            .into_iter()
            .map(|message| message.usage)
            .reduce(|mut total, usage| {
                total.accumulate(&usage);
                total
            })
            .map(|mut total| {
                if !output_known {
                    total.output_tokens = None;
                }
                total
            }),
        usage => usage,
    };
    if let Some(usage) = usage {
        report_result_usage(thread, address, &result, usage).await?;
    }
    let outcome = result_outcome(&result);
    let failure_message = if matches!(outcome, turn::TurnOutcome::Failed { .. }) {
        result.failure_message()
    } else {
        None
    };
    let (checkpoint, unanswered, duration_ms) = {
        let mut decoder = thread.decoder.lock().await;
        decoder.last_result = Some(result);
        decoder.current_api_message = None;
        decoder.partial_inputs.clear();
        (
            decoder.checkpoint.clone(),
            decoder.unanswered_input,
            decoder.usage_duration_ms(),
        )
    };
    // Decide under the turn lock so concurrently written steering either joins this decision
    // or is rejected. Steering the CLI has not started yet starts the next CLI turn, which
    // continues this Forge turn. An interrupt discards queued input, so it always ends the turn.
    let mut active = thread.gate.active.write().await;
    let Some(active) = active.as_mut() else {
        return Ok(());
    };
    active.native_turn_running = false;
    if !active.interrupting && thread.awaits_native_start(active) {
        return Ok(());
    }
    let (outcome, failure_message) = if active.interrupting || interrupted {
        (turn::TurnOutcome::Interrupted, None)
    } else {
        (outcome, failure_message)
    };
    thread.end_turn(Ok(TurnEnd {
        outcome,
        failure_message,
        completed_at_ms: now_ms(),
        duration_ms,
        checkpoint,
        commands: active.commands.clone(),
        unanswered,
    }));
    Ok(())
}

async fn report_result_usage(
    thread: &ThreadEvents,
    address: TurnAddress,
    result: &ResultFrame,
    usage: Usage,
) -> Result<(), ProviderError> {
    let report_id = identity::UsageReportId::new(result.uuid.clone())
        .map_err(|error| provider_failure(ProviderErrorKind::Protocol).with_source(error))?;
    let tokens = usage::TokenUsage {
        input: usage.total_input(),
        cached_input: usage.cache_read_input_tokens,
        reasoning: None,
        output: usage.output_tokens,
    };
    let report =
        TurnUsageReport::call(report_id, None, now_ms(), Some(tokens), result.duration_ms);
    let Ok(report) = report else {
        let _ = thread.notice("Claude reported unusable turn usage").await;
        return Ok(());
    };
    thread.decoder
        .lock()
        .await
        .usage_durations
        .push(result.duration_ms);
    thread.emit(AdapterActivity::Turn {
        thread_id: address.thread_id,
        turn_id: address.turn_id,
        event: TurnMetadataEvent::Usage(report),
    })
    .await
}
