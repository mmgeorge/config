//! Route native callbacks and normalize the ordered Claude stdout stream.

pub(super) mod children;
pub(super) mod decode;

use self::decode::{
    append_text, apply_compact_metadata, apply_compaction_status, classify_pending,
    compaction_explanation, complete_text, finish_tool, record_message_usage, result_outcome,
    start_tool,
};
use super::{ClaudeSessionState, CompactionEnd, OutputCount, TurnEnd, TurnProgress};
use crate::transport::wire::content::{ContentBlock, UserContent};
use crate::transport::wire::control::{ControlReply, InboundControlRequest};
use crate::transport::wire::stdout::{
    AssistantFrame, ResultFrame, StdoutFrame, StreamDelta, StreamEvent, SystemFrame, UserFrame,
};
use crate::transport::{FrameHandler, TransportFailure};
use async_trait::async_trait;
use forge_provider_api::{
    AdapterActivity, AgentMessageRole, CompactionState, FailureDisposition, ProviderError,
    ProviderFailure, ProviderFailureKind, ProviderOperation, ProviderPhase, ThreadEvent,
    TurnMetadataEvent, TurnUsageReport, events, identity, lifecycle, turn, usage,
};
use forge_provider_runtime::error::{LockUnpoisoned, now_ms, provider_failure};
use tokio_util::sync::CancellationToken;

#[async_trait]
impl FrameHandler for ClaudeSessionState {
    async fn frame(&self, frame: StdoutFrame) {
        let stage = match &frame {
            StdoutFrame::Assistant(_) => "Claude assistant message",
            StdoutFrame::User(_) => "Claude user or tool result message",
            StdoutFrame::Result(_) => "Claude terminal result",
            StdoutFrame::System(_) => "Claude system notification",
            StdoutFrame::StreamEvent(_) => "Claude streaming content update",
            StdoutFrame::RateLimit(_) => "Claude rate limit notification",
            StdoutFrame::ControlRequest(_) => "Claude control request",
            StdoutFrame::ControlResponse(_) => "Claude control response",
            StdoutFrame::ControlCancelRequest { .. } => "Claude control cancellation",
            StdoutFrame::CommandLifecycle(_) => "Claude command lifecycle transition",
            StdoutFrame::Recognized { .. } => "Claude unhandled schema frame",
            StdoutFrame::Unknown { .. } => "Claude unknown stdout frame",
        };
        if let Err(error) = self.handle_frame(frame).await {
            let observation = lifecycle::ObservationFailure::Protocol.at_provider_stage(stage, &error);
            if let Some(sink) = self.publication_sink().await {
                sink.fail(events::EventDeliveryError::Observation(observation.clone()));
            }
            self.invalidate_binding(ProviderError::Observation(observation)).await;
        }
    }

    async fn control(
        &self,
        request: InboundControlRequest,
        cancelled: CancellationToken,
    ) -> Result<ControlReply, String> {
        self.handle_control(request, cancelled).await
    }

    async fn closed(&self, failure: Option<TransportFailure>) {
        self.commands.lock_unpoisoned().clear();
        let kind = match &failure {
            Some(TransportFailure::Decode(_)) => ProviderFailureKind::Protocol,
            _ => ProviderFailureKind::Transport,
        };
        use crate::transport::wire::stdout::FrameDecodeError;
        let reason = match &failure {
            Some(TransportFailure::Decode(error)) => match error.as_ref() {
                FrameDecodeError::NotJson(_) => "Claude stdout contained invalid JSON",
                FrameDecodeError::MissingType(_) => "Claude stdout frame omitted its type",
                FrameDecodeError::InvalidPayload { .. } => "Claude stdout frame has invalid fields",
            },
            Some(TransportFailure::Read(_)) => "Claude stdout read failed",
            Some(TransportFailure::Write(_)) => "Claude stdin write failed",
            Some(TransportFailure::Waiter(_)) => "Claude control reply channel closed",
            Some(TransportFailure::Encode(_)) => "Claude input serialization failed",
            Some(TransportFailure::Rejected { .. }) => "Claude rejected a control request",
            Some(TransportFailure::Closed) | None => "Claude stdout closed",
        };
        let cause = ProviderError::from_failure(
            ProviderFailure::new(ProviderOperation::TurnStart, kind)
                .at_phase(ProviderPhase::Observation, FailureDisposition::Invalidated),
            Some(reason.to_owned()),
        );
        let cause = match failure {
            Some(failure) => cause.with_source(failure),
            None => cause,
        };
        self.invalidate_binding(cause).await;
    }
}

impl ClaudeSessionState {
    async fn handle_frame(&self, frame: StdoutFrame) -> Result<(), ProviderError> {
        match frame {
            StdoutFrame::StreamEvent(frame) if frame.parent_tool_use_id.is_none() && frame.agent_id.is_none() => {
                self.stream_event(frame.event).await
            }
            StdoutFrame::Assistant(frame) if frame.parent_tool_use_id.is_none() && frame.agent_id.is_none() => {
                self.assistant(frame).await
            }
            StdoutFrame::User(frame) if frame.parent_tool_use_id.is_none() && frame.agent_id.is_none() => {
                self.user(frame).await
            }
            StdoutFrame::Assistant(frame) => children::assistant(self, frame).await,
            StdoutFrame::User(frame) => children::user(self, frame).await,
            // Child text arrives as complete assistant blocks. Never add partial deltas twice.
            StdoutFrame::StreamEvent(_) => Ok(()),
            StdoutFrame::Result(result) => self.result(result).await,
            StdoutFrame::System(system) => self.system(system).await,
            StdoutFrame::CommandLifecycle(lifecycle) => self.command_lifecycle(lifecycle).await,
            StdoutFrame::Recognized { .. } | StdoutFrame::RateLimit(_) => Ok(()),
            StdoutFrame::Unknown { kind, .. } => self.unsupported(&kind).await,
            StdoutFrame::ControlRequest(_)
            | StdoutFrame::ControlResponse(_)
            | StdoutFrame::ControlCancelRequest { .. } => Ok(()),
        }
    }

    async fn stream_event(&self, event: StreamEvent) -> Result<(), ProviderError> {
        let received_at = std::time::Instant::now();
        let Some(address) = self.active_address().await else {
            return Ok(());
        };
        // Prose streamed while a steer waits for the CLI is never the final answer: the steer
        // joins the next model step or starts another CLI turn within this Forge turn.
        let steering = self.steering_waits().await;
        let events = {
            let mut decoder = self.decoder.lock().await;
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
                StreamEvent::ContentBlockStart { index, block_kind } => {
                    if let Some(message) = decoder.current_api_message.clone() {
                        decoder.block_kind.insert((message, index), block_kind);
                    }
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
                                    Some(AgentMessageRole::Commentary),
                                ));
                            }
                            events
                        }
                        StreamDelta::Thinking(text) => {
                            append_text(&mut decoder, &address, &message, index, true, text)?
                        }
                        StreamDelta::Other => Vec::new(),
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
                        Some("tool_use") => classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Commentary),
                        ),
                        Some("end_turn") if steering => classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Commentary),
                        ),
                        Some("end_turn") => classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Response),
                        ),
                        _ => Vec::new(),
                    }
                }
                StreamEvent::ContentBlockStop { .. }
                | StreamEvent::MessageStop
                | StreamEvent::Other { .. } => Vec::new(),
            }
        };
        if !events.is_empty() {
            self.publish_started_steering().await?;
        }
        for event in events {
            self.emit(event).await?;
        }
        Ok(())
    }

    async fn assistant(&self, frame: AssistantFrame) -> Result<(), ProviderError> {
        let Some(address) = self.active_address().await else {
            return Ok(());
        };
        if let Some(error) = frame.error.as_deref() {
            self.decoder.lock().await.last_result = None;
            self.record_assistant_error(error).await;
        }
        let message_id = frame.message.id.clone();
        let mut events = Vec::new();
        {
            let mut decoder = self.decoder.lock().await;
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
            for block in frame.message.content {
                let index = {
                    let counter = decoder
                        .assistant_blocks
                        .entry(message_id.clone())
                        .or_insert(0);
                    let index = *counter;
                    *counter += 1;
                    index
                };
                match block {
                    ContentBlock::Text(text) => events.extend(complete_text(
                        &mut decoder,
                        &address,
                        &message_id,
                        index,
                        false,
                        text.text,
                    )?),
                    ContentBlock::Thinking(thinking) => events.extend(complete_text(
                        &mut decoder,
                        &address,
                        &message_id,
                        index,
                        true,
                        thinking.thinking,
                    )?),
                    ContentBlock::ToolUse(tool) => {
                        // Every earlier prose block precedes this tool call.
                        events.extend(classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Commentary),
                        ));
                        events.extend(start_tool(&mut decoder, &address, tool)?);
                    }
                    ContentBlock::RedactedThinking
                    | ContentBlock::ToolResult(_)
                    | ContentBlock::Image
                    | ContentBlock::Other { .. } => {}
                }
            }
        }
        if !events.is_empty() {
            self.publish_started_steering().await?;
        }
        for event in events {
            self.emit(event).await?;
        }
        Ok(())
    }

    async fn record_assistant_error(&self, error: &str) {
        let _ = self
            .notice(&format!("Claude Code reported an API error: {error}"))
            .await;
    }

    async fn user(&self, frame: UserFrame) -> Result<(), ProviderError> {
        let received_at = std::time::Instant::now();
        let blocks = match frame.message.content {
            UserContent::Text(text) => {
                if !text.starts_with("<local-command") {
                    let mut operation = self.operation.lock().await;
                    if let Some(operation) = operation.as_mut() {
                        if operation.compaction.state == CompactionState::Running {
                            // The first message in the new context is the CLI's compaction summary.
                            operation.compaction.result.summary_content = Some(text);
                        }
                        return Ok(());
                    }
                    drop(operation);
                    self.native_compaction_summary(text).await?;
                }
                return Ok(());
            }
            UserContent::Blocks(blocks) => blocks,
        };
        let Some((address, turn_progress)) = self.active.read().await.as_ref().map(|active| {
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
        let mut workspace_changed = false;
        let mut tool_called = false;
        // Claude supplies one metadata object per frame. A batch cannot prove its owner.
        let mut results = blocks.iter().filter_map(|block| match block {
            ContentBlock::ToolResult(result) => Some(result),
            _ => None,
        });
        if let (Some(result), None) = (results.next(), results.next())
            && !frame.is_replay && !frame.is_synthetic
        {
            children::tool_result(self, result, frame.tool_use_result.as_ref()).await?;
        }
        {
            let mut decoder = self.decoder.lock().await;
            for block in blocks {
                let ContentBlock::ToolResult(result) = block else {
                    continue;
                };
                if let Some(uuid) = &frame.uuid {
                    decoder.checkpoint = Some(uuid.clone());
                }
                let (completion_events, changed) = finish_tool(
                    &mut decoder,
                    &address,
                    turn_progress,
                    result,
                    frame.tool_use_result.as_ref(),
                );
                tool_called |= !completion_events.is_empty();
                workspace_changed |= changed;
                events.extend(completion_events);
            }
            if decoder.tools.values().all(|tool| tool.finished)
                && let Some(started_at) = decoder.native_wait_started.take()
            {
                decoder.native_tool_waits.push((started_at, received_at));
            }
        }
        if tool_called || workspace_changed {
            let mut output = self.output.lock().await;
            output.evidence.tool_called |= tool_called;
            output.evidence.workspace_changed |= workspace_changed;
        }
        for event in events {
            self.emit(event).await?;
        }
        Ok(())
    }

    async fn system(&self, system: SystemFrame) -> Result<(), ProviderError> {
        match system {
            SystemFrame::Init(_) => Ok(()),
            SystemFrame::Status(status) => {
                let mut operation = self.operation.lock().await;
                let Some(operation) = operation.as_mut() else {
                    drop(operation);
                    return self.native_compaction_status(status).await;
                };
                let update = apply_compaction_status(&mut operation.compaction, &status);
                if update {
                    let event = AdapterActivity::Thread {
                        thread_id: operation.sink.scope().thread_id().clone(),
                        event: ThreadEvent::compaction_updated(operation.compaction.clone()),
                    };
                    operation.sink.activity_writer().send_wait(event).await?;
                }
                Ok(())
            }
            SystemFrame::CompactBoundary(boundary) => {
                let mut operation = self.operation.lock().await;
                let Some(operation) = operation.as_mut() else {
                    drop(operation);
                    return self.native_compaction_boundary(boundary).await;
                };
                let metadata = &boundary.compact_metadata;
                apply_compact_metadata(&mut operation.compaction, metadata);
                let result = &mut operation.compaction.result;
                result.context_tokens_before = metadata.pre_tokens;
                result.context_tokens_after = metadata.post_tokens;
                Ok(())
            }
            SystemFrame::TaskStarted(task) => {
                if !children::task_started(self, &task).await? && task.is_backgrounded == Some(true) {
                    self.notice("Claude Code started a background task, which Forge does not track").await?;
                }
                Ok(())
            }
            SystemFrame::TaskNotification(task) => children::notification(self, task).await,
            SystemFrame::ApiRetry(retry) => {
                let attempt = match (retry.attempt, retry.max_retries) {
                    (Some(attempt), Some(maximum)) => format!(" (attempt {attempt} of {maximum})"),
                    _ => String::new(),
                };
                let text = format!(
                    "Claude Code is retrying an API request{attempt}: {}",
                    retry.error.as_deref().unwrap_or("unknown error")
                );
                // Retries repeat with new attempt numbers; report each one.
                self.reported_notices.lock().await.remove(&text);
                self.notice(&text).await
            }
            SystemFrame::Informational(info) => {
                if matches!(info.level.as_deref(), Some("warning" | "notice")) {
                    self.notice(&info.content).await
                } else {
                    Ok(())
                }
            }
            SystemFrame::Notification(notification) => self.notice(&notification.text).await,
            SystemFrame::Unknown { subtype, .. } => {
                self.unsupported(&format!("system/{subtype}")).await
            }
            SystemFrame::ThinkingTokens
            | SystemFrame::SessionStateChanged { .. }
            | SystemFrame::Recognized { .. } => Ok(()),
        }
    }

    async fn result(&self, result: ResultFrame) -> Result<(), ProviderError> {
        if let Some(operation) = self.operation.lock().await.as_mut()
            && result.local_command.as_deref() == Some("compact")
        {
            if operation.compaction.state == CompactionState::Running {
                operation.compaction.state = if result.is_error {
                    CompactionState::Failed
                } else {
                    CompactionState::Completed
                };
                operation.compaction.completed_at_ms = Some(now_ms());
            }
            // The command's output is the CLI's answer to the user, such as "Not enough
            // messages to compact.", and explains a failure whose status carried no words.
            if operation.compaction.state == CompactionState::Failed
                && operation.compaction.result.provider_explanation.is_none()
            {
                operation.compaction.result.provider_explanation = result
                    .result
                    .as_deref()
                    .into_iter()
                    .chain(result.errors.iter().map(String::as_str))
                    .find_map(compaction_explanation);
            }
            if let Some(ended) = operation.ended.take() {
                let _ = ended.send(CompactionEnd {
                    compaction: Some(operation.compaction.clone()),
                });
            }
            return Ok(());
        }
        let active = self
            .active
            .read()
            .await
            .as_ref()
            .map(|active| (active.address.clone(), active.interrupting));
        let Some((address, interrupting)) = active else {
            if result.unsolicited() {
                return Err(ProviderError::Observation(
                    lifecycle::ObservationFailure::LifecycleUnavailable,
                ));
            }
            return Ok(());
        };
        let streamed_usage = std::mem::take(&mut self.decoder.lock().await.message_usage);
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
            self.decoder
                .lock()
                .await
                .usage_durations
                .push(result.duration_ms);
            let report = TurnUsageReport::accounting(
                identity::UsageReportId::new(result.uuid.clone()).map_err(|error| {
                    provider_failure(ProviderFailureKind::Protocol).with_source(error)
                })?,
                now_ms(),
                Some(usage::TokenUsage {
                    input: usage.total_input(),
                    cached_input: usage.cache_read_input_tokens,
                    reasoning: None,
                    output: usage.output_tokens,
                }),
                result.duration_ms,
            )
            .map_err(|error| provider_failure(ProviderFailureKind::Protocol).with_source(error))?;
            self.emit(AdapterActivity::Turn {
                thread_id: address.thread_id,
                turn_id: address.turn_id,
                event: TurnMetadataEvent::Usage(report),
            })
            .await?;
        }
        let outcome = result_outcome(&result);
        let failure_message = if matches!(outcome, turn::TurnOutcome::Failed { .. }) {
            result.failure_message()
        } else {
            None
        };
        let (checkpoint, unanswered, duration_ms) = {
            let mut decoder = self.decoder.lock().await;
            decoder.last_result = Some(result);
            decoder.current_api_message = None;
            (
                decoder.checkpoint.clone(),
                decoder.unanswered_input,
                decoder.usage_duration_ms(),
            )
        };
        // Decide under the turn lock so concurrently written steering either joins this decision
        // or is rejected. Steering the CLI has not started yet starts the next CLI turn, which
        // continues this Forge turn. An interrupt discards queued input, so it always ends the turn.
        let mut active = self.active.write().await;
        let Some(active) = active.as_mut() else {
            return Ok(());
        };
        active.native_turn_running = false;
        if !active.interrupting && self.awaits_native_start(active) {
            return Ok(());
        }
        let (outcome, failure_message) = if active.interrupting || interrupted {
            (turn::TurnOutcome::Interrupted, None)
        } else {
            (outcome, failure_message)
        };
        self.end_turn(Ok(TurnEnd {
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
}
