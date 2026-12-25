use super::*;

mod planning;
mod tools;

use planning::planning_steps;
use tools::{
    FileArguments, configure_unset_checks, mock_call_id, run_file_write, run_native_subagent,
    run_tool_call,
};

/// Track dispatch separately from acceptance, including terminal-only acknowledgments.
enum PromptState {
    Preparing,
    Dispatched,
    Accepted,
}

struct PromptProgress {
    prompt_state: PromptState,
    start: NativeTurnStart,
    covered: Vec<CoveredInput>,
}

pub(super) async fn run_prompt(
    session: Arc<MockSession>,
    control: Arc<MockControl>,
    request: PromptRequest,
    script: Option<TestPromptScript>,
    cancelled: watch::Receiver<bool>,
    accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
    start: NativeTurnStart,
) -> Result<(), ProviderError> {
    let mut progress = PromptProgress {
        prompt_state: PromptState::Preparing,
        start,
        covered: request.input_coverage(),
    };
    let mut accepted = Some(accepted);
    let result = run_prompt_inner(
        session.clone(),
        control,
        &request,
        script,
        cancelled,
        &mut accepted,
        &mut progress,
    )
    .await;
    match result {
        Ok(()) => accept_prompt(&session, &request, &mut accepted, &mut progress).await,
        Err(error) => Err(error),
    }
}

async fn run_prompt_inner(
    session: Arc<MockSession>,
    control: Arc<MockControl>,
    request: &PromptRequest,
    script: Option<TestPromptScript>,
    mut cancelled: watch::Receiver<bool>,
    accepted: &mut Option<tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>>,
    progress: &mut PromptProgress,
) -> Result<(), ProviderError> {
    let _operation = session.operation.lock().await;
    if *cancelled.borrow() {
        return Err(reject_before_send(&request.receipt, ProviderError::Cancelled).await);
    }

    control
        .submitted_inputs
        .lock()
        .unwrap()
        .entry(session.thread_id.clone())
        .or_default()
        .push(testing::TestSubmittedInput {
            turn_id: request.turn_id.clone(),
            turn: request.input.clone(),
            message_block: request.user_message_block(),
            attachments: request
                .attachments
                .iter()
                .map(|attachment| attachment.path.clone())
                .collect(),
        });
    let thread_id = session.thread_id.clone();
    let scope = request.scope.clone();
    let sink = session.sink.invocation_sink(&scope)?.activity_writer();
    let token = RecoveryToken::new(
        format!(
            "mock-sending\n{}\n{}\n{}",
            request.submission_id.as_str(),
            request.attempt_id.as_str(),
            session
                .binding
                .provider_session_id
                .as_ref()
                .map(ProviderSessionId::as_str)
                .unwrap_or_default()
        )
        .into_bytes(),
    )
    .map_err(|_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Unknown))?;
    request
        .receipt
        .clone()
        .record_sending(Some(token))
        .await
        .map_err(|error| ProviderError::InputNotConsumed(Some(Box::new(error))))?;
    ensure_open(&session, ProviderOperation::TurnStart)?;
    request.send.confirm();
    progress.prompt_state = PromptState::Dispatched;
    let timing = script
        .as_ref()
        .map(|script| script.acceptance)
        .unwrap_or_default();
    if timing == testing::TestInputAcceptance::BeforeResponse {
        accept_prompt(&session, request, accepted, progress).await?;
    }

    // A cancellation observed after dispatch reaches the arrival select below, which retains an
    // interrupted terminal. Returning an error here would invalidate the binding instead.
    let turn = TurnAddress {
        scope: scope.clone(),
        thread_id: request.thread_id.clone(),
        turn_id: request.turn_id.clone(),
    };
    progress.start.publish_started(now_ms()).await?;
    if let Some(model_id) = session.invocation_model.lock().await.clone() {
        sink.send_wait(AdapterActivity::Turn {
            thread_id: turn.thread_id.clone(),
            turn_id: turn.turn_id.clone(),
            event: TurnMetadataEvent::ModelResolved(ResolvedModel {
                model_id: ModelId::new(model_id).map_err(|_| {
                    failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
                })?,
                confirmed_at_ms: now_ms(),
            }),
        })
        .await?;
    }
    let mut prompt_parts = Vec::new();
    for (index, recovered) in request.recovered_inputs.iter().enumerate() {
        prompt_parts.push(recovered.block(index + 1));
        prompt_parts.extend(
            recovered
                .attachments
                .iter()
                .map(|attachment| attachment.context.clone()),
        );
        prompt_parts.extend(recovered.input.user_input().map(input::render_input));
    }
    // Harness workflow instructions are a provider contract, not user-visible prompt text, so
    // response holds and echoes report only what the user and task supplied.
    prompt_parts.extend(
        request
            .attachments
            .iter()
            .map(|attachment| attachment.context.clone()),
    );
    prompt_parts.push(render_turn(&request.input));
    if request.input.user_input().is_some()
        && request.input.restarted_steering_ids().next().is_some()
    {
        prompt_parts.push(forge_provider_api::forge::input_block(&request.input));
    }
    let prompt = prompt_parts.join("\n\n");
    // A leading collection barrier also applies when the prompt is interrupted
    // during the initial response hold, before any response steps execute.
    if let Some(TestPromptStep::CollectionBarrier { id }) =
        script.as_ref().and_then(|script| script.steps.first())
    {
        *session.collection_barrier.lock().await = Some(id.clone());
    }
    let hold = tokio::select! {
        result = control.arrive(&thread_id, request.execution, prompt.clone()) => result,
        _ = cancelled.wait_for(|value| *value) => Err(ProviderError::Cancelled),
    };
    let steering = {
        let mut active = session.active.lock().await;
        let invocation = active
            .as_mut()
            .filter(|active| active.scope == scope)
            .ok_or_else(|| {
                ProviderError::from(
                    ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::WrongInvocation,
                    )
                    .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Invalidated),
                )
            })?;
        match std::mem::replace(&mut invocation.phase, MockInputPhase::Responding) {
            MockInputPhase::Receiving(steering) => steering,
            MockInputPhase::Responding => Vec::new(),
        }
    };
    let mut submissions = vec![request.submission_id.clone()];
    submissions.extend(steering.iter().filter_map(|input| input.submission.clone()));
    progress
        .covered
        .extend(steering.iter().filter_map(|input| input.covered.clone()));
    if let Err(error) = hold {
        if matches!(error, ProviderError::Cancelled) {
            retain_terminal(
                &session,
                &sink,
                &scope,
                Some(turn.clone()),
                TurnOutcome::Interrupted,
                &progress.covered,
                None,
            )
            .await?;
            *session.cancelled_submission.lock().await = Some(request.submission_id.clone());
            return Ok(());
        }
        return Err(error);
    }
    // The response begins here, so this is where the mock consumes queued steering. Each
    // tracked input reports its consumption as a native user item carrying its submission,
    // the same evidence real providers publish, before any output that could use it.
    for input in &steering {
        let Some(submission) = input.submission.clone() else {
            continue;
        };
        let item_id =
            ItemId::new(uuid::Uuid::new_v4().to_string()).expect("allocated item ID is nonempty");
        for activity in AdapterActivity::input_consumed(
            &turn.thread_id,
            &turn.turn_id,
            &item_id,
            submission,
            input.text.clone(),
        ) {
            sink.send_wait(activity).await?;
        }
    }

    let unscripted = script.is_none();
    let script = match script {
        Some(script) => script,
        None => {
            let steering = if steering.is_empty() {
                String::new()
            } else {
                format!(
                    "\n\nSteering constraints:\n{}",
                    steering
                        .iter()
                        .map(|input| format!("- {}", input.text))
                        .collect::<Vec<_>>()
                        .join("\n")
                )
            };
            let mut steps = planning_steps(request, &prompt);
            steps.push(TestPromptStep::Message {
                content: TestMessageContent::Response,
                text: format!("Mock response: {prompt}{steering}"),
            });
            TestPromptScript {
                acceptance: testing::TestInputAcceptance::BeforeResponse,
                steps,
                terminal: TestPromptTerminal::Completed,
            }
        }
    };
    let steps = if script.steps.is_empty() {
        vec![TestPromptStep::Message {
            content: TestMessageContent::Response,
            text: format!("Mock response: {prompt}"),
        }]
    } else {
        script.steps.clone()
    };
    if unscripted {
        let configured = tokio::select! {
            result = configure_unset_checks(&session, request, &prompt, &sink, &turn) => result,
            _ = cancelled.wait_for(|value| *value) => Err(ProviderError::Cancelled),
        };
        if let Err(error) = configured {
            if matches!(error, ProviderError::Cancelled) {
                retain_terminal(
                    &session,
                    &sink,
                    &scope,
                    Some(turn),
                    TurnOutcome::Interrupted,
                    &progress.covered,
                    None,
                )
                .await?;
                return Ok(());
            }
            return Err(error);
        }
    }
    // Streamed messages the script started, by its own name, with their accumulated text.
    let mut streamed: HashMap<String, (ItemId, String)> = HashMap::new();
    // A scripted shell command is a command item from its announcement to its completion, as
    // every real adapter reports one.
    let mut command_items = std::collections::HashSet::new();
    for step in steps {
        match step {
            TestPromptStep::CollectionBarrier { id } => {
                *session.collection_barrier.lock().await = Some(id);
            }
            TestPromptStep::UnclassifiedMessageStart { item, text } => {
                let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())
                    .expect("allocated item ID is nonempty");
                if streamed
                    .insert(item, (item_id.clone(), text.clone()))
                    .is_some()
                {
                    return Err(scripted_message_failure());
                }
                sink.send_wait(AdapterActivity::Item {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    item_id,
                    event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                        text: text.into(),
                        classification: MessageClassification::Unclassified,
                    })),
                })
                .await?;
            }
            TestPromptStep::MessageDelta { item, text } => {
                let (item_id, accumulated) = streamed
                    .get_mut(&item)
                    .ok_or_else(scripted_message_failure)?;
                accumulated.push_str(&text);
                sink.send_wait(AdapterActivity::Item {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    item_id: item_id.clone(),
                    event: ItemEvent::Message {
                        event: MessageItemEvent::Delta(text),
                    },
                })
                .await?;
            }
            TestPromptStep::MessageSnapshot { item, content } => {
                let (item_id, text) = streamed
                    .remove(&item)
                    .ok_or_else(scripted_message_failure)?;
                let role = match content {
                    TestMessageContent::Commentary => AgentMessageRole::Commentary,
                    TestMessageContent::Response => AgentMessageRole::Response,
                    TestMessageContent::Reasoning(_) => return Err(scripted_message_failure()),
                };
                for event in [
                    ItemEvent::Message {
                        event: MessageItemEvent::Classified(MessageClassification::Known(role)),
                    },
                    ItemEvent::Completed(FinishedItem::AgentMessage(MessageSnapshot {
                        text: text.into(),
                        outcome: MessageOutcome::Completed,
                    })),
                ] {
                    sink.send_wait(AdapterActivity::Item {
                        thread_id: turn.thread_id.clone(),
                        turn_id: turn.turn_id.clone(),
                        item_id: item_id.clone(),
                        event,
                    })
                    .await?;
                }
            }
            TestPromptStep::Barrier { id } => {
                let hold = control.find(&thread_id, &id)?;
                let result = tokio::select! {
                    result = control.arrive_hold(hold, &thread_id, request.execution, prompt.clone()) => result,
                    _ = cancelled.wait_for(|value| *value) => Err(ProviderError::Cancelled),
                };
                if let Err(error) = result {
                    if matches!(error, ProviderError::Cancelled) {
                        retain_terminal(
                            &session,
                            &sink,
                            &scope,
                            Some(turn),
                            TurnOutcome::Interrupted,
                            &progress.covered,
                            None,
                        )
                        .await?;
                        *session.cancelled_submission.lock().await =
                            Some(request.submission_id.clone());
                        return Ok(());
                    }
                    return Err(error);
                }
            }
            TestPromptStep::Message { content, text } => {
                let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())
                    .expect("allocated item ID is nonempty");
                let text = Arc::new(text);
                let start = match content {
                    TestMessageContent::Reasoning(forge_provider_api::ReasoningKind::Full) => {
                        ItemStart::Reasoning(ReasoningStart {
                            text: text.as_ref().clone(),
                            kind: ReasoningKind::Full,
                        })
                    }
                    TestMessageContent::Reasoning(forge_provider_api::ReasoningKind::Summary) => {
                        ItemStart::Reasoning(ReasoningStart {
                            text: text.as_ref().clone(),
                            kind: ReasoningKind::Summary,
                        })
                    }
                    TestMessageContent::Commentary => ItemStart::AgentMessage(AgentMessageStart {
                        text: Arc::clone(&text),
                        classification: MessageClassification::Known(AgentMessageRole::Commentary),
                    }),
                    TestMessageContent::Response => ItemStart::AgentMessage(AgentMessageStart {
                        text: Arc::clone(&text),
                        classification: MessageClassification::Known(AgentMessageRole::Response),
                    }),
                };
                let snapshot = MessageSnapshot {
                    text,
                    outcome: MessageOutcome::Completed,
                };
                let snapshot = match content {
                    TestMessageContent::Reasoning(forge_provider_api::ReasoningKind::Full)
                    | TestMessageContent::Reasoning(forge_provider_api::ReasoningKind::Summary) => {
                        FinishedItem::Reasoning(snapshot)
                    }
                    TestMessageContent::Commentary | TestMessageContent::Response => {
                        FinishedItem::AgentMessage(snapshot)
                    }
                };
                sink.send_wait(AdapterActivity::Item {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    item_id: item_id.clone(),
                    event: ItemEvent::Started(start),
                })
                .await?;
                sink.send_wait(AdapterActivity::Item {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    item_id,
                    event: ItemEvent::Completed(snapshot),
                })
                .await?;
            }
            TestPromptStep::Todos { todos } => {
                *session.todos.lock().await = todos;
                sink.send_wait(AdapterActivity::Turn {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    event: forge_provider_api::TurnMetadataEvent::TodosChanged,
                })
                .await?;
            }
            TestPromptStep::ContextUsage { report } => {
                sink.send_wait(AdapterActivity::Thread {
                    thread_id: turn.thread_id.clone(),
                    event: ThreadEvent::ContextUsage(report),
                })
                .await?;
            }
            TestPromptStep::Usage { report } => {
                sink.send_wait(AdapterActivity::Turn {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    event: forge_provider_api::TurnMetadataEvent::Usage(report),
                })
                .await?;
            }
            TestPromptStep::CompactionStarted { id } => {
                sink.send_wait(AdapterActivity::Thread {
                    thread_id: turn.thread_id.clone(),
                    event: ThreadEvent::CompactionUpdated {
                        turn_id: Some(turn.turn_id.clone()),
                        compaction: Box::new(Compaction {
                            id,
                            thread_id: turn.thread_id.as_str().to_owned(),
                            state: CompactionState::Running,
                            manual: false,
                            started_at_ms: None,
                            completed_at_ms: None,
                            result: CompactionResult::default(),
                        }),
                    },
                })
                .await?;
            }
            TestPromptStep::ToolCall { name, arguments } => {
                let call = host_tools::ToolCall {
                    id: mock_call_id(),
                    item_id: None,
                    name,
                    arguments: arguments.into(),
                };
                let called = tokio::select! {
                    result = run_tool_call(&session, request, &sink, &turn, call) => result.map(drop),
                    _ = cancelled.wait_for(|value| *value) => Err(ProviderError::Cancelled),
                };
                if let Err(error) = called {
                    if matches!(error, ProviderError::Cancelled) {
                        retain_terminal(
                            &session,
                            &sink,
                            &scope,
                            Some(turn),
                            TurnOutcome::Interrupted,
                            &progress.covered,
                            None,
                        )
                        .await?;
                        return Ok(());
                    }
                    return Err(error);
                }
            }
            TestPromptStep::FileWrite { path, text } => {
                run_file_write(&session, request, &sink, &turn, path, text).await?;
            }
            TestPromptStep::NativeSubagent {
                name,
                text,
                finishes_after_cancel,
            } => {
                let cancellation = finishes_after_cancel.then_some(&mut cancelled);
                run_native_subagent(&session, &sink, &turn, name, text, cancellation).await?;
                if finishes_after_cancel {
                    retain_terminal(
                        &session,
                        &sink,
                        &scope,
                        Some(turn),
                        TurnOutcome::Interrupted,
                        &progress.covered,
                        None,
                    )
                    .await?;
                    return Ok(());
                }
            }
            TestPromptStep::FileRead { path } => {
                ensure_open(&session, ProviderOperation::TurnStart)?;
                let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())
                    .expect("allocated identity is nonempty");
                let descriptor = ToolDescriptor {
                    semantics: tool::ToolSemantics::Read {
                        paths: vec![path.clone()],
                        directory: None,
                    },
                    name: "read_file".into(),
                    title: format!("Read {path}"),
                    arguments: InspectableArguments::capture(FileArguments { path: &path })
                        .expect("file arguments serialize"),
                };
                sink.send_wait(AdapterActivity::Item {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    item_id: item_id.clone(),
                    event: ItemEvent::Started(ItemStart::ToolCall(descriptor)),
                })
                .await?;
                sink.send_wait(AdapterActivity::Item {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    item_id,
                    event: ItemEvent::Completed(FinishedItem::ToolCall(ToolSnapshot {
                        outcome: ToolOutcome::Succeeded,
                        descriptor: None,
                        output: None,
                        changes: ProviderChangeSet::default(),
                    })),
                })
                .await?;
            }
            TestPromptStep::ToolEvent { id, event } => {
                ensure_open(&session, ProviderOperation::TurnStart)?;
                let event = match event {
                    forge_provider_api::testing::TestToolEvent::Announced { descriptor } => {
                        if matches!(descriptor.semantics, tool::ToolSemantics::Command { .. }) {
                            command_items.insert(id.clone());
                            ItemEvent::Started(ItemStart::CommandExecution(descriptor))
                        } else {
                            ItemEvent::Started(ItemStart::ToolCall(descriptor))
                        }
                    }
                    forge_provider_api::testing::TestToolEvent::ExecutionStarted => {
                        ItemEvent::Tool {
                            event: ToolItemEvent::ExecutionStarted,
                        }
                    }
                    forge_provider_api::testing::TestToolEvent::OutputDelta { text } => {
                        ItemEvent::Tool {
                            event: ToolItemEvent::Output(forge_provider_api::TextUpdate::Append(
                                text,
                            )),
                        }
                    }
                    forge_provider_api::testing::TestToolEvent::Completed { outcome } => {
                        let snapshot = ToolSnapshot {
                            outcome,
                            descriptor: None,
                            output: None,
                            changes: ProviderChangeSet::default(),
                        };
                        ItemEvent::Completed(if command_items.contains(&id) {
                            FinishedItem::CommandExecution(snapshot)
                        } else {
                            FinishedItem::ToolCall(snapshot)
                        })
                    }
                };
                sink.send_wait(AdapterActivity::Item {
                    thread_id: turn.thread_id.clone(),
                    turn_id: turn.turn_id.clone(),
                    item_id: id,
                    event,
                })
                .await?;
            }
        }
    }
    let (outcome, failure) = match script.terminal {
        TestPromptTerminal::Completed => (
            TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
            },
            None,
        ),
        TestPromptTerminal::Cancelled => (TurnOutcome::Interrupted, None),
        TestPromptTerminal::Failed(kind) => (TurnOutcome::uncertain_failure(), Some((kind, None))),
        TestPromptTerminal::FailedWithMessage { kind, message } => (
            TurnOutcome::uncertain_failure(),
            Some((kind, Some(message))),
        ),
        TestPromptTerminal::ExecutionFailed(failure) => {
            return Err(ProviderError::Execution(failure));
        }
        TestPromptTerminal::RejectedBeforeDispatch(_)
        | TestPromptTerminal::AcknowledgementDisconnected => {
            unreachable!("pre-dispatch terminals are handled before task creation")
        }
    };
    retain_terminal(
        &session,
        &sink,
        &scope,
        Some(turn),
        outcome,
        &progress.covered,
        failure,
    )
    .await?;
    Ok(())
}

/// Commit native acceptance once, independently of dispatch and response observation.
async fn accept_prompt(
    session: &MockSession,
    request: &PromptRequest,
    accepted: &mut Option<tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>>,
    progress: &mut PromptProgress,
) -> Result<(), ProviderError> {
    if matches!(progress.prompt_state, PromptState::Accepted) {
        return Ok(());
    }
    let provider_session_id = session
        .binding
        .provider_session_id
        .as_ref()
        .map(|id| id.as_str())
        .unwrap_or_default();
    let receipt = RecoveryToken::new(
        format!(
            "mock-accepted\n{}\n{}\n{provider_session_id}",
            request.submission_id.as_str(),
            request.attempt_id.as_str()
        )
        .into_bytes(),
    )
    .map_err(|_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Unknown))?;
    if let Some(history) = &session.binding.provider_session_id {
        session.accepted_inputs.lock().await.insert(
            (request.submission_id.clone(), request.attempt_id.clone()),
            history.clone(),
        );
    }
    request
        .receipt
        .clone()
        .record_accepted(Some(receipt))
        .await?;
    progress.prompt_state = PromptState::Accepted;
    let acceptance = InputAcceptance {
        submission_id: request.submission_id.clone(),
    };
    if let Some(accepted) = accepted.take() {
        let _ = accepted.send(Ok(acceptance));
    }
    Ok(())
}

/// Retain native completion evidence without publishing a lifecycle event.
async fn retain_terminal(
    session: &MockSession,
    _sink: &AdapterActivityWriter,
    _scope: &InvocationScope,
    _address: Option<TurnAddress>,
    outcome: TurnOutcome,
    covered: &[CoveredInput],
    scripted_failure: Option<(ProviderErrorKind, Option<String>)>,
) -> Result<(), ProviderError> {
    if matches!(outcome, TurnOutcome::Interrupted) {
        *session.cancelled_submission.lock().await =
            covered.first().map(|input| input.submission_id().clone());
    }
    let checkpoint = covered.last().map(|input| {
        CheckpointId::new(input.submission_id().as_str()).expect("covered input is nonempty")
    });
    *session.history_boundary.lock().await = checkpoint.clone();
    if let Some(checkpoint) = &checkpoint {
        let mut histories = session.control.histories.lock().unwrap();
        let history = histories.entry(session.thread_id.clone()).or_default();
        if history.last() != Some(checkpoint) {
            history.push(checkpoint.clone());
        }
    }
    let (outcome, message) = match (outcome, scripted_failure) {
        (TurnOutcome::Failed { error, retry }, Some((kind, message))) => (
            TurnOutcome::Failed {
                error: ProviderOperationError::new(error.operation(), kind)
                    .at_phase(error.phase(), error.disposition()),
                retry,
            },
            message,
        ),
        (outcome, None) => (outcome, None),
        (
            TurnOutcome::Completed { .. } | TurnOutcome::Interrupted | TurnOutcome::Unknown,
            Some(_),
        ) => {
            unreachable!("only a failed prompt supplies a scripted failure")
        }
    };
    *session.terminal.lock().await = Some(
        TurnResult::new(
            outcome,
            now_ms(),
            None,
            covered.to_vec(),
            vec![],
            checkpoint,
        )
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol))?
        .with_failure_message(message),
    );
    Ok(())
}

/// Reject a scripted message step that names no started message, restarts one, or classifies
/// prose as reasoning.
fn scripted_message_failure() -> ProviderError {
    ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).into()
}
