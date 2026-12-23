//! Construct native notifications and outcomes for the event provider.
use forge_provider_api::{
    InvocationScope, MessageClassification, ProviderError, ProviderEvent, TestMessageContent,
    TurnAddress,
};
use forge_thread_identity::ScopeOwner;
use std::sync::Arc;

/// Consume one deterministic fixture gate without adding native error semantics.
pub async fn wait_gate(gate: &tokio::sync::Semaphore) -> Result<(), ProviderError> {
    gate.acquire()
        .await
        .map_err(|_| {
            ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Rejected,
            )
        })?
        .forget();
    Ok(())
}

/// Resolve only the host identities registered before native fixture dispatch.
pub fn address(scope: &InvocationScope) -> TurnAddress {
    TurnAddress {
        scope: scope.clone(),
        thread_id: scope.owner().thread_id(),
        turn_id: scope
            .turn_id()
            .expect("fixture invocation identity is nonempty"),
    }
}

pub fn message(
    turn: &TurnAddress,
    id: impl Into<String>,
    role: Option<TestMessageContent>,
    text: impl Into<String>,
) -> Vec<ProviderEvent> {
    let text = text.into();
    if text.is_empty() {
        return Vec::new();
    }
    let text = Arc::new(text);
    use forge_provider_api::message::{
        AgentMessageRole, AgentMessageStart, ItemCompletion, ItemEvent, ItemStart,
        MessageCompletion, MessageOutcome, ReasoningStart,
    };
    let item_id =
        forge_provider_api::ItemId::new(id.into()).expect("fixture item identity is nonempty");
    let start = match role {
        Some(TestMessageContent::Reasoning(kind)) => ItemStart::Reasoning(ReasoningStart {
            text: text.as_ref().clone(),
            kind,
        }),
        Some(TestMessageContent::Commentary) => ItemStart::AgentMessage(AgentMessageStart {
            text: Arc::clone(&text),
            classification: MessageClassification::Known(AgentMessageRole::Commentary),
        }),
        Some(TestMessageContent::Response) => ItemStart::AgentMessage(AgentMessageStart {
            text: Arc::clone(&text),
            classification: MessageClassification::Known(AgentMessageRole::Response),
        }),
        None => ItemStart::AgentMessage(AgentMessageStart {
            text: Arc::clone(&text),
            classification: MessageClassification::Unclassified,
        }),
    };
    let completion = MessageCompletion {
        text,
        outcome: MessageOutcome::Completed,
    };
    let completion = match &start {
        ItemStart::Reasoning(_) => ItemCompletion::Reasoning(completion),
        ItemStart::AgentMessage(_) => ItemCompletion::AgentMessage(completion),
        ItemStart::UserMessage(_)
        | ItemStart::CommandExecution(_)
        | ItemStart::FileChange(_)
        | ItemStart::ToolCall(_) => {
            unreachable!("message fixture constructs assistant prose or reasoning only")
        }
    };
    [ItemEvent::Started(start), ItemEvent::Completed(completion)]
        .into_iter()
        .map(|event| ProviderEvent::Item {
            thread_id: turn.thread_id.clone(),
            turn_id: turn.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        })
        .collect()
}

/// Account for this fixture's exact accepted request in its native result.
pub fn native_result(
    request: &forge_provider_api::PromptRequest,
    outcome: forge_provider_api::turn::TurnOutcome,
) -> forge_provider_api::TurnResult {
    forge_provider_api::TurnResult::new(
        outcome,
        forge_provider_runtime::error::now_ms(),
        None,
        request.input_coverage(),
        Vec::new(),
        None,
    )
    .expect("one accepted fixture input has nonconflicting coverage")
}

/// Restrict fixture observations to the same activity vocabulary available to real adapters.
pub fn activity(
    event: ProviderEvent,
) -> Result<forge_provider_api::AdapterActivity, ProviderError> {
    use forge_provider_api::{
        AdapterActivity, ProviderConnectionEvent, TurnEvent, TurnMetadataEvent,
    };
    match event {
        ProviderEvent::Thread { thread_id, event } => {
            Ok(AdapterActivity::Thread { thread_id, event })
        }
        ProviderEvent::Item {
            thread_id,
            turn_id,
            item_id,
            event,
        } => Ok(AdapterActivity::Item {
            thread_id,
            turn_id,
            item_id,
            event,
        }),
        ProviderEvent::Agent { agent_id, event } => Ok(AdapterActivity::Agent { agent_id, event }),
        ProviderEvent::Turn {
            thread_id,
            turn_id,
            event,
        } => {
            let event = match event {
                TurnEvent::Error { error, message } => TurnMetadataEvent::Error { error, message },
                TurnEvent::ModelResolved(model) => TurnMetadataEvent::ModelResolved(model),
                TurnEvent::Usage(usage) => TurnMetadataEvent::Usage(usage),
                TurnEvent::InstructionRead(read) => TurnMetadataEvent::InstructionRead(read),
                TurnEvent::Status(message) => TurnMetadataEvent::Status(message),
                TurnEvent::TodosChanged => TurnMetadataEvent::TodosChanged,
                TurnEvent::Started(_) | TurnEvent::Completed(_) => {
                    return Err(ProviderError::Execution(
                        forge_provider_api::ExecutionFault::InvalidRequiredEvent,
                    ));
                }
            };
            Ok(AdapterActivity::Turn {
                thread_id,
                turn_id,
                event,
            })
        }
        ProviderEvent::Provider {
            event: ProviderConnectionEvent::Warning(warning),
        } => Ok(AdapterActivity::Warning(warning)),
        ProviderEvent::Provider {
            event:
                ProviderConnectionEvent::CapabilitiesChanged(_)
                | ProviderConnectionEvent::Unavailable(_),
        } => Err(ProviderError::Execution(
            forge_provider_api::ExecutionFault::InvalidRequiredEvent,
        )),
    }
}

/// Hold an accepted turn, fail it, then reject native initialization during recovery.
pub struct FailedRestart {
    /// Signals that the first turn owns the provider's steering lane.
    pub started: tokio::sync::oneshot::Receiver<()>,
    /// Release the failed terminal only after the test has queued its follow-ups.
    pub finish: tokio::sync::oneshot::Sender<()>,
    /// Inputs delivered after the editor reopens the conversation.
    pub resumed: tokio::sync::mpsc::UnboundedReceiver<String>,
    /// Adapter shared by the original and resumed session.
    pub provider: std::sync::Arc<super::EventFixtureProvider>,
}

/// Install a session that cannot recover automatically after a protocol failure.
pub fn failed_restart() -> FailedRestart {
    use forge_provider_api::{ProviderFailureKind, ProviderOperation, turn::TurnOutcome};
    let catalog = super::catalog();
    let descriptor = catalog
        .descriptor(&catalog.nonselectable_id().unwrap())
        .unwrap();
    let (entered, started) = tokio::sync::oneshot::channel();
    let (finish, gate) = tokio::sync::oneshot::channel();
    let turn = std::sync::Mutex::new(Some((entered, gate)));
    let (delivered, resumed) = tokio::sync::mpsc::unbounded_channel();
    let provider = super::EventFixtureProvider::new(descriptor, move |request, sink, start, _| {
        let turn = turn.lock().unwrap().take();
        let delivered = delivered.clone();
        async move {
            start.observed(1).await?;
            let Some((entered, gate)) = turn else {
                if let Some(forge_provider_api::PromptInput::Text(text)) =
                    request.input.user_input()
                {
                    let _ = delivered.send(text.clone());
                }
                for event in message(
                    &address(&request.scope),
                    "reply",
                    Some(TestMessageContent::Response),
                    "Recovered",
                ) {
                    sink.send_wait(activity(event)?).await?;
                }
                return Ok(native_result(
                    &request,
                    TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ));
            };
            let _ = entered.send(());
            gate.await.map_err(|_| ProviderError::Cancelled)?;
            Ok(native_result(&request, TurnOutcome::uncertain_failure()))
        }
    });
    provider.with_steering(|_| async { Err(ProviderError::InputNotConsumed(None)) });
    // The root runtime keeps one adapter across owner replacement. Only the automatic
    // restart fails. The editor's later resume opens a new binding on this adapter.
    let opens = std::sync::atomic::AtomicUsize::new(0);
    provider.with_session_open(move |_| {
        let attempt = opens.fetch_add(1, std::sync::atomic::Ordering::AcqRel);
        async move {
            if attempt != 1 {
                Ok(())
            } else {
                Err(ProviderError::failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::Initialization,
                ))
            }
        }
    });
    FailedRestart {
        started,
        finish,
        resumed,
        provider,
    }
}
