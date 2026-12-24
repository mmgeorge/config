//! Trace native observation identity and sanitized diagnostics.

use crate::session::provider::{HarnessEvent, Provider, ThreadIdentity};
use forge_provider_api::{
    ProviderConnectionEvent, ProviderEvent as NativeEvent, TurnEvent,
};

#[derive(Default)]
struct ObservationDiagnostic<'a> {
    message: Option<&'a str>,
    error: Option<String>,
}

pub(super) fn trace(event: &HarnessEvent, provider: &Provider, thread: &ThreadIdentity) {
    if let HarnessEvent::Native {
        source,
        scope,
        event,
    } = event
        && tracing::enabled!(target: "forge::record", tracing::Level::TRACE)
    {
        let diagnostic = observation_diagnostic(event);
        tracing::trace!(
            target: "forge::record",
            event_name = "adapter.observation",
            direction = "incoming",
            provider = provider.descriptor().kind.as_str(),
            session_id = thread.session_id().as_str(),
            exchange_id = scope.invocation().map(|scope| scope.exchange_id.as_str()),
            binding_id = source.binding_id.as_str(),
            event_sequence = source.sequence.get(),
            thread_id = scope.thread_id().as_str(),
            turn_id = scope.invocation().map(|scope| scope.turn_id.as_str()),
            item_id = match event.as_ref() {
                NativeEvent::Item { item_id, .. } => Some(item_id.as_str()),
                _ => None,
            },
            agent_id = match event.as_ref() {
                NativeEvent::Agent { agent_id, .. } => Some(agent_id.as_str()),
                _ => None,
            },
            message = diagnostic.message,
            error = diagnostic.error.as_deref(),
            event = forge_provider_api::events::event_kind(event),
        );
    }
}

/// Extract explanations without formatting message bodies, tool output or native sources.
fn observation_diagnostic(event: &NativeEvent) -> ObservationDiagnostic<'_> {
    use forge_provider_api::{AgentEvent, AgentLifecycleEvent, AgentOutcome, ThreadEvent};
    let mut diagnostic = ObservationDiagnostic::default();
    match event {
        NativeEvent::Provider {
            event: ProviderConnectionEvent::Warning(warning),
        } => {
            diagnostic.message = Some(warning.message.as_str());
        }
        NativeEvent::Provider {
            event: ProviderConnectionEvent::Unavailable(unavailable),
        } => {
            diagnostic.message = Some(unavailable.message.as_str());
            diagnostic.error = Some(match &unavailable.cause {
                Some(cause) => cause.to_string(),
                None => unavailable.failure.to_string(),
            });
        }
        NativeEvent::Thread {
            event: ThreadEvent::Error { error, message },
            ..
        }
        | NativeEvent::Turn {
            event: TurnEvent::Error { error, message },
            ..
        } => {
            diagnostic.message = message.as_deref();
            diagnostic.error = Some(error.to_string());
        }
        NativeEvent::Turn {
            event: TurnEvent::Completed(turn),
            ..
        } => {
            diagnostic.error = turn.result().failure_error().map(|error| error.to_string());
        }
        NativeEvent::Thread {
            event: ThreadEvent::TerminalsUpdated(Err(error)),
            ..
        }
        | NativeEvent::Agent {
            event:
                AgentEvent::Lifecycle {
                    event:
                        AgentLifecycleEvent::Finished {
                            outcome: AgentOutcome::Failed(error),
                            ..
                        },
                },
            ..
        } => diagnostic.error = Some(error.to_string()),
        NativeEvent::Item {
            event: forge_provider_api::ItemEvent::Completed(item),
            ..
        } => {
            diagnostic.error = tool_failure(item);
        }
        _ => {}
    }
    diagnostic
}

fn tool_failure(item: &forge_provider_api::FinishedItem) -> Option<String> {
    use forge_provider_api::{FinishedItem, ToolOutcome};
    let (FinishedItem::CommandExecution(tool)
    | FinishedItem::FileChange(tool)
    | FinishedItem::ToolCall(tool)) = item
    else {
        return None;
    };
    match &tool.outcome {
        ToolOutcome::Failed { diagnostic } => Some(diagnostic.message.to_string()),
        ToolOutcome::Denied { reason } => Some(reason.to_string()),
        _ => None,
    }
}

