//! Resolve native turn evidence and determine whether automatic replay is safe.

use crate::session::provider::{InvocationScope, ProviderError, ThreadScope, TurnMetadata, TurnReport, TurnUpdate};
use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
use forge_provider_api::{
    CompletedTurn, FinishedItem, ItemEvent, ItemId, ItemStart, ProviderEvent, ProviderOperationError,
    SanitizedMessage, ThreadEvent, ToolOutcome, TurnAddress, TurnEvent,
};

/// Native evidence used to interpret a terminal result.
#[derive(Default)]
pub(super) struct TurnEvidence {
    metadata: TurnMetadata,
    has_model_output: bool,
    last_tool: LastTool,
}

/// Resolved outcome and facts used to settle or continue the host turn.
pub(super) struct TurnDisposition {
    /// Native outcome merged with host effect reports.
    pub(super) outcome: Result<TurnReport, ProviderError>,
    /// Last tool denial when the model ended without answering it.
    pub(super) unanswered_denial: Option<SanitizedMessage>,
    /// Native failure from a turn with a checkpoint and acknowledged inputs.
    pub(super) terminal_failure: Option<ProviderOperationError>,
}

impl TurnEvidence {
    /// Accumulate only the native observations needed to interpret the result.
    pub(super) fn observe(&mut self, event: &ProviderEvent) {
        match event {
            ProviderEvent::Item { item_id, event, .. } => self.observe_item(item_id, event),
            ProviderEvent::Turn { event: TurnEvent::ModelResolved(model), .. } => {
                self.metadata.runtime.model = Some(model.model_id.to_string());
            }
            ProviderEvent::Thread { event: ThreadEvent::IdentityResolved(identity), .. } => {
                self.metadata.provider_session_id = Some(identity.clone());
            }
            ProviderEvent::Thread { event: ThreadEvent::ContextUsage(usage), .. } => {
                self.metadata.context_usage = Some(usage.clone());
            }
            _ => {}
        }
    }

    /// Integrate host updates and prevent replay after native assistant output.
    pub(super) fn resolve(
        &self,
        scope: &InvocationScope,
        terminal: Result<&CompletedTurn, ProviderError>,
        batches: &[TurnUpdate],
    ) -> TurnDisposition {
        let turn = match terminal {
            Ok(turn) => turn.result(),
            Err(error) => return TurnDisposition {
                outcome: Err(error),
                unanswered_denial: None,
                terminal_failure: None,
            },
        };
        let mut outcome = TurnReport::resolve_turn(
            turn,
            &self.metadata,
            &TurnAddress {
                scope: scope.clone(),
                thread_id: scope.thread_id().clone(),
                turn_id: scope.turn_id.clone(),
            },
            TurnUpdate::merge_reports(batches),
        );
        if self.has_model_output
            && matches!(outcome, Err(ProviderError::Retryable(_)))
            && let Some(error) = turn.failure_error()
        {
            outcome = Err(error);
        }
        let turn_outcome = turn.outcome();
        let unanswered_denial = match (&self.last_tool, &turn_outcome) {
            (LastTool::Denied(reason), TurnOutcome::Completed { stop_reason: TurnEndReason::Normal }) => {
                Some(reason.clone())
            }
            _ => None,
        };
        let terminal_failure = match turn_outcome {
            TurnOutcome::Failed { error, .. }
                if !turn.covered_inputs().is_empty() && turn.checkpoint_id().is_some() => Some(error),
            _ => None,
        };
        TurnDisposition { outcome, unanswered_denial, terminal_failure }
    }

    fn observe_item(&mut self, id: &ItemId, event: &ItemEvent) {
        self.has_model_output |= has_model_output(event);
        match event {
            ItemEvent::Started(
                ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_),
            ) => {
                self.metadata.evidence.tool_called = true;
                self.last_tool = LastTool::Pending(id.clone());
            }
            ItemEvent::Started(ItemStart::AgentMessage(_) | ItemStart::UserMessage(_)) => {
                self.last_tool = LastTool::None;
            }
            ItemEvent::Completed(
                FinishedItem::CommandExecution(tool)
                | FinishedItem::FileChange(tool)
                | FinishedItem::ToolCall(tool),
            ) if matches!(&self.last_tool, LastTool::Pending(current) if current == id) => {
                self.last_tool = match &tool.outcome {
                    ToolOutcome::Denied { reason } => LastTool::Denied(reason.clone()),
                    _ => LastTool::None,
                };
            }
            ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::Changes(changes),
            } => {
                self.metadata.evidence.workspace_changed |= !changes.is_empty();
            }
            ItemEvent::Started(ItemStart::Reasoning(_))
            | ItemEvent::Completed(_)
            | ItemEvent::Tool { .. }
            | ItemEvent::Message { .. } => {}
        }
    }
}

/// Only the latest tool can end a prompt at a denial. Late results for earlier tools
/// cannot supersede a new call or answer, even when prompt settlement closes them.
#[derive(Default)]
enum LastTool {
    #[default]
    None,
    Pending(ItemId),
    Denied(SanitizedMessage),
}

/// Detect native assistant content that makes automatic replay unsafe.
fn has_model_output(event: &forge_provider_api::message::ItemEvent) -> bool {
    use forge_provider_api::message::{FinishedItem, ItemEvent, ItemStart, MessageItemEvent};
    match event {
        ItemEvent::Started(ItemStart::AgentMessage(message)) => !message.text.is_empty(),
        ItemEvent::Started(ItemStart::Reasoning(reasoning)) => !reasoning.text.is_empty(),
        ItemEvent::Message {
            event: MessageItemEvent::Delta(text),
        } => !text.is_empty(),
        ItemEvent::Completed(
            FinishedItem::AgentMessage(message) | FinishedItem::Reasoning(message),
        ) => !message.text.is_empty(),
        ItemEvent::Started(
            ItemStart::UserMessage(_)
            | ItemStart::CommandExecution(_)
            | ItemStart::FileChange(_)
            | ItemStart::ToolCall(_),
        )
        | ItemEvent::Message {
            event: MessageItemEvent::Classified(_),
        }
        | ItemEvent::Tool { .. }
        | ItemEvent::Completed(
            FinishedItem::UserMessage(_)
            | FinishedItem::CommandExecution(_)
            | FinishedItem::FileChange(_)
            | FinishedItem::ToolCall(_),
        ) => false,
    }
}

