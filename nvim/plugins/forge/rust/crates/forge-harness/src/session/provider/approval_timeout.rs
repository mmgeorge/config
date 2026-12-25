use super::host_event::{ApprovalScope, PermissionApprovalRequest};
use crate::error::Result;
use crate::session::Exchange;
use forge_transcript::tool_outcome::{TIMEOUT_OUTCOME, execution_display};
use tokio::sync::watch;

/// Track a thread's pending feedback and its subscribers independently.
#[derive(Default)]
pub(super) struct ThreadTimeoutFeedback {
    pub(super) pending: ApprovalTimeoutFeedback,
    sender: Option<watch::Sender<bool>>,
}

impl ThreadTimeoutFeedback {
    /// Subscribe at the current pending state while the registry is locked.
    pub(super) fn subscribe(&mut self) -> watch::Receiver<bool> {
        self.sender
            .get_or_insert_with(|| watch::channel(!self.pending.is_empty()).0)
            .subscribe()
    }

    /// Publish the new presence of feedback before releasing the registry lock.
    pub(super) fn publish(&self) {
        if let Some(sender) = &self.sender {
            sender.send_if_modified(|pending| {
                let present = !self.pending.is_empty();
                if present == *pending {
                    return false;
                }
                *pending = present;
                true
            });
        }
    }

    /// Retain feedback without a subscriber, or a subscriber awaiting future feedback.
    pub(super) fn is_retained(&self) -> bool {
        !self.pending.is_empty()
            || self.sender.as_ref().is_some_and(|sender| sender.receiver_count() > 0)
    }
}

/// Retain the expired requests separately from the instructions sent to their execution owner.
#[derive(Default)]
pub(crate) struct ApprovalTimeoutFeedback {
    request: Vec<PermissionApprovalRequest>,
}

impl ApprovalTimeoutFeedback {
    pub(super) fn request_push(&mut self, request: PermissionApprovalRequest) {
        self.request.push(request);
    }

    pub(super) fn is_empty(&self) -> bool {
        self.request.is_empty()
    }

    /// Check that all retained requests name provider turns in the exchange.
    pub(crate) fn belongs_to_exchange(&self, exchange: &Exchange) -> bool {
        !self.request.is_empty()
            && self.request.iter().all(|request| names_exchange_turn(&request.scope, exchange))
    }

    /// Drop feedback already answered within the settled exchange's turns.
    ///
    /// Thread and operation scopes name no turn and stay for the next provider call.
    /// Return whether any feedback was removed.
    pub(super) fn discard_settled_turns(&mut self, exchange: &Exchange) -> bool {
        let retained = self.request.len();
        self.request.retain(|request| !names_exchange_turn(&request.scope, exchange));
        self.request.len() != retained
    }

    /// Tell the execution owner that each expired operation did not run and is not approved.
    ///
    /// An expiry is not a user rejection, and the model once read "not an explicit rejection" as
    /// permission to run the same command through a terminal tool. The guidance therefore names
    /// the operation, states that it is not approved, and forbids every other route to its effect.
    pub(crate) fn feedback(&self) -> String {
        self.request
            .iter()
            .map(|request| {
                let operation = request
                    .targets
                    .iter()
                    .map(|target| {
                        let detail = target.detail.split_whitespace().collect::<Vec<_>>().join(" ");
                        if detail.is_empty() {
                            target.title.clone()
                        } else {
                            format!("{}: {detail}", target.title)
                        }
                    })
                    .collect::<Vec<_>>()
                    .join("; ");
                format!(
                    "Approval {} ({operation}) expired before the user answered, so Harness rejected it and the operation did not run. It is not approved: do not perform it, or anything with the same effect such as another shell, a terminal or MCP tool, or a script, unless the user approves a new request. Continue the parts of the user's request that do not depend on it, and report that this operation still needs the user's approval. Do not ask whether to continue work the user already requested.",
                    request.request_id.as_str()
                )
            })
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// Format the human notice from original request records and their exact admitted tool items.
    pub(crate) fn display(&self, exchange: Option<&crate::session::Exchange>) -> Result<String> {
        let mut display = String::new();
        for request in &self.request {
            if !display.is_empty() {
                display.push_str("\n\n");
            }
            display.push_str("Request\n  ");
            let question = request
                .reason
                .as_ref()
                .map(|reason| reason.as_str().to_owned())
                .unwrap_or_else(|| {
                    request
                        .targets
                        .iter()
                        .map(|target| target.title.as_str())
                        .collect::<Vec<_>>()
                        .join("; ")
                });
            display.push_str(&question.replace('\n', "\n  "));
            display.push_str("\n\nAction");
            for target in &request.targets {
                display.push_str(&format!(
                    "\n  {}\n    {}",
                    target.title,
                    target.detail.replace('\n', "\n    ")
                ));
                for command in &target.commands {
                    if command.source != target.detail {
                        display
                            .push_str(&format!("\n    {}", command.source.replace('\n', "\n    ")));
                    }
                }
            }
            if let ApprovalScope::Item {
                thread_id,
                turn_id,
                item_id,
            } = &request.scope
            {
                let execution = exchange
                    .into_iter()
                    .flat_map(|exchange| exchange.entry.iter())
                    .filter_map(|entry| match entry {
                        crate::session::ExchangeEntry::Commentary { commentary } => {
                            Some(commentary)
                        }
                        _ => None,
                    })
                    .flat_map(|commentary| &commentary.tool)
                    .filter_map(|tools| tools.store.execution(item_id.as_str()))
                    .find(|execution| {
                        execution.address.thread_id == *thread_id
                            && execution.address.turn_id == *turn_id
                    });
                if let Some(execution) = execution {
                    display.push_str(&execution_display(execution)?);
                }
            }
            display.push_str("\n\n");
            display.push_str(TIMEOUT_OUTCOME);
        }
        Ok(display)
    }
}

fn names_exchange_turn(scope: &ApprovalScope, exchange: &Exchange) -> bool {
    let (thread_id, turn_id) = match scope {
        ApprovalScope::Item { thread_id, turn_id, .. }
        | ApprovalScope::Turn { thread_id, turn_id } => (thread_id, turn_id),
        ApprovalScope::Thread { .. } | ApprovalScope::Operation { .. } => return false,
    };
    exchange.turn.iter().any(|turn| {
        let provider = turn.provider();
        provider.thread_id == *thread_id && provider.turn_id == *turn_id
    })
}
