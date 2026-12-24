use std::collections::HashSet;

use crate::session::command::AdmittedPrompt;
use crate::session::input::{
    InputStatus, InputIntent as QueueIntent, InputMessage, InputKind, InputRoute,
    InputSnapshot,
};
use forge_transcript::{PendingInputRows, PresentedInput};

/// Collect admitted composer prompts and queued messages for display.
pub(super) fn pending_inputs(
    mut admitted: Vec<AdmittedPrompt>,
    input: &InputSnapshot,
    automatic_route: Option<InputRoute>,
) -> Option<PendingInputRows> {
    let mut queue = Vec::new();
    let mut steering = Vec::new();
    let mut applied_ids = HashSet::new();
    for message in &input.messages {
        if !admitted.is_empty() {
            applied_ids.insert(&message.id);
        }
        let question_reply = matches!(
            message.kind,
            InputKind::Question { .. } | InputKind::Clarification { .. }
        );
        if !question_reply && !matches!(message.kind, InputKind::User) {
            continue;
        }
        // The queue retains an accepted steer until the exchange owns it. pending_row
        // suppresses the overlap, including a stale receipt after consumption.
        let status = message.status();
        if status == InputStatus::Accepted {
            if message.is_accepted_user_steer() {
                steering.push(presented_input(message, false));
            }
            continue;
        }
        let claimed_steer = status == InputStatus::Sending
            && message.route() == Some(InputRoute::Steering);
        let destination = if claimed_steer && !question_reply {
            Some(InputRoute::Steering)
        } else if question_reply
            || input.suspended
            || message.reservation().is_some()
            || message.error().is_some()
            || message.intent == QueueIntent::Queue
        {
            Some(InputRoute::Turn)
        } else if status == InputStatus::Sending {
            None
        } else {
            automatic_route
        };
        if let Some(destination) = destination {
            match destination {
                InputRoute::Steering => steering.push(presented_input(message, question_reply)),
                InputRoute::Turn => queue.push(presented_input(message, question_reply)),
            }
        }
    }
    for prompt in &mut admitted {
        if !applied_ids.insert(&prompt.id) {
            continue;
        }
        let destination = if prompt.intent == QueueIntent::Queue || input.suspended {
            Some(InputRoute::Turn)
        } else {
            automatic_route
        };
        if let Some(destination) = destination {
            let row = PresentedInput {
                id: prompt.id.as_str().to_owned(),
                text: std::mem::take(&mut prompt.text),
                editing: false,
                failure: None,
                question_reply: false,
            };
            match destination {
                InputRoute::Steering => steering.push(row),
                InputRoute::Turn => queue.push(row),
            }
        }
    }
    PendingInputRows::new(queue, steering, input.suspended)
}

fn presented_input(message: &InputMessage, question_reply: bool) -> PresentedInput {
    PresentedInput {
        id: message.id.as_str().to_owned(),
        text: message.text.clone(),
        editing: message.reservation().is_some(),
        failure: message.error().map(str::to_owned),
        question_reply,
    }
}
