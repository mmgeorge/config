//! Place accepted input in source order and track when the provider consumes it.

use crate::{
    Exchange, ExchangeInput, ExchangeNode, ExchangeState, InputConsumption,
    error::Result,
    input::{InputAttachment, InputRoute, UserInputContent},
    source_sequence::SourceHandle,
};
use forge_provider_api::{InvocationScope, SubmissionId};

/// What one recorded turn message is, as far as the transcript is concerned.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum NativeInput {
    /// A message the model produced.
    NotInput,
    /// The echo of a Forge submission, whose own input node stands for it.
    Submission(forge_provider_api::SubmissionId),
    /// Input Harness wrote, which the transcript never shows.
    HarnessAuthored,
    /// Input from outside Forge, such as another client of the same thread, which keeps a row.
    Foreign,
    /// Native input whose text the provider has not reported yet.
    Unread,
}

/// Where input came from, which determines when the model can consume it.
#[derive(Clone, Copy, Debug)]
pub(crate) enum InputOrigin<'turn> {
    /// The provider acknowledged receipt under this invocation.
    Steering(&'turn InvocationScope),
    /// The provider accepted the input as the prompt of this invocation.
    TurnPrompt(&'turn InvocationScope),
    /// The provider accepted the fallback prompt before its history row was saved.
    RecoveredPrompt(&'turn InvocationScope),
}

/// A validated input and its placement in the exchange's current source order.
pub struct PreparedInput(pub(super) PreparedInputRecord);

impl PreparedInput {
    /// Retain the same attachments used by the acknowledged native steer.
    pub fn retain_steering_attachments(
        &mut self,
        route: InputRoute,
        attachments: &[InputAttachment],
    ) {
        if matches!(route, InputRoute::Steering)
            && let PreparedInputRecord::New { prompt, .. } = &mut self.0
        {
            prompt.steering_attachments = attachments.to_vec();
        }
    }

    /// Keep the native message timestamp when a late receipt takes its place.
    pub fn display_at_ms(&self, exchange: &Exchange, now_ms: i64) -> i64 {
        if let PreparedInputRecord::New {
            placement:
                InputPlacement {
                    anchor: Some(handle),
                    before: None,
                },
            ..
        } = &self.0
            && let Some(message) = exchange.message_for_node(&exchange.node_list[*handle])
        {
            return message.opened_at_ms();
        }
        now_ms
    }

    /// Borrow the input to persist.
    pub fn prompt<'input>(&'input self, exchange: &'input Exchange) -> &'input ExchangeInput {
        match &self.0 {
            PreparedInputRecord::New { prompt, .. } => prompt,
            PreparedInputRecord::Existing(handle) => exchange.input_at(*handle),
        }
    }

    /// Find where to place input, or keep its first recorded position on a repeat.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn new(
        exchange: &Exchange,
        origin: InputOrigin<'_>,
        id: Option<String>,
        submission_id: Option<SubmissionId>,
        content: UserInputContent,
        now_ms: i64,
    ) -> Result<Self> {
        let state = exchange.state();
        let accepts_input = match origin {
            InputOrigin::Steering(_) | InputOrigin::TurnPrompt(_) => {
                matches!(state, ExchangeState::Running | ExchangeState::Finalizing)
            }
            InputOrigin::RecoveredPrompt(_) => true,
        };
        let by_id = id.as_deref().and_then(|id| exchange.input_handle(id));
        let by_submission = submission_id
            .as_ref()
            .and_then(|submission| {
                exchange
                    .content_index
                    .input_by_submission
                    .get(submission)?
                    .first()
            })
            .map(|position| position.handle);
        if let Some(position) = by_id
            .into_iter()
            .chain(by_submission)
            .min_by_key(|&handle| exchange.node_list.rank(handle))
        {
            return Ok(Self(PreparedInputRecord::Existing(position)));
        }
        crate::error::ensure!(
            accepts_input,
            "input append rejected: exchange={}, state={:?}, origin={origin:?}, input_id={id:?}",
            exchange.id,
            state,
        );
        // Only steering with a submission ID can report consumption. Other input is part of the
        // exchange as soon as Harness records it.
        let steering = match (origin, &submission_id) {
            (InputOrigin::Steering(invocation), Some(submission)) => Some((invocation, submission)),
            _ => None,
        };
        let prompt_invocation = match origin {
            InputOrigin::TurnPrompt(invocation) | InputOrigin::RecoveredPrompt(invocation) => {
                Some(invocation)
            }
            InputOrigin::Steering(_) => None,
        };
        let anchor = steering
            .or(prompt_invocation.zip(submission_id.as_ref()))
            .and_then(|(invocation, submission)| {
                exchange
                    .content_index
                    .consumption_anchors
                    .get(submission)?
                    .get(invocation)?
                    .first()
                    .map(|position| position.handle)
            });
        let consumption = match steering {
            None => InputConsumption::Consumed,
            Some(_) if anchor.is_some() => InputConsumption::Consumed,
            Some((invocation, _)) if exchange.closed_input_consumption.contains(invocation) => {
                InputConsumption::Unconfirmed
            }
            Some((invocation, _)) => InputConsumption::AwaitingConsumption {
                invocation: invocation.clone(),
            },
        };
        let receiving_turn = steering
            .map(|(invocation, _)| invocation)
            .or(prompt_invocation)
            .and_then(|invocation| exchange.turn_by_invocation.get(invocation))
            .map(|&position| &exchange.turn[position]);
        let before = prompt_invocation
            .and(receiving_turn)
            .and_then(|turn| exchange.content_index.turn_nodes.get(turn.id())?.first())
            .map(|position| position.handle)
            .filter(|&first| {
                anchor.is_none_or(|anchor| {
                    exchange.node_list.rank(first) < exchange.node_list.rank(anchor)
                })
            });
        let prompt_ordinal = exchange.content_index.input_positions.len() + 1;
        let prompt = ExchangeInput {
            saved_steer_id: None,
            access_label: receiving_turn
                .and_then(crate::turn::Turn::access_label)
                .map(str::to_owned),
            adopted_attachments: None,
            steering_attachments: Vec::new(),
            text: content.label(),
            content,
            id: id.unwrap_or_else(|| format!("{}:input:{prompt_ordinal}", exchange.id)),
            created_at_ms: now_ms,
            submission_id,
            restarted_submission: None,
            consumption,
        };
        Ok(Self(PreparedInputRecord::New {
            prompt,
            placement: InputPlacement { anchor, before },
        }))
    }
}

#[allow(
    clippy::large_enum_variant,
    reason = "new inputs move directly into source order"
)]
pub(super) enum PreparedInputRecord {
    New {
        prompt: ExchangeInput,
        placement: InputPlacement,
    },
    Existing(SourceHandle),
}

pub(super) struct InputPlacement {
    anchor: Option<SourceHandle>,
    before: Option<SourceHandle>,
}

impl InputPlacement {
    pub(super) fn insert(&self, exchange: &mut Exchange, prompt: ExchangeInput) -> SourceHandle {
        exchange.place_admitted_input(
            ExchangeNode::ExchangeInput { prompt },
            self.anchor,
            self.before,
        )
    }

    // A hidden check result can release a previously blocked response.
    pub(super) fn insert_check_result(
        &self,
        exchange: &mut Exchange,
        prompt: ExchangeInput,
    ) -> (SourceHandle, bool) {
        let node = ExchangeNode::ExchangeInput { prompt };
        let waiting: Vec<_> = exchange
            .check_result_dependents(&node)
            .into_iter()
            .filter(|node| {
                exchange
                    .message_for_node(node)
                    .is_some_and(|message| exchange.awaits_check_result(node, message))
            })
            .filter_map(|node| exchange.content_node_handle(node.id()))
            .collect();
        let handle = exchange.place_admitted_input(node, self.anchor, self.before);
        let changed = self.anchor.is_some()
            || exchange.check_result_changes_previous_boundary(&exchange.node_list[handle])
            || waiting.into_iter().any(|candidate| {
                let node = &exchange.node_list[candidate];
                let message = exchange
                    .message_for_node(node)
                    .expect("check-dependent message");
                !exchange.awaits_check_result(node, message)
            });
        (handle, changed)
    }
}
