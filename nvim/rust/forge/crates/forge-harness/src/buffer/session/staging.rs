use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use super::{TranscriptChange, TranscriptEntry};
use crate::error::{Context, Result};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_session_view::presentation::OpenPresentation;
use forge_session_view::staging::{StagingRow, render};

use crate::buffer::projection::ActivityHeadings;
use crate::buffer::status::{STAGING_BLOCK, StatusDocument};
use crate::buffer::transcript::TranscriptRenderer;
use crate::exchange::command::AdmittedPrompt;
use crate::exchange::{Exchange, ExchangeInput};
use crate::input::{
    InputDelivery, InputIntent as QueueIntent, InputMessage, InputPurpose, InputRoute,
    InputSnapshot,
};
use crate::timeline::{
    TimelineEntry,
    stream::{EntryDetail, EntryPublication, TimelineOperation, TimelineStream},
};

/// Project pending host input alongside accepted steers waiting for consumption.
#[derive(Default)]
pub(super) struct Staging {
    pending: Option<PendingInputRows>,
    inputs_by_exchange: HashMap<String, HashSet<String>>,
    input_owner_count: HashMap<String, usize>,
    waiting_by_exchange: HashMap<String, Vec<WaitingInput>>,
    steering_order: HashMap<String, usize>,
    /// Assistant item visible when each pending steer first appeared.
    pub(super) steering_output: HashMap<String, Option<String>>,
    withdrawn: HashSet<BlockId>,
    retired: HashSet<String>,
    indexed_visibility_changed: bool,
}

#[derive(PartialEq, Eq)]
pub(super) struct PendingInputRows {
    queue: Vec<PresentedInput>,
    steering: Vec<PresentedInput>,
    queue_paused: Option<String>,
}

#[derive(PartialEq, Eq)]
struct PresentedInput {
    id: Option<String>,
    text: String,
    failed: bool,
    failure_notice: Option<String>,
    question_reply: bool,
}

struct WaitingInput {
    id: String,
    text: String,
}

impl From<&ExchangeInput> for WaitingInput {
    fn from(input: &ExchangeInput) -> Self {
        Self {
            id: input.id.clone(),
            text: input.text.clone(),
        }
    }
}

impl Staging {
    /// Show pending user input beside the output it followed, even before native acceptance.
    /// Keep status independent so a new message can retire a preview without confirming delivery.
    pub(super) fn sync_steering(
        &mut self,
        timeline: &TimelineStream,
        view: &mut OpenPresentation<ActivityHeadings>,
    ) -> Result<()> {
        if self.steering_order.is_empty()
            && self.steering_output.is_empty()
            && self.withdrawn.is_empty()
        {
            return Ok(());
        }
        let Some(exchange) = timeline.latest_root_exchange().filter(|exchange| {
            crate::buffer::layout::streams_output(crate::exchange::ConversationSection::whole(
                exchange,
            ))
        }) else {
            self.steering_output.clear();
            self.withdrawn.clear();
            return Ok(());
        };
        let owner = &exchange.id;
        let Some(entry) = view.entry.get_mut(owner) else {
            return Ok(());
        };
        let Some(heading) = entry.activity.exchange.get_mut(owner) else {
            return Ok(());
        };
        let removed = std::mem::take(&mut self.withdrawn);
        let mut additions = Vec::new();
        for (id, order) in &self.steering_order {
            let output = self
                .steering_output
                .entry(id.clone())
                .or_insert_with(|| heading.output.clone());
            let block = BlockId(format!("{id}:prompt"));
            if *output != heading.output || view.transcript.document.block(&block).is_some() {
                continue;
            }
            let text = if let Some(input) = exchange.input_node(id) {
                if !exchange.input_waits_in_status(input) {
                    continue;
                }
                &input.text
            } else if let Some(input) = self
                .pending
                .iter()
                .flat_map(|pending| &pending.steering)
                .find(|row| row.id.as_ref() == Some(id) && !row.failed && !row.question_reply)
            {
                &input.text
            } else {
                continue;
            };
            additions.push((*order, block, text));
        }
        if additions.is_empty() && removed.is_empty() {
            return Ok(());
        }
        additions.sort_unstable_by_key(|(order, _, _)| *order);
        if !removed.is_empty() {
            withdraw_previews(&mut view.transcript, owner, &removed)?;
        }
        let document = &view.transcript.document;
        let commentary = heading
            .output
            .as_ref()
            .and_then(|output| document.block(&BlockId(output.clone())))
            .filter(|block| super::is_progress(block));
        let width = view.transcript.views.profile().unwrap_or(&view.last_width);
        let mut previews = Vec::new();
        let indent = if commentary.is_some() { 2 } else { 0 };
        let renderer =
            TranscriptRenderer::new(forge_buffer::width::LayoutWidth::from(width).inset(indent))?;
        for (_, id, text) in additions {
            let mut block = renderer.unconfirmed_prompt_with_access(
                id,
                text,
                exchange.turn.last().and_then(|turn| turn.access_label()),
            )?;
            block.metadata.transcript_exchange = Some(owner.clone());
            if commentary.is_some() {
                crate::buffer::layout::nest_retained(std::slice::from_mut(&mut block), 2)?;
            }
            TranscriptRenderer::resolve_marker(&mut block)?;
            crate::buffer::message::prepare(&mut block, width)?;
            previews.push(block);
        }
        let mut changes = Vec::new();
        if let Some(parent) = commentary
            && !previews.is_empty()
        {
            changes.push(append_previews(document, owner, parent, previews)?);
        } else {
            for mut block in previews {
                if let Some(node) = &mut block.metadata.node {
                    node.order = heading.next_order;
                    heading.next_order += 1;
                    block.metadata.content_node = Some(node.id.clone());
                }
                changes.push(TranscriptChange::AppendBlock {
                    owner: owner.clone(),
                    block: Box::new(block),
                });
            }
        }
        view.transcript.tool_layout(changes)?;
        view.transcript.combine_section_changes();
        entry.response_tail = None;
        view.apply_projection()?;
        Ok(())
    }

    pub(super) fn new(timeline: &TimelineStream) -> Self {
        let mut staging = Self::default();
        for entry in timeline.entry_list() {
            let TimelineEntry::Exchange { id, exchange, .. } = entry else {
                continue;
            };
            let inputs: HashSet<String> = history_inputs(exchange).map(str::to_owned).collect();
            for input in &inputs {
                *staging.input_owner_count.entry(input.clone()).or_default() += 1;
            }
            if !inputs.is_empty() {
                staging.inputs_by_exchange.insert(id.clone(), inputs);
            }
            staging.refresh_waiting(id, Some(exchange));
        }
        staging
    }

    /// Apply the final ownership of affected entries once, even when a move is remove-plus-insert.
    pub(super) fn update_history(
        &mut self,
        timeline: &TimelineStream,
        operations: &[TimelineOperation],
        settled: &HashSet<String>,
    ) -> bool {
        let mut affected = HashMap::new();
        let mut previous_visibility = HashMap::new();
        let mut dirty = std::mem::take(&mut self.indexed_visibility_changed);
        for operation in operations {
            match operation {
                TimelineOperation::Replace {
                    entry:
                        EntryPublication {
                            id,
                            accepted_input: Some(input),
                            ..
                        },
                    ..
                } => {
                    let TimelineEntry::Exchange { exchange, .. } =
                        timeline.entry(id).expect("retained input owner")
                    else {
                        unreachable!("an accepted input requires a root exchange");
                    };
                    let prompt = exchange
                        .input_node(&input.id)
                        .expect("published input node");
                    dirty |= self.record_input_acceptance(
                        id,
                        exchange,
                        prompt,
                        &mut previous_visibility,
                    );
                }
                TimelineOperation::Replace { entry, .. } if !entry.adopted_inputs.is_empty() => {
                    let TimelineEntry::Exchange { exchange, .. } =
                        timeline.entry(&entry.id).expect("retained steering owner")
                    else {
                        unreachable!("adopted steering requires a root exchange");
                    };
                    for id in &entry.adopted_inputs {
                        let prompt = exchange.input_node(id).expect("published steering row");
                        dirty |= self.record_input_acceptance(
                            &entry.id,
                            exchange,
                            prompt,
                            &mut previous_visibility,
                        );
                    }
                }
                TimelineOperation::Replace {
                    entry:
                        EntryPublication {
                            id,
                            consumed_inputs: Some(input),
                            ..
                        },
                    ..
                } => {
                    if let Some(waiting) = self.waiting_by_exchange.get_mut(id) {
                        let count = waiting.len();
                        let consumed: HashSet<&str> =
                            input.ids.iter().map(String::as_str).collect();
                        waiting.retain(|row| !consumed.contains(row.id.as_str()));
                        dirty |= waiting.len() != count;
                        if waiting.is_empty() {
                            self.waiting_by_exchange.remove(id);
                        }
                    }
                }
                TimelineOperation::Insert { entry, .. }
                | TimelineOperation::Replace { entry, .. }
                    if entry.changed_exchange.is_none()
                        && (matches!(entry.detail, EntryDetail::Exchange { .. })
                            || self.inputs_by_exchange.contains_key(&entry.id)
                            || self.waiting_by_exchange.contains_key(&entry.id)) =>
                {
                    affected.entry(entry.id.as_str()).or_insert(false);
                }
                TimelineOperation::Remove { id, .. } => {
                    affected.insert(id.as_str(), true);
                }
                _ => {}
            }
        }
        for (owner, moved) in affected {
            let exchange = match timeline.entry(owner) {
                Some(TimelineEntry::Exchange { exchange, .. }) => Some(exchange.as_ref()),
                _ => None,
            };
            if !settled.contains(owner) {
                let inputs = exchange
                    .into_iter()
                    .flat_map(history_inputs)
                    .collect::<HashSet<_>>();
                self.replace_inputs(owner, inputs, &mut previous_visibility);
            }
            dirty |= self.refresh_waiting(owner, exchange);
            dirty |= moved && self.waiting_by_exchange.contains_key(owner);
        }
        dirty | self.finish_visibility_change(previous_visibility)
    }

    /// Keep the input ownership of an exchange now represented by a saved summary.
    pub(super) fn retain_summary_inputs(&mut self, owner: &str, blocks: &[BufferBlock]) {
        let mut inputs = self
            .inputs_by_exchange
            .get(owner)
            .cloned()
            .unwrap_or_default();
        inputs.extend(
            blocks
                .iter()
                .filter_map(|block| block.metadata.prompt_input_id.clone()),
        );
        let mut previous = HashMap::new();
        self.replace_inputs(
            owner,
            inputs.iter().map(String::as_str).collect(),
            &mut previous,
        );
        self.indexed_visibility_changed |= self.finish_visibility_change(previous);
    }

    /// Clear ownership only when the saved transcript entry itself is removed.
    pub(super) fn retire_summary_inputs(&mut self, owner: &str) {
        let mut previous = HashMap::new();
        self.replace_inputs(owner, HashSet::new(), &mut previous);
        self.indexed_visibility_changed |= self.finish_visibility_change(previous);
    }

    fn finish_visibility_change(&mut self, previous: HashMap<String, bool>) -> bool {
        let mut dirty = false;
        if !previous.is_empty()
            && let Some(pending) = &self.pending
        {
            for id in pending.input_ids() {
                if let Some(&before) = previous.get(id) {
                    let after = self.input_owner_count.contains_key(id);
                    if before && !after {
                        // A queue snapshot sent before Stop must not bring the removed prompt back.
                        self.retired.insert(id.to_owned());
                    }
                    dirty |= before != after;
                }
            }
        }
        dirty
    }

    fn record_input_acceptance(
        &mut self,
        owner: &str,
        exchange: &Exchange,
        prompt: &ExchangeInput,
        previous_visibility: &mut HashMap<String, bool>,
    ) -> bool {
        if self
            .inputs_by_exchange
            .entry(owner.to_owned())
            .or_default()
            .insert(prompt.id.clone())
        {
            let count = self.input_owner_count.entry(prompt.id.clone()).or_default();
            previous_visibility
                .entry(prompt.id.clone())
                .or_insert(*count != 0);
            *count += 1;
        }
        if exchange.input_waits_in_status(prompt) {
            self.waiting_by_exchange
                .entry(owner.to_owned())
                .or_default()
                .push(prompt.into());
            return true;
        }
        false
    }

    pub(super) fn replace_pending(
        &mut self,
        pending: Option<PendingInputRows>,
        timeline: &TimelineStream,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<()> {
        if self.pending == pending {
            return Ok(());
        }
        let order = self.publish(pending.as_ref(), timeline, width, status)?;
        // Only withdrawals need an explicit removal. Confirmation replaces the entry
        // with the canonical prompt in the same timeline update.
        for id in self.steering_order.keys() {
            if !order.contains_key(id)
                && !self.input_owner_count.contains_key(id)
                && self.steering_output.remove(id).is_some()
            {
                self.withdrawn.insert(BlockId(format!("{id}:prompt")));
            }
        }
        self.steering_order = order;
        if let Some(pending) = &pending {
            let ids: HashSet<&str> = pending.input_ids().collect();
            self.retired.retain(|id| ids.contains(id.as_str()));
        } else {
            self.retired.clear();
        }
        self.pending = pending;
        Ok(())
    }

    pub(super) fn refresh(
        &mut self,
        timeline: &TimelineStream,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<()> {
        self.steering_order = self.publish(self.pending.as_ref(), timeline, width, status)?;
        Ok(())
    }

    fn replace_inputs(
        &mut self,
        owner: &str,
        next: HashSet<&str>,
        previous: &mut HashMap<String, bool>,
    ) {
        let mut before = self.inputs_by_exchange.remove(owner).unwrap_or_default();
        before.retain(|id| {
            if next.contains(id.as_str()) {
                return true;
            }
            previous.entry(id.clone()).or_insert(true);
            let count = self
                .input_owner_count
                .get_mut(id)
                .expect("indexed staging input owner");
            *count -= 1;
            if *count == 0 {
                self.input_owner_count.remove(id);
            }
            false
        });
        for id in next {
            if before.contains(id) {
                continue;
            }
            let count = self.input_owner_count.entry(id.to_owned()).or_default();
            previous.entry(id.to_owned()).or_insert(*count != 0);
            *count += 1;
            before.insert(id.to_owned());
        }
        if !before.is_empty() {
            self.inputs_by_exchange.insert(owner.to_owned(), before);
        }
    }

    fn refresh_waiting(&mut self, owner: &str, exchange: Option<&Exchange>) -> bool {
        let next = exchange
            .into_iter()
            .flat_map(Exchange::pending_status_inputs)
            .collect::<Vec<_>>();
        let before = self
            .waiting_by_exchange
            .get(owner)
            .map_or(&[][..], Vec::as_slice);
        if before.len() == next.len()
            && before
                .iter()
                .zip(&next)
                .all(|(before, after)| before.id == after.id && before.text == after.text)
        {
            return false;
        }
        if next.is_empty() {
            self.waiting_by_exchange.remove(owner);
        } else {
            self.waiting_by_exchange.insert(
                owner.to_owned(),
                next.into_iter().map(WaitingInput::from).collect(),
            );
        }
        true
    }

    /// Return the order of the visible IDs only after the status document accepts the rows.
    fn publish(
        &self,
        pending: Option<&PendingInputRows>,
        timeline: &TimelineStream,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<HashMap<String, usize>> {
        let mut waiting = self
            .waiting_by_exchange
            .iter()
            .map(|(id, input)| {
                (
                    timeline
                        .entry_position(id)
                        .expect("indexed steering exchange"),
                    input,
                )
            })
            .collect::<Vec<_>>();
        waiting.sort_unstable_by_key(|(position, _)| *position);
        let queue = pending.map_or(&[][..], |pending| pending.queue.as_slice());
        let steering = pending.map_or(&[][..], |pending| pending.steering.as_slice());
        let waiting_rows = waiting
            .into_iter()
            .flat_map(|(_, inputs)| inputs.iter())
            .map(|input| {
                let row = StagingRow {
                    text: Cow::Borrowed(&input.text),
                    failed: false,
                };
                (Some(input.id.as_str()), row)
            });
        let steering_rows = steering
            .iter()
            .filter(|input| !input.question_reply)
            .filter_map(|input| Some((input.id.as_deref(), self.pending_row(input)?)));
        // A later steer can reach the exchange first. Keep already visible IDs in place
        // across that ownership change and forget them as soon as they leave status.
        let mut visible = waiting_rows.chain(steering_rows).collect::<Vec<_>>();
        visible.sort_by_key(|(id, _)| {
            id.and_then(|id| self.steering_order.get(id).copied())
                .unwrap_or(usize::MAX)
        });
        let order = visible
            .iter()
            .enumerate()
            .filter_map(|(index, (id, _))| id.map(|id| (id.to_owned(), index)))
            .collect();
        let block = render(
            STAGING_BLOCK,
            width,
            pending.and_then(|pending| pending.queue_paused.as_deref()),
            visible.into_iter().map(|(_, row)| row),
            queue
                .iter()
                .filter(|input| !input.question_reply)
                .filter_map(|input| self.pending_row(input)),
            steering
                .iter()
                .chain(queue)
                .filter(|input| input.question_reply)
                .filter_map(|input| self.pending_row(input)),
        )?;
        status.set_staging(block)?;
        Ok(order)
    }

    fn pending_row<'source>(&self, input: &'source PresentedInput) -> Option<StagingRow<'source>> {
        let mut text = Cow::Borrowed(input.text.as_str());
        let id = input.id.as_deref();
        if let Some(id) = id {
            if self.retired.contains(id) {
                return None;
            }
            if self.input_owner_count.contains_key(id) {
                if !input.failed {
                    return None;
                }
                text = input
                    .failure_notice
                    .as_deref()
                    .map_or(Cow::Borrowed("Input needs recovery"), |reason| {
                        Cow::Owned(format!("Input needs recovery · {reason}"))
                    });
            }
        }
        Some(StagingRow {
            text,
            failed: input.failed,
        })
    }
}

impl PendingInputRows {
    /// Project admitted and applied composer prompts through the same status document.
    pub(super) fn from_input(
        admitted: Vec<AdmittedPrompt>,
        input: &InputSnapshot,
        automatic_route: Option<InputRoute>,
    ) -> Option<Self> {
        let mut rows = Self {
            queue: Vec::new(),
            steering: Vec::new(),
            queue_paused: input.suspended.then(String::new),
        };
        let mut applied_ids = HashSet::new();
        for message in &input.messages {
            applied_ids.insert(message.id.clone());
            let question_reply = matches!(
                message.purpose,
                InputPurpose::Question { .. } | InputPurpose::Clarification { .. }
            );
            if !question_reply && !matches!(message.purpose, InputPurpose::User) {
                continue;
            }
            // The queue retains an accepted steer until the exchange owns it. pending_row
            // suppresses the overlap, including a stale receipt after consumption.
            if message.delivery() == InputDelivery::Accepted {
                if message.is_accepted_user_steer() {
                    rows.steering
                        .push(PresentedInput::from_message(message, false));
                }
                continue;
            }
            let claimed_steer = message.delivery() == InputDelivery::Delivering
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
            } else if message.delivery() == InputDelivery::Delivering {
                None
            } else {
                automatic_route
            };
            if let Some(destination) = destination {
                rows.push(
                    destination,
                    PresentedInput::from_message(message, question_reply),
                );
            }
        }
        for prompt in admitted {
            if !applied_ids.insert(prompt.id.clone()) {
                continue;
            }
            let destination = if prompt.intent == QueueIntent::Queue || input.suspended {
                Some(InputRoute::Turn)
            } else {
                automatic_route
            };
            if let Some(destination) = destination {
                rows.push(
                    destination,
                    PresentedInput {
                        id: Some(prompt.id),
                        text: prompt.text,
                        failed: false,
                        failure_notice: None,
                        question_reply: false,
                    },
                );
            }
        }
        (!rows.queue.is_empty() || !rows.steering.is_empty()).then_some(rows)
    }

    fn push(&mut self, destination: InputRoute, row: PresentedInput) {
        match destination {
            InputRoute::Steering => self.steering.push(row),
            InputRoute::Turn => self.queue.push(row),
        }
    }

    fn input_ids(&self) -> impl Iterator<Item = &str> {
        self.queue
            .iter()
            .chain(&self.steering)
            .filter_map(|input| input.id.as_deref())
    }
}

impl PresentedInput {
    fn from_message(message: &InputMessage, question_reply: bool) -> Self {
        let error = message.error();
        let text = if let Some(error) = error {
            format!("[failed] {} — {error}", message.text)
        } else if message.reservation().is_some() {
            format!("[editing] {}", message.text)
        } else {
            message.text.clone()
        };
        Self {
            id: Some(message.id.clone()),
            text,
            failed: error.is_some(),
            failure_notice: error.map(str::to_owned),
            question_reply,
        }
    }
}

/// A withdrawal can remove the last child or the entire body of a live fold.
fn withdraw_previews(
    transcript: &mut super::TranscriptDocument,
    owner: &str,
    removed: &HashSet<BlockId>,
) -> Result<()> {
    let mut blocks = transcript
        .source_entry(owner)?
        .block
        .into_iter()
        .cloned()
        .collect::<Vec<_>>();
    if let Some(index) = blocks.iter().rposition(|block| {
        super::is_progress(block)
            && block
                .metadata
                .fold
                .iter()
                .any(|fold| removed.contains(&fold.end.block))
    }) {
        let (before, children) = blocks.split_at_mut(index + 1);
        let parent = &mut before[index];
        let end = children
            .iter()
            .rposition(|child| removed.contains(&child.id))
            .and_then(|position| {
                children[..position]
                    .iter()
                    .rfind(|child| !removed.contains(&child.id))
            });
        crate::buffer::projection::preview_fold(parent, end)?;
    }
    blocks.retain(|block| !removed.contains(&block.id));
    crate::buffer::nodes::link(&mut blocks);
    transcript.replace_entries(vec![TranscriptEntry {
        id: owner.to_owned(),
        block: blocks,
    }])?;
    Ok(())
}

/// Extend an existing commentary branch or promote the bare message to a fold.
fn append_previews(
    document: &forge_buffer::document::BufferDocument,
    owner: &str,
    parent: &BufferBlock,
    mut previews: Vec<BufferBlock>,
) -> Result<TranscriptChange> {
    let node = parent
        .metadata
        .node
        .as_ref()
        .context("missing commentary node")?;
    if let Some(fold) = parent.metadata.fold.iter().find(|fold| fold.id == node.id) {
        let start = document
            .block_index(&parent.id)
            .context("missing commentary")?;
        let end = document
            .block_index(&fold.end.block)
            .context("missing commentary tail")?;
        let order = document
            .blocks(document.revision(), start + 1..end + 1)?
            .filter_map(|block| block.metadata.node.as_ref())
            .filter(|child| child.parent.as_ref() == Some(&node.id))
            .count();
        for (offset, preview) in previews.iter_mut().enumerate() {
            if let Some(child) = &mut preview.metadata.node {
                child.parent = Some(node.id.clone());
                child.order = order + offset;
                preview.metadata.content_node = Some(child.id.clone());
            }
        }
        Ok(TranscriptChange::AppendFoldChild {
            owner: owner.to_owned(),
            anchor: fold.end.block.clone(),
            parent: vec![parent.id.clone()],
            block: previews,
        })
    } else {
        let mut first = parent.clone();
        crate::buffer::projection::preview_fold(&mut first, previews.last())?;
        previews.insert(0, first);
        crate::buffer::nodes::link(&mut previews);
        previews[0]
            .metadata
            .node
            .as_mut()
            .expect("live commentary")
            .order = node.order;
        Ok(TranscriptChange::ReplaceFoldLeaf {
            owner: owner.to_owned(),
            anchor: parent.id.clone(),
            parent: Vec::new(),
            block: previews,
        })
    }
}

fn history_inputs(exchange: &Exchange) -> impl Iterator<Item = &str> {
    exchange.input_message_id.iter().map(String::as_str).chain(
        exchange
            .input_nodes()
            .filter(|input| !input.is_check_result())
            .map(|input| input.id.as_str()),
    )
}
