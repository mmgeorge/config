use crate::error::Result;
use crate::status::StatusDocument;
use crate::update::{EntryChange, TimelineOperation, TimelineView};
use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_exchange::{Exchange, ExchangeInput};
use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::time::{Duration, Instant};

const STEERING_DELAY: Duration = Duration::from_millis(64);

/// Queue and steering rows prepared from the current session input.
#[derive(PartialEq, Eq)]
pub struct PendingInputRows {
    queue: Vec<PresentedInput>,
    steering: Vec<PresentedInput>,
    queue_paused: bool,
}

impl PendingInputRows {
    /// Keep the queue and steering rows when either has content.
    pub fn new(
        queue: Vec<PresentedInput>,
        steering: Vec<PresentedInput>,
        queue_paused: bool,
    ) -> Option<Self> {
        (!queue.is_empty() || !steering.is_empty()).then_some(Self {
            queue,
            steering,
            queue_paused,
        })
    }

    fn input_ids(&self) -> impl Iterator<Item = &str> {
        self.queue
            .iter()
            .chain(&self.steering)
            .map(|input| input.id.as_str())
    }
}

/// One pending input and its send status.
#[derive(PartialEq, Eq)]
pub struct PresentedInput {
    /// Input identity shared with any exchange that accepts it.
    pub id: String,
    /// User input text.
    pub text: String,
    /// Whether the composer has reserved this input for editing.
    pub editing: bool,
    /// Send error, if present.
    pub failure: Option<String>,
    /// Whether to list the input with question replies.
    pub question_reply: bool,
}

/// Track pending rows and accepted steering input until the exchange consumes it.
#[derive(Default)]
pub(crate) struct InputRows {
    pending: Option<PendingInputRows>,
    inputs_by_exchange: HashMap<String, HashSet<String>>,
    input_exchange_count: HashMap<String, usize>,
    waiting_by_exchange: HashMap<String, Vec<WaitingInput>>,
    steering: SteeringSchedule,
    retired: HashSet<String>,
    saved_visibility_changed: bool,
}

impl InputRows {
    /// Build the input index from the exchanges already on the live timeline.
    pub(crate) fn new<'a>(exchanges: impl Iterator<Item = (&'a str, &'a Exchange)>) -> Self {
        let mut rows = Self::default();
        for (id, exchange) in exchanges {
            let inputs: HashSet<String> = history_inputs(exchange).map(str::to_owned).collect();
            for input in &inputs {
                *rows.input_exchange_count.entry(input.clone()).or_default() += 1;
            }
            if !inputs.is_empty() {
                rows.inputs_by_exchange.insert(id.to_owned(), inputs);
            }
            rows.refresh_waiting(id, Some(exchange));
        }
        rows
    }

    /// Apply each input transfer once even when a move is a remove followed by an insert.
    pub(crate) fn update_history(
        &mut self,
        timeline: &TimelineView<'_>,
        operations: &[TimelineOperation],
        settled: &HashSet<String>,
    ) -> bool {
        let mut affected = HashMap::<_, (Option<&Exchange>, bool)>::new();
        let mut previous_visibility = HashMap::new();
        let mut dirty = std::mem::take(&mut self.saved_visibility_changed);
        for operation in operations {
            let (exchange_id, moved) = match operation {
                TimelineOperation::Replace { entry, .. } => {
                    let id = entry.id.as_str();
                    match &entry.change {
                        EntryChange::Accepted { ids, .. } => {
                            let exchange = timeline
                                .exchange(id)
                                .expect("accepted input has a live exchange");
                            for id in ids {
                                let prompt = exchange.input_node(id).expect("published input node");
                                dirty |= self.record_input_acceptance(
                                    exchange,
                                    prompt,
                                    &mut previous_visibility,
                                );
                            }
                            continue;
                        }
                        EntryChange::Consumed { ids, .. } => {
                            dirty |= self.consume_inputs(id, ids);
                            continue;
                        }
                        EntryChange::Full => (id, false),
                        EntryChange::Content => continue,
                    }
                }
                TimelineOperation::Insert { entry, .. } => (entry.id.as_str(), false),
                TimelineOperation::Remove { id, .. } => (id.as_str(), true),
                _ => continue,
            };
            let exchange = timeline.exchange(exchange_id);
            if !moved && exchange.is_none() && !self.tracks_exchange(exchange_id) {
                continue;
            }
            affected
                .entry(exchange_id)
                .and_modify(|(_, was_moved)| *was_moved |= moved)
                .or_insert((exchange, moved));
        }
        for (id, (exchange, moved)) in affected {
            if !settled.contains(id) {
                let inputs = exchange.into_iter().flat_map(history_inputs).collect();
                self.replace_inputs(id, inputs, &mut previous_visibility);
            }
            dirty |= self.refresh_waiting(id, exchange);
            dirty |= moved && self.waiting_by_exchange.contains_key(id);
        }
        dirty | self.finish_visibility_change(previous_visibility)
    }

    /// Check whether the index holds any input for an exchange.
    fn tracks_exchange(&self, exchange_id: &str) -> bool {
        self.inputs_by_exchange.contains_key(exchange_id)
            || self.waiting_by_exchange.contains_key(exchange_id)
    }

    fn consume_inputs(&mut self, exchange_id: &str, ids: &[String]) -> bool {
        let Some(waiting) = self.waiting_by_exchange.get_mut(exchange_id) else {
            return false;
        };
        let count = waiting.len();
        let consumed: HashSet<&str> = ids.iter().map(String::as_str).collect();
        waiting.retain(|row| !consumed.contains(row.id.as_str()));
        let changed = waiting.len() != count;
        if waiting.is_empty() {
            self.waiting_by_exchange.remove(exchange_id);
        }
        changed
    }

    /// Keep the inputs for an exchange now represented by a saved summary.
    pub(crate) fn retain_summary_inputs(&mut self, exchange_id: &str, blocks: &[BufferBlock]) {
        let mut inputs = self
            .inputs_by_exchange
            .get(exchange_id)
            .cloned()
            .unwrap_or_default();
        inputs.extend(
            blocks
                .iter()
                .filter_map(|block| block.metadata.prompt_input_id.clone()),
        );
        let mut previous = HashMap::new();
        self.replace_inputs(
            exchange_id,
            inputs.iter().map(String::as_str).collect(),
            &mut previous,
        );
        self.saved_visibility_changed |= self.finish_visibility_change(previous);
    }

    /// Forget inputs when the saved transcript entry leaves the view.
    pub(crate) fn retire_summary_inputs(&mut self, exchange_id: &str) {
        let mut previous = HashMap::new();
        self.replace_inputs(exchange_id, HashSet::new(), &mut previous);
        self.saved_visibility_changed |= self.finish_visibility_change(previous);
    }

    fn finish_visibility_change(&mut self, previous: HashMap<String, bool>) -> bool {
        let mut dirty = false;
        if !previous.is_empty()
            && let Some(pending) = &self.pending
        {
            for id in pending.input_ids() {
                if let Some(&before) = previous.get(id) {
                    let after = self.input_exchange_count.contains_key(id);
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
        exchange: &Exchange,
        prompt: &ExchangeInput,
        previous_visibility: &mut HashMap<String, bool>,
    ) -> bool {
        if self
            .inputs_by_exchange
            .entry(exchange.id.to_owned())
            .or_default()
            .insert(prompt.id.clone())
        {
            let count = self
                .input_exchange_count
                .entry(prompt.id.clone())
                .or_default();
            previous_visibility
                .entry(prompt.id.clone())
                .or_insert(*count != 0);
            *count += 1;
        }
        if exchange.input_waits_in_status(prompt) {
            self.waiting_by_exchange
                .entry(exchange.id.to_owned())
                .or_default()
                .push(prompt.into());
            return true;
        }
        false
    }

    /// Replace pending input rows and commit the status block and its display schedule.
    pub(crate) fn replace_pending(
        &mut self,
        timeline: &TimelineView<'_>,
        now: Instant,
        pending: Option<PendingInputRows>,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<()> {
        if self.pending == pending {
            return Ok(());
        }
        self.steering = self.publish(timeline, now, pending.as_ref(), width, status)?;
        if let Some(pending) = &pending {
            let ids: HashSet<&str> = pending.input_ids().collect();
            self.retired.retain(|id| ids.contains(id.as_str()));
        } else {
            self.retired.clear();
        }
        self.pending = pending;
        Ok(())
    }

    /// Refresh the status block from pending input and accepted steering rows.
    pub(crate) fn refresh(
        &mut self,
        timeline: &TimelineView<'_>,
        now: Instant,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<()> {
        self.steering = self.publish(timeline, now, self.pending.as_ref(), width, status)?;
        Ok(())
    }

    /// Round up so the editor never spins on a fractional millisecond.
    pub(crate) fn due_in_ms(&self, now: Instant) -> Option<u64> {
        self.steering.due_in_ms(now)
    }

    fn replace_inputs(
        &mut self,
        exchange_id: &str,
        next: HashSet<&str>,
        previous: &mut HashMap<String, bool>,
    ) {
        let mut before = self
            .inputs_by_exchange
            .remove(exchange_id)
            .unwrap_or_default();
        before.retain(|id| {
            if next.contains(id.as_str()) {
                return true;
            }
            previous.entry(id.clone()).or_insert(true);
            let count = self
                .input_exchange_count
                .get_mut(id)
                .expect("input is indexed under this exchange");
            *count -= 1;
            if *count == 0 {
                self.input_exchange_count.remove(id);
            }
            false
        });
        for id in next {
            if before.contains(id) {
                continue;
            }
            let count = self.input_exchange_count.entry(id.to_owned()).or_default();
            previous.entry(id.to_owned()).or_insert(*count != 0);
            *count += 1;
            before.insert(id.to_owned());
        }
        if !before.is_empty() {
            self.inputs_by_exchange
                .insert(exchange_id.to_owned(), before);
        }
    }

    fn refresh_waiting(&mut self, exchange_id: &str, exchange: Option<&Exchange>) -> bool {
        let next = exchange
            .into_iter()
            .flat_map(Exchange::pending_status_inputs)
            .collect::<Vec<_>>();
        let before = self
            .waiting_by_exchange
            .get(exchange_id)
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
            self.waiting_by_exchange.remove(exchange_id);
        } else {
            self.waiting_by_exchange.insert(
                exchange_id.to_owned(),
                next.into_iter().map(WaitingInput::from).collect(),
            );
        }
        true
    }

    /// Commit deadlines and order only after the status document accepts the rows.
    fn publish(
        &self,
        timeline: &TimelineView<'_>,
        now: Instant,
        pending: Option<&PendingInputRows>,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<SteeringSchedule> {
        let queue = pending.map_or(&[][..], |pending| pending.queue.as_slice());
        let steering = pending.map_or(&[][..], |pending| pending.steering.as_slice());
        let mut waiting: Vec<_> = self
            .waiting_by_exchange
            .iter()
            .map(|(id, rows)| (timeline.positions[id], rows))
            .collect();
        waiting.sort_unstable_by_key(|(position, _)| *position);
        let waiting_rows = waiting
            .into_iter()
            .flat_map(|(_, rows)| rows)
            .map(|input| (input.id.as_str(), InputRow::Pending(&input.text)));
        let steering_rows = steering
            .iter()
            .filter(|input| !input.question_reply)
            .filter_map(|input| Some((input.id.as_str(), self.pending_row(input)?)));
        let (schedule, visible) = self
            .steering
            .visible(now, waiting_rows.chain(steering_rows));
        let inputs = render(
            width,
            pending.is_some_and(|pending| pending.queue_paused),
            visible,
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
        status.set_inputs(inputs)?;
        Ok(schedule)
    }

    fn pending_row<'a>(&self, input: &'a PresentedInput) -> Option<InputRow<'a>> {
        if self.retired.contains(&input.id) {
            return None;
        }
        let reason = input.failure.as_deref();
        if self.input_exchange_count.contains_key(&input.id) {
            return reason.map(InputRow::NeedsRecovery);
        }
        Some(match reason {
            Some(reason) => InputRow::Failed {
                text: &input.text,
                reason,
            },
            None if input.editing => InputRow::Editing(&input.text),
            None => InputRow::Pending(&input.text),
        })
    }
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

fn history_inputs(exchange: &Exchange) -> impl Iterator<Item = &str> {
    exchange.input_message_id.iter().map(String::as_str).chain(
        exchange
            .input_nodes()
            .filter(|input| !input.is_check_result())
            .map(|input| input.id.as_str()),
    )
}

/// Delay new steering rows without changing their order when a provider accepts them.
#[derive(Default)]
struct SteeringSchedule {
    rows: HashMap<String, SteeringRow>,
    next: Option<Instant>,
}

struct SteeringRow {
    order: usize,
    show_at: Instant,
}

impl SteeringSchedule {
    /// Compute the next schedule and the rows due at the supplied clock reading.
    fn visible<'input>(
        &self,
        now: Instant,
        rows: impl Iterator<Item = (&'input str, InputRow<'input>)>,
    ) -> (Self, impl Iterator<Item = InputRow<'input>>) {
        let mut rows: Vec<_> = rows.collect();
        rows.sort_by_key(|(id, _)| self.rows.get(*id).map_or(usize::MAX, |row| row.order));
        let mut updated = Self::default();
        rows.retain(|(id, row)| {
            let show_at = self
                .rows
                .get(*id)
                .map_or(now + STEERING_DELAY, |row| row.show_at);
            let order = updated.rows.len();
            updated
                .rows
                .insert((*id).to_owned(), SteeringRow { order, show_at });
            if row.failed() || show_at <= now {
                return true;
            }
            updated.next = Some(updated.next.map_or(show_at, |next| next.min(show_at)));
            false
        });
        (updated, rows.into_iter().map(|(_, row)| row))
    }

    /// Round up to the next millisecond so the editor waits until a row is due.
    fn due_in_ms(&self, now: Instant) -> Option<u64> {
        self.next.map(|due| {
            let remaining = due.saturating_duration_since(now);
            remaining.as_nanos().div_ceil(1_000_000) as u64
        })
    }
}

enum InputRow<'a> {
    /// Message waiting to send.
    Pending(&'a str),
    /// Message reserved for editing.
    Editing(&'a str),
    /// Message that failed to send.
    Failed {
        /// Original input text.
        text: &'a str,
        /// Send error.
        reason: &'a str,
    },
    /// Message needing recovery after the exchange already adopted it.
    NeedsRecovery(&'a str),
}

impl InputRow<'_> {
    /// Indicate whether an unsuccessful message should bypass the presentation delay.
    fn failed(&self) -> bool {
        matches!(self, Self::Failed { .. } | Self::NeedsRecovery(_))
    }

    fn text(&self) -> Cow<'_, str> {
        match self {
            Self::Pending(text) => Cow::Borrowed(text),
            Self::Editing(text) => Cow::Owned(format!("[editing] {text}")),
            Self::Failed { text, reason } => Cow::Owned(format!("[failed] {text} — {reason}")),
            Self::NeedsRecovery(reason) => Cow::Owned(format!("Input needs recovery · {reason}")),
        }
    }
}

/// Build one replacement so a failed layout cannot publish a partial input section.
fn render<'source>(
    width: &WidthProfile,
    paused: bool,
    active: impl Iterator<Item = InputRow<'source>>,
    queue: impl Iterator<Item = InputRow<'source>>,
    replies: impl Iterator<Item = InputRow<'source>>,
) -> Result<Option<BufferBlock>> {
    let mut rows = Vec::new();
    let mut decoration = Vec::new();
    append_section(
        &mut rows,
        "Steering active turn",
        active,
        width,
        false,
        &mut decoration,
    )?;
    append_section(
        &mut rows,
        if paused {
            "Queued follow-up inputs · paused"
        } else {
            "Queued follow-up inputs"
        },
        queue,
        width,
        true,
        &mut decoration,
    )?;
    append_section(
        &mut rows,
        "Question replies",
        replies,
        width,
        false,
        &mut decoration,
    )?;
    if rows.is_empty() {
        return Ok(None);
    }
    let mut block = BufferBlock {
        id: BlockId("harness:staging".into()),
        text: BufferText::from_rows(rows)?,
        metadata: Default::default(),
    };
    block.metadata.decoration.push(Decoration {
        range: row_range(0, block.text.row_count()),
        capture: "ForgeStatusHint".into(),
        priority: 100,
    });
    block.metadata.decoration.extend(decoration);
    Ok(Some(block))
}

fn append_section<'source>(
    rows: &mut Vec<String>,
    label: &str,
    values: impl Iterator<Item = InputRow<'source>>,
    width: &WidthProfile,
    preview: bool,
    decoration: &mut Vec<Decoration>,
) -> Result<()> {
    let mut values = values.peekable();
    if values.peek().is_none() {
        return Ok(());
    }
    if !rows.is_empty() {
        rows.push(String::new());
    }
    rows.extend(width.wrap_plain(label, 0)?);
    for value in values {
        let start = rows.len();
        let text = value.text();
        if preview {
            let first = text.split(['\r', '\n']).next().unwrap_or_default();
            rows.push(width.clip_plain(&format!("• {first}"), "…")?);
        } else {
            rows.extend(
                width.wrap_plain(&format!("• {text}"), 2.min(width.columns.saturating_sub(1)))?,
            );
        }
        if value.failed() {
            decoration.push(Decoration {
                range: row_range(start, rows.len()),
                capture: "ForgeDiagnosticError".into(),
                priority: 110,
            });
        }
    }
    Ok(())
}

fn row_range(start: usize, end: usize) -> TextRange {
    TextRange {
        start: TextPosition {
            row: start,
            column: 0,
        },
        end: TextPosition {
            row: end,
            column: 0,
        },
    }
}
