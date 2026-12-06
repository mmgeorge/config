use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use anyhow::Result;
use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;

use super::{StagedContent, StagedInput};
use crate::buffer::status::{STAGING_BLOCK, StatusDocument};
use crate::exchange::{Exchange, ExchangeInput, InputIntent};
use crate::input::UserInputContent;
use crate::timeline::{
    TimelineEntry,
    stream::{EntryDetail, EntryPublication, TimelineOperation, TimelineStream},
};

/// Own the editor queue and the root exchanges that can affect its visible rows.
#[derive(Default)]
pub(super) struct Staging {
    editor: Option<EditorStaging>,
    inputs_by_exchange: HashMap<String, HashSet<String>>,
    input_owner_count: HashMap<String, usize>,
    waiting_by_exchange: HashMap<String, Vec<WaitingInput>>,
    retired: HashSet<String>,
    indexed_visibility_changed: bool,
}

#[derive(PartialEq, Eq)]
pub(super) struct EditorStaging {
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

struct StagingRow<'source> {
    id: Option<&'source str>,
    text: Cow<'source, str>,
    failed: bool,
}

impl Staging {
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
                    entry: EntryPublication { id, accepted_input: Some(input), .. }, ..
                } => {
                    let TimelineEntry::Exchange { exchange, .. } =
                        timeline.entry(id).expect("retained input owner")
                    else {
                        unreachable!("an accepted input requires a root exchange");
                    };
                    let prompt = exchange.input_node(&input.id).expect("published input node");
                    dirty |= self.record_input_acceptance(id, prompt, &mut previous_visibility);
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
                            &entry.id, prompt, &mut previous_visibility,
                        );
                    }
                }
                TimelineOperation::Replace {
                    entry: EntryPublication { id, consumed_inputs: Some(input), .. }, ..
                } => {
                    if let Some(waiting) = self.waiting_by_exchange.get_mut(id) {
                        let count = waiting.len();
                        let consumed: HashSet<&str> = input.ids.iter().map(String::as_str).collect();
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
                        && entry.observed_heading.is_none()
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
                let inputs = exchange.into_iter().flat_map(history_inputs).collect::<HashSet<_>>();
                self.replace_inputs(owner, inputs, &mut previous_visibility);
            }
            dirty |= self.refresh_waiting(owner, exchange);
            dirty |= moved && self.waiting_by_exchange.contains_key(owner);
        }
        dirty | self.finish_visibility_change(previous_visibility)
    }

    /// Keep the input ownership of an exchange now represented by a saved summary.
    pub(super) fn retain_summary_inputs(&mut self, owner: &str, blocks: &[BufferBlock]) {
        let mut inputs = self.inputs_by_exchange.get(owner).cloned().unwrap_or_default();
        inputs.extend(blocks.iter().filter_map(|block| block.metadata.prompt_input_id.clone()));
        let mut previous = HashMap::new();
        self.replace_inputs(owner, inputs.iter().map(String::as_str).collect(), &mut previous);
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
            && let Some(editor) = &self.editor
        {
            for id in editor.input_ids() {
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
        prompt: &ExchangeInput,
        previous_visibility: &mut HashMap<String, bool>,
    ) -> bool {
        if self.inputs_by_exchange.entry(owner.to_owned()).or_default().insert(prompt.id.clone()) {
            let count = self.input_owner_count.entry(prompt.id.clone()).or_default();
            previous_visibility.entry(prompt.id.clone()).or_insert(*count != 0);
            *count += 1;
        }
        if prompt.is_awaiting_consumption() {
            self.waiting_by_exchange.entry(owner.to_owned()).or_default().push(WaitingInput {
                id: prompt.id.clone(),
                text: prompt.text.clone(),
            });
            return true;
        }
        false
    }

    pub(super) fn replace_editor(
        &mut self,
        editor: Option<EditorStaging>,
        timeline: &TimelineStream,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<()> {
        if self.editor == editor {
            return Ok(());
        }
        let block = self.render(editor.as_ref(), timeline, width)?;
        status.set_staging(block)?;
        if let Some(editor) = &editor {
            let ids: HashSet<&str> = editor.input_ids().collect();
            self.retired.retain(|id| ids.contains(id.as_str()));
        } else {
            self.retired.clear();
        }
        self.editor = editor;
        Ok(())
    }

    pub(super) fn refresh(
        &self,
        timeline: &TimelineStream,
        width: &WidthProfile,
        status: &mut StatusDocument,
    ) -> Result<()> {
        status.set_staging(self.render(self.editor.as_ref(), timeline, width)?)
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
            .filter(|exchange| !exchange.is_finished())
            .into_iter()
            .flat_map(Exchange::awaiting_inputs)
            .filter(|prompt| !matches!(
                &prompt.intent,
                InputIntent::User { content }
                    if content.is_question_reply() || matches!(content, UserInputContent::CheckResult { .. })
            ))
            .collect::<Vec<&ExchangeInput>>();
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
                next.into_iter()
                    .map(|input| WaitingInput {
                        id: input.id.clone(),
                        text: input.text.clone(),
                    })
                    .collect(),
            );
        }
        true
    }

    fn render(
        &self,
        editor: Option<&EditorStaging>,
        timeline: &TimelineStream,
        width: &WidthProfile,
    ) -> Result<Option<BufferBlock>> {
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
        let queue = editor.map_or(&[][..], |editor| editor.queue.as_slice());
        let steering = editor.map_or(&[][..], |editor| editor.steering.as_slice());
        let mut rows = Vec::new();
        let mut decoration = Vec::new();
        let mut steering_ids = Vec::new();
        let waiting_rows = waiting
            .into_iter()
            .flat_map(|(_, inputs)| inputs.iter())
            .map(|input| StagingRow {
                id: Some(&input.id),
                text: Cow::Borrowed(&input.text),
                failed: false,
            });
        let steering_rows = steering
            .iter()
            .filter(|input| !input.question_reply)
            .filter_map(|input| self.editor_row(input));
        append_section(
            &mut rows,
            "Steering active turn",
            waiting_rows.chain(steering_rows).inspect(|row| {
                if !row.failed
                    && let Some(id) = row.id
                {
                    steering_ids.push(id.to_owned());
                }
            }),
            width,
            false,
            &mut decoration,
        )?;
        append_section(
            &mut rows,
            &queue_heading(editor.and_then(|editor| editor.queue_paused.as_deref())),
            queue
                .iter()
                .filter(|input| !input.question_reply)
                .filter_map(|input| self.editor_row(input)),
            width,
            true,
            &mut decoration,
        )?;
        append_section(
            &mut rows,
            "Question replies",
            steering
                .iter()
                .chain(queue)
                .filter(|input| input.question_reply)
                .filter_map(|input| self.editor_row(input)),
            width,
            false,
            &mut decoration,
        )?;
        if rows.is_empty() {
            return Ok(None);
        }
        let mut block = BufferBlock {
            id: BlockId(STAGING_BLOCK.into()),
            text: BufferText::from_rows(rows)?,
            metadata: Default::default(),
        };
        block.metadata.steering_input_ids = steering_ids;
        block.metadata.decoration.push(Decoration {
            range: row_range(0, block.text.row_count()),
            capture: "ForgeStatusHint".into(),
            priority: 100,
        });
        block.metadata.decoration.extend(decoration);
        Ok(Some(block))
    }

    fn editor_row<'source>(&self, input: &'source PresentedInput) -> Option<StagingRow<'source>> {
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
            id,
            text,
            failed: input.failed,
        })
    }
}

impl EditorStaging {
    pub(super) fn resolve(
        queue: Vec<StagedInput>,
        steering: Vec<StagedInput>,
        queue_paused: Option<String>,
        questions: &crate::question::QuestionSnapshot,
    ) -> Result<Option<Self>> {
        if queue.is_empty() && steering.is_empty() {
            return Ok(None);
        }
        let resolve = |inputs: Vec<StagedInput>| {
            inputs
                .into_iter()
                .map(|input| PresentedInput::resolve(input, questions))
                .collect::<Result<Vec<_>>>()
        };
        Ok(Some(Self {
            queue: resolve(queue)?,
            steering: resolve(steering)?,
            queue_paused,
        }))
    }

    fn input_ids(&self) -> impl Iterator<Item = &str> {
        self.queue
            .iter()
            .chain(&self.steering)
            .filter_map(|input| input.id.as_deref())
    }
}

impl PresentedInput {
    fn resolve(input: StagedInput, questions: &crate::question::QuestionSnapshot) -> Result<Self> {
        match input {
            StagedInput::Text(text) => Ok(Self {
                id: None,
                text,
                failed: false,
                failure_notice: None,
                question_reply: false,
            }),
            StagedInput::Message {
                id,
                text,
                failed,
                failure_notice,
                content,
            } => {
                let question_reply = match content {
                    StagedContent::Message => false,
                    StagedContent::QuestionResponse { responses } => {
                        crate::question::input_content(
                            &forge_provider_api::forge::TurnInput::new(
                                forge_provider_api::forge::TurnKind::QuestionBatch { responses },
                            ),
                            &text,
                            questions,
                        )?
                        .is_question_reply()
                    }
                };
                Ok(Self {
                    id: Some(id),
                    text,
                    failed,
                    failure_notice,
                    question_reply,
                })
            }
        }
    }
}

fn history_inputs(exchange: &Exchange) -> impl Iterator<Item = &str> {
    exchange
        .input_message_id
        .iter()
        .map(String::as_str)
        .chain(exchange.input_nodes().filter(|input| !input.is_check_result()).map(|input| input.id.as_str()))
}

fn queue_heading(paused: Option<&str>) -> Cow<'_, str> {
    match paused {
        None => Cow::Borrowed("Queued follow-up inputs"),
        Some("") => Cow::Borrowed("Queued follow-up inputs · paused"),
        Some(hint) => Cow::Owned(format!("Queued follow-up inputs · paused · {hint}")),
    }
}

fn append_section<'source>(
    rows: &mut Vec<String>,
    label: &str,
    values: impl Iterator<Item = StagingRow<'source>>,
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
        if preview {
            let first = value.text.split(['\r', '\n']).next().unwrap_or_default();
            rows.push(width.clip_plain(&format!("• {first}"), "…")?);
        } else {
            rows.extend(width.wrap_plain(
                &format!("• {}", value.text),
                2.min(width.columns.saturating_sub(1)),
            )?);
        }
        if value.failed {
            decoration.push(Decoration {
                range: row_range(start, rows.len()),
                capture: "DiagnosticError".into(),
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
