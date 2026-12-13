//! A continued chat's source conversation, rendered once as data for the receiving agent.
//!
//! The record is built by the host from saved history and handed to [`render`](super::render),
//! which writes it after the turn's instructions. [`Handoff::fit`] keeps the rendered text under
//! a byte budget by dropping the least valuable material first.

use serde::{Deserialize, Serialize};

use super::writer::Writer;

/// Byte budget for one rendered handoff. The value is 120,000.
pub const HANDOFF_BYTE_BUDGET: usize = 120_000;

/// Number of diagnostics kept for the latest failed run of one check. The value is 5.
const DIAGNOSTIC_LIMIT: usize = 5;

/// Select the framing used to fit and deliver a handoff.
#[derive(Clone, Copy)]
pub enum HandoffRecipient {
    /// Continue the source chat on another provider.
    Chat,
    /// Supply context for a separate child assignment.
    Child,
}

/// A source conversation rendered once for a new provider.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Handoff {
    /// Session that supplied the record.
    pub source_session_id: String,
    /// Display name of the source chat.
    pub source_name: String,
    /// Provider the source chat last used.
    pub from_provider: String,
    /// Model the source chat last used.
    pub from_model: String,
    /// Exchanges in visible order, oldest first, numbered from 1 across the whole lineage.
    pub exchanges: Vec<HandoffExchange>,
    /// Numbers of exchanges dropped to fit the budget, oldest first.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub omitted: Vec<u32>,
    /// Latest run of each check named in the exchanges, in first-appearance order.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub checks: Vec<HandoffCheck>,
}

/// One root exchange of the source chat.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct HandoffExchange {
    /// Position of the exchange in the lineage, starting at 1.
    pub number: u32,
    /// What opened the exchange.
    pub opening: HandoffOpening,
    /// Recorded entries in display order.
    pub entries: Vec<HandoffEntry>,
    /// Workspace paths the exchange changed, without contents.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub changed_files: Vec<String>,
}

/// Why an exchange began.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum HandoffOpening {
    /// The user typed a prompt; it is the exchange's first [`HandoffEntry::Prompt`].
    User,
    /// Harness started a task with this title.
    TaskStarted { title: String },
    /// Harness continued a task for this reason.
    TaskContinuation { reason: String },
    /// A collected check result opened the exchange.
    CheckResult,
    /// The user's answer to a question opened the exchange.
    QuestionResponse,
    /// The user changed a status, such as a plan decision, from the editor.
    StatusChange,
}

/// One recorded item within an exchange.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum HandoffEntry {
    /// The user's prompt, with the file names of its attachments.
    Prompt {
        /// Text the user typed.
        text: String,
        /// File names of the prompt's attachments, without contents.
        attachments: Vec<String>,
    },
    /// The user's steering message during the exchange.
    Steer { text: String },
    /// The previous agent's working commentary.
    Commentary { text: String },
    /// The previous agent's final response; `interrupted` when the user stopped the turn.
    Response { text: String, interrupted: bool },
    /// Completed assistant text whose provider did not say whether it was commentary or a response.
    Unclassified { text: String },
    /// A question the previous agent asked and the user's answer, if any.
    Question {
        /// Short header the agent gave the question.
        header: String,
        /// Full question text.
        body: String,
        /// The user's selected option label or written answer; absent when unanswered.
        answer: Option<String>,
    },
    /// The user's decision on a submitted plan, with its comments.
    PlanReview { decision: String, comments: String },
    /// The previous agent delegated a task to a child agent.
    AgentSpawned {
        /// Child agent path, such as `/root/explorer`.
        name: String,
        /// Profile the child ran under.
        profile: String,
        /// Task text the parent gave the child.
        task: String,
    },
    /// A child agent's final answer.
    AgentResult { name: String, text: String },
    /// One check result, by name, outcome, and run identity.
    CheckResult {
        /// Saved check name.
        name: String,
        /// Outcome word, such as `passed` or `failed`.
        outcome: String,
        /// Run identity, readable with `check_detail`.
        run_id: String,
    },
}

/// The latest run of one check across the handoff.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct HandoffCheck {
    /// Saved check name.
    pub name: String,
    /// Run identity, readable with `check_detail` from the continued chat.
    pub run_id: String,
    /// Outcome of the run.
    pub state: HandoffCheckState,
    /// A later exchange changed files after this run.
    pub stale: bool,
    /// Diagnostic lines of a failed run, in report order.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub diagnostics: Vec<String>,
}

/// Terminal outcome of a check run named in a handoff.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum HandoffCheckState {
    /// Every command passed or was skipped.
    Passed,
    /// A command failed.
    Failed,
    /// Configuration or execution prevented a verdict.
    Blocked,
    /// An interrupt or stop ended the run before its result.
    Interrupted,
}

impl Handoff {
    /// Shrink the handoff until its rendered text fits `budget` bytes.
    ///
    /// Commentary in older exchanges goes first, oldest exchange first. Then whole middle
    /// exchanges go, oldest first, and their numbers are listed in `omitted`. Then the longest
    /// older texts are clipped. The first exchange's prompt and the last exchange always survive,
    /// so a handoff whose required parts alone exceed `budget` stays over it.
    pub fn fit(&mut self, budget: usize) {
        self.fit_for(budget, HandoffRecipient::Chat);
    }

    /// Fit the record using the same framing that the recipient will see.
    pub fn fit_for(&mut self, budget: usize, recipient: HandoffRecipient) {
        let last = self.exchanges.len().saturating_sub(1);
        for index in 0..last {
            if self.rendered_len(recipient) <= budget {
                return;
            }
            self.exchanges[index]
                .entries
                .retain(|entry| !matches!(entry, HandoffEntry::Commentary { .. }));
        }
        while self.rendered_len(recipient) > budget && self.exchanges.len() > 2 {
            let removed = self.exchanges.remove(1);
            self.omitted.push(removed.number);
        }
        while self.rendered_len(recipient) > budget && self.clip_longest() {}
    }

    /// Measure the rendered element text in bytes.
    fn rendered_len(&self, recipient: HandoffRecipient) -> usize {
        let mut writer = Writer::default();
        self.write(&mut writer, recipient);
        writer.finish().len()
    }

    /// Clip the longest clippable text in an older exchange. Report whether it shrank.
    fn clip_longest(&mut self) -> bool {
        let last = self.exchanges.len().saturating_sub(1);
        let mut longest: Option<(usize, usize, usize)> = None;
        for (exchange_index, exchange) in self.exchanges.iter().enumerate() {
            if exchange_index == last {
                continue;
            }
            for (entry_index, entry) in exchange.entries.iter().enumerate() {
                if exchange_index == 0 && entry_index == 0 {
                    continue;
                }
                let Some(text) = entry_text(entry) else {
                    continue;
                };
                if longest.is_none_or(|(length, _, _)| text.len() > length) {
                    longest = Some((text.len(), exchange_index, entry_index));
                }
            }
        }
        let Some((_, exchange_index, entry_index)) = longest else {
            return false;
        };
        let entry = &mut self.exchanges[exchange_index].entries[entry_index];
        entry_text_mut(entry).is_some_and(clip_text)
    }

    /// Write the `<handoff>` element with its framing, exchanges, omissions, and check summary.
    pub(super) fn write(&self, writer: &mut Writer, recipient: HandoffRecipient) {
        writer.open(
            "handoff",
            &[
                ("from_provider", self.from_provider.clone()),
                ("from_model", self.from_model.clone()),
                ("source_session_id", self.source_session_id.clone()),
            ],
        );
        match recipient {
            HandoffRecipient::Chat => writer.text(&handoff_framing(
                &self.source_name,
                &self.from_provider,
                &self.source_session_id,
            )),
            HandoffRecipient::Child => writer.text(
                "This is the parent’s earlier conversation. Use it as background for your assignment.",
            ),
        }
        for exchange in &self.exchanges {
            write_exchange(writer, exchange);
        }
        if !self.omitted.is_empty() {
            writer.empty(
                "omitted",
                &[
                    ("exchanges", join_numbers(&self.omitted)),
                    ("reason", "budget".into()),
                ],
            );
        }
        if !self.checks.is_empty() {
            writer.open("checks", &[]);
            for check in &self.checks {
                write_check(writer, check);
            }
            writer.close();
        }
        writer.close();
    }
}

/// Clip a text to about half its length at a character boundary, marking the cut.
fn clip_text(text: &mut String) -> bool {
    let mut cut = text.len() / 2;
    while !text.is_char_boundary(cut) {
        cut -= 1;
    }
    let clipped = format!("{}…", &text[..cut]);
    if clipped.len() >= text.len() {
        return false;
    }
    *text = clipped;
    true
}

/// The single text an entry carries, when it carries one that may be clipped.
fn entry_text(entry: &HandoffEntry) -> Option<&str> {
    match entry {
        HandoffEntry::Prompt { text, .. }
        | HandoffEntry::Steer { text }
        | HandoffEntry::Commentary { text }
        | HandoffEntry::Response { text, .. }
        | HandoffEntry::Unclassified { text }
        | HandoffEntry::AgentResult { text, .. } => Some(text),
        _ => None,
    }
}

/// Mutable form of [`entry_text`].
fn entry_text_mut(entry: &mut HandoffEntry) -> Option<&mut String> {
    match entry {
        HandoffEntry::Prompt { text, .. }
        | HandoffEntry::Steer { text }
        | HandoffEntry::Commentary { text }
        | HandoffEntry::Response { text, .. }
        | HandoffEntry::Unclassified { text }
        | HandoffEntry::AgentResult { text, .. } => Some(text),
        _ => None,
    }
}

/// Framing text: the conversation continues from another chat, and the record lists what it omits.
fn handoff_framing(source_name: &str, from_provider: &str, source_session_id: &str) -> String {
    format!(
        "This conversation continues the chat \"{source_name}\" (session {source_session_id}), which ran on {from_provider}. The record below is that chat's conversation, rendered by Harness from saved history. It omits tool output and file contents, and the omitted exchanges are listed in <omitted>. Descriptions of file changes are the earlier agent's account, so check the workspace before relying on them. Use the harness_session_* tools to inspect the source session when a detail matters."
    )
}

/// Write one `<exchange n="...">` element and its entries in order.
fn write_exchange(writer: &mut Writer, exchange: &HandoffExchange) {
    let mut attributes = vec![
        ("n", exchange.number.to_string()),
        ("opening", opening_name(&exchange.opening).to_owned()),
    ];
    match &exchange.opening {
        HandoffOpening::TaskStarted { title } => attributes.push(("title", title.clone())),
        HandoffOpening::TaskContinuation { reason } => {
            attributes.push(("reason", reason.clone()));
        }
        _ => {}
    }
    writer.open("exchange", &attributes);
    for entry in &exchange.entries {
        write_entry(writer, entry);
    }
    if !exchange.changed_files.is_empty() {
        writer.element("changed_files", &[], &exchange.changed_files.join("\n"));
    }
    writer.close();
}

/// Write one entry as its element.
fn write_entry(writer: &mut Writer, entry: &HandoffEntry) {
    match entry {
        HandoffEntry::Prompt { text, attachments } => {
            if attachments.is_empty() {
                text_element(writer, "prompt", &[], text);
            } else {
                text_element(
                    writer,
                    "prompt",
                    &[("attachments", attachments.join(", "))],
                    text,
                );
            }
        }
        HandoffEntry::Steer { text } => text_element(writer, "steer", &[], text),
        HandoffEntry::Commentary { text } => text_element(writer, "commentary", &[], text),
        HandoffEntry::Response { text, interrupted } => text_element(
            writer,
            "response",
            &[("interrupted", interrupted.to_string())],
            text,
        ),
        HandoffEntry::Unclassified { text } => text_element(writer, "unclassified", &[], text),
        HandoffEntry::Question {
            header,
            body,
            answer,
        } => {
            writer.open("question", &[("header", header.clone())]);
            writer.text(body);
            if let Some(answer) = answer {
                text_element(writer, "answer", &[], answer);
            }
            writer.close();
        }
        HandoffEntry::PlanReview { decision, comments } => text_element(
            writer,
            "plan_review",
            &[("decision", decision.clone())],
            comments,
        ),
        HandoffEntry::AgentSpawned {
            name,
            profile,
            task,
        } => {
            writer.open(
                "agent_spawned",
                &[("name", name.clone()), ("profile", profile.clone())],
            );
            writer.text(task);
            writer.close();
        }
        HandoffEntry::AgentResult { name, text } => {
            text_element(writer, "agent_result", &[("name", name.clone())], text);
        }
        HandoffEntry::CheckResult {
            name,
            outcome,
            run_id,
        } => writer.empty(
            "check_result",
            &[
                ("name", name.clone()),
                ("outcome", outcome.clone()),
                ("run", run_id.clone()),
            ],
        ),
    }
}

/// Write one `<latest>` check line, with diagnostics only for a failed run.
fn write_check(writer: &mut Writer, check: &HandoffCheck) {
    writer.open(
        "latest",
        &[
            ("name", check.name.clone()),
            ("outcome", check_outcome(check.state).to_owned()),
            ("run", check.run_id.clone()),
            ("stale", check.stale.to_string()),
        ],
    );
    if check.state == HandoffCheckState::Failed {
        let kept: Vec<&str> = check
            .diagnostics
            .iter()
            .take(DIAGNOSTIC_LIMIT)
            .map(String::as_str)
            .collect();
        writer.text(&kept.join("\n"));
        writer.text(&format!(
            "Read the full output with check_detail and run {}.",
            check.run_id
        ));
    }
    writer.close();
}

/// Write an element whose content is one text, even when the text is empty.
fn text_element(writer: &mut Writer, tag: &'static str, attributes: &[(&str, String)], text: &str) {
    writer.open(tag, attributes);
    writer.text(text);
    writer.close();
}

/// Outcome word of a check state, as the record shows it.
fn check_outcome(state: HandoffCheckState) -> &'static str {
    match state {
        HandoffCheckState::Passed => "passed",
        HandoffCheckState::Failed => "failed",
        HandoffCheckState::Blocked => "blocked",
        HandoffCheckState::Interrupted => "interrupted",
    }
}

/// Element name of an opening kind, as the record shows it.
fn opening_name(opening: &HandoffOpening) -> &'static str {
    match opening {
        HandoffOpening::User => "user",
        HandoffOpening::TaskStarted { .. } => "task_started",
        HandoffOpening::TaskContinuation { .. } => "task_continuation",
        HandoffOpening::CheckResult => "check_result",
        HandoffOpening::QuestionResponse => "question_response",
        HandoffOpening::StatusChange => "status_change",
    }
}

/// Join exchange numbers with commas.
fn join_numbers(numbers: &[u32]) -> String {
    numbers
        .iter()
        .map(u32::to_string)
        .collect::<Vec<_>>()
        .join(", ")
}
