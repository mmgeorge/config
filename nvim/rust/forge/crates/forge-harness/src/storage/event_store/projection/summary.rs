use std::{collections::HashSet, path::Path};

use anyhow::{Context, Result, ensure};
use forge_buffer::block::{BlockMetadata, BufferBlock};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::NodeKind;
use forge_buffer::width::WidthProfile;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::buffer::projection::{ProjectedEntry, RetainedAgentDisplay};
use crate::buffer::transcript::TranscriptRenderer;
use crate::exchange::{Exchange, ExchangePhase, ToolCounter};
use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineEntry};

use super::super::{check, checkpoint, exchange, transcript, turn};
use super::{
    Body, DetailScope, DocumentBodyPage, DocumentTextBody, DocumentTextRole, HistoryPresentation,
    Row, SessionEntry, SessionPage, authored_message_id, finish_activity_heading, managed,
    project_document, project_document_notice, project_exchange, project_notice,
    retain_indexed_summary, retained_section_phase, retained_text,
    summary_check::SettledChecks,
    summary_host_change::SettledHostChange,
    summary_plan::SettledPlanResult,
    summary_terminal::{self, TerminalNotice},
};

/// Width-independent facts needed to render a settled exchange without reading its detail events.
#[derive(Debug, Deserialize, Serialize)]
pub(in crate::storage::event_store) struct ExchangeSummary {
    opening: Option<TextReference>,
    opening_prompt_id: Option<String>,
    opening_display: OpeningDisplay,
    opening_plan: Vec<SettledPlanResult>,
    // Earlier hosts require this array when reading summaries in the same state version.
    #[serde(skip_deserializing)]
    restart_access: [(); 0],
    sections: Vec<Section>,
    elapsed_ms: Option<u64>,
    tool_counts: ToolCounts,
    edits: Option<(checkpoint::EditsSummary, checkpoint::IndexedCheckpointDiff)>,
    managed_agents: Option<RetainedAgentDisplay>,
}

#[derive(Debug, Deserialize, Serialize)]
enum OpeningDisplay {
    Prompt,
    Task {
        label: String,
        continuation: bool,
    },
    Answers {
        question_id: String,
        answered: usize,
    },
}

#[derive(Debug, Deserialize, Serialize)]
struct Section {
    follow_up_prompt_id: Option<String>,
    opening: Option<TextReference>,
    phase: Option<ExchangePhase>,
    elapsed_ms: Option<u64>,
    has_activity: bool,
    activity_after: transcript::SourcePosition,
    activity_before: Option<transcript::SourcePosition>,
    checklist: Option<ChecklistHeading>,
    host_changes: Vec<SettledHostChange>,
    checks: Option<SettledChecks>,
    results: Vec<ExchangeResult>,
    terminal: Vec<TerminalNotice>,
    tail: Vec<SectionTail>,
    conclusion: Vec<TaskConclusion>,
}

#[derive(Debug, Deserialize, Serialize)]
struct TaskConclusion {
    event_id: i64,
    notice: SessionEventRecord,
}

#[derive(Debug, Deserialize, Serialize)]
struct ChecklistHeading {
    event_id: i64,
    label: String,
}

#[derive(Debug, Deserialize, Serialize)]
enum ExchangeResult {
    UnconfirmedSteering {
        event_id: i64,
        body: TextReference,
    },
    Plan {
        event_id: i64,
        plan: Box<SettledPlanResult>,
    },
    ImplementationReport {
        event_id: i64,
        label: String,
    },
}

impl ExchangeResult {
    fn event_id(&self) -> i64 {
        match self {
            Self::UnconfirmedSteering { event_id, .. }
            | Self::Plan { event_id, .. }
            | Self::ImplementationReport { event_id, .. } => *event_id,
        }
    }
}

#[derive(Debug, Deserialize, Serialize)]
enum SectionTail {
    Response {
        event_id: i64,
        block: String,
        body: TextReference,
    },
    Notice {
        event_id: i64,
        notice: Box<SessionEventRecord>,
        has_body: bool,
    },
}

impl SectionTail {
    fn event_id(&self) -> i64 {
        match self {
            Self::Response { event_id, .. } | Self::Notice { event_id, .. } => *event_id,
        }
    }
}

#[derive(Debug, Deserialize, Serialize)]
struct TextReference {
    stream_id: String,
    byte_end: usize,
    role: DocumentTextRole,
    access_label: Option<String>,
}

#[derive(Debug, Deserialize, Serialize)]
struct ToolCounts {
    total: usize,
    completed: usize,
    failed: usize,
    denied: usize,
}

enum SummarySource<'source> {
    Resident(&'source Exchange),
    Durable,
    Refresh(&'source ExchangeSummary),
}

/// Build the collapsed projection in the transaction that commits this exchange's close.
pub(in crate::storage::event_store) fn summarize_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    opening_event_id: i64,
    closing_event_id: i64,
) -> Result<ExchangeSummary> {
    summarize(
        connection,
        session_id,
        exchange_id,
        opening_event_id,
        closing_event_id,
        SummarySource::Durable,
    )
}

/// Use the settled owner's resident clock and tool totals with durable display identities.
pub(in crate::storage::event_store) fn summarize_live_exchange(
    connection: &Connection,
    exchange: &Exchange,
    opening_event_id: i64,
    closing_event_id: i64,
) -> Result<ExchangeSummary> {
    summarize(
        connection,
        &exchange.session_id,
        &exchange.id,
        opening_event_id,
        closing_event_id,
        SummarySource::Resident(exchange),
    )
}

/// Refresh settled facts without rereading an unchanged reply's already validated text.
pub(in crate::storage::event_store) fn refresh_exchange_summary(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    opening_event_id: i64,
    closing_event_id: i64,
    previous: &ExchangeSummary,
) -> Result<ExchangeSummary> {
    summarize(
        connection,
        session_id,
        exchange_id,
        opening_event_id,
        closing_event_id,
        SummarySource::Refresh(previous),
    )
}

fn summarize(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    opening_event_id: i64,
    closing_event_id: i64,
    source: SummarySource<'_>,
) -> Result<ExchangeSummary> {
    let (live, previous) = match source {
        SummarySource::Resident(exchange) => (Some(exchange), None),
        SummarySource::Durable => (None, None),
        SummarySource::Refresh(previous) => (None, Some(previous)),
    };
    let (root, page) = transcript::local_summary(connection, session_id, opening_event_id)?
        .context("settled exchange has no visible opening")?;
    ensure!(
        root.exchange_id.as_deref() == Some(exchange_id),
        "summary exchange does not own its opening"
    );
    ensure!(
        opening_event_id < closing_event_id,
        "summary close precedes its opening"
    );
    let owner = exchange::ExchangeOwner {
        session_id,
        exchange_id,
    };
    let opening = authored_opening(
        connection,
        &root.event,
        turn::opening_access(
            connection,
            session_id,
            exchange_id,
            root.cutoff,
            root.event.details.as_deref(),
        )?,
    )?;
    let admission = root
        .event
        .details
        .as_ref()
        .map(|_| super::decode::<exchange::Opening>(&root.event))
        .transpose()?;
    let opening_prompt_id = admission
        .as_ref()
        .and_then(|opening| opening.prompt_id.clone());
    let opening_display = OpeningDisplay::from_admission(admission);
    let counts = match live {
        Some(exchange) => exchange.tool_counter,
        None => managed::tool_counts(connection, owner, root.cutoff)?,
    };
    let elapsed_ms = match live {
        Some(exchange) => Some(exchange.clock.duration_ms()),
        None => exchange::runtime::clock_observation(connection, owner, closing_event_id)?
            .map(|observation| observation.clock.duration_ms()),
    };
    let mut sections = Vec::new();
    let mut section = Section {
        follow_up_prompt_id: None,
        opening: None,
        phase: None,
        elapsed_ms: None,
        has_activity: false,
        activity_after: transcript::SourcePosition::at(opening_event_id),
        activity_before: None,
        checklist: None,
        host_changes: Vec::new(),
        checks: None,
        results: Vec::new(),
        terminal: Vec::new(),
        tail: Vec::new(),
        conclusion: Vec::new(),
    };
    let mut opened_at_ms = None;
    let mut has_delegation = false;
    let mut first_response = None;
    let mut check_ids = Vec::new();
    let mut section_turns = Vec::new();
    let mut native_turns = HashSet::new();

    // Split accepted prompts into their original conversation sections.
    for entry in page.display.entries.into_iter().rev() {
        let event = &entry.introduction;
        has_delegation |= event.kind == transcript::EventKind::Delegation;
        if let Some((prompt_id, at_ms)) = event.follow_up()? {
            let position = event.position()?;
            section.activity_before.get_or_insert(position);
            section.observe_phase(connection, &root, exchange_id, opened_at_ms, Some(at_ms))?;
            section.capture_checks(
                connection,
                owner,
                first_response.take(),
                Some(position.event_id),
                &check_ids,
            )?;
            check_ids.clear();
            section_turns.push(std::mem::take(&mut native_turns));
            sections.push(section);
            let access = if let Some(turn_id) = event.turn_id.as_deref() {
                let owner = turn::TurnOwner {
                    session_id,
                    exchange_id,
                    turn_id,
                };
                owner
                    .timing_through(connection, root.cutoff)?
                    .and_then(|(_, timing)| timing.access_label)
            } else {
                None
            };
            section = Section {
                follow_up_prompt_id: Some(prompt_id.to_owned()),
                opening: authored_opening(connection, event, access)?,
                phase: None,
                elapsed_ms: None,
                has_activity: false,
                activity_after: position,
                activity_before: None,
                checklist: None,
                host_changes: Vec::new(),
                checks: None,
                results: Vec::new(),
                terminal: Vec::new(),
                tail: Vec::new(),
                conclusion: Vec::new(),
            };
            opened_at_ms = Some(at_ms);
            continue;
        }
        use transcript::EventKind;
        if matches!(
            event.kind,
            EventKind::MessageOpened | EventKind::CommentaryOpened | EventKind::ToolOpened
        ) && let Some(turn_id) = &event.turn_id
        {
            native_turns.insert(turn_id.clone());
        }
        match event.kind {
            EventKind::PlanLifecycle | EventKind::PlanAmendment => {
                let plan = SettledPlanResult::capture(connection, session_id, exchange_id, event)?;
                section.results.push(ExchangeResult::Plan {
                    event_id: event.event_id,
                    plan: Box::new(plan),
                });
                continue;
            }
            EventKind::ImplementationReport => {
                let reference: crate::plan::implementation_report::ImplementationReportRef =
                    super::decode(event)?;
                section.results.push(ExchangeResult::ImplementationReport {
                    event_id: event.event_id,
                    label: reference.summary(),
                });
                continue;
            }
            EventKind::CheckStarted | EventKind::CheckFinished => {
                if let Some(id) = &event.item_id {
                    check_ids.push(id.clone());
                }
                continue;
            }
            EventKind::SteeringUnconfirmed | EventKind::SteeringAdopted
                if matches!(
                    Row::resolve_text_role(&entry, |_| Ok(false))?,
                    Some(DocumentTextRole::UnconfirmedPrompt)
                ) =>
            {
                if let Some(body) = Body::from_entry(&entry) {
                    section.results.push(ExchangeResult::UnconfirmedSteering {
                        event_id: event.event_id,
                        body: TextReference::new(
                            connection,
                            body,
                            DocumentTextRole::UnconfirmedPrompt,
                            None,
                        )?,
                    });
                }
                continue;
            }
            _ => {}
        }
        if event.kind == transcript::EventKind::MessageOpened
            && let Some(body) = Body::from_entry(&entry)
        {
            let position = event.position()?;
            let role = Row::resolve_text_role(&entry, |run| {
                check::result::precedes_response(
                    connection,
                    opening_event_id,
                    run,
                    section.activity_after.event_id,
                    position.event_id,
                    page.cutoff,
                )
            })?;
            if matches!(role, Some(DocumentTextRole::Response)) {
                let unchanged = previous
                    .is_some_and(|summary| summary.confirms_response(event.event_id, &body));
                if !unchanged && !has_visible_text(connection, &body)? {
                    continue;
                }
                first_response.get_or_insert(event.event_id);
                section.has_activity |= !section.tail.is_empty();
                section.tail.clear();
                section.tail.push(SectionTail::Response {
                    event_id: event.event_id,
                    block: authored_message_id(event).0,
                    body: TextReference::new(connection, body, DocumentTextRole::Response, None)?,
                });
                continue;
            }
        }
        if matches!(
            event.kind,
            transcript::EventKind::TaskTimeline
                | transcript::EventKind::CompactionStarted
                | transcript::EventKind::CompactionFinished
        ) {
            let Some(TimelineEntry::SessionEvent { event: notice, .. }) =
                project_notice(session_id.to_owned(), &entry)?
            else {
                continue;
            };
            if matches!(notice.detail, SessionEventKind::TaskFinished { .. }) {
                section.conclusion.push(TaskConclusion {
                    event_id: event.event_id,
                    notice,
                });
                continue;
            }
            if !section.tail.is_empty() {
                section.tail.push(SectionTail::Notice {
                    event_id: event.event_id,
                    notice: Box::new(notice),
                    has_body: Body::from_entry(&entry).is_some(),
                });
                continue;
            }
        }
        section.has_activity = true;
    }
    if let Some(exchange) = live.filter(|_| sections.is_empty()) {
        section.phase = Some(exchange.phase.clone());
        section.elapsed_ms = elapsed_ms;
    } else {
        section.observe_phase(connection, &root, exchange_id, opened_at_ms, None)?;
    }
    let checklist: Option<(i64, String)> = connection
        .prepare_cached(
            "SELECT event_id, details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND event_id <= ?3
           AND kind IN ('checklist_revised', 'tool_checklist_attributed')
         ORDER BY event_id DESC LIMIT 1",
        )?
        .query_row(params![session_id, exchange_id, root.cutoff], |row| {
            Ok((row.get(0)?, row.get(1)?))
        })
        .optional()?;
    if let Some((event_id, details)) = checklist {
        let snapshot: crate::exchange::ChecklistSnapshot = serde_json::from_str(&details)?;
        if let Some(label) = crate::buffer::projection::retained_checklist_heading(&snapshot) {
            section.checklist = Some(ChecklistHeading { event_id, label });
        }
    }
    section.capture_checks(connection, owner, first_response, None, &check_ids)?;
    sections.push(section);
    section_turns.push(native_turns);
    let split = sections.len() > 1;
    for (index, turns) in section_turns.iter().enumerate() {
        let before = sections.get(index + 1).map(|next| next.activity_after);
        let section = &mut sections[index];
        section.terminal = summary_terminal::capture(
            connection,
            owner,
            root.cutoff,
            section.activity_after,
            before,
            split.then_some(turns),
        )?;
        section.host_changes = SettledHostChange::capture(
            connection,
            owner,
            root.cutoff,
            section.activity_after,
            before,
            index == 0,
            split,
        )?;
    }
    let disposition = owner.disposition(connection, root.cutoff)?;
    for section in &mut sections {
        if let Some(phase) = &mut section.phase {
            phase.set_disposition(disposition)?;
        }
    }
    let managed_agents = if has_delegation {
        managed::ManagedSection::settled_display(connection, owner, root.cutoff)?
    } else {
        None
    };
    let opening_plan = read_opening_plan(connection, session_id, exchange_id, root.cutoff)?;
    if matches!(opening_display, OpeningDisplay::Task { .. })
        && let [only] = sections.as_mut_slice()
        && !only.has_activity
        && only.tail.is_empty()
        && only.results.is_empty()
        && only.checklist.is_none()
        && only.checks.is_none()
        && only.terminal.is_empty()
        && only.host_changes.is_empty()
        && managed_agents.is_none()
    {
        only.phase = None;
    }
    Ok(ExchangeSummary {
        opening,
        opening_prompt_id,
        opening_display,
        opening_plan,
        restart_access: [],
        sections,
        elapsed_ms,
        tool_counts: ToolCounts::from(counts),
        edits: checkpoint::visible_edits(connection, owner, root.cutoff)?,
        managed_agents,
    })
}

impl From<ToolCounter> for ToolCounts {
    fn from(counts: ToolCounter) -> Self {
        Self {
            total: counts.total,
            completed: counts.completed,
            failed: counts.failed,
            denied: counts.denied,
        }
    }
}

impl From<&ToolCounts> for ToolCounter {
    fn from(counts: &ToolCounts) -> Self {
        Self {
            total: counts.total,
            completed: counts.completed,
            failed: counts.failed,
            denied: counts.denied,
            running: 0,
        }
    }
}

impl ExchangeSummary {
    fn confirms_response(&self, event_id: i64, source: &Body<'_>) -> bool {
        self.sections.iter().flat_map(|section| &section.tail).any(|row| {
            matches!(row, SectionTail::Response { event_id: previous, body, .. }
                if *previous == event_id && body.stream_id == source.stream_id && Some(body.byte_end) == source.byte_end)
        })
    }

    /// Render the requested settled scopes without selecting a transcript page.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn expand(
        &self,
        connection: &Connection,
        history_root: &Path,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        opening_event_id: i64,
        detail: DetailScope<'_>,
    ) -> Result<ProjectedEntry> {
        self.render_sections(
            connection,
            width,
            session_id,
            exchange_id,
            Some((history_root, detail.expanded)),
            |section| {
                if !detail
                    .expanded
                    .contains(&section.activity_fold(exchange_id))
                {
                    return Ok(Vec::new());
                }
                section.materialize(
                    connection,
                    history_root,
                    session_id,
                    width,
                    opening_event_id,
                    detail,
                )
            },
        )
    }

    /// Render the collapsed exchange with only its visible prompt and response ranges.
    pub(super) fn render(
        &self,
        connection: &Connection,
        width: &WidthProfile,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<ProjectedEntry> {
        self.render_sections(connection, width, session_id, exchange_id, None, |_| {
            Ok(Vec::new())
        })
    }

    fn render_sections(
        &self,
        connection: &Connection,
        width: &WidthProfile,
        session_id: &str,
        exchange_id: &str,
        expansion: Option<(&Path, &std::collections::HashSet<FoldId>)>,
        mut read_activity: impl FnMut(&Section) -> Result<Vec<ProjectedEntry>>,
    ) -> Result<ProjectedEntry> {
        let renderer = TranscriptRenderer::new(width)?;
        let expanded = expansion.map(|(_, choices)| choices);
        let mut admission = Vec::new();
        for plan in &self.opening_plan {
            admission.extend(plan.render(width, exchange_id, expanded)?);
        }
        if admission.is_empty()
            || !matches!(
                self.opening_display,
                OpeningDisplay::Task {
                    continuation: true,
                    ..
                }
            )
        {
            admission.push(self.render_opening(connection, &renderer, width, exchange_id)?);
        }
        let mut admission = admission.into_iter();
        let mut entry = admission
            .next()
            .context("settled exchange has no admission row")?;
        entry.retain_rows(admission);
        entry.entry.id = exchange_id.to_owned();

        let counts = (self.sections.len() == 1).then(|| (&self.tool_counts).into());
        for (index, section) in self.sections.iter().enumerate() {
            section.render_activity(
                connection,
                &renderer,
                width,
                exchange_id,
                &mut entry,
                read_activity(section)?,
                counts,
            )?;
            let section_id = section.identity(exchange_id);
            for steering in section
                .results
                .iter()
                .filter(|row| matches!(row, ExchangeResult::UnconfirmedSteering { .. }))
            {
                entry.retain_rows(steering.render(
                    connection,
                    &renderer,
                    width,
                    &section_id,
                    expanded,
                )?);
            }
            if let Some(checklist) = &section.checklist {
                let expanded = expanded.is_some_and(|choices| {
                    choices.contains(&FoldId(format!("{section_id}:provider-checklist")))
                });
                let owner = exchange::ExchangeOwner {
                    session_id,
                    exchange_id,
                };
                entry.retain_rows([checklist.render(
                    connection,
                    owner,
                    &renderer,
                    width,
                    &section_id,
                    expanded,
                )?]);
            }
            for change in &section.host_changes {
                entry.retain_rows([change.render(width, session_id, &section_id)?]);
            }
            if index + 1 == self.sections.len() {
                let agents_expanded = expanded.is_some_and(|choices| {
                    choices.contains(&FoldId(format!("{exchange_id}:agents")))
                });
                if let Some(agents) = &self.managed_agents {
                    entry.retain_rows([agents.render(width, exchange_id, agents_expanded)?]);
                }
                entry.retain_rows(self.render_edits(&renderer, width, exchange_id)?);
            }
            if let Some(checks) = &section.checks {
                let detail = expansion
                    .filter(|(_, choices)| {
                        choices.contains(&FoldId(format!("{section_id}:results:checks")))
                    })
                    .map(|(root, _)| (connection, root));
                let owner = exchange::ExchangeOwner {
                    session_id,
                    exchange_id,
                };
                entry.retain_rows([checks.render(detail, owner, width, &section_id)?]);
            }
            section.render_reply_and_results(
                connection,
                &renderer,
                width,
                &section_id,
                &mut entry,
                expanded,
            )?;
        }
        Ok(entry)
    }

    fn render_opening(
        &self,
        connection: &Connection,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        exchange_id: &str,
    ) -> Result<ProjectedEntry> {
        use forge_buffer::identity::TargetId;

        let (suffix, label, question, more) = match &self.opening_display {
            OpeningDisplay::Prompt => {
                let opening_id = BlockId(format!("{exchange_id}:prompt"));
                if let Some(opening) = &self.opening {
                    let mut prompt =
                        opening.render(connection, renderer, width, opening_id, exchange_id)?;
                    prompt.entry.block[0]
                        .metadata
                        .prompt_input_id
                        .clone_from(&self.opening_prompt_id);
                    return Ok(prompt);
                }
                ("prompt", "Exchange".into(), None, false)
            }
            OpeningDisplay::Task {
                label,
                continuation,
            } => {
                let (suffix, heading) = if *continuation {
                    ("origin", TranscriptRenderer::continuation_heading(label))
                } else {
                    ("start", label.as_str())
                };
                let id = BlockId(format!("{exchange_id}:{suffix}"));
                let mut heading = renderer.notice_heading(id.clone(), heading)?;
                heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
                let mut entry = ProjectedEntry::retained_block(heading, width, true)?;
                if self.opening.as_ref().is_some_and(|body| body.byte_end > 0) {
                    retain_indexed_summary(&mut entry, &id.0)?;
                    let heading = &mut entry.entry.block[0];
                    TranscriptRenderer::fold_marker(heading);
                    TranscriptRenderer::resolve_marker(heading)?;
                }
                return Ok(entry);
            }
            OpeningDisplay::Answers {
                question_id,
                answered,
            } => {
                let noun = if *answered == 1 {
                    "question"
                } else {
                    "questions"
                };
                (
                    "prompt",
                    format!("▸ Answered {answered} {noun}"),
                    Some(question_id),
                    true,
                )
            }
        };
        let id = BlockId(format!("{exchange_id}:{suffix}"));
        let mut heading = renderer.literal(id.clone(), &label, 0)?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        if question.is_some() {
            TranscriptRenderer::heading_marker(&mut heading, "ForgeHarnessPrompt");
        }
        let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
        entry.prompt.push(id.clone());
        if let Some(question_id) = question {
            let target = TargetId(id.0.clone());
            crate::buffer::projection::retained_question_action(&mut entry, target, question_id);
        }
        if more {
            retain_indexed_summary(&mut entry, &id.0)?;
        }
        Ok(entry)
    }

    fn render_edits(
        &self,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        exchange_id: &str,
    ) -> Result<Option<ProjectedEntry>> {
        self.edits
            .as_ref()
            .map(|(summary, source)| {
                use checkpoint::EditsSummary;
                match summary {
                    EditsSummary::Compared { files: 0, .. } => Ok(None),
                    EditsSummary::Compared {
                        files,
                        additions,
                        deletions,
                    } => {
                        let stats = forge_diff::patch::PatchStats {
                            file_count: *files,
                            additions: *additions,
                            deletions: *deletions,
                        };
                        ProjectedEntry::retained_edits(width, exchange_id, stats, source.clone())
                            .map(Some)
                    }
                    EditsSummary::Unavailable { reason } => {
                        let mut block = renderer.literal(
                            BlockId(format!("{exchange_id}:results:changes")),
                            &format!("◇ Edits unavailable: {reason}"),
                            0,
                        )?;
                        block.metadata.transcript_exchange = Some(exchange_id.to_owned());
                        ProjectedEntry::retained_block(block, width, false).map(Some)
                    }
                }
            })
            .transpose()
            .map(Option::flatten)
    }
}

impl Section {
    fn capture_checks(
        &mut self,
        connection: &Connection,
        owner: exchange::ExchangeOwner<'_>,
        first_response: Option<i64>,
        next_section: Option<i64>,
        check_ids: &[String],
    ) -> Result<()> {
        if check_ids.is_empty() {
            return Ok(());
        }
        let next_turn = if let Some(first_response) = first_response {
            connection
                .prepare_cached(
                    "SELECT event_id FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2
                   AND kind = 'turn_requested' AND event_id > ?3 ORDER BY event_id LIMIT 1",
                )?
                .query_row(
                    params![owner.session_id, owner.exchange_id, first_response],
                    |row| row.get::<_, i64>(0),
                )
                .optional()?
        } else {
            None
        };
        let before = next_section.into_iter().chain(next_turn).min();
        self.checks =
            SettledChecks::capture(connection, owner, self.activity_after.event_id, before)?;
        self.has_activity |= check_ids.iter().any(|id| {
            !self
                .checks
                .as_ref()
                .is_some_and(|checks| checks.contains_run(id))
        });
        Ok(())
    }

    fn identity(&self, exchange_id: &str) -> String {
        self.follow_up_prompt_id.as_ref().map_or_else(
            || exchange_id.to_owned(),
            |id| format!("{exchange_id}:follow-up:{id}"),
        )
    }

    fn activity_fold(&self, exchange_id: &str) -> FoldId {
        FoldId(format!("{}:exchange", self.identity(exchange_id)))
    }

    #[allow(clippy::too_many_arguments)]
    fn materialize(
        &self,
        connection: &Connection,
        history_root: &Path,
        session_id: &str,
        width: &WidthProfile,
        opening_event_id: i64,
        detail: DetailScope<'_>,
    ) -> Result<Vec<ProjectedEntry>> {
        let (root, mut page) = transcript::local_activity(
            connection,
            session_id,
            opening_event_id,
            self.activity_after,
            self.activity_before,
            |event| {
                use transcript::EventKind;
                match event.kind {
                    EventKind::ToolOpened => {
                        let group = transcript::grouping_boundary(
                            connection,
                            opening_event_id,
                            event.position()?,
                            i64::MAX,
                        )?
                        .map(|boundary| boundary.position())
                        .transpose()?
                        .map_or(opening_event_id, |position| position.event_id);
                        if !super::group_expanded(detail.expanded, "thought", group) {
                            return Ok(false);
                        }
                        Ok(
                            super::retained_tool_kind(event)? == crate::turn::ToolKind::FileChange
                                || super::group_expanded(detail.expanded, "tools", group),
                        )
                    }
                    EventKind::CommentaryOpened => Ok(super::group_expanded(
                        detail.expanded,
                        "thought",
                        event.event_id,
                    )),
                    _ => Ok(true),
                }
            },
        )?
        .context("settled activity lost its opening")?;
        page.display.entries.retain(|entry| {
            let event = &entry.introduction;
            !self
                .results
                .iter()
                .any(|row| row.event_id() == event.event_id)
                && !self
                    .conclusion
                    .iter()
                    .any(|row| row.event_id == event.event_id)
                && !self.tail.iter().any(|row| row.event_id() == event.event_id)
                && !(matches!(
                    event.kind,
                    transcript::EventKind::CheckStarted | transcript::EventKind::CheckFinished
                ) && self.checks.as_ref().is_some_and(|checks| {
                    event
                        .item_id
                        .as_deref()
                        .is_some_and(|id| checks.contains_run(id))
                }))
        });
        let mut page = project_exchange(connection, opening_event_id, page)?;
        for row in &mut page.rows {
            if matches!(row.text_role, Some(DocumentTextRole::Response)) {
                row.text_role = Some(DocumentTextRole::Commentary);
            }
        }
        // The summary renders opening and response rows around this isolated Activity.
        page.preceding_follow_up = None;
        page.following_follow_up_at_ms = None;
        let source = SessionPage {
            entries: vec![SessionEntry::Exchange {
                root,
                continued: true,
                page,
            }],
            #[cfg(test)]
            next: None,
        };
        Ok(project_document(
            connection,
            history_root,
            session_id,
            source,
            width,
            HistoryPresentation::Transcript,
            Some(detail),
        )?
        .entries)
    }

    fn observe_phase(
        &mut self,
        connection: &Connection,
        root: &transcript::Root,
        exchange_id: &str,
        opened_at_ms: Option<i64>,
        next_at_ms: Option<i64>,
    ) -> Result<()> {
        if root.event.details.is_some() {
            let (phase, elapsed) = retained_section_phase(
                connection,
                root,
                exchange_id,
                HistoryPresentation::Transcript,
                opened_at_ms,
                next_at_ms,
            )?;
            self.phase = Some(phase);
            self.elapsed_ms = elapsed;
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn render_activity(
        &self,
        connection: &Connection,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        exchange_id: &str,
        entry: &mut ProjectedEntry,
        detail: Vec<ProjectedEntry>,
        counts: Option<ToolCounter>,
    ) -> Result<()> {
        let owner = self.identity(exchange_id);
        let owner = owner.as_str();
        if let Some((opening, prompt_id)) =
            self.opening.as_ref().zip(self.follow_up_prompt_id.as_ref())
        {
            let mut prompt = opening.render(
                connection,
                renderer,
                width,
                BlockId(format!("{owner}:prompt")),
                owner,
            )?;
            prompt.entry.block[0].metadata.prompt_input_id = Some(prompt_id.clone());
            entry.retain_rows([prompt]);
        }
        if let Some(phase) = &self.phase {
            let id = BlockId(format!("{owner}:summary"));
            let mut heading = crate::buffer::projection::retained_exchange_heading(
                width,
                id.clone(),
                phase,
                self.elapsed_ms,
                counts,
            )?;
            heading.metadata.transcript_exchange = Some(owner.to_owned());
            let mut activity = ProjectedEntry::retained_block(heading, width, false)?;
            if self.has_activity {
                if detail.is_empty() {
                    activity.entry.block.push(deferred_block(&id, owner));
                } else {
                    activity.retain_rows(detail);
                    for block in &mut activity.entry.block {
                        block.metadata.transcript_exchange = Some(owner.to_owned());
                    }
                }
                ProjectedEntry::retained_fold(&mut activity.entry.block, 0, NodeKind::Exchange)?;
                let fold_id = self.activity_fold(exchange_id);
                for block in &mut activity.entry.block {
                    if let Some(node) = &mut block.metadata.node {
                        if node.id.0 == id.0 {
                            node.id = fold_id.clone();
                        }
                        if node.parent.as_ref().is_some_and(|parent| parent.0 == id.0) {
                            node.parent = Some(fold_id.clone());
                        }
                    }
                    for fold in &mut block.metadata.fold {
                        if fold.id.0 == id.0 {
                            fold.id = fold_id.clone();
                        }
                    }
                }
            }
            finish_activity_heading(&mut activity.entry.block[0], true);
            entry.retain_rows([activity]);
        }
        Ok(())
    }

    fn render_reply_and_results(
        &self,
        connection: &Connection,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        owner: &str,
        entry: &mut ProjectedEntry,
        expanded: Option<&std::collections::HashSet<FoldId>>,
    ) -> Result<()> {
        for row in self
            .results
            .iter()
            .filter(|row| !matches!(row, ExchangeResult::UnconfirmedSteering { .. }))
        {
            entry.retain_rows(row.render(connection, renderer, width, owner, expanded)?);
        }
        for row in &self.tail {
            let projected = match row {
                SectionTail::Response { block, body, .. } => {
                    body.render(connection, renderer, width, BlockId(block.clone()), owner)?
                }
                SectionTail::Notice {
                    notice, has_body, ..
                } => render_owned_notice(notice, *has_body, width, owner)?,
            };
            entry.retain_rows([projected]);
        }
        for task in &self.conclusion {
            entry.retain_rows(task.render(width, owner)?);
        }
        for notice in &self.terminal {
            entry.retain_rows([notice.render(renderer, width, owner)?]);
        }
        Ok(())
    }
}

impl TaskConclusion {
    fn render(&self, width: &WidthProfile, owner: &str) -> Result<Vec<ProjectedEntry>> {
        use crate::plan::{ExchangePlanEvent, PlanEventContent, PlanExecutionLifecycleEvent};
        use crate::task::{TaskKind, TaskOutcomeState};

        if let SessionEventKind::TaskFinished { outcome } = &self.notice.detail
            && matches!(outcome.kind, TaskKind::Implement)
            && matches!(outcome.state, TaskOutcomeState::Complete)
        {
            let event = ExchangePlanEvent {
                id: self.notice.id.clone(),
                node_count: 0,
                occurred_at_ms: Some(self.notice.created_at_ms),
                content: PlanEventContent::Execution {
                    event: PlanExecutionLifecycleEvent::Completed {
                        title: outcome.title.clone(),
                    },
                },
            };
            return SettledPlanResult::event(event).render(width, owner, None);
        }
        render_owned_notice(&self.notice, false, width, owner).map(|notice| vec![notice])
    }
}

fn render_owned_notice(
    notice: &SessionEventRecord,
    has_body: bool,
    width: &WidthProfile,
    owner: &str,
) -> Result<ProjectedEntry> {
    let timeline = TimelineEntry::SessionEvent {
        id: notice.id.clone(),
        created_at_ms: notice.created_at_ms,
        event: notice.clone(),
    };
    let mut projected = project_document_notice(&timeline, has_body, width, false)?;
    for block in &mut projected.entry.block {
        block.metadata.transcript_exchange = Some(owner.to_owned());
    }
    Ok(projected)
}

fn has_visible_text(connection: &Connection, body: &Body<'_>) -> Result<bool> {
    let mut offset = 0;
    let mut pending = Vec::new();
    loop {
        let page = body.read(connection, offset, crate::buffer::sections::PAGE_BYTES)?;
        pending.extend(page.content);
        let text = DocumentBodyPage::visible_text(&pending, page.next_offset.is_some())?;
        if !text.trim().is_empty() {
            return Ok(true);
        }
        let Some(next) = page.next_offset else {
            return Ok(false);
        };
        let consumed = text.len();
        pending.drain(..consumed);
        offset = next;
    }
}

impl OpeningDisplay {
    fn from_admission(opening: Option<exchange::Opening>) -> Self {
        use crate::input::UserInputContent;
        use exchange::OpeningInput;
        let Some(opening) = opening else {
            return Self::Prompt;
        };
        match opening.input {
            OpeningInput::TaskStarted { start } => Self::Task {
                label: start.heading(),
                continuation: false,
            },
            OpeningInput::TaskContinuation { reason } => Self::Task {
                label: reason,
                continuation: true,
            },
            OpeningInput::Generated {
                content: UserInputContent::QuestionResponse { responses },
            } if !responses.is_empty()
                && responses.iter().all(|response| {
                    matches!(
                        response.reply.response,
                        forge_provider_api::QuestionReplyResponse::Answer { .. }
                    )
                }) =>
            {
                Self::Answers {
                    question_id: responses[0].reply.question_id.clone(),
                    answered: responses.len(),
                }
            }
            OpeningInput::UserText | OpeningInput::Generated { .. } => Self::Prompt,
        }
    }
}

impl ExchangeResult {
    fn render(
        &self,
        connection: &Connection,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        owner: &str,
        expanded: Option<&std::collections::HashSet<FoldId>>,
    ) -> Result<Vec<ProjectedEntry>> {
        match self {
            Self::UnconfirmedSteering { event_id, body } => body
                .render(
                    connection,
                    renderer,
                    width,
                    super::block_id(*event_id),
                    owner,
                )
                .map(|entry| vec![entry]),
            Self::Plan { plan, .. } => plan.render(width, owner, expanded),
            Self::ImplementationReport { event_id, label } => {
                let id = BlockId(format!("history-event:{event_id}:implementation-report"));
                let mut block = renderer.literal(id.clone(), &format!("▸ {label}"), 0)?;
                block.metadata.transcript_exchange = Some(owner.to_owned());
                let mut retained = ProjectedEntry::retained_block(block, width, false)?;
                retain_indexed_summary(&mut retained, &id.0)?;
                Ok(vec![retained])
            }
        }
    }
}

impl ChecklistHeading {
    fn render(
        &self,
        connection: &Connection,
        owner: exchange::ExchangeOwner<'_>,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        section_id: &str,
        expanded: bool,
    ) -> Result<ProjectedEntry> {
        let id = BlockId(format!("{section_id}:provider-checklist"));
        let mut heading = renderer.literal(id.clone(), &self.label, 0)?;
        heading.metadata.transcript_exchange = Some(section_id.to_owned());
        let mut projected = ProjectedEntry::retained_block(heading, width, false)?;
        if expanded {
            let source = super::super::checklist::visible(connection, owner, self.event_id)?
                .context("settled checklist lost its source")?;
            projected.entry.block = crate::buffer::projection::retained_checklist_blocks(
                &source, section_id, true, 0, width,
            )?;
        } else {
            projected.entry.block.push(deferred_block(&id, section_id));
            ProjectedEntry::retained_fold(&mut projected.entry.block, 0, NodeKind::Group)?;
        }
        Ok(projected)
    }
}

fn read_opening_plan(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    cutoff: i64,
) -> Result<Vec<SettledPlanResult>> {
    use crate::plan::{PlanLifecycleKind, PlanLifecycleRecord};

    let mut statement = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
           AND kind = 'plan_lifecycle' AND stream_id IS NULL AND event_id <= ?3
           AND json_extract(details, '$.anchor.node_count') = 0
         ORDER BY event_id",
    )?;
    let mut result = Vec::new();
    let rows = statement.query_map(params![session_id, exchange_id, cutoff], |row| {
        row.get::<_, String>(0)
    })?;
    for row in rows {
        let record: PlanLifecycleRecord = serde_json::from_str(&row?)?;
        if matches!(
            record.kind,
            PlanLifecycleKind::Accepted | PlanLifecycleKind::ChangesRequested
        ) && let Some((_, mut event)) = crate::timeline::lifecycle_event(record, "")
        {
            super::summary_plan::fill_plan_title(connection, session_id, &mut event)?;
            result.push(SettledPlanResult::event(event));
        }
    }
    Ok(result)
}

impl TextReference {
    fn new(
        connection: &Connection,
        body: Body<'_>,
        role: DocumentTextRole,
        access_label: Option<String>,
    ) -> Result<Self> {
        let byte_end = match body.byte_end {
            Some(end) => end,
            None => usize::try_from(connection.query_row(
                "SELECT coalesce((SELECT byte_offset + length(bytes) FROM content_chunk
                    WHERE stream_id = ?1 ORDER BY byte_offset DESC LIMIT 1), 0)",
                [body.stream_id],
                |row| row.get::<_, i64>(0),
            )?)?,
        };
        Ok(Self {
            stream_id: body.stream_id.to_owned(),
            byte_end,
            role,
            access_label,
        })
    }

    fn render(
        &self,
        connection: &Connection,
        renderer: &TranscriptRenderer<'_>,
        width: &WidthProfile,
        id: BlockId,
        exchange_id: &str,
    ) -> Result<ProjectedEntry> {
        let source = Body {
            stream_id: &self.stream_id,
            byte_end: Some(self.byte_end),
        };
        let mut body = DocumentTextBody::preview(connection, source, self.role)?;
        body.access_label.clone_from(&self.access_label);
        retained_text(body, renderer, id, exchange_id, width)
    }
}

fn authored_opening(
    connection: &Connection,
    event: &transcript::Event,
    label: Option<String>,
) -> Result<Option<TextReference>> {
    event
        .stream_id
        .as_deref()
        .map(|stream_id| {
            TextReference::new(
                connection,
                Body {
                    stream_id,
                    byte_end: None,
                },
                DocumentTextRole::Prompt,
                label,
            )
        })
        .transpose()
}

pub(super) fn deferred_block(heading: &BlockId, exchange_id: &str) -> BufferBlock {
    BufferBlock {
        id: BlockId(format!("{}:unloaded", heading.0)),
        text: Default::default(),
        metadata: BlockMetadata {
            transcript_exchange: Some(exchange_id.to_owned()),
            ..Default::default()
        },
    }
}
