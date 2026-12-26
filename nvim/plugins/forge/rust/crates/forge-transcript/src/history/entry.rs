//! Format saved exchange entries and their selected folds.

use std::collections::{HashMap, HashSet};

use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeState};
use forge_buffer::width::WidthProfile;
use forge_exchange::{ArtifactChange, agent::ChildSummary, checks::LiveCheckRuns};
use forge_history::{
    activity::DisplayOrder,
    artifact::record::ArtifactId,
    checkpoint::IndexedCheckpointDiff,
    exchange::ExchangeKey,
    exchange_summary::record::CompletedExchangeSummary,
    fork_lineage,
    notice::{Notice, NoticeKind, PlanNotice},
    objects::ObjectStore,
    question::display::SavedQuestion,
    reader::{HistoryReader, HistoryRow, HistoryWindow, SavedExchangeEntry},
    timeline::{
        diff::{ReviewPatch, SavedDiff},
        exchange::{Opening, SavedExchange},
    },
};

use crate::{
    action::{DiffSource, TranscriptAction},
    blocks,
    error::{Context, Result, ensure},
    heading::HeadingDisplay,
    identity::DisplayRegistry,
    render::{
        self, EntrySource, RenderedEntry, saved_question_action, saved_row_action,
        saved_row_action_at,
    },
    saved::DocumentTextBody,
};

use super::{question, rows as saved_rows, saved_response_window};
use text::{ExchangeText, TextSource};

mod compaction;
mod text;
mod thought;

pub(crate) use super::rows::render_notice;
pub use compaction::compaction_row;

/// Rendered entries from one bounded history read and the cursor for older entries.
pub struct DocumentPage {
    pub entries: Vec<RenderedEntry>,
    pub history_root: std::path::PathBuf,
    pub before: Option<DisplayOrder>,
}

impl DocumentPage {
    /// Settle older responses and return the exchange IDs that remain open.
    pub(crate) fn settle_responses(&mut self, live: Vec<String>) -> Vec<String> {
        let recent = saved_response_window(
            live,
            self.entries.iter().rev().filter_map(|row| {
                row.entry
                    .has_exchange_response()
                    .map(|response| (row.entry.id.as_str(), response))
            }),
        );
        for row in &mut self.entries {
            if !recent.contains(&row.entry.id) {
                row.settle_responses();
            }
        }
        recent
    }
}

/// Session and display preferences for rendering saved records.
#[derive(Clone, Copy)]
pub struct HistoryView<'a> {
    /// Session whose history grants visibility of rows and actions.
    pub session_id: &'a str,
    /// Display width and rendering preferences.
    pub width: &'a WidthProfile,
    /// Effective token display preference.
    pub heading_display: HeadingDisplay,
}

#[derive(Default)]
struct ExpandedSections {
    thought: Option<Vec<RenderedEntry>>,
    checks: Option<RenderedEntry>,
    agents: Option<Vec<RenderedEntry>>,
    questions: Option<Vec<RenderedEntry>>,
    notice_details: HashMap<i64, Vec<RenderedEntry>>,
}

/// Render the selected history rows in reader order without accessing storage.
pub fn render_window(
    view: HistoryView<'_>,
    window: HistoryWindow,
    now_ms: i64,
) -> Result<(Vec<RenderedEntry>, Option<DisplayOrder>)> {
    render_rows(view, window, now_ms, |_| Ok(ExpandedSections::default()))
}

/// Restore selected folds from the same snapshot as their summaries and text previews.
pub fn refresh_window(
    reader: &HistoryReader<'_>,
    objects: &ObjectStore,
    view: HistoryView<'_>,
    window: HistoryWindow,
    expanded: &HashMap<String, HashSet<FoldId>>,
    checks: &LiveCheckRuns,
    now_ms: i64,
) -> Result<(Vec<RenderedEntry>, Option<DisplayOrder>)> {
    if expanded.is_empty() {
        return render_window(view, window, now_ms);
    }
    render_rows(view, window, now_ms, |exchange| {
        let Some(folds) = expanded.get(&exchange.record.id.to_string()) else {
            return Ok(ExpandedSections::default());
        };
        render_expanded_sections(reader, objects, view, exchange, folds, Some(checks))
    })
}

fn render_rows(
    view: HistoryView<'_>,
    window: HistoryWindow,
    now_ms: i64,
    sections: impl Fn(&SavedExchange) -> Result<ExpandedSections>,
) -> Result<(Vec<RenderedEntry>, Option<DisplayOrder>)> {
    let mut entries = Vec::with_capacity(window.rows.len());
    for (position, row) in window.rows {
        let leading_separator = !entries.is_empty() || window.before.is_some();
        let mut entry = match row {
            HistoryRow::Exchange(mut exchange) => {
                let source = TextSource::Window {
                    opening: exchange.record.opening_preview.take(),
                    response: exchange.record.response_preview.take(),
                };
                let sections = sections(&exchange)?;
                render_exchange(view, &exchange, source, sections, leading_separator)?
            }
            HistoryRow::Notice(notice) => {
                render_notice(view.width, view.session_id, None, &notice)?
            }
            HistoryRow::Compaction(row) => {
                let Some(entry) = compaction_row(view.width, &row)? else {
                    continue;
                };
                entry
            }
            HistoryRow::Fork(notice) => fork_divider(
                view.session_id,
                &notice,
                view.width,
                leading_separator,
                now_ms,
            )?,
        };
        entry.order = Some(position);
        entries.push(entry);
    }
    Ok((entries, window.before))
}

/// Render one saved exchange with bounded opening and response previews.
pub fn collapsed_exchange(
    reader: &HistoryReader<'_>,
    view: HistoryView<'_>,
    selected: &SavedExchangeEntry,
) -> Result<RenderedEntry> {
    let mut entry = render_exchange(
        view,
        &selected.exchange,
        TextSource::Preview(reader),
        ExpandedSections::default(),
        selected.leading_separator,
    )?;
    entry.order = Some(selected.order);
    Ok(entry)
}

/// Load the open sections and render their rows within the caller's saved snapshot.
pub fn exchange_with_folds(
    reader: &HistoryReader<'_>,
    objects: &ObjectStore,
    view: HistoryView<'_>,
    selected: &SavedExchangeEntry,
    folds: &HashSet<FoldId>,
    live_checks: Option<&LiveCheckRuns>,
) -> Result<RenderedEntry> {
    let exchange = &selected.exchange;
    let sections = render_expanded_sections(reader, objects, view, exchange, folds, live_checks)?;
    let mut entry = render_exchange(
        view,
        exchange,
        TextSource::Preview(reader),
        sections,
        selected.leading_separator,
    )?;
    entry.order = Some(selected.order);
    Ok(entry)
}

/// Render a conversation fork's immediate origin and bind the whole row to its source.
pub fn fork_divider(
    session_id: &str,
    notice: &fork_lineage::ForkNotice,
    width: &WidthProfile,
    leading_separator: bool,
    now_ms: i64,
) -> Result<RenderedEntry> {
    let age = forge_buffer::presentation_time::relative_ms(notice.created_at_ms, now_ms);
    let id = BlockId(format!("fork-notice:{session_id}"));
    let heading = blocks::fork_divider(width, id, &notice.parent_name, &age)?;
    let mut entry = RenderedEntry::saved_block(heading, width, false)?;
    entry.fork = Some(notice.clone());
    entry.order = Some(notice.display_order());
    saved_row_action_at(
        &mut entry,
        TargetId(format!("fork-source:{}", notice.parent_id)),
        TranscriptAction::Session {
            session_id: notice.parent_id.clone(),
        },
    );
    if leading_separator {
        prepend_separator(width, &mut entry)?;
    }
    Ok(entry)
}

fn render_exchange(
    view: HistoryView<'_>,
    exchange: &SavedExchange,
    source: TextSource<'_, '_>,
    mut sections: ExpandedSections,
    leading_separator: bool,
) -> Result<RenderedEntry> {
    let text = ExchangeText::load(&exchange.record, source)?;
    let HistoryView {
        session_id: viewing_session_id,
        width,
        heading_display,
    } = view;
    let id = exchange.record.id.to_string();
    let mut entry = render_opening(width, exchange, &id, text.opening)?;
    entry.entry.block[0].metadata.exchange_opened_at_ms =
        Some(exchange.record.opening.opened_at_ms);
    entry.entry.id.clone_from(&id);
    entry.retain_rows([render_thought(
        width,
        exchange,
        &id,
        heading_display,
        sections.thought.take(),
    )?]);
    if let Some(summary) = exchange
        .record
        .summary
        .as_deref()
        .filter(|_| saved_rows::exchange_has_questions(exchange))
    {
        let heading = saved_rows::question_heading(summary);
        let mut group = render_group(
            width,
            &id,
            "questions",
            &heading,
            sections.questions.is_none(),
        )?;
        if let Some(rows) = sections.questions.take() {
            group.retain_rows(rows);
            crate::rows::saved_fold(&mut group.entry.block, 0, NodeKind::Group)?;
        }
        entry.retain_rows([group]);
    }
    if let Some(diagnostic) = &exchange.record.opening.failure {
        let mut block = blocks::literal(
            width,
            BlockId(format!("{id}:results:failure")),
            diagnostic,
            2,
        )?;
        block.metadata.transcript_exchange = Some(id.clone());
        entry.retain_rows([RenderedEntry::saved_block(block, width, false)?]);
    }
    if let Some(summary) = exchange.record.summary.as_deref() {
        entry.retain_rows(workspace_results(
            width,
            exchange,
            summary,
            viewing_session_id,
            &id,
        )?);
        entry.retain_rows(render_sections(
            width,
            summary,
            heading_display,
            &id,
            exchange.record.opening.has_agents,
            &mut sections,
        )?);
    }
    let response = text.response;
    let mut notice_details = sections.notice_details;
    let (before_response, after_response) = exchange
        .notices
        .iter()
        .filter(|notice| {
            !saved_rows::approval_timeout_notice(notice)
                && !saved_rows::agent_interaction_notice(notice)
        })
        .partition::<Vec<_>, _>(|notice| {
            saved_rows::before_response(
                notice,
                response
                    .as_ref()
                    .map(|(body, at_ms)| (body.stream_id(), *at_ms)),
            )
        });
    for notice in before_response {
        entry.retain_rows([render_expanded_notice(
            width,
            viewing_session_id,
            &id,
            notice,
            notice_details.remove(&notice.id),
        )?]);
    }
    if let Some((response, _)) = response {
        let block_id =
            saved_rows::message_block_id(response.stream_id(), || format!("{id}:response"));
        let prompt =
            if exchange.record.opening.session_id == viewing_session_id && !response.has_more() {
                entry
                    .text_body
                    .get(&BlockId(format!("{id}:prompt")))
                    .filter(|prompt| !prompt.has_more())
                    .map(DocumentTextBody::text)
                    .transpose()?
            } else {
                None
            };
        let rendered = text::render(response, block_id, &id, width, prompt)?;
        entry.retain_rows([rendered]);
    }
    for notice in after_response {
        entry.retain_rows([render_expanded_notice(
            width,
            viewing_session_id,
            &id,
            notice,
            notice_details.remove(&notice.id),
        )?]);
    }
    entry.source_session = exchange
        .record
        .closed
        .then(|| exchange.record.opening.session_id.clone());
    if exchange.record.opening.session_id != viewing_session_id {
        entry.restrict_fork_navigation();
    }
    if leading_separator {
        prepend_separator(width, &mut entry)?;
    }
    Ok(entry)
}

fn render_expanded_notice(
    width: &WidthProfile,
    session_id: &str,
    exchange_id: &str,
    notice: &Notice,
    details: Option<Vec<RenderedEntry>>,
) -> Result<RenderedEntry> {
    let mut entry = render_notice(width, session_id, Some(exchange_id), notice)?;
    if let Some(details) = details.filter(|rows| !rows.is_empty()) {
        if matches!(
            notice.kind,
            NoticeKind::Plan {
                activity: PlanNotice::RevisionRequested,
                ..
            }
        ) {
            // The structured thread replaces the deferred Markdown summary.
            entry.entry.block.truncate(1);
            if let Some(node) = &mut entry.entry.block[0].metadata.node {
                node.more = false;
            }
        }
        entry.retain_rows(details);
    } else if matches!(notice.kind, NoticeKind::ImplementationReport(_)) {
        let heading = &entry.entry.block[0].id;
        let placeholder = saved_rows::deferred_block(heading, exchange_id);
        entry.entry.block.push(placeholder);
    } else {
        return Ok(entry);
    }
    crate::rows::saved_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
    if matches!(notice.kind, NoticeKind::ImplementationReport(_)) {
        blocks::fold_marker(&mut entry.entry.block[0]);
        blocks::resolve_marker(&mut entry.entry.block[0])?;
    }
    Ok(entry)
}

/// Use only summary counts and immutable references when rendering a collapsed exchange.
fn workspace_results(
    width: &WidthProfile,
    exchange: &SavedExchange,
    summary: &CompletedExchangeSummary,
    viewing_session_id: &str,
    exchange_id: &str,
) -> Result<Vec<RenderedEntry>> {
    use crate::render::workspace::{self, Checkpoint, EditHeading};
    use forge_diff::patch::PatchStats;
    use forge_exchange::change::replay::EditComparison;

    let stats =
        |files: u64, additions: Option<u64>, deletions: Option<u64>| -> Result<PatchStats> {
            Ok(PatchStats {
                file_count: files.try_into()?,
                additions: additions
                    .context("workspace result has no addition count")?
                    .try_into()?,
                deletions: deletions
                    .context("workspace result has no deletion count")?
                    .try_into()?,
            })
        };
    let edits = if let Some(files) = summary.edit_file_count {
        let action = summary
            .edit_object_id
            .as_ref()
            .map(|object_id| TranscriptAction::Diff {
                source: DiffSource::Saved(SavedDiff::Edits {
                    session_id: viewing_session_id.to_owned(),
                    exchange_id: summary.exchange_id,
                    object_id: object_id.clone(),
                }),
            });
        let comparison = match summary.edit_comparison.as_deref() {
            _ if files > 0 && action.is_none() => EditComparison::Incomplete,
            Some("matches") => EditComparison::Matches,
            Some("differs") => EditComparison::Differs,
            _ => EditComparison::Incomplete,
        };
        Some(EditHeading {
            stats: stats(
                files,
                summary.edit_added_line_count,
                summary.edit_deleted_line_count,
            )?,
            comparison,
            action,
        })
    } else {
        None
    };
    ensure!(
        summary.file_edits_unavailable_reason.is_some() == summary.file_edits_diagnostic.is_some(),
        "checkpoint summary has incomplete failure details"
    );
    let checkpoint = if let Some(diagnostic) = &summary.file_edits_diagnostic {
        Checkpoint::Unavailable(diagnostic)
    } else if let Some(files) = summary.file_changed_count {
        let before = summary
            .file_checkpoint_before_id
            .clone()
            .context("checkpoint has no baseline")?;
        let after = summary
            .file_checkpoint_after_id
            .clone()
            .context("checkpoint has no closing capture")?;
        Checkpoint::Captured {
            stats: stats(
                files,
                summary.file_added_line_count,
                summary.file_deleted_line_count,
            )?,
            action: TranscriptAction::Diff {
                source: DiffSource::Checkpoint(IndexedCheckpointDiff::new(
                    &exchange.record.opening.session_id,
                    summary.exchange_id,
                    before,
                    after,
                )),
            },
            suffix: "",
        }
    } else {
        Checkpoint::Absent
    };
    let mut rows = workspace::rows(width.into(), exchange_id, edits, checkpoint)?;
    if summary.has_plan_edits && exchange.record.opening.session_id == viewing_session_id {
        let source = SavedDiff::PlanEdits {
            session_id: viewing_session_id.to_owned(),
            exchange_id: summary.exchange_id,
        };
        rows.insert(
            0,
            workspace::plan_edits(width.into(), exchange_id, DiffSource::Saved(source))?,
        );
    }
    rows.into_iter()
        .map(|row| workspace::retained(row, width, exchange_id).map_err(Into::into))
        .collect()
}

fn render_sections(
    width: &WidthProfile,
    summary: &CompletedExchangeSummary,
    heading_display: HeadingDisplay,
    exchange_id: &str,
    has_agents: bool,
    sections: &mut ExpandedSections,
) -> Result<Vec<RenderedEntry>> {
    let mut rows = Vec::new();
    if let Some(checks) = sections.checks.take() {
        rows.push(checks);
    } else if let Some(heading) = saved_rows::check_heading(summary) {
        rows.push(render_group(
            width,
            exchange_id,
            "results:checks",
            &heading,
            summary.check_has_detail,
        )?);
    }
    if has_agents {
        let agent_heading = saved_rows::agent_heading(summary, heading_display);
        let mut group = render_group(
            width,
            exchange_id,
            "agents",
            &agent_heading,
            sections.agents.is_none(),
        )?;
        if let Some(agents) = sections.agents.take() {
            group.retain_rows(agents);
            crate::rows::saved_fold(&mut group.entry.block, 0, NodeKind::Group)?;
        }
        rows.push(group);
    }
    Ok(rows)
}

fn render_group(
    width: &WidthProfile,
    exchange_id: &str,
    suffix: &str,
    label: &str,
    fold: bool,
) -> Result<RenderedEntry> {
    let id = BlockId(format!("{exchange_id}:{suffix}"));
    let mut heading = blocks::literal(width, id.clone(), label, 0)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = RenderedEntry::saved_block(heading, width, false)?;
    if fold {
        entry
            .entry
            .block
            .push(saved_rows::deferred_block(&id, exchange_id));
        crate::rows::saved_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
    }
    Ok(entry)
}

fn render_opening(
    width: &WidthProfile,
    exchange: &SavedExchange,
    exchange_id: &str,
    text: Option<DocumentTextBody>,
) -> Result<RenderedEntry> {
    let prompt_id = BlockId(format!("{exchange_id}:prompt"));
    match &exchange.record.opening.opening {
        Opening::Prompt { input_id } => {
            if let Some(body) = text {
                let mut entry = text::render(body, prompt_id, exchange_id, width, None)?;
                entry.entry.block[0]
                    .metadata
                    .prompt_input_id
                    .clone_from(input_id);
                return Ok(entry);
            }
            let mut block = blocks::literal(width, prompt_id, "Exchange", 0)?;
            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
            Ok(RenderedEntry::saved_block(block, width, false)?)
        }
        Opening::AnsweredQuestions { set_id, count } => {
            let block =
                saved_rows::answered_opening(width, prompt_id.clone(), exchange_id, *count)?;
            let mut entry = RenderedEntry::saved_block(block, width, false)?;
            entry.prompt.push(prompt_id.clone());
            saved_question_action(&mut entry, exchange.record.id, set_id);
            saved_rows::defer_summary(&mut entry.entry.block, &prompt_id.0)?;
            Ok(entry)
        }
        Opening::TaskStarted(start) => {
            render_task_opening(width, exchange, exchange_id, "start", &start.heading())
        }
        Opening::TaskFollowUp { reason } => render_task_opening(
            width,
            exchange,
            exchange_id,
            "origin",
            blocks::task_follow_up_heading(reason),
        ),
    }
}

fn render_task_opening(
    width: &WidthProfile,
    exchange: &SavedExchange,
    exchange_id: &str,
    suffix: &str,
    heading: &str,
) -> Result<RenderedEntry> {
    let id = BlockId(format!("{exchange_id}:{suffix}"));
    let mut block = blocks::notice_heading(width, id.clone(), heading)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = RenderedEntry::saved_block(block, width, true)?;
    if exchange
        .record
        .opening_body()?
        .and_then(|body| body.byte_end)
        .is_some_and(|end| end > 0)
    {
        saved_rows::defer_summary(&mut entry.entry.block, &id.0)?;
        blocks::fold_marker(&mut entry.entry.block[0]);
        blocks::resolve_marker(&mut entry.entry.block[0])?;
    }
    Ok(entry)
}

fn render_thought(
    width: &WidthProfile,
    exchange: &SavedExchange,
    exchange_id: &str,
    heading_display: HeadingDisplay,
    detail: Option<Vec<RenderedEntry>>,
) -> Result<RenderedEntry> {
    let id = BlockId(format!("{exchange_id}:summary"));
    let heading =
        saved_rows::thought_heading(width, &exchange.record, exchange_id, heading_display)?;
    let mut entry = RenderedEntry::saved_block(heading, width, false)?;
    if saved_rows::exchange_has_thought(exchange) {
        if let Some(detail) = detail.filter(|rows| !rows.is_empty()) {
            entry.retain_rows(detail);
        } else {
            entry
                .entry
                .block
                .push(saved_rows::deferred_block(&id, exchange_id));
        }
        entry.finish_activity(&format!("{exchange_id}:exchange"), NodeKind::Exchange)?;
    } else {
        entry.entry.block[0].metadata.node = Some(NodeState::new(
            FoldId(id.0),
            NodeKind::Exchange,
            NodeDisplay::Heading,
        ));
    }
    Ok(entry)
}

fn render_expanded_sections(
    reader: &HistoryReader<'_>,
    objects: &ObjectStore,
    view: HistoryView<'_>,
    exchange: &SavedExchange,
    folds: &HashSet<FoldId>,
    live_checks: Option<&LiveCheckRuns>,
) -> Result<ExpandedSections> {
    let exchange_id = exchange.record.id.to_string();
    let notice_details = expanded_notices(reader, objects, view, exchange, &exchange_id, folds)?;
    let agents_open = folds.contains(&FoldId(format!("{exchange_id}:agents")));
    let thought_open = folds.contains(&FoldId(format!("{exchange_id}:exchange")))
        && saved_rows::exchange_has_thought(exchange);
    let children = if exchange.record.opening.has_agents && (agents_open || thought_open) {
        reader.child_summaries(exchange.record.id)?
    } else {
        Vec::new()
    };
    let agents = if agents_open && !children.is_empty() {
        let rows = agent_rows(view, &exchange_id, &children)?;
        (!rows.is_empty()).then_some(rows)
    } else {
        None
    };
    let questions = if folds.contains(&FoldId(format!("{exchange_id}:questions")))
        && saved_rows::exchange_has_questions(exchange)
    {
        let questions = reader.questions(exchange.record.id)?;
        Some(render_question_groups(
            reader,
            view.width,
            &exchange_id,
            &questions,
            folds,
        )?)
    } else {
        None
    };
    let thought = if thought_open {
        Some(thought::read(
            reader,
            view.session_id,
            view.width,
            exchange,
            &exchange_id,
            &children,
        )?)
    } else {
        None
    };
    let checks = expanded_checks(
        reader,
        objects,
        view.width,
        exchange,
        &exchange_id,
        folds,
        live_checks,
    )?;
    Ok(ExpandedSections {
        thought,
        checks,
        agents,
        questions,
        notice_details,
    })
}

fn expanded_notices(
    reader: &HistoryReader<'_>,
    objects: &ObjectStore,
    view: HistoryView<'_>,
    exchange: &SavedExchange,
    exchange_id: &str,
    folds: &HashSet<FoldId>,
) -> Result<HashMap<i64, Vec<RenderedEntry>>> {
    let mut details_by_notice = HashMap::new();
    for notice in &exchange.notices {
        let id = format!("notice:{}", notice.id);
        if !folds.contains(&FoldId(id.clone())) {
            continue;
        }
        let details = match notice.kind {
            NoticeKind::ImplementationReport(artifact_id) => {
                let report = reader.implementation_report(objects, artifact_id)?;
                vec![render::render(
                    EntrySource::SavedReport {
                        exchange_id: exchange_id,
                        identity: &id,
                        report: &report,
                    },
                    view.width,
                    0,
                    false,
                    &HashMap::new(),
                    &HashMap::new(),
                    &mut DisplayRegistry::for_history(exchange.record.opening.opened_at_ms),
                )?]
            }
            NoticeKind::Plan {
                review: Some(artifact_id),
                activity,
                ref plan_id,
                revision,
            } => {
                let review = reader.plan_review(objects, artifact_id)?;
                if matches!(activity, PlanNotice::RevisionRequested)
                    && !review.annotation.is_empty()
                {
                    vec![render::render(
                        EntrySource::SavedReview {
                            exchange_id: exchange_id,
                            identity: &id,
                            plan_id,
                            revision,
                            detail: &review,
                        },
                        view.width,
                        0,
                        false,
                        &HashMap::new(),
                        &HashMap::new(),
                        &mut DisplayRegistry::for_history(exchange.record.opening.opened_at_ms),
                    )?]
                } else {
                    render_plan_patches(
                        view.width,
                        view.session_id,
                        exchange_id,
                        notice.id,
                        artifact_id,
                        review.artifact,
                    )?
                }
            }
            _ => continue,
        };
        details_by_notice.insert(notice.id, details);
    }
    Ok(details_by_notice)
}

fn expanded_checks(
    reader: &HistoryReader<'_>,
    objects: &ObjectStore,
    width: &WidthProfile,
    exchange: &SavedExchange,
    exchange_id: &str,
    folds: &HashSet<FoldId>,
    live_checks: Option<&LiveCheckRuns>,
) -> Result<Option<RenderedEntry>> {
    if !folds.contains(&FoldId(format!("{exchange_id}:results:checks")))
        || !exchange
            .record
            .summary
            .as_deref()
            .is_some_and(|summary| summary.check_has_detail)
    {
        return Ok(None);
    }
    let exchange_key = ExchangeKey {
        session_id: &exchange.record.opening.session_id,
        exchange_id,
    };
    let mut runs = reader.check_results(objects, exchange_key)?;
    if runs.is_empty() {
        return Ok(None);
    }
    if let Some(live_checks) = live_checks {
        for run in &mut runs {
            live_checks.attach_output(run);
        }
    }
    let identity = format!("{exchange_id}:results");
    let expansion = folds.iter().map(|fold| (fold.0.clone(), true)).collect();
    Ok(Some(render::render(
        EntrySource::SavedCheckGroup {
            exchange_id,
            identity: &identity,
            runs: &runs,
        },
        width,
        0,
        false,
        &expansion,
        &HashMap::new(),
        &mut DisplayRegistry::for_history(exchange.record.opening.opened_at_ms),
    )?))
}

fn agent_rows(
    view: HistoryView<'_>,
    exchange_id: &str,
    children: &[ChildSummary],
) -> Result<Vec<RenderedEntry>> {
    let labels = crate::agent::summary::labels(children, view.heading_display, view.width.into())?;
    labels
        .into_iter()
        .map(|label| {
            let id = BlockId(format!("{exchange_id}:agents:{}", label.suffix));
            let mut block = blocks::literal(view.width, id, &label.label, 2)?;
            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
            let mut row = RenderedEntry::saved_block(block, view.width, false)?;
            if let Some(child_key) = label.child_key {
                saved_row_action(
                    &mut row,
                    TranscriptAction::AgentExchange {
                        session_id: child_key.to_owned(),
                        exchange_id: exchange_id.to_owned(),
                    },
                );
            }
            Ok(row)
        })
        .collect()
}

fn render_plan_patches(
    width: &WidthProfile,
    viewing_session_id: &str,
    exchange_id: &str,
    notice_id: i64,
    artifact_id: ArtifactId,
    artifact: Option<ArtifactChange>,
) -> Result<Vec<RenderedEntry>> {
    use forge_diff::patch::UnifiedPatch;

    let Some(artifact) = artifact else {
        return Ok(Vec::new());
    };
    let mut rows = Vec::new();
    let patches = [
        (
            "changes",
            "Proposed changes",
            artifact.diff_text.as_str(),
            "file",
            ReviewPatch::ProposedChanges,
        ),
        (
            "overview",
            "Document overview",
            artifact.declaration.document_diff.as_str(),
            "section",
            ReviewPatch::DocumentOverview,
        ),
    ];
    for (suffix, label, text, unit, patch) in patches {
        if text.trim().is_empty() {
            continue;
        }
        let stats = UnifiedPatch::parse(text)?.display()?.stats();
        rows.push(RenderedEntry::saved_patch(
            width,
            exchange_id,
            format!("notice:{notice_id}:{suffix}"),
            label,
            unit,
            stats,
            SavedDiff::Review {
                session_id: viewing_session_id.to_owned(),
                notice_id,
                artifact_id,
                patch,
            },
        )?);
    }
    Ok(rows)
}

fn render_question_groups(
    reader: &HistoryReader<'_>,
    width: &WidthProfile,
    exchange_id: &str,
    questions: &[SavedQuestion],
    folds: &HashSet<FoldId>,
) -> Result<Vec<RenderedEntry>> {
    let mut groups = Vec::<Vec<&SavedQuestion>>::new();
    let mut group_index = HashMap::<&str, usize>::new();
    for question in questions {
        let index = *group_index
            .entry(&question.question_set_id)
            .or_insert_with(|| {
                groups.push(Vec::new());
                groups.len() - 1
            });
        groups[index].push(question);
    }
    groups
        .into_iter()
        .map(|mut group| {
            group.sort_by_key(|question| question.ordinal);
            let set_id = &group[0].question_set_id;
            let expanded = folds.contains(&question::group_fold(exchange_id, set_id));
            render_question_set(reader, width, exchange_id, &group, expanded)
        })
        .collect()
}

fn render_question_set(
    reader: &HistoryReader<'_>,
    width: &WidthProfile,
    exchange_id: &str,
    questions: &[&SavedQuestion],
    expanded: bool,
) -> Result<RenderedEntry> {
    let first = questions.first().context("saved question set is empty")?;
    let (heading, prompt) = question::group_heading(
        width,
        exchange_id,
        &first.question_set_id,
        questions.iter().copied(),
    )?;
    let group_id = heading.id.clone();
    let mut entry = RenderedEntry::saved_block(heading, width, prompt)?;
    saved_question_action(&mut entry, first.exchange_id, &first.question_set_id);
    if expanded {
        for question in questions {
            let details = reader.question_details(question)?;
            let source = reader.question_branch(question, &details)?;
            let rows = question::branch(width, exchange_id, &group_id, question, source)?;
            for (index, (block, prompt)) in rows.into_iter().enumerate() {
                let mut row = RenderedEntry::saved_block(block, width, prompt)?;
                if index == 0 {
                    saved_question_action(
                        &mut row,
                        question.exchange_id,
                        &question.question_set_id,
                    );
                }
                entry.retain_rows([row]);
            }
        }
    } else {
        entry
            .entry
            .block
            .push(saved_rows::deferred_block(&group_id, exchange_id));
    }
    crate::rows::saved_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
    Ok(entry)
}

fn prepend_separator(width: &WidthProfile, entry: &mut RenderedEntry) -> Result<()> {
    let separator = saved_rows::separator(width, &entry.entry.id)?;
    entry.entry.block.insert(0, separator);
    Ok(())
}
