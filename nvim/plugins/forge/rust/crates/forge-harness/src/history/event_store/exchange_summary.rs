use crate::error::{Context, Result, ensure};
use rusqlite::Connection;

use super::exchange::ExchangeOwner;
use crate::{
    history::SqliteStore,
    session::{Exchange, ExchangeNode, ExchangeOutcome, ProviderChangeIndex, ToolCounter},
};

#[cfg(test)]
pub(super) use forge_history::exchange_summary::update_resident_terminal;
pub(super) use forge_history::exchange_summary::{self as persisted, record};

/// Save summary and display references from the resident exchange in its close transaction.
pub(super) fn write_resident(
    connection: &Connection,
    root: &std::path::Path,
    exchange: &Exchange,
) -> Result<()> {
    use forge_exchange::checks::facts::CheckRunFacts;

    let id = super::admission::row_id(&exchange.id)?;
    let outcome = ExchangeOutcome::try_from(exchange.state())?;
    super::context_growth::write_resident(connection, exchange)?;
    if outcome == ExchangeOutcome::Interrupted {
        return Ok(());
    }
    let mut summary = record::CompletedExchangeSummary::new(id, outcome);
    measure(&mut summary, exchange)?;
    let questions = match (
        exchange.metrics.question_counts,
        crate::session::questions::workflow_summary_counts(
            root,
            &exchange.session_id,
            &exchange.id,
        )?,
    ) {
        (Some(mut decisions), Some(workflow)) => {
            decisions.pending += workflow.pending;
            decisions.answered += workflow.answered;
            decisions.withdrawn += workflow.withdrawn;
            decisions.moved += workflow.moved;
            decisions
        }
        _ => forge_history::question::display::counts(connection, id)?,
    };
    summary.question_pending_count = questions.pending;
    summary.question_answered_count = questions.answered;
    summary.question_withdrawn_count = questions.withdrawn;
    summary.question_moved_count = questions.moved;
    if let Some(edits) = exchange.metrics.edit_view() {
        use forge_exchange::change::replay::EditComparison;

        summary.edit_file_count = Some(edits.stats.file_count.try_into()?);
        summary.edit_added_line_count = Some(edits.stats.additions.try_into()?);
        summary.edit_deleted_line_count = Some(edits.stats.deletions.try_into()?);
        summary.edit_object_id.clone_from(&edits.object_id);
        let comparison = match edits.comparison {
            EditComparison::Matches => "matches",
            EditComparison::Differs => "differs",
            EditComparison::Incomplete | EditComparison::Pending => "incomplete",
        };
        summary.edit_comparison = Some(comparison.to_owned());
    }
    if let Some(totals) = &exchange.metrics.agent_totals {
        summary.agent_totals.clone_from(totals);
    }
    summary.agent_closed_count = exchange.metrics.agent_closed_count;
    summary.agent_incomplete_count = exchange.metrics.agent_incomplete_count;
    summary.agent_revision = exchange.metrics.agent_revision;
    let context = &exchange.metrics.context;
    (summary.context_before, summary.context_after) = exchange.context_endpoints();
    summary.context_compacted = context
        .compacted()
        .filter(|_| context.turns().count() == exchange.turn.len());
    let (tokens, duration) = exchange.model_throughput_measurement();
    summary.response_token_output_count = tokens;
    summary.estimated_model_active_ms = duration;
    summary.native_model_active_ms = exchange.native_model_active_ms();
    summary.opening_access_label = exchange.opening_access_label.clone();
    summary.opening_text_end_byte = Some(exchange.prompt.len().try_into()?);
    if let Some((body, displayed_at)) = super::message::entity::resident_response(exchange) {
        summary.response_stream_id = Some(body.stream_id);
        summary.response_text_end_byte = Some(body.end_byte.try_into()?);
        summary.response_at_ms = Some(displayed_at);
    }
    let response_id = exchange.response().map(|(node, message)| {
        if summary.response_stream_id.is_some() {
            summary.response_text = Some(message.text().to_owned());
        }
        node.id()
    });
    summary.thinking_has_detail = exchange.tools().next().is_some()
        || exchange.node_list.iter().any(|node| {
            matches!(
                node,
                ExchangeNode::SkillRead { .. }
                    | ExchangeNode::InstructionRead { .. }
                    | ExchangeNode::AgentInteraction { .. }
                    | ExchangeNode::ExchangeInput { .. }
                    | ExchangeNode::Compaction { .. }
            ) || (response_id != Some(node.id())
                && exchange.displays_node(node)
                && exchange.message_for_node(node).is_some_and(|message| {
                    message.kind().is_assistant_prose() && message.has_visible_text
                }))
        });
    summary.has_plan_edits = exchange.metrics.agent_has_plan_edits
        || forge_exchange::change::has_authoring_changes(exchange);
    if let Some(patch) = exchange.checkpoint_diff_text.as_deref() {
        use super::checkpoint::EditsSummary;

        match EditsSummary::from_patch(patch) {
            EditsSummary::Compared {
                files,
                additions,
                deletions,
            } => {
                summary.file_changed_count = Some(files.try_into()?);
                summary.file_added_line_count = Some(additions.try_into()?);
                summary.file_deleted_line_count = Some(deletions.try_into()?);
            }
            EditsSummary::Unavailable { kind, reason } => {
                summary.file_edits_unavailable_reason = Some(kind);
                summary.file_edits_diagnostic = Some(reason);
            }
        }
    }

    let check_facts = exchange
        .checks()
        .map(CheckRunFacts::capture)
        .collect::<Vec<_>>();
    if let Some(group) = CheckRunFacts::settled(&check_facts) {
        summary.check_latest_state = Some(group.state);
        summary.check_latest_diagnostic = group.diagnostic;
        summary.check_has_detail = group.has_details;
        summary.check_duration_ms = Some(group.duration_ms);
        summary.check_run_count = group.run_count;
        (
            summary.check_definition_passed_count,
            summary.check_definition_count,
        ) = group.definitions;
        (summary.check_case_passed_count, summary.check_case_count) = group.cases;
    }
    summary.write_row(connection)?;
    Ok(())
}

impl SqliteStore {
    /// Test whether this session has a settled summary for the exact exchange.
    pub fn has_exchange_summary(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        persisted::has_exchange_summary(&self.connection, session_id, exchange_id)
            .map_err(crate::HarnessError::from)
    }
}

/// Collect the saved detail facts needed at a detached or addressed summary boundary.
pub(super) fn apply_sections(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    persisted::apply_sections(connection, summary)?;
    super::check::record::apply_summary(connection, summary).map_err(crate::HarnessError::from)
}

/// Refresh collapsed facts from the saved owner rows while preserving the close boundary.
pub(super) fn refresh_closed(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary refresh requires a transaction"
    );
    refresh_local(connection, owner)
}

fn refresh_local(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    let id = super::admission::row_id(owner.exchange_id)?;
    let saved = persisted::saved(connection, owner.session_id, id)?;
    let Some(mut summary) = saved else {
        return Ok(());
    };
    let exchange = super::exchange::hydrate::load(connection, owner.exchange_id, None, false)?
        .context("cannot read measurements for a settled exchange")?;
    measure(&mut summary, &exchange)?;
    summary.has_plan_edits |= forge_exchange::change::has_authoring_changes(&exchange);
    apply_sections(connection, &mut summary)?;
    summary.write(connection).map_err(crate::HarnessError::from)
}

/// Save the same measurements used by the live heading after settlement or late usage.
fn measure(summary: &mut record::CompletedExchangeSummary, exchange: &Exchange) -> Result<()> {
    ensure!(
        super::admission::row_id(&exchange.id)? == summary.exchange_id,
        "summary measurements belong to a different exchange"
    );
    let ToolCounter {
        total,
        completed,
        running: _,
        failed,
        denied,
    } = exchange.tool_counter;
    let display_at_ms = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);
    let elapsed_ms = exchange.elapsed(display_at_ms);
    let usage = exchange.usage();
    let metrics = &exchange.metrics;
    let changed_files = ProviderChangeIndex::workspace_file_count(exchange);

    summary.exchange_elapsed_ms = Some(elapsed_ms);
    summary.tool_count = total.try_into()?;
    summary.tool_success_count = completed.try_into()?;
    summary.tool_failure_count = failed.try_into()?;
    summary.tool_denial_count = denied.try_into()?;
    summary.tool_duration_ms = exchange.tool_duration(display_at_ms);
    summary.token_input_count = usage.input;
    summary.token_cached_input_count = usage.cached_input;
    summary.token_output_count = usage.output;
    summary.response_duration_ms = metrics.reported_response_ms;
    summary.response_timing_complete = Some(metrics.timing_complete);
    summary.file_provider_changed_count = Some(changed_files.try_into()?);
    Ok(())
}
