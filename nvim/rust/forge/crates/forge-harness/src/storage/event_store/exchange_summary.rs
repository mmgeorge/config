use crate::error::{Context, Result, ensure};
use rusqlite::Connection;

use super::exchange::ExchangeOwner;
use crate::{
    exchange::{Exchange, ExchangeNode, ExchangeOutcome, ProviderChangeIndex, ToolCounter},
    storage::SqliteStore,
};

pub(super) use forge_harness_storage::exchange_summary::{
    self as persisted, has_thought_detail, record, update_resident_terminal,
};

/// Save summary and display references from the resident exchange in its close transaction.
pub(super) fn write_resident(connection: &Connection, exchange: &Exchange) -> Result<()> {
    use forge_exchange::checks::facts::CheckRunFacts;

    let id = super::admission::row_id(&exchange.id)?;
    let outcome = ExchangeOutcome::try_from(exchange.state())?;
    let mut summary = record::CompletedExchangeSummary::new(id, outcome);
    measure(&mut summary, exchange)?;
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
    super::context_growth::write_resident(connection, exchange)?;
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
    if !exchange.prompt.is_empty() {
        summary.opening_text_end_byte = Some(exchange.prompt.len().try_into()?);
    }
    if let Some((body, displayed_at)) = super::message::entity::resident_response(exchange) {
        summary.response_stream_id = Some(body.stream_id);
        summary.response_text_end_byte = Some(body.end_byte.try_into()?);
        summary.response_at_ms = Some(displayed_at);
    }
    let response_id = exchange.response().map(|(node, _)| node.id());
    summary.thinking_has_detail = exchange.tools().next().is_some()
        || exchange.node_list.iter().any(|node| {
            matches!(
                node,
                ExchangeNode::SkillRead { .. }
                    | ExchangeNode::InstructionRead { .. }
                    | ExchangeNode::ExchangeInput { .. }
                    | ExchangeNode::Compaction { .. }
            ) || (response_id != Some(node.id())
                && exchange.displays_node(node)
                && exchange.message_for_node(node).is_some_and(|message| {
                    message.kind().is_assistant_prose() && message.has_visible_text
                }))
        });
    summary.timeline_has_notices = exchange.node_list.iter().any(|node| {
        matches!(
            node,
            ExchangeNode::TimelineEvent { .. }
                | ExchangeNode::PlanEvent { .. }
                | ExchangeNode::ArtifactChange { .. }
        )
    }) || !exchange.tool_timeout.is_empty()
        || exchange.turn.iter().any(|turn| {
            !turn.errors().is_empty()
                || matches!(turn.state(), crate::turn::TurnState::Finished {
                    outcome: crate::turn::TurnOutcome::Completed { stop_reason },
                } if stop_reason != forge_provider_api::turn::TurnCompletionReason::Normal)
        })
        || exchange.approval_resolution.iter().any(|approval| {
            if let crate::provider::PermissionApprovalEvent::Resolved(resolution) = approval {
                resolution.targets.iter().any(|target| {
                    matches!(
                        target.decision,
                        crate::provider::PermissionDecision::TimedOut
                    )
                })
            } else {
                false
            }
        });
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
    summary
        .write_row(connection)
        .map_err(crate::HarnessError::from)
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
    measure_assigned_files(connection, owner, &mut summary)?;
    apply_sections(connection, &mut summary)?;
    summary.write(connection).map_err(crate::HarnessError::from)
}

fn measure_assigned_files(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    let assigned = persisted::assigned(connection, owner.session_id, summary.exchange_id)?;
    if assigned {
        summary.file_provider_changed_count =
            forge_harness_storage::file_paths::count(connection, owner)?
                .map(u64::try_from)
                .transpose()?;
    }
    Ok(())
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
