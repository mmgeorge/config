use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use super::exchange::ExchangeOwner;
use crate::{
    exchange::{
        Exchange, ExchangeNode, ExchangeOutcome, TerminalTurn, ToolCounter,
        tool_duration::ToolInterval,
    },
    storage::SqliteStore,
};

pub(super) mod record;

const TERMINAL: &str = "owner.state IN (3, 4, 5, 6)";

/// Save summary and display references from the resident exchange in its close transaction.
pub(super) fn write_resident(connection: &Connection, exchange: &Exchange) -> Result<()> {
    use crate::buffer::projection::CheckRunFacts;

    let id = super::admission::row_id(&exchange.id)?;
    let outcome = ExchangeOutcome::try_from(exchange.state())?;
    let mut summary = record::CompletedExchangeSummary::new(id, outcome);
    summary.measure(exchange)?;
    let agents = &exchange.metrics.settled_agents;
    summary.agent_count = agents.count.try_into()?;
    summary.agent_completed_count = agents.completed_count.try_into()?;
    summary.agent_tool_count = agents.tool_count.try_into()?;
    summary.agent_tool_success_count = agents.tool_success_count.try_into()?;
    summary.agent_tool_denial_count = agents.tool_denial_count.try_into()?;
    summary.agent_elapsed_ms = agents.wall_ms();
    summary.agent_tool_duration_ms = agents.tool_ms;
    summary.agent_token_input_count = agents.usage.input;
    summary.agent_token_cached_input_count = agents.usage.cached_input;
    summary.agent_token_output_count = agents.usage.output;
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
    if let Some(checklist) = exchange.checklist.as_ref() {
        let current = &checklist.current;
        summary.checklist_item_count = current.len().try_into()?;
        summary.checklist_completed_count = current
            .iter()
            .filter(|item| item.status == forge_provider_api::ChecklistStatus::Completed)
            .count()
            .try_into()?;
        summary.checklist_superseded_count = checklist.superseded.len().try_into()?;
        if !current.is_empty() {
            summary.checklist_id = Some(id);
            summary.checklist_name = checklist.heading_name().map(str::to_owned);
        }
    }
    summary.write_row(connection)
}

impl SqliteStore {
    /// Test whether this session has a settled summary for the exact exchange.
    pub(crate) fn has_exchange_summary(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        let sql = format!(
            "SELECT EXISTS (
                SELECT 1 FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
                WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL}
            )",
        );
        let mut statement = self.connection.prepare_cached(&sql)?;
        Ok(statement.query_row(
            params![session_id, super::admission::row_id(exchange_id)?],
            |row| row.get(0),
        )?)
    }
}

/// Collect the saved detail facts needed at a detached or addressed summary boundary.
pub(super) fn apply_sections(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    summary.thinking_has_detail = has_thought_detail(
        connection,
        summary.exchange_id,
        summary.response_stream_id.as_deref(),
    )?;
    summary.timeline_has_notices = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM notice WHERE exchange_id = ?1 AND retired_at_ms IS NULL
                       AND kind NOT BETWEEN 18 AND 21)",
        [summary.exchange_id],
        |row| row.get(0),
    )?;
    super::check::record::apply_summary(connection, summary)?;
    apply_checklist(connection, summary)?;
    apply_agents(connection, summary)
}

/// Determine whether the exchange has a saved Thought body.
pub(super) fn has_thought_detail(
    connection: &Connection,
    exchange_id: i64,
    selected_response: Option<&str>,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM tool_call WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM skill_read WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM instruction_read WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM exchange_text WHERE exchange_id = ?1 AND kind IS NOT NULL
                        AND text_end_byte > 0 AND stream_id IS NOT ?2)
              OR EXISTS(SELECT 1 FROM steer WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM compaction WHERE exchange_id = ?1 AND visible = 1 AND state <> 0)",
        params![exchange_id, selected_response],
        |row| row.get(0),
    )?)
}

fn apply_checklist(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    use forge_provider_api::ChecklistStatus;

    summary.checklist_id = None;
    summary.checklist_name = None;
    summary.checklist_item_count = 0;
    summary.checklist_completed_count = 0;
    summary.checklist_superseded_count = 0;
    let exchange_id = summary.exchange_id;
    let Some(version_id) = super::checklist::record::latest_id(connection, exchange_id)? else {
        return Ok(());
    };
    let version = super::checklist::record::read(connection, exchange_id, version_id)?
        .context("latest checklist version is missing")?;
    for item in version.items {
        match item.state {
            ChecklistStatus::Pending | ChecklistStatus::InProgress => {
                summary.checklist_item_count += 1
            }
            ChecklistStatus::Completed => {
                summary.checklist_item_count += 1;
                summary.checklist_completed_count += 1;
            }
            ChecklistStatus::Superseded => summary.checklist_superseded_count += 1,
        }
    }
    if summary.checklist_item_count > 0 {
        summary.checklist_id = Some(version_id);
        summary.checklist_name = version.name;
    }
    Ok(())
}

/// Refresh collapsed facts from the saved owner rows while preserving the close boundary.
pub(super) fn refresh_closed(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary refresh requires a transaction"
    );
    refresh_local(connection, owner)?;
    refresh_parent(connection, owner.exchange_id)
}

/// Update only the summary measurements amended by a resident terminal receipt.
pub(super) fn update_resident_terminal(
    connection: &Connection,
    exchange: &Exchange,
    terminal: &TerminalTurn,
) -> Result<()> {
    let usage = exchange.metrics.completion_measurements(&terminal.usage);
    let tool_changed = !terminal.tool_finishes.is_empty();
    let mut tools = exchange.tool_counter;
    let mut duration = exchange.tool_duration_index().clone();
    for finish in &terminal.tool_finishes {
        let tool = exchange
            .tool(&terminal.turn.turn_id, &finish.call.item_id)
            .context("retained tool has no resident owner")?;
        duration.replace(ToolInterval::of(tool), ToolInterval::after_finish(finish));
        tools.replace(
            ToolCounter::contribution(tool),
            ToolCounter {
                total: 1,
                running: 0,
                completed: usize::from(matches!(
                    finish.outcome,
                    forge_provider_api::ToolOutcome::Succeeded
                )),
                failed: usize::from(matches!(
                    finish.outcome,
                    forge_provider_api::ToolOutcome::Failed { .. }
                )),
                denied: usize::from(matches!(
                    finish.outcome,
                    forge_provider_api::ToolOutcome::Denied { .. }
                )),
            },
        );
    }
    let display_at = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);
    connection.execute(
        "UPDATE exchange_summary SET token_input_count = ?2, token_cached_input_count = ?3,
             token_output_count = ?4, response_token_output_count = ?5, response_duration_ms = ?6,
             tool_count = CASE WHEN ?7 THEN ?8 ELSE tool_count END,
             tool_success_count = CASE WHEN ?7 THEN ?9 ELSE tool_success_count END,
             tool_failure_count = CASE WHEN ?7 THEN ?10 ELSE tool_failure_count END,
             tool_denial_count = CASE WHEN ?7 THEN ?11 ELSE tool_denial_count END,
             tool_duration_ms = CASE WHEN ?7 THEN ?12 ELSE tool_duration_ms END
         WHERE exchange_id = ?1",
        params![
            super::admission::row_id(&exchange.id)?,
            usage.tokens.input,
            usage.tokens.cached_input,
            usage.tokens.output,
            usage.response_tokens,
            usage.response_duration_ms,
            tool_changed,
            i64::try_from(tools.total)?,
            i64::try_from(tools.completed)?,
            i64::try_from(tools.failed)?,
            i64::try_from(tools.denied)?,
            duration.elapsed(exchange.tool_instant(display_at)),
        ],
    )?;
    Ok(())
}

/// Refresh the collapsed managed-agent outcome under the exact assigning exchange.
pub(super) fn refresh_parent(connection: &Connection, child_exchange_id: &str) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "parent summary refresh requires a transaction"
    );
    let parent: Option<i64> = connection
        .query_row(
            "SELECT assigning_exchange_id FROM exchange WHERE id = ?1",
            [super::admission::row_id(child_exchange_id)?],
            |row| row.get(0),
        )
        .optional()?
        .flatten();
    if let Some(id) = parent {
        let existing = connection
            .query_row(
                "SELECT saved.*, owner.state AS exchange_outcome,
                owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                owner.closing_checkpoint_id AS file_checkpoint_after_id
                 FROM exchange_summary AS saved JOIN exchange AS owner ON owner.id = saved.exchange_id
                 WHERE saved.exchange_id = ?1",
                [id],
                record::CompletedExchangeSummary::read,
            )
            .optional()?;
        if let Some(mut summary) = existing {
            apply_agents(connection, &mut summary)?;
            summary.write(connection)?;
        }
    }
    Ok(())
}

fn refresh_local(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    let id = super::admission::row_id(owner.exchange_id)?;
    let saved = connection
        .query_row(
            "SELECT saved.*, owner.state AS exchange_outcome,
                owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                owner.closing_checkpoint_id AS file_checkpoint_after_id
         FROM exchange_summary AS saved
             JOIN exchange AS owner ON owner.id = saved.exchange_id
             WHERE owner.session_id = ?1 AND owner.id = ?2",
            params![owner.session_id, id],
            record::CompletedExchangeSummary::read,
        )
        .optional()?;
    let Some(mut summary) = saved else {
        return Ok(());
    };
    let exchange = super::exchange::hydrate::load(connection, owner.exchange_id, None, false)?
        .context("cannot read measurements for a settled exchange")?;
    summary.measure(&exchange)?;
    measure_assigned_files(connection, owner, &mut summary)?;
    apply_sections(connection, &mut summary)?;
    summary.write(connection)
}

fn measure_assigned_files(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    let assigned: bool = connection.query_row(
        "SELECT assigning_exchange_id IS NOT NULL FROM exchange WHERE id = ?1 AND session_id = ?2",
        params![summary.exchange_id, owner.session_id],
        |row| row.get(0),
    )?;
    if assigned {
        summary.file_provider_changed_count = super::file_paths::count(connection, owner)?
            .map(u64::try_from)
            .transpose()?;
    }
    Ok(())
}

fn apply_agents(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    (
        summary.agent_count,
        summary.agent_completed_count,
        summary.agent_elapsed_ms,
        summary.agent_tool_count,
        summary.agent_tool_success_count,
        summary.agent_tool_denial_count,
        summary.agent_tool_duration_ms,
        summary.agent_token_input_count,
        summary.agent_token_cached_input_count,
        summary.agent_token_output_count,
    ) = connection.query_row(
        "SELECT count(*), count(*) FILTER (WHERE child.state = 3),
                max(0, max(child.opened_at_ms + saved.exchange_elapsed_ms) -
                    min(child.opened_at_ms) FILTER (WHERE saved.exchange_elapsed_ms IS NOT NULL)),
                coalesce(sum(saved.tool_count), 0),
                coalesce(sum(saved.tool_success_count), 0),
                coalesce(sum(saved.tool_denial_count), 0),
                CASE WHEN count(*) = count(saved.tool_duration_ms) THEN sum(saved.tool_duration_ms) END,
                CASE WHEN count(*) = count(saved.token_input_count) THEN sum(saved.token_input_count) END,
                CASE WHEN count(*) = count(saved.token_cached_input_count) THEN sum(saved.token_cached_input_count) END,
                CASE WHEN count(*) = count(saved.token_output_count) THEN sum(saved.token_output_count) END
         FROM exchange AS child LEFT JOIN exchange_summary AS saved ON saved.exchange_id = child.id
         WHERE child.assigning_exchange_id = ?1
           AND child.state IN (3, 4, 5, 6)
           AND child.history_disposition = 0 AND child.retracted_at_ms IS NULL",
        [summary.exchange_id],
        |row| Ok((
            row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?,
            row.get(5)?, row.get(6)?, row.get(7)?, row.get(8)?, row.get(9)?,
        )),
    )?;
    Ok(())
}
