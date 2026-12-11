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
    super::context_growth::write_resident(connection, exchange)?;
    let context = &exchange.metrics.context;
    summary.context_before = context.before;
    summary.context_after = context.after;
    summary.context_compacted = context.compacted();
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
    Ok(())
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
    refresh_local(connection, owner)
}

/// Update only the summary measurements amended by a resident terminal receipt.
pub(super) fn update_resident_terminal(
    connection: &Connection,
    exchange: &Exchange,
    terminal: &TerminalTurn,
) -> Result<()> {
    let usage = exchange.metrics.completion_measurements(&terminal.usage);
    let mut measured_turn = exchange
        .turn
        .iter()
        .filter(|turn| turn.completed_normally() && turn.estimated_model_active_ms > 0)
        .peekable();
    let response_tokens = if measured_turn.peek().is_some() {
        let corrected: std::collections::HashMap<_, _> = terminal.usage.breakdowns().collect();
        measured_turn.try_fold(0_u64, |total, turn| {
            let output = if let Some(breakdown) = corrected.get(&turn.provider().scope.turn_id) {
                let (count, incomplete) = breakdown[1];
                u64::try_from(count.filter(|_| !incomplete)?).ok()
            } else {
                turn.usage()?.output
            };
            total.checked_add(output?)
        })
    } else {
        None
    };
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
             token_output_count = ?4, response_duration_ms = ?5,
             tool_count = CASE WHEN ?6 THEN ?7 ELSE tool_count END,
             tool_success_count = CASE WHEN ?6 THEN ?8 ELSE tool_success_count END,
             tool_failure_count = CASE WHEN ?6 THEN ?9 ELSE tool_failure_count END,
             tool_denial_count = CASE WHEN ?6 THEN ?10 ELSE tool_denial_count END,
             tool_duration_ms = CASE WHEN ?6 THEN ?11 ELSE tool_duration_ms END,
             response_token_output_count = CASE WHEN estimated_model_active_ms > 0 THEN ?12 END
         WHERE exchange_id = ?1",
        params![
            super::admission::row_id(&exchange.id)?,
            usage.tokens.input,
            usage.tokens.cached_input,
            usage.tokens.output,
            usage.response_duration_ms,
            tool_changed,
            i64::try_from(tools.total)?,
            i64::try_from(tools.completed)?,
            i64::try_from(tools.failed)?,
            i64::try_from(tools.denied)?,
            duration.elapsed(exchange.tool_instant(display_at)),
            response_tokens,
        ],
    )?;
    Ok(())
}

/// Refresh the measured normal-turn token total after a late usage correction.
pub(super) fn refresh_model_output(connection: &Connection, exchange_id: i64) -> Result<()> {
    let normal = serde_json::to_string(&forge_provider_api::turn::TurnCompletionReason::Normal)?;
    connection.execute(
        "UPDATE exchange_summary SET response_token_output_count = (
             SELECT CASE WHEN count(*) = count(output_tokens) THEN sum(output_tokens) END
             FROM turn WHERE exchange_id = ?1 AND estimated_model_active_ms > 0
                AND completion_reason = ?2
         ) WHERE exchange_id = ?1 AND estimated_model_active_ms > 0",
        params![exchange_id, normal],
    )?;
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
