//! Save the collapsed timeline heading and refresh it after late results.
use crate::{Context, Result, ensure};
use crate::{checkpoint::EditsSummary, exchange::ExchangeKey, identity::row_id};
use forge_exchange::{
    Exchange, ExchangeOutcome, ToolCounter, change::ProviderChangeIndex,
    checks::facts::CheckRunFacts, node::ExchangeNode, question::QuestionCounts,
};
use rusqlite::{Connection, OptionalExtension, params};

pub mod record;
use record::CompletedExchangeSummary;

const TERMINAL: &str = "owner.closed_at_ms IS NOT NULL AND owner.state IN (3, 4, 5, 7)";

/// Save the live exchange's measurements in the transaction that closes it.
pub fn write_closed(
    connection: &Connection,
    exchange: &Exchange,
    outcome: ExchangeOutcome,
    workflow: Option<QuestionCounts>,
    edits: Option<EditsSummary>,
) -> Result<()> {
    let id = row_id(&exchange.id)?;
    let mut summary = CompletedExchangeSummary::new(id, outcome);
    summary.measure(exchange)?;
    summary.count_questions(connection, exchange.metrics.question_counts, workflow)?;
    summary.record_edits(exchange, edits)?;
    summary.record_model_usage(exchange);
    summary.record_messages(exchange)?;
    let check_facts = exchange
        .checks()
        .map(CheckRunFacts::capture)
        .collect::<Vec<_>>();
    summary.record_checks(&check_facts);
    summary.write_row(connection)
}

/// Update a settled heading after a late check or file change in the caller's transaction.
pub fn refresh_closed(connection: &Connection, key: ExchangeKey<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary refresh requires a transaction"
    );
    let Some(mut summary) = saved(connection, key.session_id, row_id(key.exchange_id)?)? else {
        return Ok(());
    };
    let exchange = crate::exchange::load(connection, key.exchange_id, None, false)?
        .context("cannot read measurements for a settled exchange")?;
    summary.measure(&exchange)?;
    summary.has_plan_edits |= forge_exchange::change::has_authoring_changes(&exchange);
    summary.thinking_has_detail = has_thought_detail(
        connection,
        summary.exchange_id,
        summary.response_stream_id.as_deref(),
    )?;
    summary.record_checks(&saved_checks(connection, summary.exchange_id)?);
    summary.write(connection)
}

/// Check whether the exchange has a terminal summary in this session.
pub fn has_exchange_summary(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<bool> {
    let sql = format!(
            "SELECT EXISTS (
                SELECT 1 FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
                WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL}
            )",
        );
    let mut statement = connection.prepare_cached(&sql)?;
    Ok(statement.query_row(params![session_id, row_id(exchange_id)?], |row| row.get(0))?)
}

/// Load the settled measurements at an exact session and exchange identity.
pub fn saved(
    connection: &Connection,
    session_id: &str,
    id: i64,
) -> Result<Option<CompletedExchangeSummary>> {
    let saved = connection
        .query_row(
            "SELECT saved.*, owner.state AS exchange_outcome,
                owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                owner.closing_checkpoint_id AS file_checkpoint_after_id
         FROM exchange_summary AS saved
             JOIN exchange AS owner ON owner.id = saved.exchange_id
             WHERE owner.session_id = ?1 AND owner.id = ?2 AND owner.closed_at_ms IS NOT NULL
               AND owner.state IN (3, 4, 5, 7)",
            params![session_id, id],
            CompletedExchangeSummary::read,
        )
        .optional()?;

    Ok(saved)
}

impl CompletedExchangeSummary {
    fn measure(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            row_id(&exchange.id)? == self.exchange_id,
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

        self.exchange_elapsed_ms = Some(elapsed_ms);
        self.tool_count = total.try_into()?;
        self.tool_success_count = completed.try_into()?;
        self.tool_failure_count = failed.try_into()?;
        self.tool_denial_count = denied.try_into()?;
        self.tool_duration_ms = exchange.tool_duration(display_at_ms);
        self.token_input_count = usage.input;
        self.token_cached_input_count = usage.cached_input;
        self.token_output_count = usage.output;
        self.response_duration_ms = metrics.reported_response_ms;
        self.response_timing_complete = Some(metrics.timing_complete);
        self.file_provider_changed_count = Some(changed_files.try_into()?);
        Ok(())
    }

    fn count_questions(
        &mut self,
        connection: &Connection,
        decisions: Option<QuestionCounts>,
        workflow: Option<QuestionCounts>,
    ) -> Result<()> {
        let questions = match (decisions, workflow) {
            (Some(mut decisions), Some(workflow)) => {
                decisions.pending += workflow.pending;
                decisions.answered += workflow.answered;
                decisions.withdrawn += workflow.withdrawn;
                decisions.moved += workflow.moved;
                decisions
            }
            _ => crate::question::display::counts(connection, self.exchange_id)?,
        };
        self.question_pending_count = questions.pending;
        self.question_answered_count = questions.answered;
        self.question_withdrawn_count = questions.withdrawn;
        self.question_moved_count = questions.moved;
        Ok(())
    }

    fn record_edits(&mut self, exchange: &Exchange, edits: Option<EditsSummary>) -> Result<()> {
        if let Some(edits) = exchange.metrics.edit_view() {
            use forge_exchange::change::replay::EditComparison;

            self.edit_file_count = Some(edits.stats.file_count.try_into()?);
            self.edit_added_line_count = Some(edits.stats.additions.try_into()?);
            self.edit_deleted_line_count = Some(edits.stats.deletions.try_into()?);
            self.edit_object_id.clone_from(&edits.object_id);
            let comparison = match edits.comparison {
                EditComparison::Matches => "matches",
                EditComparison::Differs => "differs",
                EditComparison::Incomplete | EditComparison::Pending => "incomplete",
            };
            self.edit_comparison = Some(comparison.to_owned());
        }
        self.has_plan_edits = exchange.metrics.agent_has_plan_edits
            || forge_exchange::change::has_authoring_changes(exchange);
        let Some(edits) = edits else {
            return Ok(());
        };
        match edits {
            EditsSummary::Compared {
                files,
                additions,
                deletions,
            } => {
                self.file_changed_count = Some(files.try_into()?);
                self.file_added_line_count = Some(additions.try_into()?);
                self.file_deleted_line_count = Some(deletions.try_into()?);
            }
            EditsSummary::Unavailable { kind, reason } => {
                self.file_edits_unavailable_reason = Some(kind);
                self.file_edits_diagnostic = Some(reason);
            }
        }
        Ok(())
    }

    fn record_model_usage(&mut self, exchange: &Exchange) {
        if let Some(totals) = &exchange.metrics.agent_totals {
            self.agent_totals.clone_from(totals);
        }
        self.agent_closed_count = exchange.metrics.agent_closed_count;
        self.agent_incomplete_count = exchange.metrics.agent_incomplete_count;
        self.agent_revision = exchange.metrics.agent_revision;
        let context = &exchange.metrics.context;
        (self.context_before, self.context_after) = exchange.context_endpoints();
        self.context_compacted = context
            .compacted()
            .filter(|_| context.turns().count() == exchange.turn.len());
        let (tokens, duration) = exchange.model_throughput_measurement();
        self.response_token_output_count = tokens;
        self.estimated_model_active_ms = duration;
        self.native_model_active_ms = exchange.native_model_active_ms();
    }

    fn record_messages(&mut self, exchange: &Exchange) -> Result<()> {
        self.opening_access_label = exchange.opening_access_label.clone();
        self.opening_text_end_byte = Some(exchange.prompt.len().try_into()?);
        if let Some((body, displayed_at)) = crate::message::response_range(exchange) {
            self.response_stream_id = Some(body.stream_id);
            self.response_text_end_byte = Some(body.end_byte.try_into()?);
            self.response_at_ms = Some(displayed_at);
        }
        let response_id = exchange.response().map(|(node, message)| {
            if self.response_stream_id.is_some() {
                self.response_text = Some(message.text().to_owned());
            }
            node.id()
        });
        self.thinking_has_detail = exchange.tools().next().is_some()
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
        Ok(())
    }

    fn record_checks(&mut self, facts: &[CheckRunFacts]) {
        let Some(group) = CheckRunFacts::settled(facts) else {
            return;
        };
        self.check_latest_state = Some(group.state);
        self.check_latest_diagnostic = group.diagnostic;
        self.check_has_detail = group.has_details;
        self.check_duration_ms = Some(group.duration_ms);
        self.check_run_count = group.run_count;
        (
            self.check_definition_passed_count,
            self.check_definition_count,
        ) = group.definitions;
        (self.check_case_passed_count, self.check_case_count) = group.cases;
    }
}

/// Determine whether the exchange has a saved Thought body.
fn has_thought_detail(
    connection: &Connection,
    exchange_id: i64,
    selected_response: Option<&str>,
) -> Result<bool> {
    Ok(connection.query_row(
        "WITH root_turns AS (SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id IS NULL)
         SELECT EXISTS(SELECT 1 FROM tool_call WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM skill_read WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM instruction_read WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM exchange_text WHERE exchange_id = ?1 AND kind IS NOT NULL
                        AND turn_id IN root_turns AND text_end_byte > 0 AND stream_id IS NOT ?2)
              OR EXISTS(SELECT 1 FROM steer WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM compaction WHERE exchange_id = ?1 AND visible = 1 AND state <> 0
                        AND (turn_id IS NULL OR turn_id IN root_turns))",
        params![exchange_id, selected_response],
        |row| row.get(0),
    )?)
}

fn saved_checks(connection: &Connection, exchange_id: i64) -> Result<Vec<CheckRunFacts>> {
    let mut statement = connection.prepare_cached(
        "SELECT result_facts_json FROM \"check\"
         WHERE exchange_id = ?1 AND result_facts_json IS NOT NULL
         ORDER BY admitted_at_ms, id",
    )?;
    let mut rows = statement.query([exchange_id])?;
    let mut facts = Vec::new();
    while let Some(row) = rows.next()? {
        facts.push(forge_protocol::codec::from_str(&row.get::<_, String>(0)?)?);
    }
    Ok(facts)
}
