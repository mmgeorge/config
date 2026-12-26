use crate::{Exchange, ExchangeActivity, ExchangeMetrics, ExchangeNode};

/// Define which compactions may remain active after the provider finishes its turn.
#[derive(Clone, Copy, Debug)]
pub enum TerminalCompactionPolicy {
    Preserve,
    UnconfirmThread { failed_at_ms: i64 },
}

/// Validated final turn state and usage edits.
#[derive(Debug)]
pub struct TerminalTurn {
    pub previous_activity: ExchangeActivity,
    pub previous_usage: forge_provider_api::usage::TokenUsage,
    pub previous_throughput: (Option<u64>, u64),
    pub turn: crate::turn::TurnUpdate,
    model_activity: Option<crate::metrics::timing::ModelActivity>,
    pub(crate) estimated_model_active_ms: u64,
    native_model_active_spans: Option<Vec<(std::time::Instant, std::time::Instant)>>,
    pub(crate) usage: crate::TurnUsageUpdate,
    pub tool_finishes: Vec<crate::turn::ToolTurnFinish>,
    pub tool_blockers: Vec<String>,
    pub(crate) elapsed_ms: u64,
    pub compactions: Vec<TerminalCompaction>,
}

impl TerminalTurn {
    /// Prepare the final turn and compaction changes without mutating the exchange.
    pub(super) fn prepare(
        exchange: &Exchange,
        address: &forge_provider_api::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
        compaction_policy: TerminalCompactionPolicy,
    ) -> crate::error::Result<Option<Self>> {
        let Some(owned) = exchange.turn_by_address(address) else {
            return Ok(None);
        };
        let Some(turn) = owned.prepare_finish(completed)? else {
            return Ok(None);
        };
        let result = completed.result();
        let usage = exchange.metrics.prepare_turn_usage(address, result)?;
        let tool_finishes = exchange.prepare_turn_tool_finishes(
            &turn.turn_id,
            result.outcome(),
            result.completed_at_ms(),
        );
        let tool_blockers = exchange
            .metrics
            .active_tool_ids_for_turn(&turn.turn_id)
            .map(str::to_owned)
            .collect();
        let compactions = match compaction_policy {
            TerminalCompactionPolicy::Preserve => Vec::new(),
            TerminalCompactionPolicy::UnconfirmThread { failed_at_ms } => {
                running_compaction_nodes(exchange, address.thread_id.as_str())
                    .map(|(node, compaction)| TerminalCompaction {
                        node_id: node.id().to_owned(),
                        completed_at_ms: failed_at_ms
                            .max(compaction.started_at_ms.unwrap_or(failed_at_ms)),
                    })
                    .collect()
            }
        };
        let model_activity_finished_at = std::time::Instant::now();
        let mut model_activity = owned.model_activity.clone();
        let estimated_model_active_ms = model_activity.as_mut().map_or(0, |activity| {
            activity.finish(model_activity_finished_at);
            crate::metrics::timing::duration_ms(activity.spans(model_activity_finished_at, false))
        });
        let native_model_active_spans = match result.outcome() {
            forge_provider_api::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
            } => model_activity
                .as_ref()
                .zip(result.native_tool_waits())
                .and_then(|(activity, waits)| activity.native_spans(waits)),
            _ => None,
        };
        Ok(Some(Self {
            previous_activity: exchange.activity(),
            previous_usage: exchange.usage(),
            previous_throughput: exchange.model_throughput_measurement(),
            turn,
            model_activity,
            estimated_model_active_ms,
            native_model_active_spans,
            usage,
            tool_finishes,
            tool_blockers,
            elapsed_ms: exchange.elapsed(now_ms),
            compactions,
        }))
    }

    /// Install the final turn, usage, tool, and compaction changes.
    pub(super) fn apply_to(&self, exchange: &mut Exchange) {
        let turn = &self.turn;
        let index = exchange
            .turn_position(&turn.address)
            .expect("prepared terminal turn owner");
        let usage_changes = exchange.metrics.apply_turn_usage(&self.usage);
        exchange.turn[index].apply_finish(turn);
        exchange.turn[index].estimated_model_active_ms = self.estimated_model_active_ms;
        exchange.turn[index]
            .native_model_active_spans
            .clone_from(&self.native_model_active_spans);
        exchange.turn[index]
            .model_activity
            .clone_from(&self.model_activity);
        for pending in &self.compactions {
            let position = exchange
                .content_node_position(&pending.node_id)
                .expect("prepared compaction node");
            let ExchangeNode::Compaction { compaction, .. } = &mut exchange.node_list[position]
            else {
                unreachable!("prepared compaction node kind");
            };
            pending.settle(compaction, turn.completed.result().outcome());
        }
        for id in turn.streaming_message_ids() {
            exchange.refresh_message_entry(index, id);
        }
        exchange.apply_turn_tool_finishes(&turn.turn_id, &self.tool_finishes);
        for tool in &self.tool_blockers {
            exchange.metrics.block(
                ExchangeMetrics::tool_blocker_id(&turn.turn_id, tool),
                false,
                self.elapsed_ms,
            );
        }
        exchange.turn[index].set_usage(exchange.metrics.turn_usage(&turn.address));
        for (changed, usage) in usage_changes {
            if let Some(position) = exchange.turn_position(&changed) {
                exchange.turn[position].set_usage(usage);
            }
        }
        exchange.metrics.record_elapsed(self.elapsed_ms);
    }
}

/// Apply a terminal transition to one exact running compaction source row.
#[derive(Debug)]
pub struct TerminalCompaction {
    pub(crate) node_id: String,
    pub(crate) completed_at_ms: i64,
}

impl TerminalCompaction {
    /// Settle pending compaction with the turn and preserve whether it was interrupted.
    pub fn settle(
        &self,
        compaction: &mut forge_provider_api::Compaction,
        outcome: crate::turn::TurnOutcome,
    ) {
        use forge_provider_api::{
            FailureDisposition, ProviderErrorKind, ProviderOperation, ProviderOperationError,
            ProviderPhase,
        };

        compaction.state = forge_provider_api::CompactionState::Unconfirmed;
        compaction.completed_at_ms = Some(self.completed_at_ms);
        if !compaction.manual && outcome == crate::turn::TurnOutcome::Interrupted {
            compaction.result.error.get_or_insert_with(|| {
                ProviderOperationError::new(
                    ProviderOperation::ThreadCompact,
                    ProviderErrorKind::Cancelled,
                )
                .at_phase(ProviderPhase::Interruption, FailureDisposition::Uncertain)
            });
        }
    }
}

fn running_compaction_nodes<'exchange>(
    exchange: &'exchange Exchange,
    thread_id: &'exchange str,
) -> impl Iterator<
    Item = (
        &'exchange ExchangeNode,
        &'exchange forge_provider_api::Compaction,
    ),
> {
    exchange
        .content_index
        .compactions
        .iter()
        .filter_map(move |position| {
            let node = &exchange.node_list[position.handle];
            let ExchangeNode::Compaction { compaction, .. } = node else {
                unreachable!("indexed compaction kind");
            };
            (compaction.thread_id == thread_id
                && compaction.state == forge_provider_api::CompactionState::Running)
                .then_some((node, compaction.as_ref()))
        })
}
