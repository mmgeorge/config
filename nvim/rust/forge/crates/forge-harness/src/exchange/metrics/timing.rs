use std::{
    collections::{HashMap, HashSet},
    time::Instant,
};

use forge_provider_api::ItemId;

use crate::exchange::interval_coverage::IntervalCoverage;

/// Measure one turn on the host's monotonic clock.
#[derive(Clone, Debug)]
pub(crate) struct ModelActivity {
    started: Instant,
    finished: Option<Instant>,
    open_wait: HashMap<ItemId, Instant>,
    closed_wait: Vec<(Instant, Instant)>,
    background_tool: HashSet<ItemId>,
}

impl ModelActivity {
    /// Start measuring before the first model output.
    pub(crate) fn new(started: Instant) -> Self {
        Self {
            started,
            finished: None,
            open_wait: HashMap::new(),
            closed_wait: Vec::new(),
            background_tool: HashSet::new(),
        }
    }

    /// Open a candidate wait when a tool begins executing.
    pub(crate) fn tool_started(&mut self, item: &ItemId, at: Instant) {
        if !self.background_tool.contains(item) {
            self.open_wait.entry(item.clone()).or_insert(at);
        }
    }

    /// Retain a candidate that reached tool completion.
    pub(crate) fn tool_finished(&mut self, item: &ItemId, at: Instant) {
        if let Some(started) = self.open_wait.remove(item) {
            self.closed_wait.push((started, at));
        }
    }

    /// Drop an inferred wait once its tool has been identified as background work.
    pub(crate) fn tool_backgrounded(&mut self, item: &ItemId) {
        self.background_tool.insert(item.clone());
        self.open_wait.remove(item);
    }

    /// Drop open guesses when this turn emits model output.
    pub(crate) fn model_output(&mut self) {
        self.open_wait.clear();
    }

    /// Settle the measurement and drop any unresolved guesses.
    pub(crate) fn finish(&mut self, at: Instant) {
        self.finished = Some(at);
        self.open_wait.clear();
        self.background_tool.clear();
    }

    /// Get the model-active spans, optionally including provisional waits through the live clock.
    pub(crate) fn spans(&self, at: Instant, provisional: bool) -> Vec<(Instant, Instant)> {
        let end = self.finished.unwrap_or(at);
        let mut waits = self.closed_wait.clone();
        if provisional && self.finished.is_none() {
            waits.extend(self.open_wait.values().map(|&start| (start, end)));
        }
        self.active_spans(end, waits)
    }

    /// Apply native waits to the same settled turn clock as the inferred waits.
    pub(crate) fn native_spans(
        &self,
        waits: &[(Instant, Instant)],
    ) -> Option<Vec<(Instant, Instant)>> {
        self.finished
            .map(|end| self.active_spans(end, waits.to_vec()))
    }

    fn active_spans(
        &self,
        end: Instant,
        mut waits: Vec<(Instant, Instant)>,
    ) -> Vec<(Instant, Instant)> {
        let end = end.max(self.started);
        waits.sort_unstable();
        let mut active = Vec::new();
        let mut cursor = self.started;
        for (start, stop) in waits {
            let start = start.clamp(self.started, end);
            let stop = stop.clamp(start, end);
            if cursor < start {
                active.push((cursor, start));
            }
            cursor = cursor.max(stop);
        }
        if cursor < end {
            active.push((cursor, end));
        }
        active
    }
}

/// Measure a union of turn-local active spans on a common monotonic axis.
pub(crate) fn duration_ms(spans: impl IntoIterator<Item = (Instant, Instant)>) -> u64 {
    let spans = spans.into_iter().collect::<Vec<_>>();
    let Some(origin) = spans.iter().map(|(start, _)| *start).min() else {
        return 0;
    };
    let mut coverage = IntervalCoverage::default();
    for (start, end) in spans {
        coverage.insert(
            i128::try_from(start.duration_since(origin).as_nanos()).unwrap_or(i128::MAX),
            i128::try_from(end.duration_since(origin).as_nanos()).unwrap_or(i128::MAX),
        );
    }
    coverage.covered() / 1_000_000
}

/// Compute output throughput from matching tokens and model-active time.
pub(crate) fn tokens_per_second(output: Option<u64>, active_ms: u64) -> Option<f64> {
    let output = output?;
    (active_ms > 0).then(|| output as f64 * 1000.0 / active_ms as f64)
}

#[cfg(test)]
mod tests {
    use std::time::Duration;

    use super::*;

    #[test]
    fn exchange_rate_includes_only_normally_completed_turns() -> anyhow::Result<()> {
        use forge_provider_api::{
            error::{ProviderFailure, ProviderFailureKind, ProviderOperation},
            turn::{RetryDecision, TurnCompletionReason, TurnOutcome},
        };

        let mut exchange = crate::storage::test::running_exchange("normal-model-activity");
        let start = Instant::now();
        let at = |seconds| start + Duration::from_secs(seconds);
        for (id, offset, tokens, outcome) in [
            (
                "normal",
                0,
                50,
                Some(TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                }),
            ),
            (
                "second-normal",
                1,
                70,
                Some(TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                }),
            ),
            (
                "limited",
                2,
                120,
                Some(TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::TokenLimit,
                }),
            ),
            ("interrupted", 3, 150, Some(TurnOutcome::Interrupted)),
            (
                "failed",
                4,
                250,
                Some(TurnOutcome::Failed {
                    error: ProviderFailure::new(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Runtime,
                    ),
                    retry: RetryDecision::NotAllowed,
                }),
            ),
            ("open", 4, 200, None),
        ] {
            let address = crate::turn::test_support::address(&exchange, id);
            let mut turn = crate::turn::Turn::new(id.to_owned(), address, 0);
            let mut activity = ModelActivity::new(at(offset));
            if let Some(outcome) = outcome {
                turn.finish(outcome, 5)?;
                activity.finish(at(offset + 2));
                turn.estimated_model_active_ms = 2_000;
            }
            if turn.completed_normally() {
                let wait = [(start, start + Duration::from_millis(500))];
                turn.native_model_active_spans = activity.native_spans(&wait);
            }
            turn.set_usage(Some(crate::provider::usage::TokenUsage {
                output: Some(tokens),
                ..Default::default()
            }));
            turn.model_activity = Some(activity);
            exchange.turn.push(turn);
        }
        assert_eq!(exchange.model_throughput_measurement(), (Some(120), 3000));
        assert_eq!(exchange.native_model_active_ms(), Some(2500));
        exchange.turn[1].native_model_active_spans = None;
        assert_eq!(exchange.native_model_active_ms(), None);
        Ok(())
    }

    #[test]
    fn streaming_output_discards_only_waits_for_tools_still_running() -> anyhow::Result<()> {
        let start = Instant::now();
        let at = |seconds| start + Duration::from_secs(seconds);
        let mut turn = ModelActivity::new(start);
        let [a, b, c, d] = ["a", "b", "c", "d"].map(ItemId::new);
        let (a, b, c, d) = (a?, b?, c?, d?);
        for item in [&a, &b, &c, &d] {
            turn.tool_started(item, at(5));
        }
        turn.tool_finished(&a, at(6));
        turn.tool_finished(&b, at(7));
        assert_eq!(duration_ms(turn.spans(at(8), true)), 5_000);
        turn.model_output();
        assert_eq!(duration_ms(turn.spans(at(8), true)), 6_000);
        turn.tool_finished(&c, at(10));
        turn.tool_finished(&d, at(12));
        turn.finish(at(14));
        let active = turn.spans(at(20), false);
        assert_eq!(active, [(at(0), at(5)), (at(7), at(14))]);
        assert_eq!(duration_ms(active.iter().copied()), 12_000);
        assert_eq!(
            duration_ms(active.into_iter().chain([(at(4), at(8))])),
            14_000
        );
        Ok(())
    }

    #[test]
    fn background_tools_leave_only_the_wait_for_their_foreground_poll() -> anyhow::Result<()> {
        let start = Instant::now();
        let at = |seconds| start + Duration::from_secs(seconds);
        let mut turn = ModelActivity::new(start);
        let command = ItemId::new("command")?;
        let poll = ItemId::new("poll")?;
        turn.tool_started(&command, at(2));
        turn.tool_backgrounded(&command);
        turn.tool_started(&poll, at(4));
        turn.tool_finished(&poll, at(7));
        turn.tool_finished(&command, at(9));
        turn.finish(at(10));
        assert_eq!(turn.spans(at(10), false), [(at(0), at(4)), (at(7), at(10))]);
        Ok(())
    }
}
