use std::{
    collections::{HashMap, HashSet},
    time::Instant,
};

use forge_provider_api::ItemId;

use crate::interval_coverage::IntervalCoverage;

/// Measure one turn on the host's monotonic clock.
#[derive(Clone, Debug)]
pub struct ModelActivity {
    started: Instant,
    finished: Option<Instant>,
    open_wait: HashMap<ItemId, Instant>,
    closed_wait: Vec<(Instant, Instant)>,
    background_tool: HashSet<ItemId>,
}

impl ModelActivity {
    /// Start measuring before the first model output.
    pub fn new(started: Instant) -> Self {
        Self {
            started,
            finished: None,
            open_wait: HashMap::new(),
            closed_wait: Vec::new(),
            background_tool: HashSet::new(),
        }
    }

    /// Open a candidate wait when a tool begins executing.
    pub fn tool_started(&mut self, item: &ItemId, at: Instant) {
        if !self.background_tool.contains(item) {
            self.open_wait.entry(item.clone()).or_insert(at);
        }
    }

    /// Retain a candidate that reached tool completion.
    pub fn tool_finished(&mut self, item: &ItemId, at: Instant) {
        if let Some(started) = self.open_wait.remove(item) {
            self.closed_wait.push((started, at));
        }
    }

    /// Drop an inferred wait once its tool has been identified as background work.
    pub fn tool_backgrounded(&mut self, item: &ItemId) {
        self.background_tool.insert(item.clone());
        self.open_wait.remove(item);
    }

    /// Drop open guesses when this turn emits model output.
    pub fn model_output(&mut self) {
        self.open_wait.clear();
    }

    /// Settle the measurement and drop any unresolved guesses.
    pub fn finish(&mut self, at: Instant) {
        self.finished = Some(at);
        self.open_wait.clear();
        self.background_tool.clear();
    }

    /// Get the model-active spans, optionally including provisional waits through the live clock.
    pub fn spans(&self, at: Instant, provisional: bool) -> Vec<(Instant, Instant)> {
        let end = self.finished.unwrap_or(at);
        let mut waits = self.closed_wait.clone();
        if provisional && self.finished.is_none() {
            waits.extend(self.open_wait.values().map(|&start| (start, end)));
        }
        self.active_spans(end, waits)
    }

    /// Apply native waits to the same settled turn clock as the inferred waits.
    pub fn native_spans(&self, waits: &[(Instant, Instant)]) -> Option<Vec<(Instant, Instant)>> {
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
pub fn duration_ms(spans: impl IntoIterator<Item = (Instant, Instant)>) -> u64 {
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
pub fn tokens_per_second(output: Option<u64>, active_ms: u64) -> Option<f64> {
    let output = output?;
    if active_ms == 0 {
        return None;
    }
    Some(output as f64 * 1000.0 / active_ms as f64)
}
