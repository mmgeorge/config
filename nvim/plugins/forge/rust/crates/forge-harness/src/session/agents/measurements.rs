//! Incrementally replace the measured contribution of a native child's changed turn.

use forge_exchange::{Exchange, agent::AgentTotals, change};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::{Arc, Mutex},
};

/// Cache display facts in the child snapshot without retaining mutable turn references.
#[derive(Debug, Default)]
pub(super) struct Measurements(Mutex<Cursor>);

/// Display facts for one child across all its observed turns.
pub(super) struct ChildMeasurements {
    pub totals: AgentTotals,
    pub line_counts: Option<(u64, u64)>,
    pub has_plan_edits: bool,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Default)]
struct Cursor {
    index: Arc<Index>,
    dirty: BTreeMap<usize, Change>,
}

#[derive(Clone, Copy, Debug)]
enum Change {
    Metrics,
    Paths,
}

#[derive(Clone, Debug, Default)]
struct Index {
    contribution: Vec<Arc<Contribution>>,
    totals: Sums,
    starts: BTreeMap<i64, usize>,
    finishes: BTreeMap<i64, usize>,
    models: BTreeMap<usize, String>,
    unfinished: usize,
    paths: BTreeMap<String, usize>,
    authoring_turns: usize,
}

#[derive(Debug, PartialEq, Eq)]
struct Contribution {
    totals: AgentTotals,
    started: Option<i64>,
    finished: Option<i64>,
    model: Option<String>,
    paths: Arc<BTreeSet<String>>,
    line_counts: Option<(u64, u64)>,
    has_plan_edits: bool,
}

#[derive(Clone, Debug, Default)]
struct Sums {
    completed: Sum,
    failed: Sum,
    cancelled: Sum,
    interrupted: Sum,
    tools: Sum,
    successful_tools: Sum,
    denied_tools: Sum,
    tool_duration: Sum,
    input: Sum,
    cached_input: Sum,
    output: Sum,
    additions: Sum,
    deletions: Sum,
}

#[derive(Clone, Debug, Default)]
struct Sum {
    known: u128,
    missing: usize,
}

impl Clone for Measurements {
    fn clone(&self) -> Self {
        let cursor = self
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        Self(Mutex::new(cursor.clone()))
    }
}

impl Measurements {
    /// Prepare the ordered slots of a child reconstructed from saved turns.
    pub(super) fn new(turn_count: usize) -> Self {
        Self(Mutex::new(Cursor {
            index: Arc::default(),
            dirty: (0..turn_count)
                .map(|position| (position, Change::Paths))
                .collect(),
        }))
    }

    /// Invalidate only the turn the observation owner is about to mutate.
    pub(super) fn mark(&mut self, position: usize) {
        self.0
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .dirty
            .insert(position, Change::Paths);
    }

    /// Invalidate scalar measurements while preserving previously collected file paths.
    pub(super) fn mark_metrics(&mut self, position: usize) {
        self.0
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .dirty
            .entry(position)
            .or_insert(Change::Metrics);
    }

    /// Measure dirty turns and obtain the aggregate without traversing prior turns' bodies.
    pub(super) fn totals(&self, exchanges: &[Exchange]) -> ChildMeasurements {
        let mut cursor = self
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let dirty = std::mem::take(&mut cursor.dirty);
        for (position, changed) in dirty {
            let previous = cursor.index.contribution.get(position);
            let observed = match (changed, previous) {
                (Change::Metrics, Some(previous)) => {
                    Contribution::measure(&exchanges[position], Some(previous))
                }
                _ => Contribution::measure(&exchanges[position], None),
            };
            if cursor
                .index
                .contribution
                .get(position)
                .is_some_and(|previous| previous.as_ref() == &observed)
            {
                continue;
            }
            Arc::make_mut(&mut cursor.index).replace(position, observed);
        }
        let index = &cursor.index;
        ChildMeasurements {
            totals: index.totals(),
            line_counts: index.line_counts(),
            has_plan_edits: index.authoring_turns != 0,
            model: index
                .models
                .last_key_value()
                .map(|(_, model)| model.clone()),
        }
    }
}

impl Contribution {
    fn measure(exchange: &Exchange, previous_paths: Option<&Self>) -> Self {
        let (totals, paths, has_plan_edits) = if let Some(previous) = previous_paths {
            let mut totals = AgentTotals::measure_without_paths([exchange]);
            totals.agent_file_changed_count = u64::try_from(previous.paths.len()).ok();
            (totals, previous.paths.clone(), previous.has_plan_edits)
        } else {
            let (totals, changes) = AgentTotals::measure_exchanges([exchange]);
            let paths =
                Arc::new(change::workspace_paths(changes.paths().iter().cloned()).collect());
            let has_plan_edits = changes
                .paths()
                .iter()
                .any(|path| change::authoring_suffix(path).is_some());
            (totals, paths, has_plan_edits)
        };
        Self {
            totals,
            started: exchange
                .turn
                .first()
                .map(|turn| turn.started_at_ms())
                .or_else(|| exchange.execution_started_at_ms()),
            finished: exchange.completed_at_ms(),
            model: exchange
                .turn
                .iter()
                .rev()
                .find_map(|turn| turn.resolved_model())
                .map(|model| model.model_id.to_string()),
            paths,
            line_counts: match previous_paths {
                Some(previous) => previous.line_counts,
                None => change::workspace_line_counts(exchange),
            },
            has_plan_edits,
        }
    }
}

impl Index {
    fn replace(&mut self, position: usize, contribution: Contribution) {
        let paths_changed;
        if let Some(previous) = self.contribution.get(position).cloned() {
            paths_changed = previous.paths != contribution.paths;
            self.update(&previous, false, paths_changed);
        } else {
            assert_eq!(
                position,
                self.contribution.len(),
                "child turn index must be contiguous"
            );
            paths_changed = true;
        }
        self.update(&contribution, true, paths_changed);
        if let Some(model) = &contribution.model {
            self.models.insert(position, model.clone());
        } else {
            self.models.remove(&position);
        }
        let contribution = Arc::new(contribution);
        if position == self.contribution.len() {
            self.contribution.push(contribution);
        } else {
            self.contribution[position] = contribution;
        }
    }

    fn update(&mut self, contribution: &Contribution, add: bool, paths_changed: bool) {
        self.totals.update(&contribution.totals, add);
        let (additions, deletions) = contribution.line_counts.unzip();
        self.totals.additions.update(additions, add);
        self.totals.deletions.update(deletions, add);
        update_counter(
            &mut self.unfinished,
            contribution.started.is_none() || contribution.finished.is_none(),
            add,
        );
        update_counter(&mut self.authoring_turns, contribution.has_plan_edits, add);
        if let Some(start) = contribution.started {
            update_multiset(&mut self.starts, start, add);
        }
        if let Some(finish) = contribution.finished {
            update_multiset(&mut self.finishes, finish, add);
        }
        if paths_changed {
            for path in contribution.paths.iter() {
                update_multiset(&mut self.paths, path.clone(), add);
            }
        }
    }

    fn line_counts(&self) -> Option<(u64, u64)> {
        if self.paths.is_empty() {
            return None;
        }
        self.totals
            .additions
            .value()
            .zip(self.totals.deletions.value())
    }

    fn totals(&self) -> AgentTotals {
        if self.contribution.is_empty() {
            return AgentTotals::default();
        }
        let elapsed = if self.unfinished == 0 {
            self.starts
                .first_key_value()
                .zip(self.finishes.last_key_value())
                .and_then(|((start, _), (finish, _))| {
                    u64::try_from(finish.saturating_sub(*start).max(0)).ok()
                })
        } else {
            None
        };
        AgentTotals {
            agent_completed_count: self.totals.completed.value(),
            agent_failed_count: self.totals.failed.value(),
            agent_cancelled_count: self.totals.cancelled.value(),
            agent_interrupted_count: self.totals.interrupted.value(),
            agent_elapsed_ms: elapsed,
            agent_tool_count: self.totals.tools.value(),
            agent_tool_success_count: self.totals.successful_tools.value(),
            agent_tool_denial_count: self.totals.denied_tools.value(),
            agent_tool_duration_ms: self.totals.tool_duration.value(),
            agent_token_input_count: self.totals.input.value(),
            agent_token_cached_input_count: self.totals.cached_input.value(),
            agent_token_output_count: self.totals.output.value(),
            agent_file_changed_count: u64::try_from(self.paths.len()).ok(),
        }
    }
}

impl Sums {
    fn update(&mut self, totals: &AgentTotals, add: bool) {
        self.completed.update(totals.agent_completed_count, add);
        self.failed.update(totals.agent_failed_count, add);
        self.cancelled.update(totals.agent_cancelled_count, add);
        self.interrupted.update(totals.agent_interrupted_count, add);
        self.tools.update(totals.agent_tool_count, add);
        self.successful_tools
            .update(totals.agent_tool_success_count, add);
        self.denied_tools
            .update(totals.agent_tool_denial_count, add);
        self.tool_duration
            .update(totals.agent_tool_duration_ms, add);
        self.input.update(totals.agent_token_input_count, add);
        self.cached_input
            .update(totals.agent_token_cached_input_count, add);
        self.output.update(totals.agent_token_output_count, add);
    }
}

impl Sum {
    fn update(&mut self, value: Option<u64>, add: bool) {
        if let Some(value) = value {
            if add {
                self.known += u128::from(value);
            } else {
                self.known -= u128::from(value);
            }
        } else {
            update_counter(&mut self.missing, true, add);
        }
    }

    fn value(&self) -> Option<u64> {
        if self.missing == 0 {
            u64::try_from(self.known).ok()
        } else {
            None
        }
    }
}

fn update_counter(counter: &mut usize, changed: bool, add: bool) {
    let delta = usize::from(changed);
    if add {
        *counter += delta;
    } else {
        *counter -= delta;
    }
}

fn update_multiset<Key: Ord>(set: &mut BTreeMap<Key, usize>, key: Key, add: bool) {
    if add {
        *set.entry(key).or_default() += 1;
    } else if let std::collections::btree_map::Entry::Occupied(mut entry) = set.entry(key) {
        *entry.get_mut() -= 1;
        if *entry.get() == 0 {
            entry.remove();
        }
    } else {
        unreachable!("removing a contribution requires its prior indexed key");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // A rendered heading cannot distinguish reused contributions from a history rescan.
    // Exercise replacement of the cached indexes directly, including unknown and overlapping facts.
    #[test]
    fn replacing_a_turn_recovers_unknown_totals_and_releases_its_paths() {
        let contribution = |started, finished, tokens, paths: &[&str], line_counts| Contribution {
            totals: AgentTotals {
                agent_token_input_count: tokens,
                ..Default::default()
            },
            started: Some(started),
            finished,
            model: None,
            paths: Arc::new(paths.iter().map(|path| (*path).to_owned()).collect()),
            line_counts,
            has_plan_edits: false,
        };
        let mut index = Index::default();
        index.replace(
            0,
            contribution(10, Some(20), Some(5), &["gallery", "catalog"], Some((3, 1))),
        );
        index.replace(
            1,
            contribution(16, None, None, &["catalog", "schedule"], None),
        );
        assert_eq!(index.line_counts(), None);
        assert_eq!(index.totals().agent_token_input_count, None);
        assert_eq!(index.totals().agent_elapsed_ms, None);
        assert_eq!(index.totals().agent_file_changed_count, Some(3));
        index.replace(
            1,
            contribution(16, Some(40), Some(7), &["catalog"], Some((0, 4))),
        );
        assert_eq!(index.line_counts(), Some((3, 5)));
        assert_eq!(index.totals().agent_token_input_count, Some(12));
        assert_eq!(index.totals().agent_elapsed_ms, Some(30));
        assert_eq!(index.totals().agent_file_changed_count, Some(2));
    }
}
