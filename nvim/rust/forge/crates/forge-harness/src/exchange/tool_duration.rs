use super::interval_coverage::{Interval, IntervalCoverage};

use crate::turn::{ToolCall, ToolInstant, ToolState};

/// Retain occupied tool time on either clock, including overlapping background calls.
///
/// Cloning the index shares immutable subtrees. Replacing one interval copies only its
/// endpoint paths, so a retained projection cannot force the live owner to copy its history.
#[derive(Clone, Debug, Default)]
pub(crate) struct ToolDurationIndex {
    calls: usize,
    active: IntervalCoverage,
    wall: IntervalCoverage,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct ToolInterval {
    active: Interval,
    wall: Interval,
}

impl ToolInterval {
    pub(crate) fn of(call: &ToolCall) -> Option<Self> {
        if call.state() == ToolState::Denied
            || (call.started_active_ms.is_none() && call.started_at_ms.is_none())
        {
            return None;
        }
        let running = call.state() == ToolState::Running;
        Some(Self {
            active: Interval::of(call.started_active_ms, call.completed_active_ms, running),
            wall: Interval::of(call.started_at_ms, call.completed_at_ms, running),
        })
    }

    /// Get the final interval of a tool affected by an accepted turn receipt.
    pub(crate) fn after_finish(finish: &crate::turn::ToolTurnFinish) -> Option<Self> {
        if matches!(
            finish.outcome,
            forge_provider_api::ToolOutcome::Denied { .. }
        ) || (finish.started_active_ms.is_none() && finish.started_at_ms.is_none())
        {
            return None;
        }
        Some(Self {
            active: Interval::of(finish.started_active_ms, finish.completed_active_ms, false),
            wall: Interval::of(finish.started_at_ms, finish.completed_at_ms, false),
        })
    }
}

impl ToolDurationIndex {
    pub(crate) fn replace(&mut self, before: Option<ToolInterval>, after: Option<ToolInterval>) {
        if before == after {
            return;
        }
        if let Some(before) = before {
            self.calls -= 1;
            self.active.adjust(before.active, -1);
            self.wall.adjust(before.wall, -1);
        }
        if let Some(after) = after {
            self.calls += 1;
            self.active.adjust(after.active, 1);
            self.wall.adjust(after.wall, 1);
        }
    }

    pub(crate) fn elapsed(&self, now: ToolInstant) -> Option<u64> {
        if self.calls == 0 {
            return None;
        }
        self.active
            .elapsed(now.active_ms.map(i128::from))
            .or_else(|| self.wall.elapsed(Some(i128::from(now.wall_ms))))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn interval_index_matches_sorted_union_after_updates_and_retained_reads() {
        let as_tool = |interval| ToolInterval {
            active: interval,
            wall: interval,
        };
        let mut intervals = (0..128_i128)
            .map(|position| {
                let start = (position * 53) % 181;
                if position % 7 == 0 {
                    Interval::Running(start)
                } else {
                    Interval::Closed(start, start + position % 17)
                }
            })
            .collect::<Vec<_>>();
        let mut index = ToolDurationIndex::default();
        for interval in &intervals {
            index.replace(None, Some(as_tool(*interval)));
        }
        let retained = index.clone();
        let original = intervals.clone();
        for position in 0..intervals.len() {
            let old = intervals[position];
            let new = match old {
                Interval::Running(start) => Interval::Closed(start, start + 3),
                _ => Interval::Running(i128::try_from(position).unwrap()),
            };
            intervals[position] = new;
            index.replace(Some(as_tool(old)), Some(as_tool(new)));
            for now in [23_i64, 89, 200] {
                assert_eq!(
                    index.elapsed(ToolInstant::wall(now)),
                    sorted_union(&intervals, now)
                );
                assert_eq!(
                    retained.elapsed(ToolInstant::wall(now)),
                    sorted_union(&original, now)
                );
            }
        }
        for interval in intervals {
            index.replace(Some(as_tool(interval)), None);
        }
        assert_eq!(index.elapsed(ToolInstant::wall(200)), None);
    }

    fn sorted_union(intervals: &[Interval], now: i64) -> Option<u64> {
        let mut spans = intervals
            .iter()
            .map(|interval| match *interval {
                Interval::Running(start) => (start, i128::from(now)),
                Interval::Closed(start, end) => (start, end),
                Interval::Missing => unreachable!(),
            })
            .collect::<Vec<_>>();
        spans.sort_unstable();
        let mut previous = i128::MIN;
        let mut covered = 0;
        for (start, end) in spans {
            covered += (end - start.max(previous)).max(0) as u64;
            previous = previous.max(end);
        }
        Some(covered)
    }

    #[test]
    fn interval_index_falls_back_as_a_group_and_preserves_full_clock_range() {
        let mut index = ToolDurationIndex::default();
        let with_active = ToolInterval {
            active: Interval::Closed(1, 4),
            wall: Interval::Closed(i64::MIN.into(), 2),
        };
        let wall_only = ToolInterval {
            active: Interval::Missing,
            wall: Interval::Closed(1, i64::MAX.into()),
        };
        let now = ToolInstant {
            wall_ms: 20,
            active_ms: Some(10),
        };
        index.replace(None, Some(with_active));
        assert_eq!(index.elapsed(now), Some(3));
        index.replace(None, Some(wall_only));
        assert_eq!(index.elapsed(now), Some(u64::MAX));
        index.replace(Some(wall_only), None);
        assert_eq!(index.elapsed(now), Some(3));
    }
}
