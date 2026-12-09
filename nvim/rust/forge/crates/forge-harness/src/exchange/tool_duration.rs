use std::{cmp::Ordering, sync::Arc};

use crate::turn::{ToolCall, ToolInstant, ToolState};

/// Retain occupied tool time on either clock, including overlapping background calls.
///
/// Cloning the index shares immutable subtrees. Replacing one interval copies only its
/// endpoint paths, so a retained projection cannot force the live owner to copy its history.
#[derive(Clone, Debug, Default)]
pub(crate) struct ToolDurationIndex {
    calls: usize,
    active: ClockIntervals,
    wall: ClockIntervals,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct ToolInterval {
    active: Interval,
    wall: Interval,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Interval {
    Missing,
    Running(i128),
    Closed(i128, i128),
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

impl Interval {
    fn of(start: Option<impl Into<i128>>, end: Option<impl Into<i128>>, running: bool) -> Self {
        match (start.map(Into::into), end.map(Into::into)) {
            (Some(start), Some(end)) => Self::Closed(start, end),
            (Some(start), None) if running => Self::Running(start),
            _ => Self::Missing,
        }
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

#[derive(Clone, Debug, Default)]
struct ClockIntervals {
    root: Option<Arc<Endpoint>>,
    missing: usize,
}

impl ClockIntervals {
    fn adjust(&mut self, interval: Interval, change: i64) {
        match interval {
            Interval::Closed(start, end) if start < end => {
                self.root = Endpoint::adjust(self.root.take(), start, change, 0);
                self.root = Endpoint::adjust(self.root.take(), end, -change, 0);
            }
            Interval::Closed(..) => {}
            Interval::Running(start) => {
                self.root = Endpoint::adjust(self.root.take(), start, 0, change);
            }
            Interval::Missing if change > 0 => self.missing += 1,
            Interval::Missing => self.missing -= 1,
        }
    }

    fn elapsed(&self, now: Option<i128>) -> Option<u64> {
        if self.missing != 0 {
            return None;
        }
        let Some(root) = &self.root else {
            return Some(0);
        };
        let closed = root.coverage.covered();
        let Some(start) = root.earliest_running else {
            return Some(closed);
        };
        let end = now?.max(start);
        let overlap = root.covered_before(end) - root.covered_before(start);
        Some(closed.saturating_add(span(start, end) - overlap))
    }
}

/// The covered spans can be combined in order knowing only each subtree's
/// minimum depth and the length of gaps at that depth. A whole tree starts
/// at depth zero, so only gaps at depth zero are uncovered.
#[derive(Clone, Copy, Debug)]
struct Coverage {
    first: i128,
    last: i128,
    delta: i64,
    minimum: Option<(i64, u64)>,
}

impl Coverage {
    fn point(position: i128, delta: i64) -> Self {
        Self {
            first: position,
            last: position,
            delta,
            minimum: None,
        }
    }

    fn then(self, later: Self) -> Self {
        let mut minimum = self.minimum;
        extend_minimum(&mut minimum, self.delta, span(self.last, later.first));
        if let Some((depth, length)) = later.minimum {
            extend_minimum(&mut minimum, self.delta + depth, length);
        }
        Self {
            first: self.first,
            last: later.last,
            delta: self.delta + later.delta,
            minimum,
        }
    }

    fn covered(self) -> u64 {
        let uncovered = match self.minimum {
            Some((0, length)) => length,
            _ => 0,
        };
        span(self.first, self.last) - uncovered
    }
}

fn extend_minimum(minimum: &mut Option<(i64, u64)>, depth: i64, length: u64) {
    match minimum {
        Some((previous, previous_length)) if *previous == depth => *previous_length += length,
        Some((previous, _)) if *previous < depth => {}
        _ => *minimum = Some((depth, length)),
    }
}

fn span(start: i128, end: i128) -> u64 {
    u64::try_from(end - start).expect("a span stays within one tool clock")
}

#[derive(Clone, Debug)]
struct Endpoint {
    position: i128,
    delta: i64,
    running: i64,
    earlier: Option<Arc<Self>>,
    later: Option<Arc<Self>>,
    coverage: Coverage,
    earliest_running: Option<i128>,
    height: u32,
}

impl Endpoint {
    fn adjust(
        at: Option<Arc<Self>>,
        position: i128,
        delta: i64,
        running: i64,
    ) -> Option<Arc<Self>> {
        let Some(mut at) = at else {
            return Some(Arc::new(Self {
                position,
                delta,
                running,
                earlier: None,
                later: None,
                coverage: Coverage::point(position, delta),
                earliest_running: (running != 0).then_some(position),
                height: 1,
            }));
        };
        let node = Arc::make_mut(&mut at);
        match position.cmp(&node.position) {
            Ordering::Less => {
                node.earlier = Self::adjust(node.earlier.take(), position, delta, running);
            }
            Ordering::Greater => {
                node.later = Self::adjust(node.later.take(), position, delta, running);
            }
            Ordering::Equal => {
                node.delta += delta;
                node.running += running;
            }
        }
        // An internal zero endpoint may still separate retained descendants. Its
        // position contributes no depth and can be reused at later tool boundaries.
        if node.delta == 0 && node.running == 0 && node.earlier.is_none() && node.later.is_none() {
            return None;
        }
        Some(Self::balance(at))
    }

    fn covered_before(&self, position: i128) -> u64 {
        let Some(prefix) = self.through(position) else {
            return 0;
        };
        let tail = if prefix.delta > 0 {
            span(prefix.last, position)
        } else {
            0
        };
        prefix.covered() + tail
    }

    fn through(&self, position: i128) -> Option<Coverage> {
        if position < self.position {
            return self.earlier.as_ref()?.through(position);
        }
        let point = self.before().map_or_else(
            || Coverage::point(self.position, self.delta),
            |before| before.then(Coverage::point(self.position, self.delta)),
        );
        Some(
            self.later
                .as_ref()
                .and_then(|later| later.through(position))
                .map_or(point, |later| point.then(later)),
        )
    }

    fn before(&self) -> Option<Coverage> {
        self.earlier.as_ref().map(|earlier| earlier.coverage)
    }

    fn refresh(&mut self) {
        let point = Coverage::point(self.position, self.delta);
        self.coverage = self.before().map_or(point, |before| before.then(point));
        if let Some(later) = &self.later {
            self.coverage = self.coverage.then(later.coverage);
        }
        self.earliest_running = self
            .earlier
            .as_ref()
            .and_then(|node| node.earliest_running)
            .or((self.running != 0).then_some(self.position))
            .or_else(|| self.later.as_ref().and_then(|node| node.earliest_running));
        self.height = 1 + Self::height(&self.earlier).max(Self::height(&self.later));
    }

    fn height(node: &Option<Arc<Self>>) -> u32 {
        node.as_ref().map_or(0, |node| node.height)
    }

    fn skew(&self) -> i64 {
        i64::from(Self::height(&self.earlier)) - i64::from(Self::height(&self.later))
    }

    fn balance(mut at: Arc<Self>) -> Arc<Self> {
        let node = Arc::make_mut(&mut at);
        node.refresh();
        match node.skew() {
            2.. => {
                if node.earlier.as_ref().is_some_and(|child| child.skew() < 0) {
                    node.earlier = node.earlier.take().map(Self::raise_later);
                }
                Self::raise_earlier(at)
            }
            ..=-2 => {
                if node.later.as_ref().is_some_and(|child| child.skew() > 0) {
                    node.later = node.later.take().map(Self::raise_earlier);
                }
                Self::raise_later(at)
            }
            _ => at,
        }
    }

    fn raise_earlier(mut at: Arc<Self>) -> Arc<Self> {
        let node = Arc::make_mut(&mut at);
        let mut earlier = node.earlier.take().expect("earlier endpoint pivot");
        let pivot = Arc::make_mut(&mut earlier);
        node.earlier = pivot.later.take();
        node.refresh();
        pivot.later = Some(at);
        pivot.refresh();
        earlier
    }

    fn raise_later(mut at: Arc<Self>) -> Arc<Self> {
        let node = Arc::make_mut(&mut at);
        let mut later = node.later.take().expect("later endpoint pivot");
        let pivot = Arc::make_mut(&mut later);
        node.later = pivot.earlier.take();
        node.refresh();
        pivot.earlier = Some(at);
        pivot.refresh();
        later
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
        assert!(Arc::ptr_eq(
            index.active.root.as_ref().unwrap(),
            retained.active.root.as_ref().unwrap()
        ));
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
