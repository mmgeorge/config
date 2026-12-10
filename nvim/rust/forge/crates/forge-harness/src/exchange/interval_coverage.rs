use std::{cmp::Ordering, sync::Arc};

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cloned_coverage_shares_the_tree_until_update() {
        let mut index = IntervalCoverage::default();
        index.insert(0, 4);
        let retained = index.clone();
        assert!(Arc::ptr_eq(
            index.root.as_ref().unwrap(),
            retained.root.as_ref().unwrap()
        ));
        index.insert(2, 8);
        assert_eq!(index.covered(), 8);
        assert_eq!(retained.covered(), 4);
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Interval {
    Missing,
    Running(i128),
    Closed(i128, i128),
}

impl Interval {
    pub(super) fn of(
        start: Option<impl Into<i128>>,
        end: Option<impl Into<i128>>,
        running: bool,
    ) -> Self {
        match (start.map(Into::into), end.map(Into::into)) {
            (Some(start), Some(end)) => Self::Closed(start, end),
            (Some(start), None) if running => Self::Running(start),
            _ => Self::Missing,
        }
    }
}

/// Track the length of the union of intervals on one time axis.
#[derive(Clone, Debug, Default)]
pub(crate) struct IntervalCoverage {
    root: Option<Arc<Endpoint>>,
    missing: usize,
}

impl IntervalCoverage {
    /// Add a closed span to the union.
    pub(crate) fn insert(&mut self, start: i128, end: i128) {
        self.adjust(Interval::Closed(start, end), 1);
    }

    /// Get the combined duration of all closed spans.
    pub(crate) fn covered(&self) -> u64 {
        self.root.as_ref().map_or(0, |root| root.coverage.covered())
    }

    pub(super) fn adjust(&mut self, interval: Interval, change: i64) {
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

    pub(super) fn elapsed(&self, now: Option<i128>) -> Option<u64> {
        if self.missing != 0 {
            return None;
        }
        let Some(root) = &self.root else {
            return Some(0);
        };
        let closed = self.covered();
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
