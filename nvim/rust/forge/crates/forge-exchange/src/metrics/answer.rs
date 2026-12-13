use super::ledger::{MeasurementTotal, ReportPosition};
use std::cmp::Ordering;

/// Summarize the answer after the last turn with unknown output.
#[derive(Clone, Copy, Debug, Default)]
pub(super) struct AnswerTotal {
    pub unknown_boundary: bool,
    pub output: MeasurementTotal,
    pub duration: MeasurementTotal,
}

impl AnswerTotal {
    pub fn turn(output: Option<u64>, duration: Option<u64>) -> Self {
        match output {
            Some(output) => Self {
                output: MeasurementTotal::one(Some(output)),
                duration: MeasurementTotal::one(duration),
                unknown_boundary: false,
            },
            None => Self {
                unknown_boundary: true,
                ..Self::default()
            },
        }
    }

    fn then(self, later: Self) -> Self {
        if later.unknown_boundary {
            return later;
        }
        Self {
            unknown_boundary: self.unknown_boundary,
            output: self.output.plus(later.output),
            duration: self.duration.plus(later.duration),
        }
    }
}

/// Maintain ordered turn summaries with their subtree suffix totals.
#[derive(Clone, Debug, Default)]
pub(super) struct AnswerIndex {
    root: Option<Box<TurnNode>>,
}

impl AnswerIndex {
    pub fn insert(&mut self, position: ReportPosition, total: AnswerTotal) {
        self.root = Some(TurnNode::insert(self.root.take(), position, total));
    }

    pub fn remove(&mut self, position: ReportPosition) {
        self.root = TurnNode::remove(self.root.take(), position);
    }

    pub fn total(&self) -> AnswerTotal {
        TurnNode::total(&self.root)
    }

    /// Get the suffix totals after replacing only the addressed report positions.
    pub fn amended_total(&self, edits: &[(ReportPosition, Option<AnswerTotal>)]) -> AnswerTotal {
        TurnNode::amended_total(self.root.as_deref(), edits)
    }
}

#[derive(Clone, Debug)]
struct TurnNode {
    position: ReportPosition,
    turn: AnswerTotal,
    aggregate: AnswerTotal,
    height: u32,
    earlier: Option<Box<Self>>,
    later: Option<Box<Self>>,
}

impl TurnNode {
    fn amended_total(
        node: Option<&Self>,
        edits: &[(ReportPosition, Option<AnswerTotal>)],
    ) -> AnswerTotal {
        let Some(node) = node else {
            return edits
                .iter()
                .filter_map(|(_, total)| *total)
                .fold(AnswerTotal::default(), AnswerTotal::then);
        };
        if edits.is_empty() {
            return node.aggregate;
        }
        let middle = edits.partition_point(|(position, _)| *position < node.position);
        let replacement = edits
            .get(middle)
            .filter(|(position, _)| *position == node.position);
        let current = replacement.map_or(Some(node.turn), |(_, total)| *total);
        let later = middle + usize::from(replacement.is_some());
        Self::amended_total(node.earlier.as_deref(), &edits[..middle])
            .then(current.unwrap_or_default())
            .then(Self::amended_total(node.later.as_deref(), &edits[later..]))
    }

    fn total(node: &Option<Box<Self>>) -> AnswerTotal {
        node.as_ref()
            .map_or_else(AnswerTotal::default, |node| node.aggregate)
    }

    fn height(node: &Option<Box<Self>>) -> u32 {
        node.as_ref().map_or(0, |node| node.height)
    }

    fn insert(node: Option<Box<Self>>, position: ReportPosition, total: AnswerTotal) -> Box<Self> {
        let Some(mut node) = node else {
            return Box::new(Self {
                position,
                turn: total,
                aggregate: total,
                height: 1,
                earlier: None,
                later: None,
            });
        };
        match position.cmp(&node.position) {
            Ordering::Less => {
                node.earlier = Some(Self::insert(node.earlier.take(), position, total))
            }
            Ordering::Greater => {
                node.later = Some(Self::insert(node.later.take(), position, total))
            }
            Ordering::Equal => node.turn = total,
        }
        node.balance()
    }

    fn remove(node: Option<Box<Self>>, position: ReportPosition) -> Option<Box<Self>> {
        let mut node = node?;
        match position.cmp(&node.position) {
            Ordering::Less => node.earlier = Self::remove(node.earlier.take(), position),
            Ordering::Greater => node.later = Self::remove(node.later.take(), position),
            Ordering::Equal => {
                let Some(later) = node.later.take() else {
                    return node.earlier;
                };
                let Some(earlier) = node.earlier.take() else {
                    return Some(later);
                };
                let (mut successor, remainder) = later.take_first();
                successor.earlier = Some(earlier);
                successor.later = remainder;
                node = successor;
            }
        }
        Some(node.balance())
    }

    fn take_first(mut self: Box<Self>) -> (Box<Self>, Option<Box<Self>>) {
        let Some(earlier) = self.earlier.take() else {
            let remainder = self.later.take();
            return (self, remainder);
        };
        let (first, remainder) = earlier.take_first();
        self.earlier = remainder;
        (first, Some(self.balance()))
    }

    fn balance(mut self: Box<Self>) -> Box<Self> {
        self.refresh();
        match self.skew() {
            2.. => {
                if self
                    .earlier
                    .as_ref()
                    .expect("higher earlier subtree")
                    .skew()
                    < 0
                {
                    self.earlier = self.earlier.take().map(Self::rotate_later_up);
                }
                self.rotate_earlier_up()
            }
            ..=-2 => {
                if self.later.as_ref().expect("higher later subtree").skew() > 0 {
                    self.later = self.later.take().map(Self::rotate_earlier_up);
                }
                self.rotate_later_up()
            }
            _ => self,
        }
    }

    fn skew(&self) -> i64 {
        i64::from(Self::height(&self.earlier)) - i64::from(Self::height(&self.later))
    }

    fn rotate_earlier_up(mut self: Box<Self>) -> Box<Self> {
        let mut root = self.earlier.take().expect("earlier rotation pivot");
        self.earlier = root.later.take();
        self.refresh();
        root.later = Some(self);
        root.refresh();
        root
    }

    fn rotate_later_up(mut self: Box<Self>) -> Box<Self> {
        let mut root = self.later.take().expect("later rotation pivot");
        self.later = root.earlier.take();
        self.refresh();
        root.earlier = Some(self);
        root.refresh();
        root
    }

    fn refresh(&mut self) {
        self.height = 1 + Self::height(&self.earlier).max(Self::height(&self.later));
        self.aggregate = Self::total(&self.earlier)
            .then(self.turn)
            .then(Self::total(&self.later));
    }
}
