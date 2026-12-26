pub(crate) mod line;
pub(crate) mod structural;
pub(crate) mod token;

#[derive(Clone, Copy)]
pub(crate) enum Decision {
    Neutral,
    Weight(i64),
    Reject,
}

pub(crate) trait MatchingRule<Input> {
    fn labels(&self) -> [&'static str; 3];
    fn evaluate(&self, input: &Input) -> Decision;
}

pub(crate) mod metrics;
use metrics::score;
