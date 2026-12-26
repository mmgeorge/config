use super::TaskPermit;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum GoalTermination {
    Complete,
    Blocked,
}

/// Ask Harness to finish or block the goal when its exchange closes.
#[derive(Clone, Debug)]
pub(crate) struct GoalRequest {
    pub(crate) permit: TaskPermit,
    pub(crate) termination: GoalTermination,
    pub(crate) message: String,
}
