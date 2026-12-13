pub use forge_protocol::timeout::*;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
/// Publishes the current input owner independently of execution admission.
pub(crate) struct InputSchedule {
    /// Changes whenever input ownership, timing, or continuation eligibility changes.
    pub revision: u64,
    /// Identifies the owning plan or exchange and its question set.
    pub identity: Option<String>,
    /// Invalidates pending expiry work when answers or question content change.
    pub question_revision: Option<u32>,
    /// Retains one monotonic timer for the current durable deadline.
    pub deadline: Option<InputDeadline>,
    /// Allows approval feedback to continue only outside question and acceptance waits.
    pub approval_allowed: bool,
}

impl InputSchedule {
    /// Adopt durable input state without extending an unchanged live deadline.
    pub fn update(&mut self, mut next: Self, now_ms: i64) -> bool {
        next.revision = self.revision;
        if *self == next {
            return false;
        }
        if self.identity == next.identity && self.deadline == next.deadline {
            next.deadline = self.deadline.clone();
        } else if let Some(deadline) = &mut next.deadline {
            deadline.restore(now_ms);
        }
        next.revision += 1;
        *self = next;
        true
    }
}
