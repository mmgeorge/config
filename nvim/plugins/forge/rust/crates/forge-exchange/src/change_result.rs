/// Borrows a saved comparison with both checkpoint identities present.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct CheckpointComparison<'exchange> {
    pub(super) text: &'exchange str,
    pub session_id: &'exchange str,
    pub before: &'exchange str,
    pub after: &'exchange str,
}

impl<'exchange> CheckpointComparison<'exchange> {
    pub fn text(self) -> &'exchange str {
        self.text
    }
}

/// Classifies committed workspace evidence without reading the current workspace.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ExchangeChangeResult<'exchange> {
    /// The exchange ended before its initial workspace checkpoint was captured.
    NotStarted,
    /// A child's edits belong to the checkpoints of the exchange that delegated to it, so the
    /// child's own exchange records none. This holds for provider-native children and for
    /// managed children, which share the root's workspace and checkpoint settlement.
    Delegated,
    Pending {
        previous: Option<CheckpointComparison<'exchange>>,
    },
    Captured(CheckpointComparison<'exchange>),
    Unavailable {
        previous: Option<CheckpointComparison<'exchange>>,
        reason: &'exchange str,
    },
}
