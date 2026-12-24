use serde::{Deserialize, Serialize};

use crate::{
    ExchangeState,
    task::{TaskId, TaskRevision, TaskTurnId},
};
use forge_provider_api::ExchangeId;

/// Capture source identity and terminal-turn revision without exposing mutable latest selection.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ExchangeContinuationSelection {
    pub id: ExchangeId,
    pub task: Option<SelectedTask>,
    pub completed_turn: TaskTurnId,
    pub state: ExchangeState,
}

/// Select one task revision from a committed snapshot rather than whichever task is newest later.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "RawSelectedTask", into = "RawSelectedTask")]
pub struct SelectedTask {
    pub id: TaskId,
    pub revision: TaskRevision,
}

impl TryFrom<RawSelectedTask> for SelectedTask {
    type Error = super::EmptyIdentityError;
    /// Reject empty persisted or caller-supplied identities before constructing a task target.
    fn try_from(raw: RawSelectedTask) -> Result<Self, Self::Error> {
        let RawSelectedTask { id, revision } = raw;
        if id.as_str().trim().is_empty() || revision.as_str().trim().is_empty() {
            return Err(super::EmptyIdentityError);
        }
        Ok(Self { id, revision })
    }
}

impl From<SelectedTask> for RawSelectedTask {
    /// Preserve the selected task's wire spelling without exposing mutation access.
    fn from(selection: SelectedTask) -> Self {
        let SelectedTask { id, revision } = selection;
        Self { id, revision }
    }
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct RawSelectedTask {
    id: TaskId,
    revision: TaskRevision,
}
