use serde::{Deserialize, Serialize};

use crate::{
    ExchangeState,
    task::{TaskId, TaskRevision, TaskTurnId},
};
use forge_provider_api::ExchangeId;

/// Keep the exchange and task revisions selected in the question view.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ExchangeSelection {
    pub id: ExchangeId,
    pub task: Option<TaskSelection>,
    pub completed_turn: TaskTurnId,
    pub state: ExchangeState,
}

/// Identify one task revision across commands and saved inputs.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "StoredTaskSelection")]
pub struct TaskSelection {
    pub id: TaskId,
    pub revision: TaskRevision,
}

impl TryFrom<StoredTaskSelection> for TaskSelection {
    type Error = super::EmptyIdentityError;
    /// Reject empty persisted or caller-supplied identities before constructing a task target.
    fn try_from(raw: StoredTaskSelection) -> Result<Self, Self::Error> {
        let StoredTaskSelection { id, revision } = raw;
        if id.as_str().trim().is_empty() || revision.as_str().trim().is_empty() {
            return Err(super::EmptyIdentityError);
        }
        Ok(Self { id, revision })
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct StoredTaskSelection {
    id: TaskId,
    revision: TaskRevision,
}
