use serde::{Deserialize, Serialize};

use crate::task::{TaskId, TaskRevision};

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
