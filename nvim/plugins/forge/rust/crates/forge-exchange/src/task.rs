//! Record task identities and outcomes without retaining the active task controller.
use serde::{Deserialize, Serialize};

/// Identifies the workflow independently of its permission boundary.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum TaskKind {
    /// Creates a reviewable design.
    Plan,
    /// Implements an accepted design through its verification gates.
    Implement,
    /// Continues toward an explicit objective.
    Goal,
}

/// Describe the workflow's current phase without exposing mutation authority.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TaskPhase {
    Draft,
    Review,
    Implement,
    Work,
}

/// Identifies one admitted task contract, independently of exchange and provider identities.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(transparent)]
pub struct TaskRevision(String);

/// Identifies one task across phase transitions, workflow changes, and resumes.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(transparent)]
pub struct TaskId(String);

impl TaskId {
    /// Create a distinct identity for a newly installed task.
    pub fn fresh() -> Self {
        Self(uuid::Uuid::new_v4().to_string())
    }

    /// Get the stable serialized task identity.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TaskRevision {
    pub fn fresh() -> Self {
        Self(uuid::Uuid::new_v4().to_string())
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }
}

/// Identifies a task-generated provider input across delivery retries.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "String", into = "String")]
pub struct TaskInputId(String);

impl TaskInputId {
    /// Create a distinct identity for one task-generated input.
    pub fn fresh() -> Self {
        Self(uuid::Uuid::new_v4().to_string())
    }
    /// Get the opaque input identity for persistence and correlation.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for TaskInputId {
    type Error = TaskInputIdentityError;
    /// Reject missing authority while loading task/input journals or caller targets.
    fn try_from(value: String) -> std::result::Result<Self, Self::Error> {
        if value.trim().is_empty() {
            return Err(TaskInputIdentityError);
        }
        Ok(Self(value))
    }
}

impl From<TaskInputId> for String {
    /// Persist an already-validated input identity without changing its spelling.
    fn from(value: TaskInputId) -> Self {
        value.0
    }
}

/// Reject an empty task-generated input identity without retaining arbitrary supplied text.
#[derive(Debug, thiserror::Error)]
#[error("task input identity must be nonempty")]
pub struct TaskInputIdentityError;

/// Orders completed root turns without retaining prior exchanges in task state.
#[derive(Clone, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
pub struct TaskTurnId {
    pub exchange_ordinal: u64,
    pub turn_ordinal: usize,
}

/// Retains a terminal task result without retaining a task owner in the transcript.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct TaskOutcome {
    pub id: TaskId,
    pub kind: TaskKind,
    pub title: String,
    pub state: TaskOutcomeState,
    pub summary: String,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum TaskOutcomeState {
    Complete,
    Cancelled,
}

/// Own the semantic input that begins an exchange independently of its provider turns.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum ExchangeOpening {
    User {
        content: crate::input::UserInputContent,
    },
    /// Observe provider-native child work without claiming a Harness task or user submission.
    NativeAgent,
    TaskStarted {
        start: TaskStart,
    },
    TaskContinuation {
        reason: String,
    },
}

impl Default for ExchangeOpening {
    fn default() -> Self {
        Self::user_text(String::new())
    }
}

impl ExchangeOpening {
    pub fn user_text(text: String) -> Self {
        Self::User {
            content: crate::input::UserInputContent::UserText { text },
        }
    }

    pub fn task_continuation(reason: impl Into<String>) -> Self {
        Self::TaskContinuation {
            reason: reason.into(),
        }
    }
}

/// Record the task an exchange starts, independently of the text that announces it.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct TaskStart {
    pub kind: TaskKind,
    pub title: String,
}

impl TaskStart {
    /// Name the task start in the form every provider receives ahead of the task's input.
    pub fn heading(&self) -> String {
        let label = match self.kind {
            TaskKind::Goal => "Goal",
            TaskKind::Plan => "Plan",
            TaskKind::Implement => "Execution",
        };
        format!("{label} started: {}", self.title)
    }

    /// Announce the task start as a notice on the task's first input.
    ///
    /// Providers receive no task record, so every adapter delivers the same announcement inside
    /// the turn's `<instructions>`. An untitled task adds nothing.
    pub fn announce(start: Option<&Self>, input: &mut forge_provider_api::forge::TurnInput) {
        let Some(start) = start.filter(|start| !start.title.is_empty()) else {
            return;
        };
        let label = match start.kind {
            TaskKind::Goal => "Goal",
            TaskKind::Plan => "Plan",
            TaskKind::Implement => "Execution",
        };
        input.push_notice(forge_provider_api::forge::Notice::TaskStarted {
            label: label.into(),
            title: start.title.clone(),
        });
    }
}
impl TaskOutcome {
    /// Use the same result heading and summary in the timeline and the saved task notice.
    pub fn summary_text(&self) -> String {
        let label = match self.kind {
            TaskKind::Goal => "Goal",
            TaskKind::Plan => "Plan",
            TaskKind::Implement => "Execution",
        };
        let state = match self.state {
            TaskOutcomeState::Complete => "completed",
            TaskOutcomeState::Cancelled => "cleared",
        };
        let summary = if self.summary.is_empty() {
            String::new()
        } else {
            format!("\n{}", self.summary)
        };
        format!("{label} {state}: {}{summary}", self.title)
    }
}
