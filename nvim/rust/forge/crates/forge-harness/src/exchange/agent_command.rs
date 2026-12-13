//! Admit user control through the parent FIFO while child coordinators retain execution.

use std::sync::Arc;

use serde::{Deserialize, Serialize};

use super::command::{Command, CommandFailure};
use super::queue::QueuedCommand;
use super::services::OwnerServices;
use crate::agent::AgentPromptSelection;
use crate::agent::{AgentCoordinator, AgentOperation, AgentRequest, AgentSource, AgentTarget};

/// Control one child without holding the parent slot for the child's answer.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "action", content = "request", rename_all = "snake_case")]
pub(crate) enum AgentCommand {
    /// Admit and start an independent child.
    Start(AgentStartRequest),
    /// Deliver informational input without requiring another child answer.
    SendMessage(AgentMessage),
    /// Admit a new task in the selected child conversation.
    FollowUp(AgentMessage),
    /// Collect the captured child execution or all children present at execution time.
    Interrupt(AgentTargets),
}

impl AgentCommand {
    /// Retain manual model intent on the live command before it enters the FIFO.
    pub(crate) fn with_selection(mut self, selection: Option<AgentPromptSelection>) -> Self {
        match &mut self {
            Self::Start(start) => start.selection = selection,
            Self::FollowUp(message) => message.selection = selection,
            Self::SendMessage(_) | Self::Interrupt(_) => {}
        }
        self
    }

    /// Keep the authored retry key when leading skill resolution expanded its delivery body.
    pub(crate) fn with_authored_text(mut self, authored: Option<String>) -> Self {
        match &mut self {
            Self::Start(start) => start.authored = authored,
            Self::FollowUp(message) | Self::SendMessage(message) => message.authored = authored,
            Self::Interrupt(_) => {}
        }
        self
    }

    /// Match retries against the captured manual selection.
    pub(crate) fn matches_selection(&self, selection: &Option<AgentPromptSelection>) -> bool {
        match self {
            Self::Start(start) => &start.selection == selection,
            Self::FollowUp(message) => &message.selection == selection,
            Self::SendMessage(_) | Self::Interrupt(_) => selection.is_none(),
        }
    }

    /// Compare the child prompt choices that exist only inside this live owner.
    pub(crate) fn matches_live_prompt(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Start(left), Self::Start(right)) => {
                left.selection == right.selection && left.authored == right.authored
            }
            (Self::FollowUp(left), Self::FollowUp(right))
            | (Self::SendMessage(left), Self::SendMessage(right)) => {
                left.selection == right.selection && left.authored == right.authored
            }
            _ => true,
        }
    }
    /// Get whether public admission must reserve a pending child-task slot before FIFO entry.
    pub(crate) fn creates_task(&self) -> bool {
        match self {
            Self::Start(_) | Self::FollowUp(_) => true,
            Self::SendMessage(_) | Self::Interrupt(_) => false,
        }
    }

    /// Capture stable child scope at the caller boundary.
    ///
    /// A user's interrupt also stops its children here. The command then waits in the parent
    /// FIFO behind earlier child commands, each of which waits for the broker to work through the
    /// child observations queued ahead of it, so stopping the child only when the command ran
    /// let it keep working for as long as that queue took. The command still cancels the
    /// children's queued tasks and records each interrupt when it executes.
    pub(crate) fn capture(
        operation: AgentOperation,
        children: &AgentCoordinator,
        observed_task: Option<&str>,
    ) -> Result<Self, AgentFailure> {
        let capture = |target: &str| {
            children
                .capture_target(target)
                .map_err(|_| AgentFailure::StaleTarget)
        };
        match operation {
            AgentOperation::Spawn(request) => Ok(Self::Start(request.try_into()?)),
            AgentOperation::Message { target, message } => {
                if message.trim().is_empty() {
                    return Err(AgentFailure::EmptyMessage);
                }
                Ok(Self::SendMessage(AgentMessage::try_from(
                    StoredAgentMessage {
                        target: capture(&target)?,
                        selector: target,
                        text: message,
                    },
                )?))
            }
            AgentOperation::Followup { target, message } => {
                if message.trim().is_empty() {
                    return Err(AgentFailure::EmptyMessage);
                }
                Ok(Self::FollowUp(AgentMessage::try_from(
                    StoredAgentMessage {
                        target: capture(&target)?,
                        selector: target,
                        text: Arc::new(message),
                    },
                )?))
            }
            AgentOperation::Interrupt { target: selector } => {
                let target = capture(&selector)?;
                if !children.signal_user_interrupt(&target, observed_task) {
                    return Err(AgentFailure::StaleTarget);
                }
                Ok(Self::Interrupt(AgentTargets::One { target, selector }))
            }
            AgentOperation::InterruptAll => {
                children.signal_user_interrupt_all();
                Ok(Self::Interrupt(AgentTargets::All))
            }
            AgentOperation::List { .. }
            | AgentOperation::Activity { .. }
            | AgentOperation::ToolOutput { .. } => Err(AgentFailure::InspectionOnly),
        }
    }

    /// Compare retry intent against the original selector without recapturing mutable child state.
    pub(crate) fn matches_operation(&self, operation: &AgentOperation) -> bool {
        match (self, operation) {
            (Self::Start(start), AgentOperation::Spawn(request)) => {
                !request.fork
                    && start.profile == request.profile
                    && start.authored.as_ref().unwrap_or(&start.text) == &request.text
                    && start.access == request.access
            }
            (Self::SendMessage(saved), AgentOperation::Message { target, message }) => {
                (saved.selector == *target || saved.target.agent_id() == target)
                    && saved.authored.as_deref().unwrap_or(saved.text.as_str()) == message.as_str()
            }
            (Self::FollowUp(saved), AgentOperation::Followup { target, message }) => {
                (saved.selector == *target || saved.target.agent_id() == target)
                    && saved.authored.as_deref().unwrap_or(saved.text.as_str()) == message
            }
            (
                Self::Interrupt(AgentTargets::One {
                    target: saved,
                    selector,
                }),
                AgentOperation::Interrupt { target },
            ) => selector == target || saved.agent_id() == target,
            (Self::Interrupt(AgentTargets::All), AgentOperation::InterruptAll) => true,
            _ => false,
        }
    }

    /// Get the stable command name used by correlated owner logs.
    pub(crate) fn name(&self) -> &'static str {
        match self {
            Self::Start(_) => "agent_start",
            Self::SendMessage(_) => "agent_message",
            Self::FollowUp(_) => "agent_followup",
            Self::Interrupt(_) => "agent_interrupt",
        }
    }
}

/// Preserve explicit child startup input without inheriting the parent transcript.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "crate::agent::SpawnAgentRequest")]
pub(crate) struct AgentStartRequest {
    profile: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    access: Option<crate::agent::SpawnAccess>,
    text: String,
    #[serde(skip)]
    selection: Option<AgentPromptSelection>,
    #[serde(skip)]
    authored: Option<String>,
}

/// Retain informational or follow-up input with its captured child identity.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "StoredAgentMessage")]
pub(crate) struct AgentMessage {
    target: AgentTarget,
    selector: String,
    text: Arc<String>,
    #[serde(skip)]
    selection: Option<AgentPromptSelection>,
    #[serde(skip)]
    authored: Option<String>,
}

impl TryFrom<crate::agent::SpawnAgentRequest> for AgentStartRequest {
    type Error = AgentFailure;
    /// Validate new and recovered startup requests through the same boundary.
    fn try_from(stored: crate::agent::SpawnAgentRequest) -> Result<Self, Self::Error> {
        let crate::agent::SpawnAgentRequest {
            profile,
            access,
            fork,
            text,
        } = stored;
        if fork {
            return Err(AgentFailure::ForkRequiresTool);
        }
        if text.trim().is_empty() {
            return Err(AgentFailure::EmptyMessage);
        }
        if profile
            .as_ref()
            .is_some_and(|profile| profile.trim().is_empty())
        {
            return Err(AgentFailure::InvalidProfile);
        }
        Ok(Self {
            profile,
            access,
            text,
            selection: None,
            authored: None,
        })
    }
}

impl From<AgentStartRequest> for crate::agent::SpawnAgentRequest {
    /// Preserve validated startup intent in durable command records.
    fn from(request: AgentStartRequest) -> Self {
        let AgentStartRequest {
            profile,
            access,
            text,
            selection: _,
            authored: _,
        } = request;
        Self {
            profile,
            access,
            fork: false,
            text,
        }
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct StoredAgentMessage {
    target: AgentTarget,
    selector: String,
    text: Arc<String>,
}

impl TryFrom<StoredAgentMessage> for AgentMessage {
    type Error = AgentFailure;
    /// Reject empty input even when the command came from serialized recovery data.
    fn try_from(stored: StoredAgentMessage) -> Result<Self, Self::Error> {
        let StoredAgentMessage {
            target,
            selector,
            text,
        } = stored;
        if text.trim().is_empty() {
            return Err(AgentFailure::EmptyMessage);
        }
        if selector.trim().is_empty() {
            return Err(AgentFailure::StaleTarget);
        }
        Ok(Self {
            target,
            selector,
            text,
            selection: None,
            authored: None,
        })
    }
}

/// Select child collection scope independently of mutable picker names.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "StoredAgentTargets", into = "StoredAgentTargets")]
pub(crate) enum AgentTargets {
    /// Collect only the child task captured before admission.
    One {
        target: AgentTarget,
        selector: String,
    },
    /// Capture every child when this command starts.
    All,
}

#[derive(Deserialize, Serialize)]
#[serde(
    tag = "scope",
    content = "target",
    rename_all = "snake_case",
    deny_unknown_fields
)]
enum StoredAgentTargets {
    One {
        target: AgentTarget,
        selector: String,
    },
    All,
}

impl TryFrom<StoredAgentTargets> for AgentTargets {
    type Error = AgentFailure;
    /// Validate retained selectors before restoring an interruption command.
    fn try_from(stored: StoredAgentTargets) -> Result<Self, Self::Error> {
        match stored {
            StoredAgentTargets::One { target, selector } => {
                if selector.trim().is_empty() {
                    return Err(AgentFailure::StaleTarget);
                }
                Ok(Self::One { target, selector })
            }
            StoredAgentTargets::All => Ok(Self::All),
        }
    }
}

impl From<AgentTargets> for StoredAgentTargets {
    /// Preserve the original selector and captured child authority for retries.
    fn from(targets: AgentTargets) -> Self {
        match targets {
            AgentTargets::One { target, selector } => Self::One { target, selector },
            AgentTargets::All => Self::All,
        }
    }
}

/// Preserve finite completion evidence instead of a child's eventual answer.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "outcome", content = "result", rename_all = "snake_case")]
pub(crate) enum AgentOutcome {
    /// Child task startup or queued follow-up admission completed.
    Admitted {
        agent: Box<crate::agent::Agent>,
        task: Box<crate::agent::AgentTask>,
    },
    /// Informational input reached its durable child inbox.
    Message {
        agent_id: String,
        message: crate::agent::AgentMessage,
    },
    /// Every selected target has its own collection disposition.
    Interrupted { targets: Vec<AgentInterruption> },
}

/// Keep partial interruption failures alongside successful target collection.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct AgentInterruption {
    target: AgentTarget,
    result: Result<(), AgentFailure>,
}

/// Classify failures at the child-coordinator boundary without interpreting provider text.
#[derive(Clone, Debug, Deserialize, Serialize, thiserror::Error)]
#[serde(tag = "failure", content = "detail", rename_all = "snake_case")]
pub(crate) enum AgentFailure {
    /// The selected child or its task changed before execution.
    #[error("the selected child assignment changed before the command applied")]
    StaleTarget,
    /// Child input must contain nonempty text.
    #[error("child input must not be empty")]
    EmptyMessage,
    /// A supplied profile must identify a configured child profile.
    #[error("child profile must not be empty")]
    InvalidProfile,
    /// A conversation fork is available through the model tool.
    #[error("fork is available only to the agent_spawn tool")]
    ForkRequiresTool,
    /// Read-only child queries do not enter the command queue.
    #[error("child inspection is not a mutating command")]
    InspectionOnly,
    /// The child owner rejected admission or delivery.
    #[error("the child coordinator rejected the operation")]
    Rejected,
    /// Retained child cleanup did not establish collection.
    #[error("child cleanup remains unresolved")]
    CleanupFailed,
    /// Observation timed out while the original child operation remains owned.
    #[error("child operation is still unconfirmed; its original work remains owned")]
    OutcomeUncertain,
    /// A child coordinator response violated its adapter contract.
    #[error("child coordinator returned an invalid completion")]
    InvalidCompletion,
    /// The asynchronous command worker ended without a result.
    #[error("child command worker ended without completion")]
    WorkerLost,
}

impl AgentFailure {
    /// Get the stable public failure code for this child operation.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::StaleTarget => "agent_target_changed",
            Self::EmptyMessage => "agent_empty_message",
            Self::InvalidProfile => "agent_invalid_profile",
            Self::ForkRequiresTool => "agent_fork_requires_tool",
            Self::InspectionOnly => "agent_inspection_only",
            Self::Rejected => "agent_rejected",
            Self::CleanupFailed => "agent_cleanup_failed",
            Self::OutcomeUncertain => "agent_outcome_unconfirmed",
            Self::InvalidCompletion => "agent_invalid_completion",
            Self::WorkerLost => "agent_worker_lost",
        }
    }
}

/// Retain one child-control worker independently of transient command observers.
pub(super) struct AgentCommandRun {
    pub(super) command: QueuedCommand,
    worker: RetainedAgentCommand,
    observation_deadline: Option<tokio::time::Instant>,
}

impl AgentCommandRun {
    /// Start finite child work only after the parent command's active record commits.
    pub(super) fn start(mut command: QueuedCommand, services: &OwnerServices) -> Self {
        let Command::Agent(request) = &command.record.request.command else {
            unreachable!("agent stages only own agent commands")
        };
        let request = request.clone();
        let children = Arc::clone(&services.children);
        let operation_id = command.record.request.id.as_str().to_owned();
        let task_admission = command.task_admission.take();
        let worker = RetainedAgentCommand {
            worker: Some(tokio::spawn(run(
                request,
                children,
                operation_id,
                task_admission,
            ))),
        };
        Self {
            command,
            worker,
            observation_deadline: Some(
                tokio::time::Instant::now() + std::time::Duration::from_secs(35),
            ),
        }
    }

    /// Observe a deadline once without abandoning work or releasing the FIFO slot.
    pub(super) async fn next(&mut self) -> AgentCommandEvent {
        if let Some(deadline) = self.observation_deadline {
            tokio::select! {
                result = self.worker.collect() => return AgentCommandEvent::Completed(result.map_err(CommandFailure::from)),
                _ = tokio::time::sleep_until(deadline) => {
                    self.observation_deadline = None;
                    return AgentCommandEvent::ObservationDeadline;
                }
            }
        }
        AgentCommandEvent::Completed(self.worker.collect().await.map_err(CommandFailure::from))
    }
}

/// Distinguish an observation deadline from the original operation's actual completion.
pub(super) enum AgentCommandEvent {
    /// The child coordinator established the finite operation's result.
    Completed(Result<AgentOutcome, CommandFailure>),
    /// Keep the command active and inspectable until its retained worker completes.
    ObservationDeadline,
}

/// Preserve the sole completion observer during owner shutdown or storage failure.
pub(super) struct RetainedAgentCommand {
    worker: Option<tokio::task::JoinHandle<Result<AgentOutcome, AgentFailure>>>,
}

impl RetainedAgentCommand {
    /// Collect the original operation once; cancellation of this wait retains the handle.
    pub(super) async fn collect(&mut self) -> Result<AgentOutcome, AgentFailure> {
        let Some(worker) = &mut self.worker else {
            return std::future::pending().await;
        };
        let result = worker.await.map_err(|_| AgentFailure::WorkerLost);
        self.worker = None;
        result?
    }
}

/// Translate the typed command to the existing child-owner input path.
async fn run(
    command: AgentCommand,
    children: Arc<AgentCoordinator>,
    operation_id: String,
    task_admission: Option<tokio::sync::OwnedSemaphorePermit>,
) -> Result<AgentOutcome, AgentFailure> {
    match command {
        AgentCommand::Interrupt(targets) => {
            let targets = match targets {
                AgentTargets::One {
                    target,
                    selector: _,
                } => vec![target],
                AgentTargets::All => children
                    .snapshot(None)
                    .iter()
                    .map(|(agent, _)| {
                        children
                            .capture_target(&agent.id)
                            .map_err(|_| AgentFailure::StaleTarget)
                    })
                    .collect::<Result<Vec<_>, _>>()?,
            };
            let mut outcomes = Vec::with_capacity(targets.len());
            for (index, target) in targets.into_iter().enumerate() {
                let result = interrupt(&children, &target, format!("{operation_id}:{index}")).await;
                outcomes.push(AgentInterruption { target, result });
            }
            Ok(AgentOutcome::Interrupted { targets: outcomes })
        }
        AgentCommand::Start(start) => {
            let selection = start.selection.clone();
            let value = request(
                &children,
                &operation_id,
                AgentOperation::Spawn(start.into()),
                None,
                selection,
                task_admission,
            )
            .await?;
            decode_admission(value)
        }
        AgentCommand::FollowUp(message) => {
            let value = request(
                &children,
                &operation_id,
                AgentOperation::Followup {
                    target: message.target.agent_id().into(),
                    message: Arc::unwrap_or_clone(message.text),
                },
                Some(message.target),
                message.selection,
                task_admission,
            )
            .await?;
            decode_admission(value)
        }
        AgentCommand::SendMessage(message) => {
            let agent_id = message.target.agent_id().to_owned();
            let value = request(
                &children,
                &operation_id,
                AgentOperation::Message {
                    target: agent_id.clone(),
                    message: message.text,
                },
                Some(message.target),
                None,
                task_admission,
            )
            .await?;
            let message =
                serde_json::from_value(value).map_err(|_| AgentFailure::InvalidCompletion)?;
            Ok(AgentOutcome::Message { agent_id, message })
        }
    }
}

/// Revalidate captured targets before handing work to the child coordinator.
async fn request(
    children: &AgentCoordinator,
    operation_id: &str,
    operation: AgentOperation,
    target: Option<AgentTarget>,
    selection: Option<AgentPromptSelection>,
    task_admission: Option<tokio::sync::OwnedSemaphorePermit>,
) -> Result<serde_json::Value, AgentFailure> {
    if let Some(target) = &target {
        children
            .validate_target(target)
            .map_err(|_| AgentFailure::StaleTarget)?;
    }
    children
        .sender()
        .request_captured(
            AgentRequest {
                selection,
                operation_id: operation_id.into(),
                source: AgentSource::User,
                operation,
            },
            target,
            task_admission,
        )
        .await
        .map_err(|_| AgentFailure::Rejected)
}

/// Decode one finite child admission at the child-owner adapter boundary.
fn decode_admission(value: serde_json::Value) -> Result<AgentOutcome, AgentFailure> {
    #[derive(Deserialize)]
    struct Admission {
        agent: crate::agent::Agent,
        task: crate::agent::AgentTask,
    }
    let admission: Admission =
        serde_json::from_value(value).map_err(|_| AgentFailure::InvalidCompletion)?;
    Ok(AgentOutcome::Admitted {
        agent: Box::new(admission.agent),
        task: Box::new(admission.task),
    })
}

/// Acknowledge once the owner commits the interrupt for this exact child.
async fn interrupt(
    children: &AgentCoordinator,
    target: &AgentTarget,
    operation_id: String,
) -> Result<(), AgentFailure> {
    request(
        children,
        &operation_id,
        AgentOperation::Interrupt {
            target: target.agent_id().into(),
        },
        Some(target.clone()),
        None,
        None,
    )
    .await
    .map(|_| ())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn command_requests_keep_the_exact_validated_journal_shape() -> anyhow::Result<()> {
        let start = r#"{"profile":null,"text":"inspect"}"#;
        assert_eq!(
            serde_json::to_string(&serde_json::from_str::<AgentStartRequest>(start)?)?,
            start
        );
        let read = r#"{"profile":"review","access":"read","text":"inspect"}"#;
        assert_eq!(
            serde_json::to_string(&serde_json::from_str::<AgentStartRequest>(read)?)?,
            read
        );
        assert!(
            serde_json::from_str::<AgentStartRequest>(r#"{"profile":null,"text":" "}"#).is_err()
        );

        let message = r#"{"target":{"agent_id":"child","task_id":"task"},"selector":"/root/child","text":"retain this"}"#;
        assert_eq!(
            serde_json::to_string(&serde_json::from_str::<AgentMessage>(message)?)?,
            message
        );
        assert!(serde_json::from_str::<AgentMessage>(
            r#"{"target":{"agent_id":"child","task_id":"task"},"selector":"","text":"retain this"}"#,
        ).is_err());
        Ok(())
    }
}
