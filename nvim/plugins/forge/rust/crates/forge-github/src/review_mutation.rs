use std::sync::Arc;

use crate::error::{Context, GithubError, Result, ensure};
use serde::{Deserialize, Serialize};

use crate::queue::{RemoteIntent, RemoteResource, RemoteScope};
use crate::recovery::{
    RecoveryCapture, RecoveryOperation, RecoveryPhase, RecoveryRecord, RecoveryResource,
    RecoveryResourceKind,
};
use crate::remote::{GithubRemote, RemoteError, ReviewReceipt};
use crate::service::GithubService;

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum ReviewMutation {
    /// Apply one captured set of issue or pull request header changes.
    HeaderEdit {
        edit: crate::header::HeaderEdit,
    },
    PullRequestCreate {
        repository_node_id: String,
        title: String,
        body: String,
        base: String,
        head: String,
        head_commit: String,
        draft: bool,
    },
    PullRequestStep {
        node_id: String,
        action: PullRequestAction,
    },
    ConversationCreate {
        body: String,
    },
    ReviewSubmit {
        body: String,
        event: ReviewEvent,
        commit_id: Option<String>,
        #[serde(default)]
        comment: Vec<ReviewSubmissionComment>,
    },
    ConversationEdit {
        comment_id: u64,
        body: String,
    },
    ConversationDelete {
        comment_id: u64,
    },
    ReviewerChange {
        add: ReviewerSelection,
        remove: ReviewerSelection,
    },
    ReviewerAdd {
        reviewer: Vec<String>,
        team: Vec<String>,
    },
    ReviewerRemove {
        reviewer: Vec<String>,
        team: Vec<String>,
    },
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ReviewSubmissionComment {
    pub body: String,
    pub path: String,
    pub line: u32,
    pub side: DiffSide,
    /// Omitted for a single-line comment; GitHub rejects an explicit null.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub start_line: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub start_side: Option<DiffSide>,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ReviewerSelection {
    pub reviewer: Vec<String>,
    pub team: Vec<String>,
}

impl ReviewerSelection {
    fn validate(&self) -> Result<()> {
        ensure!(
            self.reviewer
                .iter()
                .chain(&self.team)
                .all(|name| !name.is_empty()
                    && name
                        .bytes()
                        .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')),
            "invalid reviewer set"
        );
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum PullRequestAction {
    Close,
    Reopen,
    Draft,
    Ready,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "UPPERCASE")]
pub enum DiffSide {
    Left,
    Right,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum ReviewEvent {
    Approve,
    RequestChanges,
    Comment,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ReviewMutationRequest {
    pub parent_node_id: Option<String>,
    pub resource: RecoveryResource,
    pub operation_id: String,
    pub actor_node_id: String,
    pub edit_sequence: Option<u64>,
    pub draft_target: Option<String>,
    pub mutation: ReviewMutation,
}

pub enum ReviewMutationOutcome {
    Confirmed(ReviewReceipt),
    Rejected(RemoteError),
    OutcomeUnknown(RemoteError),
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "resolution", rename_all = "snake_case", deny_unknown_fields)]
pub enum RecoveryResolution {
    Link { remote_id: u64 },
    CloseUnknown,
    NotDispatched,
}

impl ReviewMutationRequest {
    pub fn validate(&self) -> Result<()> {
        self.resource.validate()?;
        ensure!(
            self.parent_node_id
                .as_ref()
                .is_none_or(|identity| !identity.is_empty()
                    && identity.len() <= 256
                    && identity.bytes().all(|byte| byte.is_ascii_graphic())),
            "invalid captured parent identity"
        );
        ensure!(
            self.draft_target
                .as_ref()
                .is_none_or(|identity| !identity.is_empty()
                    && identity.len() <= 512
                    && !identity.contains(['\n', '\r', '\0'])),
            "invalid captured draft identity"
        );
        ensure!(
            self.edit_sequence.is_none() || self.draft_target.is_some(),
            "editable mutation omitted its captured draft identity"
        );
        ensure!(
            (self.resource.kind == RecoveryResourceKind::Repository && self.resource.number == 0)
                || (1..=i32::MAX as u64).contains(&self.resource.number),
            "invalid remote resource number"
        );
        for identity in [&self.operation_id, &self.actor_node_id] {
            ensure!(
                !identity.is_empty()
                    && identity.len() <= 256
                    && identity.bytes().all(|byte| byte.is_ascii_graphic()),
                "invalid captured operation identity"
            );
        }
        if let ReviewMutation::ReviewSubmit {
            commit_id, comment, ..
        } = &self.mutation
        {
            ensure!(
                commit_id.is_some(),
                "review submission requires a captured head"
            );
            for comment in comment {
                ensure!(
                    !comment.body.trim().is_empty() && !comment.body.contains('\0'),
                    "invalid submitted review comment body"
                );
                validate_path(&comment.path)?;
                ensure!(
                    comment.line > 0
                        && comment
                            .start_line
                            .is_none_or(|start| start > 0 && start <= comment.line)
                        && (comment.start_line.is_some() == comment.start_side.is_some()),
                    "invalid submitted review comment coordinate"
                );
            }
        }
        let body = match &self.mutation {
            ReviewMutation::PullRequestCreate { body, .. } => Some(body),
            ReviewMutation::ConversationCreate { body }
            | ReviewMutation::ReviewSubmit { body, .. }
            | ReviewMutation::ConversationEdit { body, .. } => Some(body),
            _ => None,
        };
        ensure!(
            body.is_none_or(|body| !body.contains('\0')),
            "invalid remote body"
        );
        match &self.mutation {
            ReviewMutation::HeaderEdit { edit } => edit.validate()?,
            ReviewMutation::PullRequestCreate {
                repository_node_id,
                title,
                body,
                base,
                head,
                head_commit,
                ..
            } => {
                ensure!(
                    !repository_node_id.is_empty()
                        && repository_node_id.len() <= 256
                        && repository_node_id
                            .bytes()
                            .all(|byte| byte.is_ascii_graphic()),
                    "invalid creation repository identity"
                );
                ensure!(
                    self.edit_sequence.is_some()
                        && self.draft_target.as_deref() == Some("pr:create"),
                    "PR creation requires a durable captured draft"
                );
                crate::pull_request::PullRequestEdit {
                    title: Some(title.clone()),
                    body: Some(body.clone()),
                }
                .validate()?;
                for branch in [base, head] {
                    ensure!(
                        !branch.is_empty() && !branch.chars().any(char::is_control),
                        "invalid captured creation branch"
                    );
                }
                ensure!(
                    base != head,
                    "PR creation base and head branches are identical"
                );
                validate_commit(head_commit)?;
            }
            ReviewMutation::PullRequestStep { node_id, .. } => ensure!(
                !node_id.is_empty() && node_id.len() <= 256,
                "invalid PR node identity"
            ),
            ReviewMutation::ReviewSubmit {
                commit_id: Some(commit_id),
                ..
            } => validate_commit(commit_id)?,
            ReviewMutation::ConversationEdit { comment_id, .. }
            | ReviewMutation::ConversationDelete { comment_id } => {
                ensure!(*comment_id > 0, "invalid comment target")
            }
            ReviewMutation::ReviewerChange { add, remove } => {
                add.validate()?;
                remove.validate()?;
                ensure!(
                    !add.reviewer.is_empty()
                        || !add.team.is_empty()
                        || !remove.reviewer.is_empty()
                        || !remove.team.is_empty(),
                    "reviewer change is empty"
                );
            }
            ReviewMutation::ReviewerAdd { reviewer, team }
            | ReviewMutation::ReviewerRemove { reviewer, team } => ensure!(
                reviewer.iter().chain(team).all(|name| !name.is_empty()
                    && name
                        .bytes()
                        .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')),
                "invalid reviewer set"
            ),
            _ => {}
        }
        let kind = match self.mutation {
            ReviewMutation::ConversationCreate { ref body }
            | ReviewMutation::ConversationEdit { ref body, .. }
                if self.resource.kind == RecoveryResourceKind::Issue =>
            {
                ensure!(self.parent_node_id.is_some(), "missing issue node identity");
                ensure!(!body.trim().is_empty(), "empty issue reply");
                RecoveryResourceKind::Issue
            }
            ReviewMutation::HeaderEdit { ref edit } if edit.node_id.is_none() => {
                RecoveryResourceKind::Issue
            }
            ReviewMutation::PullRequestCreate { .. } => RecoveryResourceKind::Repository,
            _ => RecoveryResourceKind::PullRequest,
        };
        ensure!(
            self.resource.kind == kind,
            "mutation resource kind does not match its endpoint"
        );
        Ok(())
    }

    fn capture(&self) -> RecoveryCapture {
        let operation = match self.mutation {
            ReviewMutation::HeaderEdit { ref edit } => {
                if edit.node_id.is_some() {
                    RecoveryOperation::PullRequestEdit
                } else {
                    RecoveryOperation::IssueEdit
                }
            }
            ReviewMutation::PullRequestCreate { .. } => RecoveryOperation::PullRequestCreate,
            ReviewMutation::PullRequestStep { .. } => RecoveryOperation::PullRequestEdit,
            ReviewMutation::ConversationCreate { .. } => RecoveryOperation::ConversationCreate,
            ReviewMutation::ReviewSubmit { .. } => RecoveryOperation::ReviewSubmit,
            ReviewMutation::ConversationEdit { .. } => RecoveryOperation::CommentEdit,
            ReviewMutation::ConversationDelete { .. } => RecoveryOperation::CommentDelete,
            ReviewMutation::ReviewerChange { .. }
            | ReviewMutation::ReviewerAdd { .. }
            | ReviewMutation::ReviewerRemove { .. } => RecoveryOperation::ReviewerSet,
        };
        RecoveryCapture {
            operation_id: self.operation_id.clone(),
            actor: self.actor_node_id.clone(),
            operation,
            edit_sequence: self.edit_sequence,
            submitted: self.clone(),
        }
    }
}

impl GithubService {
    pub async fn recovery_resolve(
        &self,
        remote: Arc<dyn GithubRemote>,
        resource: RecoveryResource,
        operation_id: String,
        resolution: RecoveryResolution,
    ) -> Result<RecoveryRecord> {
        let store = self.recovery_store()?;
        resource.validate()?;
        let queue = queue_resource(&resource)?;
        let service = self.clone();
        self.run_mutation(
            queue,
            RemoteScope::PullRequest,
            RemoteIntent::Reconcile,
            move |operation| async move {
                let mut lease = service
                    .submit(move || store.resume(&resource, &operation_id))?
                    .await
                    .context("recovery ownership was not collected")??;
                let linked = if let RecoveryResolution::Link { remote_id } = resolution {
                    ensure!(remote_id > 0, "invalid recovery remote identity");
                    let request = lease.record().capture.submitted.clone();
                    Some(remote.read_review_write_result(request, remote_id).await?)
                } else {
                    None
                };
                let record = service
                    .submit(move || {
                        match resolution {
                            RecoveryResolution::Link { .. } => lease
                                .user_linked(linked.context("verified remote result missing")?)?,
                            RecoveryResolution::CloseUnknown => lease.user_closed_unknown()?,
                            RecoveryResolution::NotDispatched => {
                                ensure!(
                                    matches!(lease.record().state, RecoveryPhase::Prepared),
                                    "possible dispatch cannot be resolved as not dispatched"
                                );
                                lease.settle(RecoveryPhase::Rejected {
                                    diagnostic:
                                        "operation was prepared but never reached possible dispatch"
                                            .into(),
                                })?;
                            }
                        }
                        Ok(lease.into_record())
                    })?
                    .await
                    .context("recovery resolution was not collected")??;
                operation.reconcile()?;
                Ok(record)
            },
        )
        .await
    }

    /// Retains immutable intent and resource ownership through durable outcome publication.
    pub async fn review_mutation(
        &self,
        remote: Arc<dyn GithubRemote>,
        request: ReviewMutationRequest,
    ) -> Result<RecoveryRecord> {
        request.validate()?;
        let store = self.recovery_store()?;
        let resource = queue_resource(&request.resource)?;
        let service = self.clone();
        self.run_mutation(
            resource,
            RemoteScope::PullRequest,
            RemoteIntent::Mutation,
            move |mut operation| async move {
                let write_resource = request.resource.clone();
                let capture = request.capture();
                let mut lease = service
                    .submit(move || store.prepare(write_resource, capture))?
                    .await
                    .context("GitHub recovery record write ended without a result")??;
                let preflight = async {
                    let actor = remote
                        .read_actor(request.resource.repository.clone())
                        .await?;
                    ensure!(
                        actor.node_id == request.actor_node_id,
                        "authenticated actor changed after mutation capture"
                    );
                    remote.validate_review_write(request.clone()).await?;
                    let plan = remote.plan_review_write(request.clone()).await?;
                    ensure!(
                        !plan.is_empty() && plan.len() <= 4,
                        "remote write plan exceeds four steps"
                    );
                    Ok::<_, GithubError>(plan)
                }
                .await;
                let plan = match preflight {
                    Ok(plan) => plan,
                    Err(failure) => {
                        let diagnostic = bounded_diagnostic(failure.to_string());
                        let record = service
                            .submit(move || {
                                lease.settle(RecoveryPhase::Rejected { diagnostic })?;
                                Ok(lease.into_record())
                            })?
                            .await
                            .context("preflight rejection was not collected")??;
                        operation.finish_known();
                        return Ok(record);
                    }
                };
                lease = service
                    .submit(move || {
                        lease.dispatch_possible()?;
                        Ok(lease)
                    })?
                    .await
                    .context("GitHub write admission record was not collected")??;
                operation.begin_mutation()?;
                let mut steps = plan.into_iter().enumerate().peekable();
                let phase = loop {
                    let (index, mutation) = steps.next().context("remote write plan is empty")?;
                    let step = ReviewMutationRequest {
                        parent_node_id: request.parent_node_id.clone(),
                        resource: request.resource.clone(),
                        operation_id: request.operation_id.clone(),
                        actor_node_id: request.actor_node_id.clone(),
                        edit_sequence: request.edit_sequence,
                        draft_target: request.draft_target.clone(),
                        mutation,
                    };
                    if index > 0 {
                        let checked = async {
                            let actor = remote.read_actor(step.resource.repository.clone()).await?;
                            ensure!(
                                actor.node_id == step.actor_node_id,
                                "authenticated actor changed between confirmed mutation steps"
                            );
                            remote.validate_review_write(step.clone()).await?;
                            Ok::<_, GithubError>(())
                        }
                        .await;
                        if let Err(failure) = checked {
                            break RecoveryPhase::Rejected {
                                diagnostic: bounded_diagnostic(failure.to_string()),
                            };
                        }
                    }
                    match remote.mutate_review(step).await {
                        ReviewMutationOutcome::Confirmed(result) => {
                            if steps.peek().is_some() {
                                lease = service
                                    .submit(move || {
                                        lease.confirmed_step(result)?;
                                        Ok(lease)
                                    })?
                                    .await
                                    .context("confirmed mutation step was not collected")??;
                                continue;
                            }
                            break RecoveryPhase::Confirmed { result };
                        }
                        ReviewMutationOutcome::Rejected(failure) => {
                            break RecoveryPhase::Rejected {
                                diagnostic: bounded_diagnostic(failure.to_string()),
                            };
                        }
                        ReviewMutationOutcome::OutcomeUnknown(failure) => {
                            break RecoveryPhase::OutcomeUnknown {
                                diagnostic: bounded_diagnostic(failure.to_string()),
                            };
                        }
                    }
                };
                let uncertain = matches!(phase, RecoveryPhase::OutcomeUnknown { .. });
                let record = service
                    .submit(move || {
                        lease.settle(phase)?;
                        Ok(lease.into_record())
                    })?
                    .await
                    .context("remote outcome publication was not collected")??;
                if uncertain {
                    operation.finish_uncertain()?;
                } else {
                    operation.finish_known();
                }
                Ok(record)
            },
        )
        .await
    }
}

fn validate_path(path: &str) -> Result<()> {
    ensure!(
        !path.is_empty()
            && !path.contains(['\n', '\r', '\0'])
            && !path.starts_with('/')
            && !path.split('/').any(|part| part == ".."),
        "invalid review path"
    );
    Ok(())
}

fn validate_commit(commit: &str) -> Result<()> {
    ensure!(
        matches!(commit.len(), 40 | 64) && commit.bytes().all(|byte| byte.is_ascii_hexdigit()),
        "invalid review commit identity"
    );
    Ok(())
}

fn bounded_diagnostic(mut diagnostic: String) -> String {
    let mut end = diagnostic.len().min(32 * 1024);
    while !diagnostic.is_char_boundary(end) {
        end -= 1;
    }
    diagnostic.truncate(end);
    diagnostic
}

fn queue_resource(resource: &RecoveryResource) -> Result<RemoteResource> {
    let repository = resource.repository.clone();
    Ok(match resource.kind {
        RecoveryResourceKind::Repository => RemoteResource::repository(repository),
        _ => RemoteResource::new(repository, resource.number)?,
    })
}
