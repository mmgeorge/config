//! Resolve header identities and verify field deltas under the existing write queue.
use serde::{Deserialize, Serialize, de::DeserializeOwned};

use super::detail::Connection;
use super::review_mutation::{encode_component, invalid, lifecycle_actions};
use super::{
    ApiRequest, GithubClient, GraphQuery, GraphResponse, MutationVariables, remote_result,
    request_not_sent,
};
use crate::header::{Field, HeaderEdit, HeaderValues, labels_text, parse_assignees, parse_labels};
use crate::model::GithubRepositoryId;
use crate::pull_request::{DesiredPullRequestState, PullRequestLifecycle};
use crate::remote::{RemoteError, ReviewReceipt};
use crate::review_mutation::{
    PullRequestAction, ReviewMutation, ReviewMutationOutcome, ReviewMutationRequest,
};

const ISSUE_EDIT: &str = "mutation($input:UpdateIssueInput!){edit:updateIssue(input:$input){clientMutationId document:issue{id number}}}";
const PR_EDIT: &str = "mutation($input:UpdatePullRequestInput!){edit:updatePullRequest(input:$input){clientMutationId document:pullRequest{id number}}}";

#[derive(Serialize)]
struct Variables<'a> {
    owner: &'a str,
    name: &'a str,
    number: u64,
}

#[derive(Deserialize)]
struct QueryData {
    repository: Repository,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Repository {
    name_with_owner: String,
    viewer_permission: Option<RepositoryPermission>,
    document: Header,
}

#[derive(Deserialize)]
#[serde(rename_all = "UPPERCASE")]
enum RepositoryPermission {
    Admin,
    Maintain,
    Write,
    Triage,
    #[serde(other)]
    Other,
}

/// Retain selected node IDs for set updates, including unrelated concurrent additions.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Header {
    id: String,
    number: u64,
    title: String,
    body: String,
    state: PullRequestLifecycle,
    is_draft: Option<bool>,
    base_ref_name: Option<String>,
    labels: Connection<Member>,
    assignees: Connection<Member>,
    milestone: Option<Milestone>,
    viewer_can_assign: Option<bool>,
    viewer_can_label: bool,
    viewer_can_update: bool,
    viewer_can_close: bool,
    viewer_can_reopen: bool,
    viewer_can_set_milestone: Option<bool>,
}

impl Header {
    /// Format existing membership in the same syntax accepted by the editor.
    pub(super) fn values(&self) -> HeaderValues {
        let status = match self.state {
            PullRequestLifecycle::Closed => "Closed",
            PullRequestLifecycle::Merged => "Merged",
            PullRequestLifecycle::Open if self.is_draft == Some(true) => "Draft",
            PullRequestLifecycle::Open => "Open",
        };
        HeaderValues {
            title: self.title.clone(),
            body: self.body.clone(),
            base: self.base_ref_name.clone().unwrap_or_default(),
            milestone: self
                .milestone
                .as_ref()
                .map(|item| item.title.clone())
                .unwrap_or_default(),
            status: status.to_owned(),
            labels: labels_text(
                &self
                    .labels
                    .nodes
                    .iter()
                    .map(|item| item.name.clone())
                    .collect::<Vec<_>>(),
            ),
            assignees: self
                .assignees
                .nodes
                .iter()
                .map(|item| format!("@{}", item.name))
                .collect::<Vec<_>>()
                .join(", "),
        }
    }

    fn authorize(&self, field: Field, text: &str) -> Result<(), RemoteError> {
        let allowed = match field {
            Field::Title | Field::Body => self.viewer_can_update,
            Field::Assignees => self.viewer_can_assign == Some(true),
            Field::Labels => self.viewer_can_label,
            Field::Milestone => self
                .viewer_can_set_milestone
                .unwrap_or(self.viewer_can_label),
            Field::Base => self.viewer_can_update && self.state != PullRequestLifecycle::Merged,
            Field::Status if self.state == PullRequestLifecycle::Merged => false,
            Field::Status if text.eq_ignore_ascii_case("closed") => self.viewer_can_close,
            Field::Status if self.state == PullRequestLifecycle::Closed => self.viewer_can_reopen,
            Field::Status => self.viewer_can_update,
        };
        if !allowed {
            return Err(invalid(format!("GitHub does not allow changing {field:?}")));
        }
        Ok(())
    }
}

/// Preserve absence independently of a null milestone, which explicitly clears it.
#[derive(Serialize, Default)]
#[serde(rename_all = "camelCase")]
struct Input {
    #[serde(skip_serializing_if = "Option::is_none")]
    id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pull_request_id: Option<String>,
    client_mutation_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    body: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    label_ids: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    assignee_ids: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    milestone_id: Option<Option<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    state: Option<DesiredPullRequestState>,
    #[serde(skip_serializing_if = "Option::is_none")]
    base_ref_name: Option<String>,
}

#[derive(Deserialize)]
struct Member {
    id: String,
    name: String,
}

#[derive(Deserialize)]
struct Milestone {
    title: String,
}

#[derive(Deserialize)]
struct RemoteMilestone {
    title: String,
    node_id: String,
}

#[derive(Deserialize)]
struct Label {
    name: String,
    node_id: String,
}

#[derive(Deserialize)]
struct User {
    login: String,
    node_id: String,
}

#[derive(Deserialize)]
struct Branch {
    name: String,
}

#[derive(Deserialize)]
struct MutationData {
    edit: Confirmation,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Confirmation {
    document: Identity,
    client_mutation_id: String,
}

#[derive(Deserialize)]
struct Identity {
    id: String,
    number: u64,
}

/// Keep the validated status steps separate from a single metadata update.
pub(super) struct Prepared {
    current: HeaderValues,
    pending: HeaderEdit,
    transition: Vec<PullRequestAction>,
    input: Input,
}

impl GithubClient {
    /// Fetch a complete issue or PR by its repository and number, checking its captured identity.
    pub(super) async fn read_header_at(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
        node_id: Option<&str>,
    ) -> Result<Header, RemoteError> {
        if number == 0 || number > i32::MAX as u64 {
            return Err(invalid("invalid GitHub header number"));
        }
        let (object, field, extra) = if node_id.is_some() {
            ("PullRequest", "pullRequest", "isDraft baseRefName")
        } else {
            ("Issue", "issue", "viewerCanAssign viewerCanSetMilestone")
        };
        let query = format!("query($owner:String!,$name:String!,$number:Int!){{
            repository(owner:$owner,name:$name){{nameWithOwner viewerPermission document:{field}(number:$number){{
                id number title body state {extra} viewerCanUpdate viewerCanLabel viewerCanClose viewerCanReopen
                milestone{{title}} labels(first:100){{nodes{{id name}} pageInfo{{hasNextPage endCursor}}}}
                assignees(first:100){{nodes{{id name:login}} pageInfo{{hasNextPage endCursor}}}}
            }}}}}}");
        let hostname = repository.hostname();
        let payload = GraphQuery {
            query: &query,
            variables: Variables {
                owner: repository.owner(),
                name: repository.name(),
                number,
            },
        };
        let response: GraphResponse<QueryData> = remote_result(
            self.send(ApiRequest::graphql(hostname, &payload), |response| {
                response.into_json()
            })
            .await,
        )?;
        let source = response
            .data
            .ok_or_else(|| invalid("missing GitHub header"))?
            .repository;
        let mut header = source.document;
        if node_id.is_some() {
            // Some Enterprise schemas expose viewerCanAssign only on Issue.
            header.viewer_can_assign = Some(matches!(
                source.viewer_permission,
                Some(
                    RepositoryPermission::Admin
                        | RepositoryPermission::Maintain
                        | RepositoryPermission::Write
                        | RepositoryPermission::Triage
                )
            ));
        }
        if !source
            .name_with_owner
            .eq_ignore_ascii_case(&repository.repository_name())
            || header.id.is_empty()
            || header.number != number
            || node_id.is_some_and(|id| {
                id != header.id || header.is_draft.is_none() || header.base_ref_name.is_none()
            })
        {
            return Err(invalid("GitHub header identity changed"));
        }
        self.complete_connection(
            hostname,
            &header.id,
            object,
            "labels",
            "id name",
            &mut header.labels,
        )
        .await?;
        self.complete_connection(
            hostname,
            &header.id,
            object,
            "assignees",
            "id name:login",
            &mut header.assignees,
        )
        .await?;
        Ok(header)
    }

    /// Validate every field before admitting the first mutation, then repeat against live values at dispatch.
    pub(super) async fn prepare_header(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
        edit: &HeaderEdit,
        parent: Option<&str>,
    ) -> Result<Prepared, RemoteError> {
        edit.validate().map_err(header_error)?;
        let header = self
            .read_header_at(repository, number, edit.node_id.as_deref())
            .await?;
        if parent.is_some_and(|id| id != header.id) {
            return Err(invalid("GitHub header node changed"));
        }
        let current = header.values();
        let mut pending = edit.pending(&current).map_err(header_error)?;
        let mut input = Input {
            id: edit.node_id.is_none().then_some(header.id.clone()),
            pull_request_id: edit.node_id.clone(),
            ..Input::default()
        };
        let mut transition = Vec::new();
        for change in &pending.changes {
            let text = &change.text;
            header.authorize(change.field, text)?;
            match change.field {
                Field::Title => input.title = Some(text.clone()),
                Field::Body => input.body = Some(text.clone()),
                Field::Labels => {
                    input.label_ids = Some(
                        self.header_members(
                            repository,
                            &header.labels.nodes,
                            parse_labels(text).map_err(header_error)?,
                            Field::Labels,
                        )
                        .await?,
                    )
                }
                Field::Assignees => {
                    input.assignee_ids = Some(
                        self.header_members(
                            repository,
                            &header.assignees.nodes,
                            parse_assignees(text).map_err(header_error)?,
                            Field::Assignees,
                        )
                        .await?,
                    )
                }
                Field::Milestone => {
                    input.milestone_id = Some(self.header_milestone(repository, text).await?)
                }
                Field::Base => {
                    let branch: Branch = self
                        .header_get(repository, format!("branches/{}", encode_component(text)))
                        .await?;
                    if branch.name != *text {
                        return Err(invalid("Base branch changed during selection"));
                    }
                    input.base_ref_name = Some(text.clone());
                }
                Field::Status => {
                    let desired = if text.eq_ignore_ascii_case("closed") {
                        DesiredPullRequestState::Closed
                    } else if text.eq_ignore_ascii_case("draft") {
                        DesiredPullRequestState::Draft
                    } else {
                        DesiredPullRequestState::Open
                    };
                    if let Some(draft) = header.is_draft {
                        transition = lifecycle_actions(header.state, draft, desired)?;
                    } else {
                        input.state = Some(desired);
                    }
                }
            }
        }
        if edit.node_id.is_some() {
            pending
                .changes
                .retain(|change| change.field != Field::Status);
        }
        Ok(Prepared {
            current,
            pending,
            transition,
            input,
        })
    }

    /// Reopen before editing a closed PR and perform any closing transition last.
    pub(super) async fn header_plan(
        &self,
        request: &ReviewMutationRequest,
        edit: &HeaderEdit,
    ) -> Result<Vec<ReviewMutation>, RemoteError> {
        let prepared = self
            .prepare_header(
                &request.resource.repository,
                request.resource.number,
                edit,
                request.parent_node_id.as_deref(),
            )
            .await?;
        let mut plan = Vec::new();
        if let Some(node_id) = &edit.node_id {
            plan.extend(prepared.transition.into_iter().map(|action| {
                ReviewMutation::PullRequestStep {
                    node_id: node_id.clone(),
                    action,
                }
            }));
        }
        if !prepared.pending.is_empty() || plan.is_empty() {
            let index = usize::from(matches!(
                plan.first(),
                Some(ReviewMutation::PullRequestStep {
                    action: PullRequestAction::Reopen,
                    ..
                })
            ));
            let mut metadata = edit.clone();
            if metadata.node_id.is_some() {
                metadata
                    .changes
                    .retain(|change| change.field != Field::Status);
            }
            plan.insert(index, ReviewMutation::HeaderEdit { edit: metadata });
        }
        Ok(plan)
    }

    /// Verify the exact changed fields and membership deltas, including explicit recovery links.
    pub(super) async fn confirm_header(
        &self,
        request: &ReviewMutationRequest,
        edit: &HeaderEdit,
    ) -> Result<ReviewReceipt, RemoteError> {
        let header = self
            .read_header_at(
                &request.resource.repository,
                request.resource.number,
                edit.node_id.as_deref(),
            )
            .await?;
        if request
            .parent_node_id
            .as_ref()
            .is_some_and(|id| *id != header.id)
        {
            return Err(invalid("GitHub header node changed"));
        }
        let remote_values = header.values();
        if !edit
            .pending(&remote_values)
            .map_err(header_error)?
            .is_empty()
        {
            return Err(invalid(
                "GitHub header does not confirm the submitted changes",
            ));
        }
        Ok(ReviewReceipt::Header(Box::new(remote_values)))
    }

    /// Send one update, preserving unknown outcomes after possible dispatch.
    pub(super) async fn mutate_header(
        &self,
        request: &ReviewMutationRequest,
        edit: &HeaderEdit,
    ) -> ReviewMutationOutcome {
        let mut prepared = match self
            .prepare_header(
                &request.resource.repository,
                request.resource.number,
                edit,
                request.parent_node_id.as_deref(),
            )
            .await
        {
            Ok(prepared) => prepared,
            Err(error) => return ReviewMutationOutcome::Rejected(error),
        };
        if !prepared.transition.is_empty() {
            return ReviewMutationOutcome::Rejected(invalid(
                "PR status requires a planned transition",
            ));
        }
        if prepared.pending.is_empty() {
            return ReviewMutationOutcome::Confirmed(ReviewReceipt::Header(Box::new(
                prepared.current,
            )));
        }
        prepared
            .input
            .client_mutation_id
            .clone_from(&request.operation_id);
        let query = if edit.node_id.is_some() {
            PR_EDIT
        } else {
            ISSUE_EDIT
        };
        let node_id = prepared
            .input
            .id
            .as_ref()
            .or(prepared.input.pull_request_id.as_ref())
            .cloned();
        let payload = GraphQuery {
            query,
            variables: MutationVariables {
                input: prepared.input,
            },
        };
        let result = self
            .send(
                ApiRequest::graphql(request.resource.repository.hostname(), &payload),
                |response| {
                    let receipt = response
                        .into_json::<GraphResponse<MutationData>>()?
                        .data
                        .ok_or_else(|| invalid("missing header write response"))?
                        .edit;
                    if receipt.document.number != request.resource.number
                        || Some(receipt.document.id) != node_id
                        || receipt.client_mutation_id != request.operation_id
                    {
                        return Err(invalid("header confirmation identity changed"));
                    }
                    Ok(())
                },
            )
            .await;
        let rejected = result.as_ref().err().is_some_and(request_not_sent);
        if let Err(error) = remote_result(result) {
            return if rejected {
                ReviewMutationOutcome::Rejected(error)
            } else {
                ReviewMutationOutcome::OutcomeUnknown(error)
            };
        }
        match self.confirm_header(request, edit).await {
            Ok(receipt) => ReviewMutationOutcome::Confirmed(receipt),
            Err(error) => ReviewMutationOutcome::OutcomeUnknown(error),
        }
    }

    async fn header_get<T: DeserializeOwned>(
        &self,
        repository: &GithubRepositoryId,
        endpoint: String,
    ) -> Result<T, RemoteError> {
        let route = format!("repos/{}/{endpoint}", repository.repository_name());
        remote_result(
            self.send(ApiRequest::get(repository.hostname(), route), |response| {
                response.into_json()
            })
            .await,
        )
    }

    async fn header_members(
        &self,
        repository: &GithubRepositoryId,
        existing: &[Member],
        names: Vec<String>,
        field: Field,
    ) -> Result<Vec<String>, RemoteError> {
        let mut ids = Vec::new();
        for name in names {
            if let Some(member) = existing
                .iter()
                .find(|member| member.name.to_lowercase() == name.to_lowercase())
            {
                ids.push(member.id.clone());
                continue;
            }
            let component = encode_component(&name);
            if field == Field::Labels {
                let label: Label = self
                    .header_get(repository, format!("labels/{component}"))
                    .await
                    .map_err(|failure| named_failure(failure, &name))?;
                if label.name.to_lowercase() != name.to_lowercase() || label.node_id.is_empty() {
                    return Err(invalid(format!("unknown label {name}")));
                }
                ids.push(label.node_id);
            } else {
                let hostname = repository.hostname();
                let check = ApiRequest::get(
                    hostname,
                    format!(
                        "repos/{}/assignees/{component}",
                        repository.repository_name()
                    ),
                );
                remote_result(self.send(check, |response| response.into_success()).await)
                    .map_err(|failure| named_failure(failure, &name))?;
                let user: User = remote_result(
                    self.send(
                        ApiRequest::get(hostname, format!("users/{component}")),
                        |response| response.into_json(),
                    )
                    .await,
                )?;
                if !user.login.eq_ignore_ascii_case(&name) || user.node_id.is_empty() {
                    return Err(invalid(format!("unknown assignee @{name}")));
                }
                ids.push(user.node_id);
            }
        }
        Ok(ids)
    }

    async fn header_milestone(
        &self,
        repository: &GithubRepositoryId,
        title: &str,
    ) -> Result<Option<String>, RemoteError> {
        if title.is_empty() {
            return Ok(None);
        }
        let request = ApiRequest::get(
            repository.hostname(),
            format!(
                "repos/{}/milestones?state=open&per_page=100",
                repository.repository_name()
            ),
        );
        let pages = remote_result(self.pages::<Vec<RemoteMilestone>>(request).await)?;
        let mut matches = pages
            .into_iter()
            .flatten()
            .filter(|milestone| milestone.title == title);
        let Some(milestone) = matches.next() else {
            return Err(invalid(format!("unknown open milestone {title}")));
        };
        if matches.next().is_some() || milestone.node_id.is_empty() {
            return Err(invalid(format!("ambiguous milestone {title}")));
        }
        Ok(Some(milestone.node_id))
    }
}

fn header_error(error: crate::error::GithubError) -> RemoteError {
    invalid(error.to_string()).with_source(error)
}

fn named_failure(mut failure: RemoteError, name: &str) -> RemoteError {
    failure.message = format!("Cannot resolve {name}: {}", failure.message);
    failure
}
