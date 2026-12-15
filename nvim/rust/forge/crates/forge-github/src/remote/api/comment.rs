use std::{future::Future, pin::Pin};

use serde::Deserialize;

use super::{ApiRequest, ApiResponse, GithubClient, diagnostic, remote_result, request_not_sent};
use crate::comment::ConversationCommentCreation;
use crate::comment::{
    CommentKind, CommentMutationOutcome, CommentOperation, CommentState, CommentTarget,
    GithubCommentRemote,
};
use crate::remote::{RemoteFailure, RemoteFailureKind};

const FIELDS: &str = "__typename id databaseId: fullDatabaseId body url viewerDidAuthor";

#[derive(Deserialize)]
struct CommentRead {
    // An explicit null means the comment is gone. A missing field is a malformed reply.
    #[serde(deserialize_with = "Option::deserialize")]
    node: Option<CommentState>,
}

#[derive(Deserialize)]
struct MutationData<Receipt> {
    mutation: Option<Receipt>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct CreationReceipt {
    client_mutation_id: String,
    subject: CommentSubject,
    comment_edge: Option<CommentRead>,
}

#[derive(Deserialize)]
struct CommentSubject {
    id: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct MutationReceipt {
    client_mutation_id: String,
    comment: Option<CommentState>,
}

impl GithubCommentRemote for GithubClient {
    fn create_conversation_comment(
        &self,
        request: ConversationCommentCreation,
    ) -> Pin<Box<dyn Future<Output = CommentMutationOutcome> + Send + '_>> {
        Box::pin(self.create_conversation_at(request))
    }

    fn read_comment(
        &self,
        target: CommentTarget,
    ) -> Pin<
        Box<
            dyn Future<Output = crate::error::Result<Option<CommentState>, RemoteFailure>>
                + Send
                + '_,
        >,
    > {
        Box::pin(self.read_comment_at(target))
    }

    fn mutate_comment(
        &self,
        target: CommentTarget,
        operation: CommentOperation,
    ) -> Pin<Box<dyn Future<Output = CommentMutationOutcome> + Send + '_>> {
        Box::pin(self.mutate_comment_at(target, operation))
    }
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct CommentInput<'a> {
    #[serde(flatten)]
    target: CommentIdentity<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    body: Option<&'a str>,
    client_mutation_id: &'a str,
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
enum CommentIdentity<'a> {
    SubjectId(&'a str),
    Id(&'a str),
    PullRequestReviewCommentId(&'a str),
}

impl GithubClient {
    async fn create_conversation_at(
        &self,
        request: ConversationCommentCreation,
    ) -> CommentMutationOutcome {
        if let Err(failure) = request.validate() {
            return CommentMutationOutcome::Rejected(invalid(failure));
        }
        let query = format!(
            "mutation($input:AddCommentInput!) {{ mutation: addComment(input:$input) {{ clientMutationId subject {{ id }} commentEdge {{ node {{ {FIELDS} }} }} }} }}"
        );
        let payload = super::GraphQuery {
            query: &query,
            variables: super::MutationVariables {
                input: CommentInput {
                    target: CommentIdentity::SubjectId(&request.target.node_id),
                    body: Some(&request.body),
                    client_mutation_id: &request.receipt,
                },
            },
        };
        let api_request = ApiRequest::graphql(request.target.repository.hostname(), &payload);
        let result = self
            .send(api_request, move |response| {
                let mutation = decode_data::<MutationData<CreationReceipt>>(response)?
                    .mutation
                    .ok_or_else(|| invalid("creation omitted its receipt"))?;
                if mutation.client_mutation_id != request.receipt
                    || mutation.subject.id != request.target.node_id
                {
                    return Err(invalid(
                        "creation receipt or PR identity does not match its request",
                    ));
                }
                let state = mutation
                    .comment_edge
                    .and_then(|edge| edge.node)
                    .ok_or_else(|| invalid("creation omitted its comment"))?;
                request
                    .validate_state(&state)
                    .map_err(|error| invalid(&error).with_source(error))?;
                Ok(Some(state))
            })
            .await;
        mutation_result(result)
    }

    async fn read_comment_at(
        &self,
        target: CommentTarget,
    ) -> Result<Option<CommentState>, RemoteFailure> {
        target
            .validate()
            .map_err(|error| invalid(&error).with_source(error))?;
        let query = format!(
            "query($id:ID!) {{ node(id:$id) {{ ... on IssueComment {{ {FIELDS} }} ... on PullRequestReviewComment {{ {FIELDS} }} }} }}"
        );
        let payload = super::GraphQuery {
            query: &query,
            variables: super::NodeVariables {
                id: &target.node_id,
            },
        };
        remote_result(
            self.send(
                ApiRequest::graphql(target.pull_request.repository.hostname(), &payload),
                move |response| {
                    let Some(state) = decode_data::<CommentRead>(response)?.node else {
                        return Ok(None);
                    };
                    state
                        .validate(&target)
                        .map_err(|error| invalid(&error).with_source(error))?;
                    Ok(Some(state))
                },
            )
            .await,
        )
    }

    async fn mutate_comment_at(
        &self,
        target: CommentTarget,
        operation: CommentOperation,
    ) -> CommentMutationOutcome {
        if let Err(failure) = target.validate().and_then(|()| operation.validate()) {
            return CommentMutationOutcome::Rejected(invalid(failure));
        }
        let (field, input, body, receipt, returned) = match (&target.kind, &operation) {
            (CommentKind::IssueComment, CommentOperation::Edit { body, receipt }) => (
                "updateIssueComment",
                "UpdateIssueCommentInput",
                Some(body),
                receipt,
                Some("issueComment"),
            ),
            (CommentKind::PullRequestReviewComment, CommentOperation::Edit { body, receipt }) => (
                "updatePullRequestReviewComment",
                "UpdatePullRequestReviewCommentInput",
                Some(body),
                receipt,
                Some("pullRequestReviewComment"),
            ),
            (CommentKind::IssueComment, CommentOperation::Delete { receipt }) => (
                "deleteIssueComment",
                "DeleteIssueCommentInput",
                None,
                receipt,
                None,
            ),
            (CommentKind::PullRequestReviewComment, CommentOperation::Delete { receipt }) => (
                "deletePullRequestReviewComment",
                "DeletePullRequestReviewCommentInput",
                None,
                receipt,
                None,
            ),
            (_, CommentOperation::Reconcile) => {
                return CommentMutationOutcome::Rejected(invalid(
                    "reconciliation cannot issue a mutation",
                ));
            }
        };
        let selection = returned
            .map(|field| format!("comment: {field} {{ {FIELDS} }}"))
            .unwrap_or_default();
        let query = format!(
            "mutation($input:{input}!) {{ mutation: {field}(input:$input) {{ clientMutationId {selection} }} }}"
        );
        let identity = if target.kind == CommentKind::PullRequestReviewComment && body.is_some() {
            CommentIdentity::PullRequestReviewCommentId(&target.node_id)
        } else {
            CommentIdentity::Id(&target.node_id)
        };
        let payload = super::GraphQuery {
            query: &query,
            variables: super::MutationVariables {
                input: CommentInput {
                    target: identity,
                    body: body.map(String::as_str),
                    client_mutation_id: receipt,
                },
            },
        };
        let receipt = receipt.clone();
        let api_request = ApiRequest::graphql(target.pull_request.repository.hostname(), &payload);
        let result = self
            .send(api_request, move |response| {
                let mutation = decode_data::<MutationData<MutationReceipt>>(response)?
                    .mutation
                    .ok_or_else(|| invalid("comment mutation omitted receipt"))?;
                if mutation.client_mutation_id != receipt {
                    return Err(invalid(
                        "comment mutation receipt does not match its operation",
                    ));
                }
                if returned.is_none() {
                    return Ok(None);
                }
                let state = mutation
                    .comment
                    .ok_or_else(|| invalid("comment mutation omitted body"))?;
                state
                    .validate(&target)
                    .map_err(|error| invalid(&error).with_source(error))?;
                Ok(Some(state))
            })
            .await;
        mutation_result(result)
    }
}

fn decode_data<Data: serde::de::DeserializeOwned>(
    response: ApiResponse,
) -> Result<Data, RemoteFailure> {
    response
        .into_json::<super::GraphResponse<Data>>()?
        .data
        .ok_or_else(|| invalid("comment response omitted data"))
}

fn invalid(failure: impl std::fmt::Display) -> RemoteFailure {
    RemoteFailure {
        kind: RemoteFailureKind::InvalidResponse,
        message: diagnostic(&failure.to_string()),
        source: None,
    }
}

fn mutation_result(
    result: crate::error::Result<Result<Option<CommentState>, RemoteFailure>>,
) -> CommentMutationOutcome {
    let rejected = result.as_ref().err().is_some_and(request_not_sent);
    match remote_result(result) {
        Ok(state) => CommentMutationOutcome::Confirmed(state),
        Err(failure) if rejected => CommentMutationOutcome::Rejected(failure),
        Err(failure) => CommentMutationOutcome::Uncertain(failure),
    }
}
