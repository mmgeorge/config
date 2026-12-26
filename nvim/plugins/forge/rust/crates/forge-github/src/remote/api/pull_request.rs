use serde::Deserialize;

use super::{ApiRequest, ApiResponse, GithubClient, remote_result, request_not_sent};
use crate::pull_request::{PullRequestMutationOutcome, PullRequestState, PullRequestTarget};
use crate::remote::{RemoteError, RemoteFailureKind};
use crate::review_mutation::PullRequestAction;

const STATE_QUERY: &str = "query($owner:String!, $name:String!, $number:Int!) { repository(owner:$owner, name:$name) { pullRequest(number:$number) { id number state isDraft title body } } }";

#[derive(Deserialize)]
struct StateResponse {
    data: Option<StateData>,
}

#[derive(Deserialize)]
struct StateData {
    repository: Option<StateContainer>,
    transition: Option<StateContainer>,
}

#[derive(Deserialize)]
struct StateContainer {
    #[serde(rename = "pullRequest")]
    pull_request: Option<PullRequestState>,
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct StateVariables<'a> {
    owner: &'a str,
    name: &'a str,
    number: u64,
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct TransitionInput<'a> {
    pull_request_id: &'a str,
}

impl GithubClient {
    pub(super) async fn read_pr(
        &self,
        target: PullRequestTarget,
    ) -> Result<PullRequestState, RemoteError> {
        if let Err(failure) = target.validate() {
            return Err(RemoteError {
                kind: RemoteFailureKind::InvalidResponse,
                message: failure.to_string(),
                source: Some(std::sync::Arc::new(failure)),
            });
        }
        let owner = target.repository.owner();
        let name = target.repository.name();
        let payload = super::GraphQuery {
            query: STATE_QUERY,
            variables: StateVariables {
                owner,
                name,
                number: target.number,
            },
        };
        remote_result(
            self.send(
                ApiRequest::graphql(target.repository.hostname(), &payload),
                move |response| decode_state(response, &target, false),
            )
            .await,
        )
    }

    pub(super) async fn mutate_pr(
        &self,
        target: PullRequestTarget,
        action: PullRequestAction,
    ) -> PullRequestMutationOutcome {
        if let Err(failure) = target.validate() {
            return PullRequestMutationOutcome::Rejected(RemoteError {
                kind: RemoteFailureKind::InvalidResponse,
                message: failure.to_string(),
                source: Some(std::sync::Arc::new(failure)),
            });
        }
        let (field, input) = match action {
            PullRequestAction::Close => ("closePullRequest", "ClosePullRequestInput"),
            PullRequestAction::Reopen => ("reopenPullRequest", "ReopenPullRequestInput"),
            PullRequestAction::Draft => (
                "convertPullRequestToDraft",
                "ConvertPullRequestToDraftInput",
            ),
            PullRequestAction::Ready => (
                "markPullRequestReadyForReview",
                "MarkPullRequestReadyForReviewInput",
            ),
        };
        let query = format!(
            "mutation($input:{input}!) {{ transition: {field}(input:$input) {{ pullRequest {{ id number state isDraft }} }} }}"
        );
        let payload = super::GraphQuery {
            query: &query,
            variables: super::MutationVariables {
                input: TransitionInput {
                    pull_request_id: &target.node_id,
                },
            },
        };
        let result = self
            .send(
                ApiRequest::graphql(target.repository.hostname(), &payload),
                move |response| decode_state(response, &target, true),
            )
            .await;
        let rejected = result.as_ref().err().is_some_and(request_not_sent);
        match remote_result(result) {
            Ok(state) => PullRequestMutationOutcome::Confirmed(state),
            Err(failure) if rejected => PullRequestMutationOutcome::Rejected(failure),
            Err(failure) => PullRequestMutationOutcome::Uncertain(failure),
        }
    }
}

fn decode_state(
    response: ApiResponse,
    target: &PullRequestTarget,
    mutation: bool,
) -> Result<PullRequestState, RemoteError> {
    let response: StateResponse = response.into_json()?;
    let state = response
        .data
        .and_then(|data| {
            if mutation {
                data.transition
            } else {
                data.repository
            }
        })
        .and_then(|container| container.pull_request)
        .ok_or_else(|| RemoteError {
            source: None,
            kind: RemoteFailureKind::InvalidResponse,
            message: "GitHub returned no pull request state".into(),
        })?;
    state.validate(target).map_err(|failure| RemoteError {
        kind: RemoteFailureKind::InvalidResponse,
        message: failure.to_string(),
        source: Some(std::sync::Arc::new(failure)),
    })?;
    if !mutation && (state.title.is_none() || state.body.is_none()) {
        return Err(RemoteError {
            source: None,
            kind: RemoteFailureKind::InvalidResponse,
            message: "GitHub omitted requested PR text".into(),
        });
    }
    Ok(state)
}
