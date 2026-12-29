use {
  super::{ApiRequest, ApiResponse, GithubClient, remote_result, request_not_sent},
  crate::{
    pull_request::{PullRequestMutationOutcome, PullRequestState, PullRequestTarget},
    remote::{RemoteError, RemoteFailureKind},
    review_mutation::PullRequestAction,
  },
  serde::Deserialize,
};

#[derive(Deserialize)]
struct StateResponse {
  data: Option<StateData>,
}

#[derive(Deserialize)]
struct StateData {
  transition: Option<StateContainer>,
}

#[derive(Deserialize)]
struct StateContainer {
  #[serde(rename = "pullRequest")]
  pull_request: Option<PullRequestState>,
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct TransitionInput<'a> {
  pull_request_id: &'a str,
}

pub(super) async fn mutate_pr(
  client: &GithubClient,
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
    PullRequestAction::Draft => ("convertPullRequestToDraft", "ConvertPullRequestToDraftInput"),
    PullRequestAction::Ready => {
      ("markPullRequestReadyForReview", "MarkPullRequestReadyForReviewInput")
    },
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
  let result = client
    .send(ApiRequest::graphql(target.repository.hostname(), &payload), move |response| {
      decode_state(response, &target)
    })
    .await;
  let rejected = result.as_ref().err().is_some_and(request_not_sent);
  match remote_result(result) {
    Ok(state) => PullRequestMutationOutcome::Confirmed(state),
    Err(failure) if rejected => PullRequestMutationOutcome::Rejected(failure),
    Err(failure) => PullRequestMutationOutcome::Uncertain(failure),
  }
}

fn decode_state(
  response: ApiResponse,
  target: &PullRequestTarget,
) -> Result<PullRequestState, RemoteError> {
  let response: StateResponse = response.into_json()?;
  let state = response
    .data
    .and_then(|data| data.transition)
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
  Ok(state)
}
