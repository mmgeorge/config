use serde::Deserialize;

use super::{ApiRequest, ApiResponse, GithubClient, diagnostic, remote_result};
use crate::comment::{CommentState, CommentTarget};
use crate::remote::{RemoteError, RemoteFailureKind};

const FIELDS: &str = "id databaseId: fullDatabaseId body url viewerDidAuthor";

#[derive(Deserialize)]
struct CommentRead {
    // An explicit null means the comment is gone. A missing field is a malformed reply.
    #[serde(deserialize_with = "Option::deserialize")]
    node: Option<CommentState>,
}

impl GithubClient {
    pub(super) async fn read_comment_at(
        &self,
        target: CommentTarget,
    ) -> Result<Option<CommentState>, RemoteError> {
        target
            .validate()
            .map_err(|error| invalid(&error).with_source(error))?;
        let query =
            format!("query($id:ID!) {{ node(id:$id) {{ ... on IssueComment {{ {FIELDS} }} }} }}");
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
}

fn decode_data<Data: serde::de::DeserializeOwned>(
    response: ApiResponse,
) -> Result<Data, RemoteError> {
    response
        .into_json::<super::GraphResponse<Data>>()?
        .data
        .ok_or_else(|| invalid("comment response omitted data"))
}

fn invalid(failure: impl std::fmt::Display) -> RemoteError {
    RemoteError {
        kind: RemoteFailureKind::InvalidResponse,
        message: diagnostic(&failure.to_string()),
        source: None,
    }
}
