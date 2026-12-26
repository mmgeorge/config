use serde::Deserialize;

use super::{ApiRequest, ApiResponse, GithubClient, GraphPageInfo, GraphResponse, remote_result};
use crate::remote::{RemoteError, RemoteFailureKind};
use crate::review_api::{Check, ReviewPage, ReviewReadRequest, ReviewRecord, ReviewSection};

enum ReviewOperation {
    Graph(GraphReview),
    Rest { path: String, kind: RestReview },
}

enum GraphReview {
    EditableFields,
    Checks,
}

type ObjectDecoder = fn(ApiResponse) -> Result<ReviewRecord, RemoteError>;
type CollectionDecoder = fn(ApiResponse) -> Result<Vec<ReviewRecord>, RemoteError>;

enum RestReview {
    Object(ObjectDecoder),
    Collection(CollectionDecoder),
}

#[derive(Clone, Copy)]
struct RestPage(std::num::NonZeroU32);

enum ReviewResponse {
    Graph(GraphReview),
    Object(ObjectDecoder),
    Collection(RestPage, CollectionDecoder),
}

impl ReviewOperation {
    fn from_section(view: &ReviewSection, number: u64) -> Self {
        let (path, kind) = match view {
            ReviewSection::EditableFields => return Self::Graph(GraphReview::EditableFields),
            ReviewSection::Checks => return Self::Graph(GraphReview::Checks),
            ReviewSection::Overview => (
                format!("pulls/{number}"),
                RestReview::Object(|response| response.into_json().map(ReviewRecord::Overview)),
            ),
            ReviewSection::RequestedReviewers => (
                format!("pulls/{number}/requested_reviewers"),
                RestReview::Object(|response| {
                    response.into_json().map(ReviewRecord::RequestedReviewers)
                }),
            ),
            ReviewSection::Commits => (
                format!("pulls/{number}/commits"),
                RestReview::Collection(|response| collection(response, ReviewRecord::Commit)),
            ),
            ReviewSection::Files => (
                format!("pulls/{number}/files"),
                RestReview::Collection(|response| collection(response, ReviewRecord::File)),
            ),
            ReviewSection::Conversation => (
                format!("issues/{number}/comments"),
                RestReview::Collection(|response| collection(response, ReviewRecord::Comment)),
            ),
        };
        Self::Rest { path, kind }
    }
}

impl GraphReview {
    fn query(&self) -> &'static str {
        match self {
            Self::EditableFields => {
                "query($owner:String!,$name:String!,$number:Int!){repository(owner:$owner,name:$name){pullRequest(number:$number){id number state isDraft title body}}}"
            }
            Self::Checks => CHECK_QUERY,
        }
    }
}

impl RestPage {
    fn parse(cursor: Option<&str>) -> Result<Self, RemoteError> {
        cursor
            .unwrap_or("1")
            .parse::<std::num::NonZeroU32>()
            .map(Self)
            .map_err(|_| invalid("invalid REST page cursor"))
    }

    fn next(self) -> Result<Self, RemoteError> {
        self.0
            .checked_add(1)
            .map(Self)
            .ok_or_else(|| invalid("REST page number overflow"))
    }
}

#[derive(serde::Serialize)]
struct ReviewVariables<'a> {
    owner: &'a str,
    name: &'a str,
    number: u64,
    cursor: Option<&'a str>,
}

fn collection<Record: serde::de::DeserializeOwned>(
    response: ApiResponse,
    wrap: fn(Record) -> ReviewRecord,
) -> Result<Vec<ReviewRecord>, RemoteError> {
    Ok(response
        .into_json::<Vec<Record>>()?
        .into_iter()
        .map(wrap)
        .collect())
}

impl GithubClient {
    pub(super) async fn read_review_at(
        &self,
        request: ReviewReadRequest,
    ) -> Result<ReviewPage, RemoteError> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()).with_source(error))?;
        let hostname = request.repository.hostname();
        let (api_request, response) =
            match ReviewOperation::from_section(&request.view, request.number) {
                ReviewOperation::Graph(view) => {
                    let payload = super::GraphQuery {
                        query: view.query(),
                        variables: ReviewVariables {
                            owner: request.repository.owner(),
                            name: request.repository.name(),
                            number: request.number,
                            cursor: request.cursor.as_deref(),
                        },
                    };
                    (
                        ApiRequest::graphql(hostname, &payload),
                        ReviewResponse::Graph(view),
                    )
                }
                ReviewOperation::Rest { path, kind } => {
                    let page = RestPage::parse(request.cursor.as_deref())?;
                    let prefix = format!("repos/{}/{path}", request.repository.repository_name());
                    match kind {
                        RestReview::Object(decode) => (
                            ApiRequest::get(hostname, prefix),
                            ReviewResponse::Object(decode),
                        ),
                        RestReview::Collection(decode) => (
                            ApiRequest::get(
                                hostname,
                                format!("{prefix}?per_page=100&page={}", page.0),
                            ),
                            ReviewResponse::Collection(page, decode),
                        ),
                    }
                }
            };
        remote_result(
            self.send(api_request, move |api_response| match response {
                ReviewResponse::Object(decode) => Ok(ReviewPage {
                    records: vec![decode(api_response)?],
                    next_cursor: None,
                    complete: true,
                }),
                ReviewResponse::Collection(page, decode) => {
                    decode_collection(decode(api_response)?, page)
                }
                ReviewResponse::Graph(view) => decode_graph(api_response, view),
            })
            .await,
        )
    }
}

fn decode_collection(
    records: Vec<ReviewRecord>,
    page: RestPage,
) -> Result<ReviewPage, RemoteError> {
    let next_cursor = if records.len() >= crate::review_api::REVIEW_PAGE_SIZE {
        Some(page.next()?.0.to_string())
    } else {
        None
    };
    Ok(ReviewPage {
        records,
        complete: next_cursor.is_none(),
        next_cursor,
    })
}

#[derive(Deserialize)]
struct RepositoryQuery<PullRequest> {
    repository: Option<Repository<PullRequest>>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Repository<PullRequest> {
    pull_request: Option<PullRequest>,
}

fn pull_request<Fields: serde::de::DeserializeOwned>(
    response: ApiResponse,
) -> Result<Option<Fields>, RemoteError> {
    Ok(response
        .into_json::<GraphResponse<RepositoryQuery<Fields>>>()?
        .data
        .and_then(|data| data.repository)
        .and_then(|repository| repository.pull_request))
}

#[derive(Deserialize)]
struct Checks {
    commits: Commits,
}

#[derive(Deserialize)]
struct Commits {
    nodes: Vec<CommitNode>,
}

#[derive(Deserialize)]
struct CommitNode {
    commit: Commit,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Commit {
    // GitHub returns null for commits without checks. A missing field is a malformed response.
    #[serde(deserialize_with = "Deserialize::deserialize")]
    status_check_rollup: Option<CheckRollup>,
}

#[derive(Deserialize)]
struct CheckRollup {
    contexts: Option<CheckConnection>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct CheckConnection {
    nodes: Option<Vec<Check>>,
    page_info: Option<GraphPageInfo>,
}

fn decode_graph(response: ApiResponse, view: GraphReview) -> Result<ReviewPage, RemoteError> {
    match view {
        GraphReview::Checks => {
            let node = pull_request::<Checks>(response)?
                .and_then(|fields| fields.commits.nodes.into_iter().next())
                .ok_or_else(|| invalid("GitHub review connection is missing"))?;
            let Some(rollup) = node.commit.status_check_rollup else {
                return Ok(ReviewPage {
                    records: Vec::new(),
                    next_cursor: None,
                    complete: true,
                });
            };
            check_page(rollup.contexts)
        }
        GraphReview::EditableFields => {
            let fields = pull_request::<crate::pull_request::PullRequestState>(response)?
                .ok_or_else(|| invalid("GitHub pull request is missing"))?;
            Ok(ReviewPage {
                records: vec![ReviewRecord::EditableFields(fields)],
                next_cursor: None,
                complete: true,
            })
        }
    }
}

fn check_page(connection: Option<CheckConnection>) -> Result<ReviewPage, RemoteError> {
    let connection = connection.ok_or_else(|| invalid("GitHub review connection is missing"))?;
    let records = connection
        .nodes
        .ok_or_else(|| invalid("GitHub connection nodes are missing"))?;
    let page = connection
        .page_info
        .ok_or_else(|| invalid("GitHub page info is missing"))?;
    let next_cursor = if page.has_next_page {
        Some(
            page.end_cursor
                .filter(|cursor| !cursor.is_empty())
                .ok_or_else(|| invalid("GitHub incomplete page has no cursor"))?,
        )
    } else {
        None
    };
    Ok(ReviewPage {
        records: records.into_iter().map(ReviewRecord::Check).collect(),
        next_cursor,
        complete: !page.has_next_page,
    })
}

fn invalid(message: impl Into<String>) -> RemoteError {
    RemoteError {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: message.into(),
    }
}

const CHECK_QUERY: &str = "query($owner:String!,$name:String!,$number:Int!,$cursor:String){repository(owner:$owner,name:$name){pullRequest(number:$number){commits(last:1){nodes{commit{statusCheckRollup{contexts(first:100,after:$cursor){pageInfo{hasNextPage endCursor} nodes{__typename ... on CheckRun{id name status conclusion detailsUrl startedAt completedAt checkSuite{workflowRun{workflow{name}}}} ... on StatusContext{id context state targetUrl description}}}}}}}}}}";
