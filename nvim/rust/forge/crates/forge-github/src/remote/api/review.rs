use std::{future::Future, pin::Pin};

use serde::Deserialize;

use super::{ApiRequest, ApiResponse, GithubClient, GraphPageInfo, GraphResponse, remote_result};
use crate::remote::{RemoteFailure, RemoteFailureKind};
use crate::review_api::{
    Check, GithubReviewRemote, ReviewPage, ReviewReadRequest, ReviewRecord, ReviewSection,
    ReviewThreadRecord, ThreadComment,
};

impl GithubReviewRemote for GithubClient {
    fn read_commit_detail(
        &self,
        request: crate::review_source::ReviewCommitDetailRequest,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<crate::review_source::ReviewCommitDetail, RemoteFailure>>
                + Send
                + '_,
        >,
    > {
        Box::pin(self.read_commit_detail_at(request))
    }
    fn read_source(
        &self,
        request: crate::review_source::ReviewSourceRequest,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<crate::review_source::ReviewSource, RemoteFailure>>
                + Send
                + '_,
        >,
    > {
        Box::pin(self.read_source_at(request))
    }
    fn read_comparison(
        &self,
        request: crate::review_source::ReviewComparisonRequest,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<crate::review_source::ReviewComparison, RemoteFailure>>
                + Send
                + '_,
        >,
    > {
        Box::pin(self.read_comparison_at(request))
    }
    fn read_review(
        &self,
        request: ReviewReadRequest,
    ) -> Pin<Box<dyn Future<Output = Result<ReviewPage, RemoteFailure>> + Send + '_>> {
        Box::pin(self.read_review_at(request))
    }
}

enum ReviewOperation {
    Graph(GraphReview),
    Rest { path: String, kind: RestReview },
}

enum GraphReview {
    EditableFields,
    Threads,
    ThreadComments { thread_node_id: String },
    Checks,
}

type ObjectDecoder = fn(ApiResponse) -> Result<ReviewRecord, RemoteFailure>;
type CollectionDecoder = fn(ApiResponse) -> Result<Vec<ReviewRecord>, RemoteFailure>;

enum RestReview {
    Object(ObjectDecoder),
    Collection {
        filter: &'static str,
        decode: CollectionDecoder,
    },
    Diff,
}

#[derive(Clone, Copy)]
struct RestPage(std::num::NonZeroU32);

enum ReviewResponse {
    Graph(GraphReview),
    Object(ObjectDecoder),
    Collection(RestPage, CollectionDecoder),
    Diff,
}

impl ReviewOperation {
    fn from_section(view: &ReviewSection, number: u64) -> Self {
        let (path, kind) = match view {
            ReviewSection::EditableFields => return Self::Graph(GraphReview::EditableFields),
            ReviewSection::Threads => return Self::Graph(GraphReview::Threads),
            ReviewSection::ThreadComments { thread_node_id } => {
                return Self::Graph(GraphReview::ThreadComments {
                    thread_node_id: thread_node_id.clone(),
                });
            }
            ReviewSection::Checks => return Self::Graph(GraphReview::Checks),
            ReviewSection::Overview => (
                format!("pulls/{number}"),
                RestReview::Object(|response| response.into_json().map(ReviewRecord::Overview)),
            ),
            ReviewSection::Issue => (
                format!("issues/{number}"),
                RestReview::Object(|response| response.into_json().map(ReviewRecord::Issue)),
            ),
            ReviewSection::RequestedReviewers => (
                format!("pulls/{number}/requested_reviewers"),
                RestReview::Object(|response| {
                    response.into_json().map(ReviewRecord::RequestedReviewers)
                }),
            ),
            ReviewSection::Diff => (format!("pulls/{number}"), RestReview::Diff),
            ReviewSection::Commits => (
                format!("pulls/{number}/commits"),
                RestReview::Collection {
                    filter: "",
                    decode: |response| collection(response, ReviewRecord::Commit),
                },
            ),
            ReviewSection::Files => (
                format!("pulls/{number}/files"),
                RestReview::Collection {
                    filter: "",
                    decode: |response| collection(response, ReviewRecord::File),
                },
            ),
            ReviewSection::Reviews => (
                format!("pulls/{number}/reviews"),
                RestReview::Collection {
                    filter: "",
                    decode: |response| collection(response, ReviewRecord::Review),
                },
            ),
            ReviewSection::ReviewComments => (
                format!("pulls/{number}/comments"),
                RestReview::Collection {
                    filter: "",
                    decode: |response| collection(response, ReviewRecord::Review),
                },
            ),
            ReviewSection::Conversation => (
                format!("issues/{number}/comments"),
                RestReview::Collection {
                    filter: "",
                    decode: |response| collection(response, ReviewRecord::Review),
                },
            ),
            ReviewSection::Milestones => (
                "milestones".into(),
                RestReview::Collection {
                    filter: "&state=all",
                    decode: |response| collection(response, ReviewRecord::Milestone),
                },
            ),
            ReviewSection::Notifications => (
                "notifications".into(),
                RestReview::Collection {
                    filter: "&all=true",
                    decode: |response| collection(response, ReviewRecord::Notification),
                },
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
            Self::Threads => THREAD_QUERY,
            Self::ThreadComments { .. } => THREAD_COMMENT_QUERY,
            Self::Checks => CHECK_QUERY,
        }
    }
}

impl RestPage {
    fn parse(cursor: Option<&str>) -> Result<Self, RemoteFailure> {
        cursor
            .unwrap_or("1")
            .parse::<std::num::NonZeroU32>()
            .map(Self)
            .map_err(|_| invalid("invalid REST page cursor"))
    }

    fn next(self) -> Result<Self, RemoteFailure> {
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
    thread: Option<&'a str>,
}

fn collection<Record: serde::de::DeserializeOwned>(
    response: ApiResponse,
    wrap: fn(Record) -> ReviewRecord,
) -> Result<Vec<ReviewRecord>, RemoteFailure> {
    Ok(response
        .into_json::<Vec<Record>>()?
        .into_iter()
        .map(wrap)
        .collect())
}

impl GithubClient {
    async fn read_review_at(
        &self,
        request: ReviewReadRequest,
    ) -> Result<ReviewPage, RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()).with_source(error))?;
        let hostname = request.repository.hostname();
        let (api_request, response) =
            match ReviewOperation::from_section(&request.view, request.number) {
                ReviewOperation::Graph(view) => {
                    let thread = match &view {
                        GraphReview::ThreadComments { thread_node_id } => {
                            Some(thread_node_id.as_str())
                        }
                        _ => None,
                    };
                    let payload = super::GraphQuery {
                        query: view.query(),
                        variables: ReviewVariables {
                            owner: request.repository.owner(),
                            name: request.repository.name(),
                            number: request.number,
                            cursor: request.cursor.as_deref(),
                            thread,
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
                        RestReview::Collection { filter, decode } => (
                            ApiRequest::get(
                                hostname,
                                format!("{prefix}?per_page=100&page={}{filter}", page.0),
                            ),
                            ReviewResponse::Collection(page, decode),
                        ),
                        RestReview::Diff => (
                            ApiRequest::get(hostname, prefix)
                                .with_accept("application/vnd.github.diff"),
                            ReviewResponse::Diff,
                        ),
                    }
                }
            };
        remote_result(
            self.send(api_request, move |api_response| match response {
                ReviewResponse::Diff => {
                    let diff = String::from_utf8(api_response.into_success()?)
                        .map_err(|error| invalid(error.to_string()).with_source(error))?;
                    Ok(ReviewPage {
                        records: vec![ReviewRecord::Diff { diff }],
                        next_cursor: None,
                        complete: true,
                    })
                }
                ReviewResponse::Object(decode) => Ok(ReviewPage {
                    records: vec![decode(api_response)?],
                    next_cursor: None,
                    complete: true,
                }),
                ReviewResponse::Collection(page, decode) => {
                    decode_collection(decode(api_response)?, page)
                }
                ReviewResponse::Graph(view) => decode_graph(api_response, &request, view),
            })
            .await,
        )
    }
}

fn decode_collection(
    records: Vec<ReviewRecord>,
    page: RestPage,
) -> Result<ReviewPage, RemoteFailure> {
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
) -> Result<Option<Fields>, RemoteFailure> {
    Ok(response
        .into_json::<GraphResponse<RepositoryQuery<Fields>>>()?
        .data
        .and_then(|data| data.repository)
        .and_then(|repository| repository.pull_request))
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Threads {
    review_threads: Option<ReviewConnection<ReviewThreadRecord>>,
}

#[derive(Deserialize)]
struct ThreadQuery {
    node: Option<Thread>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Thread {
    pull_request: Option<ThreadParent>,
    comments: Option<ReviewConnection<ThreadComment>>,
}

#[derive(Deserialize)]
struct ThreadParent {
    number: u64,
    repository: ThreadRepository,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ThreadRepository {
    name_with_owner: String,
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
    contexts: Option<ReviewConnection<Check>>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ReviewConnection<Node> {
    nodes: Option<Vec<Node>>,
    page_info: Option<GraphPageInfo>,
}

fn decode_graph(
    response: ApiResponse,
    request: &ReviewReadRequest,
    view: GraphReview,
) -> Result<ReviewPage, RemoteFailure> {
    match view {
        GraphReview::ThreadComments { .. } => {
            let thread = response
                .into_json::<GraphResponse<ThreadQuery>>()?
                .data
                .and_then(|data| data.node)
                .ok_or_else(|| invalid("review thread is missing"))?;
            let parent = thread
                .pull_request
                .ok_or_else(|| invalid("thread parent is missing"))?;
            if parent.number != request.number
                || !parent
                    .repository
                    .name_with_owner
                    .eq_ignore_ascii_case(&request.repository.repository_name())
            {
                return Err(invalid("thread belongs to another pull request"));
            }
            graph_page(thread.comments, ReviewRecord::ThreadComment)
        }
        GraphReview::Threads => graph_page(
            pull_request::<Threads>(response)?.and_then(|fields| fields.review_threads),
            ReviewRecord::Thread,
        ),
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
            graph_page(rollup.contexts, ReviewRecord::Check)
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

fn graph_page<Node>(
    connection: Option<ReviewConnection<Node>>,
    wrap: fn(Node) -> ReviewRecord,
) -> Result<ReviewPage, RemoteFailure> {
    let connection = connection.ok_or_else(|| invalid("GitHub review connection is missing"))?;
    let records = connection
        .nodes
        .ok_or_else(|| invalid("GitHub connection nodes are missing"))?;
    let page = connection
        .page_info
        .ok_or_else(|| invalid("GitHub page completion is missing"))?;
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
        records: records.into_iter().map(wrap).collect(),
        next_cursor,
        complete: !page.has_next_page,
    })
}

fn invalid(message: impl Into<String>) -> RemoteFailure {
    RemoteFailure {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: message.into(),
    }
}

const THREAD_QUERY: &str = "query($owner:String!,$name:String!,$number:Int!,$cursor:String){repository(owner:$owner,name:$name){pullRequest(number:$number){reviewThreads(first:100,after:$cursor){pageInfo{hasNextPage endCursor} nodes{id isResolved isOutdated viewerCanReply viewerCanResolve viewerCanUnresolve path line startLine originalLine originalStartLine diffSide startDiffSide comments(first:1){totalCount pageInfo{hasNextPage endCursor} nodes{id databaseId body viewerDidAuthor path line originalLine startLine originalStartLine diffHunk commit{oid} originalCommit{oid} position createdAt updatedAt url author{login} pullRequestReview{id databaseId state}}}}}}}}";
const THREAD_COMMENT_QUERY: &str = "query($thread:ID!,$cursor:String){node(id:$thread){... on PullRequestReviewThread{pullRequest{number repository{nameWithOwner}} comments(first:100,after:$cursor){pageInfo{hasNextPage endCursor} nodes{id databaseId body viewerDidAuthor path line originalLine startLine originalStartLine diffHunk commit{oid} originalCommit{oid} position createdAt updatedAt url author{login} pullRequestReview{id databaseId state}}}}}}";
const CHECK_QUERY: &str = "query($owner:String!,$name:String!,$number:Int!,$cursor:String){repository(owner:$owner,name:$name){pullRequest(number:$number){commits(last:1){nodes{commit{statusCheckRollup{contexts(first:100,after:$cursor){pageInfo{hasNextPage endCursor} nodes{__typename ... on CheckRun{id name status conclusion detailsUrl startedAt completedAt checkSuite{workflowRun{workflow{name}}}} ... on StatusContext{id context state targetUrl description}}}}}}}}}}";
