use crate::error::{Result, ensure};
use serde::{Deserialize, Deserializer};

use super::{ApiRequest, ApiResponse, GithubClient, diagnostic, remote_result};
use crate::model::{ConversationComment, GithubRepositoryId, IssueDetail};
use crate::remote::{ConversationHead, IssueDetailRequest, RemoteFailure, RemoteFailureKind};

const CONVERSATION_HEAD_QUERY: &str = "
query($owner:String!, $name:String!, $number:Int!) {
  repository(owner:$owner, name:$name) {
    nameWithOwner
    issueOrPullRequest(number:$number) {
      ... on Issue { id number comments(last:1) { nodes { id createdAt } } }
      ... on PullRequest { id number comments(last:1) { nodes { id createdAt } } }
    }
  }
}";

const DETAIL_QUERY: &str = "query($owner:String!,$name:String!,$number:Int!){repository(owner:$owner,name:$name){issue(number:$number){id number title body url state createdAt updatedAt lastEditedAt author{login} milestone{title} labels(first:100){pageInfo{hasNextPage endCursor} nodes{name}} assignees(first:100){pageInfo{hasNextPage endCursor} nodes{login}} projectItems(first:100){pageInfo{hasNextPage endCursor} nodes{project{title} status:fieldValueByName(name:\"Status\"){... on ProjectV2ItemFieldSingleSelectValue{name}}}} comments(first:100){pageInfo{hasNextPage endCursor} nodes{databaseId viewerDidAuthor body createdAt lastEditedAt url author{login}}}}}}";

#[derive(Deserialize)]
struct ConversationData {
    repository: ConversationRepository,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ConversationRepository {
    name_with_owner: String,
    issue_or_pull_request: ConversationParent,
}

#[derive(Deserialize)]
struct ConversationParent {
    id: String,
    number: u64,
    comments: LatestComment,
}

#[derive(Deserialize)]
struct LatestComment {
    nodes: Vec<CommentIdentity>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct CommentIdentity {
    id: String,
    created_at: String,
}

#[derive(Deserialize)]
struct IssueData {
    repository: Option<IssueRepository>,
}

#[derive(Deserialize)]
struct IssueRepository {
    issue: Option<DetailResponse>,
}

#[derive(Deserialize)]
struct ContinuationData<Node> {
    node: Option<Continuation<Node>>,
}

#[derive(Deserialize)]
struct Continuation<Node> {
    page: Option<Connection<Node>>,
}

/// Retain pagination state until every node has been loaded.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Connection<Node> {
    page_info: super::GraphPageInfo,
    pub(super) nodes: Vec<Node>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct DetailResponse {
    id: String,
    number: u64,
    title: String,
    body: String,
    url: String,
    state: String,
    author: Option<Login>,
    created_at: String,
    updated_at: String,
    last_edited_at: Option<String>,
    #[serde(deserialize_with = "nullable_connection")]
    labels: Connection<NamedValue>,
    #[serde(deserialize_with = "nullable_connection")]
    assignees: Connection<Login>,
    milestone: Option<TitledValue>,
    #[serde(deserialize_with = "nullable_connection")]
    project_items: Connection<ProjectItem>,
    #[serde(deserialize_with = "nullable_connection")]
    comments: Connection<CommentResponse>,
}

#[derive(Deserialize)]
struct Login {
    login: String,
}

#[derive(Deserialize)]
struct NamedValue {
    name: String,
}

#[derive(Deserialize)]
struct TitledValue {
    title: String,
}

#[derive(Deserialize)]
struct ProjectItem {
    project: TitledValue,
    status: Option<ProjectStatus>,
}

#[derive(Deserialize)]
struct ProjectStatus {
    name: Option<String>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct CommentResponse {
    database_id: Option<u64>,
    #[serde(default)]
    viewer_did_author: bool,
    body: String,
    author: Option<Login>,
    created_at: String,
    last_edited_at: Option<String>,
    url: String,
}

#[derive(serde::Serialize)]
struct DetailVariables<'a> {
    owner: &'a str,
    name: &'a str,
    number: u64,
}

#[derive(serde::Serialize)]
struct ConnectionVariables<'a> {
    id: &'a str,
    cursor: &'a str,
}

impl GithubClient {
    /// Read the latest top-level comment directly from GitHub, bypassing document caches.
    /// Missing or inconsistent identities fail the read even if the conversation looks empty.
    pub async fn conversation_head(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
    ) -> Result<ConversationHead, RemoteFailure> {
        if number == 0 || i32::try_from(number).is_err() {
            return Err(invalid_response(
                "Invalid GitHub issue or pull request number",
            ));
        }
        let query = super::GraphQuery {
            query: CONVERSATION_HEAD_QUERY,
            variables: DetailVariables {
                owner: repository.owner(),
                name: repository.name(),
                number,
            },
        };
        let request = ApiRequest::graphql(repository.hostname(), &query);
        remote_result(
            self.send(request, |response| {
                decode_conversation_head(response, repository, number)
            })
            .await,
        )
    }

    pub(super) async fn read_detail(
        &self,
        request: IssueDetailRequest,
    ) -> Result<std::result::Result<IssueDetail, RemoteFailure>> {
        ensure!(
            request.number > 0 && request.number <= i32::MAX as u64,
            "invalid GitHub issue number"
        );
        let hostname = request.repository.hostname();
        let payload = super::GraphQuery {
            query: DETAIL_QUERY,
            variables: DetailVariables {
                owner: request.repository.owner(),
                name: request.repository.name(),
                number: request.number,
            },
        };
        let result = self
            .send(ApiRequest::graphql(hostname, &payload), |response| {
                response
                    .into_json::<super::GraphResponse<IssueData>>()?
                    .data
                    .and_then(|data| data.repository)
                    .and_then(|repository| repository.issue)
                    .ok_or_else(|| RemoteFailure {
                        source: None,
                        kind: RemoteFailureKind::NotFound,
                        message: format!("GitHub returned no issue #{}", request.number),
                    })
            })
            .await?;
        let mut issue = match result {
            Ok(issue) => issue,
            Err(failure) => return Ok(Err(failure)),
        };
        if let Err(failure) = self.complete_issue(hostname, &mut issue).await {
            return Ok(Err(failure));
        }
        Ok(decode_detail(issue, &request))
    }

    async fn complete_issue(
        &self,
        hostname: &str,
        issue: &mut DetailResponse,
    ) -> Result<(), RemoteFailure> {
        self.complete_connection(
            hostname,
            &issue.id,
            "Issue",
            "labels",
            "name",
            &mut issue.labels,
        )
        .await?;
        self.complete_connection(
            hostname,
            &issue.id,
            "Issue",
            "assignees",
            "login",
            &mut issue.assignees,
        )
        .await?;
        self.complete_connection(
            hostname,
            &issue.id,
            "Issue",
            "projectItems",
            "project{title} status:fieldValueByName(name:\"Status\"){... on ProjectV2ItemFieldSingleSelectValue{name}}",
            &mut issue.project_items,
        ).await?;
        self.complete_connection(
            hostname,
            &issue.id,
            "Issue",
            "comments",
            "databaseId viewerDidAuthor body createdAt lastEditedAt url author{login}",
            &mut issue.comments,
        )
        .await
    }

    /// The GraphQL alias gives every continuation the same envelope while retaining its node type.
    pub(super) async fn complete_connection<Node: serde::de::DeserializeOwned>(
        &self,
        hostname: &str,
        id: &str,
        object: &str,
        connection: &str,
        selection: &str,
        collection: &mut Connection<Node>,
    ) -> Result<(), RemoteFailure> {
        while collection.page_info.has_next_page {
            let cursor = collection
                .page_info
                .end_cursor
                .as_deref()
                .filter(|cursor| !cursor.is_empty())
                .ok_or_else(|| invalid_response("GitHub incomplete issue page has no cursor"))?;
            let query = format!(
                "query($id:ID!,$cursor:String){{node(id:$id){{... on {object}{{page:{connection}(first:100,after:$cursor){{pageInfo{{hasNextPage endCursor}} nodes{{{selection}}}}}}}}}}}"
            );
            let payload = super::GraphQuery {
                query: &query,
                variables: ConnectionVariables { id, cursor },
            };
            let page = remote_result(
                self.send(ApiRequest::graphql(hostname, &payload), |response| {
                    response
                        .into_json::<super::GraphResponse<ContinuationData<Node>>>()?
                        .data
                        .and_then(|data| data.node)
                        .and_then(|node| node.page)
                        .ok_or_else(|| {
                            invalid_response("GitHub issue continuation page is missing")
                        })
                })
                .await,
            )?;
            collection.nodes.extend(page.nodes);
            collection.page_info = page.page_info;
        }
        Ok(())
    }
}

/// Accept only a complete response for the requested conversation.
fn decode_conversation_head(
    response: ApiResponse,
    repository: &GithubRepositoryId,
    number: u64,
) -> Result<ConversationHead, RemoteFailure> {
    let data = response
        .into_json::<super::GraphResponse<ConversationData>>()?
        .data
        .ok_or_else(|| invalid_response("GitHub omitted conversation data"))?;
    let parent = data.repository.issue_or_pull_request;
    let valid_id = |id: &str| !id.is_empty() && id.bytes().all(|byte| byte.is_ascii_graphic());
    if !data
        .repository
        .name_with_owner
        .eq_ignore_ascii_case(&repository.repository_name())
        || parent.number != number
        || !valid_id(&parent.id)
    {
        return Err(invalid_response(
            "GitHub returned an unexpected issue or pull request",
        ));
    }
    let mut nodes = parent.comments.nodes;
    if nodes.len() > 1
        || nodes.first().is_some_and(|node| {
            !valid_id(&node.id) || node.id == parent.id || node.created_at.trim().is_empty()
        })
    {
        return Err(invalid_response(
            "GitHub returned an invalid latest comment",
        ));
    }
    let (latest_id, latest_created_at) = nodes.pop().map(|node| (node.id, node.created_at)).unzip();
    Ok(ConversationHead {
        parent_node_id: parent.id,
        latest_id,
        latest_created_at,
    })
}

fn decode_detail(
    response: DetailResponse,
    request: &IssueDetailRequest,
) -> std::result::Result<IssueDetail, RemoteFailure> {
    let repository = request.repository.repository_name();
    let expected_url = format!(
        "https://{}/{}/issues/{}",
        request.repository.hostname(),
        repository,
        request.number
    );
    if response.number != request.number
        || response.id.is_empty()
        || response.id.len() > 256
        || !response.id.bytes().all(|byte| byte.is_ascii_graphic())
        || !response.url.eq_ignore_ascii_case(&expected_url)
        || !matches!(response.state.as_str(), "OPEN" | "CLOSED")
        || response.title.trim().is_empty()
        || response.created_at.is_empty()
        || response.updated_at.is_empty()
    {
        return Err(invalid_response(
            "GitHub issue detail has invalid identity, state, title, or timestamps",
        ));
    }
    let mut comments = Vec::with_capacity(response.comments.nodes.len());
    for comment in response.comments.nodes {
        let Some((source, anchor)) = comment.url.split_once("#issuecomment-") else {
            return Err(invalid_response(
                "GitHub issue comment omits its source anchor",
            ));
        };
        if !source.eq_ignore_ascii_case(&expected_url)
            || anchor.is_empty()
            || !anchor.bytes().all(|byte| byte.is_ascii_digit())
            || comment.created_at.is_empty()
        {
            return Err(invalid_response(
                "GitHub issue comment has an invalid source anchor or timestamp",
            ));
        }
        comments.push(ConversationComment {
            editable_id: comment
                .database_id
                .filter(|id| *id > 0 && comment.viewer_did_author),
            body: comment.body,
            author: comment
                .author
                .map_or_else(String::new, |author| author.login),
            created_at: comment.created_at,
            updated_at: comment.last_edited_at.unwrap_or_default(),
            url: comment.url,
        });
    }
    let mut projects = Vec::new();
    for item in response.project_items.nodes {
        let project = item.project;
        let status = item
            .status
            .and_then(|status| status.name)
            .unwrap_or_default();
        if project.title.is_empty() {
            continue;
        }
        let name = if status.is_empty() {
            project.title
        } else {
            format!("{} ({status})", project.title)
        };
        if !projects.contains(&name) {
            projects.push(name);
        }
    }
    Ok(IssueDetail {
        kind: "issue".into(),
        node_id: response.id,
        repo: repository,
        number: response.number,
        title: response.title,
        body: response.body,
        url: response.url,
        state: response.state,
        author: response
            .author
            .map_or_else(String::new, |author| author.login),
        created_at: response.created_at,
        updated_at: response.updated_at,
        body_edited: response.last_edited_at.is_some(),
        labels: response
            .labels
            .nodes
            .into_iter()
            .map(|label| label.name)
            .filter(|name| !name.is_empty())
            .collect(),
        assignees: response
            .assignees
            .nodes
            .into_iter()
            .map(|assignee| assignee.login)
            .filter(|login| !login.is_empty())
            .collect(),
        milestone: response
            .milestone
            .map_or_else(String::new, |milestone| milestone.title),
        projects,
        comments_count: comments.len(),
        comments,
        subscription: String::new(),
        is_draft: false,
    })
}

fn invalid_response(message: &str) -> RemoteFailure {
    RemoteFailure {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: diagnostic(message),
    }
}

fn nullable_connection<'input, Node: Deserialize<'input>, Decoder: Deserializer<'input>>(
    deserializer: Decoder,
) -> Result<Connection<Node>, Decoder::Error> {
    Ok(
        Option::<Connection<Node>>::deserialize(deserializer)?.unwrap_or_else(|| Connection {
            page_info: super::GraphPageInfo {
                has_next_page: false,
                end_cursor: None,
            },
            nodes: Vec::new(),
        }),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    const EMPTY: &str = r#"{"data":{"repository":{"nameWithOwner":"Owner/Repo",
        "issueOrPullRequest":{"id":"parent","number":7,"comments":{"nodes":[]}}}}}"#;
    const COMMENT: &str = r#"{"id":"IC_latest","createdAt":"2026-12-15T09:20:21Z"}"#;

    // The public read requires gh credentials and HTTPS. Feed the private decoder wire
    // bytes so missing, null and partial comment connections cannot masquerade as empty.
    fn read(body: &str) -> Result<ConversationHead, RemoteFailure> {
        let repository = GithubRepositoryId::new("github.com", "owner", "repo").unwrap();
        let response = ApiResponse {
            status: reqwest::StatusCode::OK,
            headers: Default::default(),
            graphql: true,
            body: body.as_bytes().to_vec(),
        };
        decode_conversation_head(response, &repository, 7)
    }

    #[test]
    fn only_an_explicit_empty_comment_list_means_no_latest_comment() {
        let empty = read(EMPTY).unwrap();
        assert_eq!((empty.latest_id, empty.latest_created_at), (None, None));
        let one = EMPTY.replace("[]", &format!("[{COMMENT}]"));
        let head = read(&one).unwrap();
        assert_eq!(head.parent_node_id, "parent");
        assert_eq!(head.latest_id.as_deref(), Some("IC_latest"));
        assert_eq!(
            head.latest_created_at.as_deref(),
            Some("2026-12-15T09:20:21Z")
        );
        assert!(read(&one.replace("IC_latest", "")).is_err());
        assert!(read(&one.replace("2026-12-15T09:20:21Z", " ")).is_err());
        assert!(read(&EMPTY.replace("[]", &format!("[{COMMENT},{COMMENT}]"))).is_err());
        for nodes in ["null", "[null]", r#"[{"id":"comment"}]"#] {
            assert!(read(&EMPTY.replace("[]", nodes)).is_err());
        }
        assert!(read(&EMPTY.replace(r#"{"nodes":[]}"#, "null")).is_err());
        assert!(read(&EMPTY.replace(r#""nodes":[]"#, "")).is_err());
    }

    #[test]
    fn an_empty_list_cannot_hide_parent_mismatches_or_graphql_errors() {
        assert!(read(&EMPTY.replace("Owner/Repo", "Other/Repo")).is_err());
        assert!(read(&EMPTY.replace('7', "8")).is_err());
        assert!(read(&EMPTY.replace("parent", " ")).is_err());
        let partial = EMPTY.replace(
            r#""data":"#,
            r#""errors":[{"type":"RATE_LIMITED","message":"limit"}],"data":"#,
        );
        assert_eq!(
            read(&partial).unwrap_err().kind,
            RemoteFailureKind::RateLimited
        );
    }
}
