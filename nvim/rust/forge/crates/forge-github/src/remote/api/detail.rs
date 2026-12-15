use crate::error::{Result, ensure};
use serde::{Deserialize, Deserializer};

use super::{ApiRequest, GithubClient, diagnostic, remote_result};
use crate::model::{ConversationComment, IssueDetail};
use crate::remote::{IssueDetailRequest, RemoteFailure, RemoteFailureKind};

const DETAIL_QUERY: &str = "query($owner:String!,$name:String!,$number:Int!){repository(owner:$owner,name:$name){issue(number:$number){id number title body url state createdAt updatedAt lastEditedAt author{login} milestone{title} labels(first:100){pageInfo{hasNextPage endCursor} nodes{name}} assignees(first:100){pageInfo{hasNextPage endCursor} nodes{login}} projectItems(first:100){pageInfo{hasNextPage endCursor} nodes{project{title} status:fieldValueByName(name:\"Status\"){... on ProjectV2ItemFieldSingleSelectValue{name}}}} comments(first:100){pageInfo{hasNextPage endCursor} nodes{databaseId viewerDidAuthor body createdAt lastEditedAt url author{login}}}}}}";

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
