use super::{
    ApiRequest, ApiResponse, GithubClient, GraphPageInfo, GraphQuery, GraphResponse,
    IssuePage, IssuePageRequest, RemoteError, RemoteFailureKind, detail, projects,
};
use crate::error::{Context, Result, ensure};
use crate::model::{
    ClosedIssue, IssueMetadata, IssueRecord, LabelRecord, ProjectValue, ProjectValueKind, SyncScope,
};
use serde::{Deserialize, Serialize};

const ISSUE_QUERY: &str = r#"query($owner:String!, $name:String!, $states:[IssueState!], $cursor:String,
  $since:DateTime, $closedCursor:String, $includeOpen:Boolean!, $includeClosed:Boolean!) {
  rateLimit { remaining }
  repository(owner:$owner, name:$name) {
    openIssues: issues(first:100, after:$cursor, filterBy:{states:$states, since:$since},
      orderBy:{field:UPDATED_AT, direction:DESC}) @include(if:$includeOpen) {
      totalCount pageInfo { hasNextPage endCursor }
      nodes {
        id number title body state stateReason url createdAt updatedAt lastEditedAt
        author { login } assignees(first:100) { pageInfo { hasNextPage endCursor } nodes { login } }
        milestone { title } issueType { name } comments { totalCount }
        parent { number } subIssues { totalCount }
        labels(first:100) { pageInfo { hasNextPage endCursor } nodes { name color description } }
        projectItems(first:10) { pageInfo { hasNextPage endCursor } nodes { PROJECT_SELECTION } }
      }
    }
    closedIssues: issues(first:100, after:$closedCursor, filterBy:{states:[CLOSED], since:$since},
      orderBy:{field:UPDATED_AT, direction:DESC}) @include(if:$includeClosed) {
      totalCount pageInfo { hasNextPage endCursor }
      nodes { number updatedAt }
    }
  }
}"#;

const INDEX_FIELDS: &str = "
  __typename
  ... on ProjectV2ItemFieldValueCommon { field { ... on ProjectV2FieldCommon { id name } } }
  ... on ProjectV2ItemFieldTextValue { text }
  ... on ProjectV2ItemFieldNumberValue { number }
  ... on ProjectV2ItemFieldDateValue { date }
  ... on ProjectV2ItemFieldSingleSelectValue { optionId name }
  ... on ProjectV2ItemFieldIterationValue { iterationId title }";
const MULTIPLE: &str = "... on ProjectV2ItemFieldMultiSelectValue { options { id name } }";
const INDEX_PROJECT: &str = "
  id project { id title number owner { ... on Organization { login } ... on User { login } } }
  fieldValues(first:30) { pageInfo { hasNextPage endCursor } nodes { FIELD_SELECTION } }";

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct IssuePageVariables<'a> {
    owner: &'a str,
    name: &'a str,
    states: &'a [&'a str],
    cursor: Option<&'a str>,
    closed_cursor: Option<&'a str>,
    since: Option<&'a str>,
    include_open: bool,
    include_closed: bool,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct GraphData {
    repository: Option<GraphRepository>,
    rate_limit: Option<GraphRateLimit>,
}

#[derive(Deserialize)]
struct GraphRateLimit {
    remaining: u64,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct GraphRepository {
    open_issues: Option<GraphConnection<GraphIssue>>,
    closed_issues: Option<GraphConnection<ClosedIssue>>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct GraphConnection<T> {
    total_count: u64,
    page_info: GraphPageInfo,
    nodes: Vec<T>,
}

impl<T> GraphConnection<T> {
    fn next_cursor(&self) -> std::result::Result<Option<String>, RemoteError> {
        if !self.page_info.has_next_page {
            return Ok(None);
        }
        match &self.page_info.end_cursor {
            Some(cursor) if !cursor.is_empty() && !self.nodes.is_empty() => {
                Ok(Some(cursor.clone()))
            }
            _ => Err(RemoteError {
                source: None,
                kind: RemoteFailureKind::InvalidResponse,
                message: "GitHub issue pagination omits a valid next cursor or records".into(),
            }),
        }
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct GraphIssue {
    id: Option<String>,
    body: Option<String>,
    last_edited_at: Option<String>,
    state_reason: Option<String>,
    author: Option<IssueLogin>,
    assignees: Option<detail::Connection<IssueLogin>>,
    issue_type: Option<IssueName>,
    milestone: Option<IssueMilestone>,
    project_items: Option<detail::Connection<IssueProject>>,
    comments: Option<IssueCount>,
    parent: Option<IssueParent>,
    sub_issues: Option<IssueCount>,
    number: u64,
    title: String,
    state: String,
    url: String,
    created_at: String,
    updated_at: String,
    labels: detail::Connection<LabelRecord>,
}

#[derive(Deserialize)]
struct IssueLogin {
    login: String,
}

#[derive(Deserialize)]
struct IssueName {
    name: String,
}

#[derive(Deserialize)]
struct IssueMilestone {
    title: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct IssueProject {
    id: String,
    project: ProjectIdentity,
    field_values: detail::Connection<IndexedField>,
}

#[derive(Deserialize)]
struct ProjectIdentity {
    id: String,
    title: String,
    number: u64,
    owner: Option<IssueLogin>,
}

#[derive(Deserialize)]
struct FieldIdentity {
    id: String,
    name: String,
}

#[derive(Deserialize)]
struct IndexedField {
    field: Option<FieldIdentity>,
    #[serde(flatten)]
    value: IndexedValue,
}

#[derive(Deserialize)]
#[serde(tag = "__typename")]
enum IndexedValue {
    ProjectV2ItemFieldTextValue {
        text: String,
    },
    ProjectV2ItemFieldNumberValue {
        number: f64,
    },
    ProjectV2ItemFieldDateValue {
        date: String,
    },
    ProjectV2ItemFieldSingleSelectValue {
        #[serde(rename = "optionId")]
        id: String,
        name: String,
    },
    ProjectV2ItemFieldIterationValue {
        #[serde(rename = "iterationId")]
        id: String,
        title: String,
    },
    ProjectV2ItemFieldMultiSelectValue {
        options: Vec<FieldIdentity>,
    },
    #[serde(other)]
    Other,
}

impl IndexedField {
    fn append(&self, fields: &mut Vec<ProjectValue>) {
        let Some(field) = &self.field else { return };
        let mut add = |kind| {
            fields.push(ProjectValue {
                name: field.name.clone(),
                id: field.id.clone(),
                kind,
            })
        };
        use IndexedValue::*;
        use ProjectValueKind::*;
        match &self.value {
            ProjectV2ItemFieldTextValue { text } => add(Text(text.clone())),
            ProjectV2ItemFieldNumberValue { number } => add(Number(*number)),
            ProjectV2ItemFieldDateValue { date } => add(Date(date.clone())),
            ProjectV2ItemFieldSingleSelectValue { id, name } => add(SingleSelect {
                id: id.clone(),
                name: name.clone(),
            }),
            ProjectV2ItemFieldIterationValue { id, title } => add(Iteration {
                id: id.clone(),
                name: title.clone(),
            }),
            ProjectV2ItemFieldMultiSelectValue { options } => {
                for option in options {
                    add(MultiSelect {
                        id: option.id.clone(),
                        name: option.name.clone(),
                    });
                }
            }
            Other => {}
        }
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct IssueCount {
    total_count: usize,
}

#[derive(Deserialize)]
struct IssueParent {
    number: u64,
}

impl GraphIssue {
    fn metadata(&self) -> Option<IssueMetadata> {
        let mut metadata = IssueMetadata {
            node_id: self.id.clone()?,
            author: self
                .author
                .as_ref()
                .map(|a| a.login.clone())
                .unwrap_or_default(),
            milestone: self
                .milestone
                .as_ref()
                .map(|m| m.title.clone())
                .unwrap_or_default(),
            issue_type: self
                .issue_type
                .as_ref()
                .map(|t| t.name.clone())
                .unwrap_or_default(),
            body_edited: self.last_edited_at.is_some(),
            comments_count: self.comments.as_ref().map_or(0, |c| c.total_count),
            state_reason: self.state_reason.clone(),
            parent: self.parent.as_ref().map(|p| p.number),
            sub_issues_count: self.sub_issues.as_ref().map_or(0, |c| c.total_count),
            ..IssueMetadata::default()
        };
        if let Some(users) = &self.assignees {
            metadata.assignees = users.nodes.iter().map(|user| user.login.clone()).collect();
        }
        if let Some(items) = &self.project_items {
            for item in &items.nodes {
                let project = &item.project;
                if let Some(owner) = &project.owner {
                    metadata
                        .projects
                        .push(format!("{}/{}", owner.login, project.number));
                    let mut fields = Vec::new();
                    for field in &item.field_values.nodes {
                        field.append(&mut fields);
                    }
                    metadata.memberships.push(crate::model::IssueProject {
                        item_id: item.id.clone(),
                        project_id: project.id.clone(),
                        owner: owner.login.clone(),
                        number: project.number,
                        title: project.title.clone(),
                        fields,
                    });
                }
                metadata.project_titles.push(project.title.clone());
            }
        }
        Some(metadata)
    }
}

pub(super) async fn read_page(
    client: &GithubClient,
    request: IssuePageRequest,
) -> Result<std::result::Result<IssuePage, RemoteError>> {
    ensure!(
        request
            .cursor
            .as_ref()
            .is_none_or(|cursor| !cursor.is_empty()),
        "GitHub cursor must not be empty"
    );
    let name = request.repository.repository_name();
    let (owner, repository) = name
        .split_once('/')
        .context("GitHub repository identity omits its owner")?;
    let states: &[&str] = if !request.incremental && matches!(request.scope, SyncScope::All) {
        &["OPEN", "CLOSED"]
    } else {
        &["OPEN"]
    };
    let mut fields = format!("{INDEX_FIELDS} {MULTIPLE}");
    let mut project = INDEX_PROJECT.replace("FIELD_SELECTION", &fields);
    let mut query = ISSUE_QUERY.replace("PROJECT_SELECTION", &project);
    let hostname = request.repository.hostname();
    let response = loop {
        let payload = GraphQuery {
            query: &query,
            variables: IssuePageVariables {
                owner,
                name: repository,
                states,
                cursor: request.cursor.as_deref(),
                closed_cursor: request.closed_cursor.as_deref(),
                since: request.since.as_deref(),
                include_open: request.include_open,
                include_closed: request.include_closed,
            },
        };
        let response = match client
            .send(ApiRequest::graphql(hostname, &payload), Ok)
            .await?
        {
            Ok(response) => response,
            Err(error) => return Ok(Err(error)),
        };
        if fields != INDEX_FIELDS && projects::unsupported_multi_select(&response) {
            fields = INDEX_FIELDS.into();
            project = INDEX_PROJECT.replace("FIELD_SELECTION", &fields);
            query = ISSUE_QUERY.replace("PROJECT_SELECTION", &project);
            continue;
        }
        break response;
    };
    Ok(decode_page(client, response, &request, &project, &fields).await)
}

async fn decode_page(
    client: &GithubClient,
    response: ApiResponse,
    request: &IssuePageRequest,
    project: &str,
    fields: &str,
) -> std::result::Result<IssuePage, RemoteError> {
    let repository = request.repository.repository_name();
    let hostname = request.repository.hostname();
    let response: GraphResponse<GraphData> = response.into_json()?;
    let data = response.data.ok_or_else(|| RemoteError {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: "GitHub returned no GraphQL data".into(),
    })?;
    let connection = data.repository.ok_or_else(|| RemoteError {
        source: None,
        kind: RemoteFailureKind::NotFound,
        message: "GitHub returned no repository".into(),
    })?;
    let mut open = connection.open_issues;
    let closed = connection.closed_issues;
    if open.is_some() != request.include_open || closed.is_some() != request.include_closed {
        return Err(RemoteError {
            source: None,
            kind: RemoteFailureKind::InvalidResponse,
            message: "GitHub returned incomplete issue connections".into(),
        });
    }
    let next_cursor = open
        .as_ref()
        .map(GraphConnection::next_cursor)
        .transpose()?
        .flatten();
    let next_closed_cursor = closed
        .as_ref()
        .map(GraphConnection::next_cursor)
        .transpose()?
        .flatten();
    let total_count = open
        .as_ref()
        .map(|page| page.total_count + closed.as_ref().map_or(0, |page| page.total_count));
    for issue in open.iter_mut().flat_map(|page| &mut page.nodes) {
        let Some(id) = issue.id.as_deref() else {
            return Err(RemoteError {
                source: None,
                kind: RemoteFailureKind::InvalidResponse,
                message: "Missing issue node ID".into(),
            });
        };
        detail::complete_connection(client,
                hostname,
                id,
                "Issue",
                "labels",
                "name color description",
                &mut issue.labels,
            )
            .await?;
        if let Some(users) = &mut issue.assignees {
            detail::complete_connection(client, hostname, id, "Issue", "assignees", "login", users)
                .await?;
        }
        if let Some(items) = &mut issue.project_items {
            detail::complete_connection(client, hostname, id, "Issue", "projectItems", project, items)
                .await?;
            for item in &mut items.nodes {
                detail::complete_connection(client,
                        hostname,
                        &item.id,
                        "ProjectV2Item",
                        "fieldValues",
                        fields,
                        &mut item.field_values,
                    )
                    .await?;
            }
        }
    }
    let issues = open
        .into_iter()
        .flat_map(|page| page.nodes)
        .map(|issue| IssueRecord {
            metadata: issue.metadata(),
            repo: repository.clone(),
            number: issue.number,
            title: issue.title,
            state: issue.state,
            url: issue.url,
            created_at: Some(issue.created_at),
            updated_at: Some(issue.updated_at),
            body: issue.body,
            labels: issue.labels.nodes,
        })
        .collect();
    Ok(IssuePage {
        issues,
        closed: closed.map(|page| page.nodes).unwrap_or_default(),
        next_closed_cursor,
        next_cursor,
        total_count,
        rate_remaining: data.rate_limit.map(|rate| rate.remaining),
    })
}
