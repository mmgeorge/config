//! Read Projects v2 memberships and candidate projects for a single issue or PR.

use std::collections::{HashMap, HashSet};

use serde::{Deserialize, Serialize};

use super::detail::Connection;
use super::review_mutation::invalid;
use super::{
    ApiRequest, ApiResponse, GithubClient, GraphFailures, GraphQuery, GraphResponse, remote_result,
};
use crate::model::GithubRepositoryId;
use crate::remote::{RemoteError, RemoteFailureKind};

const FIELDS: &str = r"
  ... on ProjectV2FieldCommon { id name dataType }
  ... on ProjectV2SingleSelectField { options { id name } }
  ... on ProjectV2IterationField {
    configuration {
      iterations { id name:title }
      completedIterations { id name:title }
    }
  }";
const VALUES: &str = r"
  __typename
  ... on ProjectV2ItemFieldValueCommon { field { ... on ProjectV2FieldCommon { id } } }
  ... on ProjectV2ItemFieldTextValue { text }
  ... on ProjectV2ItemFieldNumberValue { number }
  ... on ProjectV2ItemFieldDateValue { date }
  ... on ProjectV2ItemFieldSingleSelectValue { optionId }
  ... on ProjectV2ItemFieldIterationValue { iterationId }";
const MULTI_FIELD: &str = "... on ProjectV2MultiSelectField { multiSelectOptions { id name } }";
const MULTI_VALUE: &str = "... on ProjectV2ItemFieldMultiSelectValue { options { id } }";

/// A scalar or a list of selected option IDs, encoded directly for the input picker.
#[derive(Debug, Deserialize, Serialize, PartialEq)]
#[serde(untagged)]
pub enum FieldValue {
    /// Text, formatted number, date, or single choice ID.
    Scalar(String),
    /// IDs of all selected choices in GitHub's order.
    Multiple(Vec<String>),
}

/// Visible memberships followed by open projects available for assignment.
#[derive(Debug, Serialize)]
pub struct Projects {
    /// Issue or PR node used for adding an item.
    pub(crate) content_id: String,
    /// Unique projects in membership, repository and owner order.
    pub(crate) projects: Vec<Project>,
}

impl Projects {
    pub(crate) fn membership(&self, project_id: &str) -> Option<(&Project, &str)> {
        let project = self
            .projects
            .iter()
            .find(|project| project.id == project_id)?;
        Some((project, project.item_id.as_deref()?))
    }
}

/// One project and its writable field definitions.
#[derive(Debug, Serialize)]
pub(crate) struct Project {
    /// GitHub project node.
    pub(crate) id: String,
    /// Display title, which may overlap another project's title.
    pub(crate) title: String,
    /// Membership node when the content already belongs to this project.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) item_id: Option<String>,
    /// Field values are unset for projects awaiting assignment.
    pub(crate) fields: Vec<Field>,
}

impl Project {
    pub(crate) fn field(&self, field_id: &str) -> Result<&Field, RemoteError> {
        self.fields
            .iter()
            .find(|field| field.id == field_id)
            .ok_or_else(|| {
                invalid("GitHub did not supply the project field needed to verify the edit")
            })
    }
}

/// A field supported by updateProjectV2ItemFieldValue.
#[derive(Debug, Serialize)]
pub(crate) struct Field {
    /// Project field node.
    pub(crate) id: String,
    /// Human-readable field label.
    pub(crate) name: String,
    /// Serialized scalar type or choice list.
    #[serde(flatten)]
    kind: Kind,
    /// Existing field content, if set.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) value: Option<FieldValue>,
}

impl Field {
    pub(crate) fn same_value(
        &self,
        remote_value: Option<&FieldValue>,
        baseline: Option<&FieldValue>,
    ) -> bool {
        match (&self.kind, remote_value, baseline) {
            (Kind::Number, Some(FieldValue::Scalar(left)), Some(FieldValue::Scalar(right))) => left
                .parse::<f64>()
                .ok()
                .zip(right.parse::<f64>().ok())
                .is_some_and(|(a, b)| a == b),
            (
                Kind::MultiSelect { .. },
                Some(FieldValue::Multiple(left)),
                Some(FieldValue::Multiple(right)),
            ) => left.iter().collect::<HashSet<_>>() == right.iter().collect::<HashSet<_>>(),
            _ => remote_value == baseline,
        }
    }
}

#[derive(Clone, Copy, PartialEq)]
enum ProjectRead {
    Picker,
    WriteEvidence,
}

#[derive(Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum Kind {
    Text,
    Date,
    Number,
    SingleSelect { options: Vec<Choice> },
    MultiSelect { options: Vec<Choice> },
    Iteration { options: Vec<Choice> },
}

#[derive(Debug, Deserialize, Serialize)]
struct Choice {
    id: String,
    name: String,
}

#[derive(Serialize)]
struct Variables<'a> {
    owner: &'a str,
    name: &'a str,
    number: u64,
}

#[derive(Deserialize)]
struct Data {
    repository: Option<Repository>,
}

#[derive(Deserialize)]
struct Repository {
    #[serde(rename = "issueOrPullRequest")]
    content: Option<Content>,
    id: String,
    owner: Option<Catalog>,
    #[serde(rename = "projectsV2")]
    linked: Option<Connection<Option<Definition>>>,
}

#[derive(Deserialize)]
struct Catalog {
    id: String,
    #[serde(rename = "projectsV2")]
    projects: Connection<Option<Definition>>,
}

#[derive(Deserialize)]
struct Content {
    id: String,
    #[serde(rename = "__typename")]
    object: String,
    #[serde(rename = "projectItems")]
    items: Option<Connection<Option<Item>>>,
}

#[derive(Deserialize)]
struct Item {
    id: String,
    project: Definition,
    #[serde(rename = "fieldValues")]
    values: Connection<Option<ValueNode>>,
}

#[derive(Deserialize)]
struct Definition {
    id: String,
    title: String,
    closed: bool,
    fields: Connection<Option<FieldNode>>,
}

#[derive(Deserialize)]
struct FieldNode {
    id: String,
    name: String,
    #[serde(flatten)]
    definition: FieldType,
}

#[derive(Deserialize)]
#[serde(tag = "dataType", rename_all = "SCREAMING_SNAKE_CASE")]
enum FieldType {
    Text,
    Date,
    Number,
    SingleSelect {
        options: Vec<Choice>,
    },
    MultiSelect {
        #[serde(rename = "multiSelectOptions")]
        options: Option<Vec<Choice>>,
    },
    Iteration {
        configuration: Iterations,
    },
    #[serde(other)]
    Unsupported,
}

#[derive(Deserialize)]
struct Iterations {
    iterations: Vec<Choice>,
    #[serde(rename = "completedIterations")]
    completed: Vec<Choice>,
}

#[derive(Deserialize)]
struct ValueNode {
    field: Option<FieldReference>,
    text: Option<String>,
    number: Option<f64>,
    date: Option<String>,
    #[serde(rename = "optionId")]
    option: Option<String>,
    options: Option<Vec<FieldReference>>,
    #[serde(rename = "iterationId")]
    iteration: Option<String>,
}

#[derive(Deserialize)]
struct FieldReference {
    id: String,
}

#[derive(Deserialize)]
struct SchemaErrors {
    errors: Vec<SchemaError>,
}

#[derive(Deserialize)]
struct SchemaError {
    extensions: SchemaExtension,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct SchemaExtension {
    code: String,
    type_name: Option<String>,
    field_name: Option<String>,
}

impl GithubClient {
    /// Load memberships, including closed projects, and the repository and owner catalogs.
    /// Credentials without project scope can still identify the issue or PR.
    pub async fn projects(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
    ) -> Result<Projects, RemoteError> {
        self.read_projects(repository, number, ProjectRead::Picker)
            .await
    }

    /// Load authoritative project memberships and field values after a write.
    pub(crate) async fn projects_for_write(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
    ) -> Result<Projects, RemoteError> {
        self.read_projects(repository, number, ProjectRead::WriteEvidence)
            .await
    }

    async fn read_projects(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
        purpose: ProjectRead,
    ) -> Result<Projects, RemoteError> {
        if number == 0 || i32::try_from(number).is_err() {
            return Err(invalid("Invalid GitHub issue or pull request number"));
        }
        let host = repository.hostname();
        let mut fields = format!("{FIELDS} {MULTI_FIELD}");
        let mut values = format!("{VALUES} {MULTI_VALUE}");
        let request = |query: &str| {
            ApiRequest::graphql(
                host,
                &GraphQuery {
                    query,
                    variables: Variables {
                        owner: repository.owner(),
                        name: repository.name(),
                        number,
                    },
                },
            )
        };
        let (project, item, data) = loop {
            let project = format!("id title closed {}", connection("fields", &fields));
            let item = format!(
                "id project {{ {project} }} {}",
                connection("fieldValues", &values)
            );
            let items = connection("projectItems", &item);
            let catalog = connection("projectsV2", &project);
            let query = format!(
                "query($owner:String!, $name:String!, $number:Int!) {{
              repository(owner:$owner, name:$name) {{
                id {catalog}
                owner {{ ... on ProjectV2Owner {{ id {catalog} }} }}
                issueOrPullRequest(number:$number) {{
                  __typename
                  ... on Issue {{ id {items} }}
                  ... on PullRequest {{ id {items} }}
                }}
              }}
            }}"
            );
            let response = remote_result(self.send(request(&query), Ok).await)?;
            if fields != FIELDS && unsupported_multi_select(&response) {
                fields = FIELDS.into();
                values = VALUES.into();
                continue;
            }
            let decoded = if purpose == ProjectRead::WriteEvidence {
                response
                    .into_json::<GraphResponse<Data>>()?
                    .data
                    .map(Some)
                    .ok_or_else(|| invalid("GitHub omitted project evidence"))?
            } else {
                decode(response)?
            };
            break (project, item, decoded);
        };
        let data = match data {
            Some(data) => data,
            None => {
                // GitHub can reject the whole query during scope validation, before resolving id.
                let identity = request(
                    "query($owner:String!, $name:String!, $number:Int!) {
                  repository(owner:$owner, name:$name) {
                    id issueOrPullRequest(number:$number) { __typename ... on Node { id } }
                  }
                }",
                );
                remote_result(
                    self.send(identity, |response| {
                        response.into_json::<GraphResponse<Data>>()
                    })
                    .await,
                )?
                .data
                .ok_or_else(|| invalid("GitHub omitted the issue or PR identity"))?
            }
        };
        let missing = || RemoteError {
            kind: RemoteFailureKind::NotFound,
            message: format!("GitHub returned no issue or PR #{number}"),
            source: None,
        };
        let mut repository = data.repository.ok_or_else(missing)?;
        let mut content = repository.content.ok_or_else(missing)?;
        if !matches!(content.object.as_str(), "Issue" | "PullRequest") || content.id.is_empty() {
            return Err(invalid("Invalid GitHub issue or PR identity"));
        }
        let mut result = Projects {
            content_id: content.id,
            projects: Vec::new(),
        };
        let mut seen = HashSet::new();
        if purpose == ProjectRead::WriteEvidence && content.items.is_none() {
            return Err(invalid("GitHub omitted project memberships"));
        }
        if let Some(items) = &mut content.items {
            self.complete_connection(
                host,
                &result.content_id,
                &content.object,
                "projectItems",
                &item,
                items,
            )
            .await?;
            require_complete_nodes(purpose, &items.nodes)?;
            for mut membership in items.nodes.drain(..).flatten() {
                if !seen.insert(membership.project.id.clone()) {
                    if purpose == ProjectRead::WriteEvidence {
                        return Err(invalid("GitHub returned ambiguous project membership"));
                    }
                    continue;
                }
                self.complete_connection(
                    host,
                    &membership.id,
                    "ProjectV2Item",
                    "fieldValues",
                    &values,
                    &mut membership.values,
                )
                .await?;
                require_complete_nodes(purpose, &membership.values.nodes)?;
                let mut values = HashMap::new();
                for mut value in membership.values.nodes.into_iter().flatten() {
                    let Some(reference) = value.field.take() else {
                        if purpose == ProjectRead::WriteEvidence {
                            return Err(invalid("GitHub omitted a project value's field identity"));
                        }
                        continue;
                    };
                    if values.insert(reference.id, value).is_some()
                        && purpose == ProjectRead::WriteEvidence
                    {
                        return Err(invalid("GitHub returned ambiguous project field values"));
                    }
                }
                result.projects.push(
                    self.read_project(
                        host,
                        &fields,
                        membership.project,
                        Some(membership.id),
                        values,
                        purpose,
                    )
                    .await?,
                );
            }
        }
        let mut available = Vec::new();
        if let Some(linked) = &mut repository.linked {
            self.complete_connection(
                host,
                &repository.id,
                "Repository",
                "projectsV2",
                &project,
                linked,
            )
            .await?;
            available.append(&mut linked.nodes);
        }
        if let Some(mut owner) = repository.owner {
            self.complete_connection(
                host,
                &owner.id,
                "ProjectV2Owner",
                "projectsV2",
                &project,
                &mut owner.projects,
            )
            .await?;
            available.append(&mut owner.projects.nodes);
        }
        for candidate in available
            .into_iter()
            .flatten()
            .filter(|candidate| !candidate.closed && seen.insert(candidate.id.clone()))
        {
            result.projects.push(
                self.read_project(host, &fields, candidate, None, HashMap::new(), purpose)
                    .await?,
            );
        }
        Ok(result)
    }

    /// Resolve field pages only for projects retained after deduplication.
    async fn read_project(
        &self,
        host: &str,
        selection: &str,
        mut project: Definition,
        item_id: Option<String>,
        mut values: HashMap<String, ValueNode>,
        purpose: ProjectRead,
    ) -> Result<Project, RemoteError> {
        self.complete_connection(
            host,
            &project.id,
            "ProjectV2",
            "fields",
            selection,
            &mut project.fields,
        )
        .await?;
        require_complete_nodes(purpose, &project.fields.nodes)?;
        let mut fields = Vec::new();
        let mut seen = HashSet::new();
        for field in project.fields.nodes.into_iter().flatten() {
            if purpose == ProjectRead::WriteEvidence && !seen.insert(field.id.clone()) {
                return Err(invalid("GitHub returned ambiguous project fields"));
            }
            let value = values.remove(&field.id);
            let had_value = value.is_some();
            if let Some(field) = field.resolve(value) {
                if purpose == ProjectRead::WriteEvidence && had_value && field.value.is_none() {
                    return Err(invalid("GitHub omitted the value of a project field"));
                }
                fields.push(field);
            }
        }
        Ok(Project {
            id: project.id,
            title: project.title,
            item_id,
            fields,
        })
    }
}

impl FieldNode {
    /// Match item values to the field's storage type and omit issue-owned fields.
    fn resolve(self, value: Option<ValueNode>) -> Option<Field> {
        let (kind, value) = match self.definition {
            FieldType::Unsupported => return None,
            FieldType::Text => (Kind::Text, value.and_then(|v| v.text)),
            FieldType::Date => (Kind::Date, value.and_then(|v| v.date)),
            FieldType::Number => (
                Kind::Number,
                value.and_then(|v| v.number).map(|n| n.to_string()),
            ),
            FieldType::SingleSelect { options } => {
                (Kind::SingleSelect { options }, value.and_then(|v| v.option))
            }
            FieldType::MultiSelect { options } => {
                return Some(Field {
                    id: self.id,
                    name: self.name,
                    kind: Kind::MultiSelect { options: options? },
                    value: value.and_then(|v| v.options).map(|options| {
                        FieldValue::Multiple(options.into_iter().map(|option| option.id).collect())
                    }),
                });
            }
            FieldType::Iteration { configuration } => {
                let mut options = configuration.iterations;
                options.extend(configuration.completed);
                (Kind::Iteration { options }, value.and_then(|v| v.iteration))
            }
        };
        Some(Field {
            id: self.id,
            name: self.name,
            kind,
            value: value.map(FieldValue::Scalar),
        })
    }
}

fn require_complete_nodes<T>(purpose: ProjectRead, nodes: &[Option<T>]) -> Result<(), RemoteError> {
    if purpose == ProjectRead::WriteEvidence && nodes.iter().any(Option::is_none) {
        return Err(invalid("GitHub returned an incomplete project page"));
    }
    Ok(())
}

/// Request GitHub's maximum page size at each level with the same selection used for continuations.
fn connection(name: &str, selection: &str) -> String {
    format!("{name}(first:100) {{ pageInfo {{ hasNextPage endCursor }} nodes {{ {selection} }} }}")
}

/// Retry only if schema validation rejected the new fragments on an older GitHub server.
pub(super) fn unsupported_multi_select(response: &ApiResponse) -> bool {
    if !(response.status.is_success() || response.status == reqwest::StatusCode::BAD_REQUEST) {
        return false;
    }
    serde_json::from_slice::<SchemaErrors>(&response.body).is_ok_and(|result| {
        !result.errors.is_empty()
            && result.errors.into_iter().all(|error| {
                let detail = error.extensions;
                matches!(
                    detail.code.as_str(),
                    "undefinedType"
                        | "unknownType"
                        | "typeNotDefined"
                        | "undefinedField"
                        | "cannotSpreadFragment"
                ) && (matches!(
                    detail.type_name.as_deref(),
                    Some("ProjectV2MultiSelectField" | "ProjectV2ItemFieldMultiSelectValue")
                ) || detail.field_name.as_deref() == Some("multiSelectOptions"))
            })
    })
}

/// Keep visible projects on a partial permission failure. A rejected document needs an ID-only lookup.
fn decode(response: ApiResponse) -> Result<Option<Data>, RemoteError> {
    let denied = response.status.is_success()
        && serde_json::from_slice::<GraphFailures>(&response.body).is_ok_and(|result| {
            !result.errors.is_empty()
                && result.errors.iter().all(|error| {
                    matches!(
                        error.kind.as_deref(),
                        Some("FORBIDDEN" | "INSUFFICIENT_SCOPES")
                    )
                })
        });
    if denied {
        let partial =
            serde_json::from_slice::<GraphResponse<Data>>(&response.body).map_err(|failure| {
                invalid(format!("Invalid partial project response: {failure}")).with_source(failure)
            })?;
        return Ok(partial.data.filter(|data| {
            data.repository
                .as_ref()
                .is_some_and(|repo| repo.content.is_some())
        }));
    }
    response
        .into_json::<GraphResponse<Data>>()?
        .data
        .map(Some)
        .ok_or_else(|| invalid("GitHub omitted project data"))
}

#[cfg(test)]
mod tests {
    use super::*;

    // GithubClient requires real gh credentials and HTTPS. Exercise the private GraphQL decoder
    // directly to verify permission handling and the tagged project-field union offline.
    #[test]
    fn partial_project_access_preserves_visible_content_and_rate_limits_still_fail() {
        let response = |kind: &str| ApiResponse {
            status: reqwest::StatusCode::OK,
            headers: Default::default(),
            graphql: true,
            body: format!(
                r#"{{
              "errors":[{{"type":"{kind}","message":"Unavailable"}}],
              "data":{{"repository":{{"id":"repo","issueOrPullRequest":{{
                "__typename":"PullRequest","id":"pr","projectItems":null
              }}}}}}
            }}"#
            )
            .into_bytes(),
        };
        let data = decode(response("FORBIDDEN")).unwrap().unwrap();
        assert_eq!(data.repository.unwrap().content.unwrap().id, "pr");
        let Err(failure) = decode(response("RATE_LIMITED")) else {
            panic!("lost the rate limit")
        };
        assert_eq!(failure.kind, RemoteFailureKind::RateLimited);
    }

    #[test]
    fn unsupported_multi_select_retries_only_relevant_schema_errors() {
        let response = |name: &str| ApiResponse {
            status: reqwest::StatusCode::OK,
            headers: Default::default(),
            graphql: true,
            body: r#"{"errors":[{"extensions":{"code":"undefinedType","typeName":"TYPE"}}]}"#
                .replace("TYPE", name)
                .into_bytes(),
        };
        assert!(unsupported_multi_select(&response(
            "ProjectV2MultiSelectField"
        )));
        assert!(unsupported_multi_select(&response(
            "ProjectV2ItemFieldMultiSelectValue"
        )));
        assert!(!unsupported_multi_select(&response(
            "ProjectV2IterationField"
        )));
    }

    #[test]
    fn multi_select_retains_selected_ids_instead_of_concatenating_labels() {
        let field: FieldNode = serde_json::from_str(
            r#"{
          "id":"field","dataType":"MULTI_SELECT","name":"Teams",
          "multiSelectOptions":[{"id":"a","name":"A, B"},{"id":"b","name":"B"}]
        }"#,
        )
        .unwrap();
        let value =
            serde_json::from_str(r#"{"field":{"id":"field"},"options":[{"id":"b"},{"id":"a"}]}"#)
                .unwrap();
        let resolved = field.resolve(Some(value)).unwrap();
        let Kind::MultiSelect { options } = resolved.kind else {
            panic!("missing multi-select choices")
        };
        assert_eq!(options[0].name, "A, B");
        assert_eq!(
            resolved.value,
            Some(FieldValue::Multiple(vec!["b".into(), "a".into()]))
        );
    }

    #[test]
    fn completed_iterations_remain_selectable_by_id_even_when_titles_overlap() {
        let field: FieldNode = serde_json::from_str(
            r#"{
          "id":"field","dataType":"ITERATION","name":"Sprint",
          "configuration":{
            "iterations":[{"id":"active","name":"Cycle"}],
            "completedIterations":[{"id":"past","name":"Cycle"}]
          }
        }"#,
        )
        .unwrap();
        let value =
            serde_json::from_str(r#"{"field":{"id":"field"},"iterationId":"past"}"#).unwrap();
        let resolved = field.resolve(Some(value)).unwrap();
        let Kind::Iteration { options } = resolved.kind else {
            panic!("missing iteration choices")
        };
        assert_eq!(options.len(), 2);
        assert_eq!(
            resolved.value,
            Some(FieldValue::Scalar(options[1].id.clone()))
        );
    }
}
