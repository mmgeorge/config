//! Apply one GitHub Projects v2 change to an issue or pull request.

use std::collections::HashSet;

use serde::{Deserialize, Serialize};

use super::projects::{FieldValue as ObservedValue, Projects};
use super::review_mutation::invalid;
use super::{
    ApiRequest, ApiResponse, GithubClient, GraphQuery, GraphResponse, MutationVariables,
    NodeVariables, remote_result,
};
use crate::model::GithubRepositoryId;
use crate::queue::{RemoteOperation, RemoteScope};
use crate::remote::RemoteFailure;

const TARGET: &str = "query($id: ID!) {
  node(id: $id) {
    ... on Issue { id number repository { nameWithOwner } }
    ... on PullRequest { id number repository { nameWithOwner } }
    ... on ProjectV2Item {
      id project { id }
      content { ... on Issue { id number repository { nameWithOwner } }
                ... on PullRequest { id number repository { nameWithOwner } } }
    }
  }
}";

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum Action {
    Add,
    Remove,
    Set,
    Clear,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum Kind {
    Text,
    Number,
    Date,
    SingleSelect,
    MultiSelect,
    Iteration,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum SubmittedValue {
    Scalar(String),
    Options(Vec<String>),
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
enum FieldValue {
    Text(String),
    Number(f64),
    Date(String),
    SingleSelectOptionId(String),
    MultiSelectOptionIds(Vec<String>),
    IterationId(String),
}

impl FieldValue {
    fn matches(&self, observed: Option<&ObservedValue>) -> bool {
        match (self, observed) {
            (Self::Number(wanted), Some(ObservedValue::Scalar(value))) => {
                value.parse::<f64>().ok() == Some(*wanted)
            }
            (
                Self::Text(wanted)
                | Self::Date(wanted)
                | Self::SingleSelectOptionId(wanted)
                | Self::IterationId(wanted),
                Some(ObservedValue::Scalar(value)),
            ) => wanted == value,
            (Self::MultiSelectOptionIds(wanted), Some(ObservedValue::Multiple(value))) => {
                wanted.iter().collect::<HashSet<_>>() == value.iter().collect::<HashSet<_>>()
            }
            _ => false,
        }
    }

    fn parse(kind: Kind, value: SubmittedValue) -> Result<Self, &'static str> {
        use SubmittedValue::{Options, Scalar};
        match (kind, value) {
            (Kind::Text, Scalar(value)) => Ok(Self::Text(value)),
            (Kind::Number, Scalar(value)) => value
                .trim()
                .parse::<f64>()
                .ok()
                .filter(|n| n.is_finite())
                .map(Self::Number)
                .ok_or("Project number must be finite"),
            (Kind::Date, Scalar(value)) if valid_date(&value) => Ok(Self::Date(value)),
            (Kind::Date, Scalar(_)) => {
                Err("Project date must be a calendar date in YYYY-MM-DD format")
            }
            (Kind::SingleSelect, Scalar(value)) => {
                Ok(Self::SingleSelectOptionId(identifier(value)?))
            }
            (Kind::Iteration, Scalar(value)) => Ok(Self::IterationId(identifier(value)?)),
            (Kind::MultiSelect, Options(options)) => {
                let ids = options
                    .into_iter()
                    .map(identifier)
                    .collect::<Result<Vec<_>, _>>()?;
                if ids.is_empty() || ids.iter().collect::<HashSet<_>>().len() != ids.len() {
                    return Err("Set requires one or more distinct project option IDs");
                }
                Ok(Self::MultiSelectOptionIds(ids))
            }
            (Kind::MultiSelect, Scalar(_)) => {
                Err("Project multi-select requires an array of option IDs")
            }
            (_, Options(_)) => Err("This project field requires a scalar value"),
        }
    }
}

#[derive(Debug, Serialize)]
#[serde(untagged, rename_all_fields = "camelCase")]
enum Operation {
    Add {
        content_id: String,
    },
    Remove {
        item_id: String,
    },
    Set {
        item_id: String,
        field_id: String,
        value: FieldValue,
    },
    Clear {
        item_id: String,
        field_id: String,
    },
}

impl Operation {
    fn item_id(&self) -> Option<&str> {
        match self {
            Self::Add { .. } => None,
            Self::Remove { item_id } | Self::Set { item_id, .. } | Self::Clear { item_id, .. } => {
                Some(item_id)
            }
        }
    }

    fn mutation(&self) -> String {
        let (name, input, result) = match self {
            Self::Add { .. } => ("addProjectV2ItemById", "AddProjectV2ItemByIdInput", "item"),
            Self::Remove { .. } => (
                "deleteProjectV2Item",
                "DeleteProjectV2ItemInput",
                "deletedItemId",
            ),
            Self::Set { .. } => (
                "updateProjectV2ItemFieldValue",
                "UpdateProjectV2ItemFieldValueInput",
                "item: projectV2Item",
            ),
            Self::Clear { .. } => (
                "clearProjectV2ItemFieldValue",
                "ClearProjectV2ItemFieldValueInput",
                "item: projectV2Item",
            ),
        };
        let fields = if matches!(self, Self::Remove { .. }) {
            ""
        } else {
            "{ id project { id } content { ... on Issue { id } ... on PullRequest { id } } }"
        };
        format!(
            "mutation($input: {input}!) {{ change: {name}(input: $input) {{ clientMutationId {result} {fields} }} }}"
        )
    }
}

/// One validated membership or field edit captured from a Projects v2 picker.
#[derive(Debug, Deserialize)]
#[serde(try_from = "ChangeRequest")]
pub struct ProjectChange {
    content_id: String,
    project_id: String,
    operation: Operation,
}

impl TryFrom<ChangeRequest> for ProjectChange {
    type Error = &'static str;

    fn try_from(request: ChangeRequest) -> Result<Self, Self::Error> {
        let ChangeRequest {
            content_id,
            project_id,
            item_id,
            action,
            field_id,
            kind,
            value,
        } = request;
        let content_id = identifier(content_id)?;
        let operation = match (action, item_id, field_id, kind, value) {
            (Action::Add, None, None, None, None) => Operation::Add {
                content_id: content_id.clone(),
            },
            (Action::Remove, Some(item), None, None, None) => Operation::Remove {
                item_id: identifier(item)?,
            },
            (Action::Set, Some(item), Some(field), Some(kind), Some(value)) => Operation::Set {
                item_id: identifier(item)?,
                field_id: identifier(field)?,
                value: FieldValue::parse(kind, value)?,
            },
            (Action::Clear, Some(item), Some(field), _, None) => Operation::Clear {
                item_id: identifier(item)?,
                field_id: identifier(field)?,
            },
            _ => return Err("Invalid combination of project action, item, field, kind and value"),
        };
        Ok(Self {
            content_id,
            project_id: identifier(project_id)?,
            operation,
        })
    }
}

/// Result established by the remote receipt or by observing the target.
#[derive(Debug, PartialEq)]
pub enum ProjectEditOutcome {
    /// The intended change already holds.
    Applied {
        /// Current item ID, or former ID when removing it.
        item_id: String,
    },
    /// The previous state still holds.
    Unchanged,
    /// The item or field differs from both the intended and previous state.
    Conflict,
}

/// The item GitHub confirmed for this change, including the former item on removal.
#[derive(Debug, Serialize)]
pub struct ProjectChangeResult {
    /// GitHub node ID of the project item.
    pub item_id: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ChangeRequest {
    content_id: String,
    project_id: String,
    item_id: Option<String>,
    action: Action,
    field_id: Option<String>,
    kind: Option<Kind>,
    value: Option<SubmittedValue>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct MutationInput<'a> {
    project_id: &'a str,
    client_mutation_id: &'a str,
    #[serde(flatten)]
    operation: &'a Operation,
}

#[derive(Deserialize)]
struct Node {
    id: String,
}

#[derive(Deserialize)]
struct Item<Content> {
    id: String,
    project: Node,
    content: Content,
}

#[derive(Deserialize)]
struct Repository {
    #[serde(rename = "nameWithOwner")]
    name: String,
}

#[derive(Deserialize)]
struct Subject {
    id: String,
    number: u64,
    repository: Repository,
}

#[derive(Deserialize)]
struct Target<T> {
    node: T,
}

#[derive(Deserialize)]
struct ChangeData {
    change: Receipt,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Receipt {
    client_mutation_id: String,
    deleted_item_id: Option<String>,
    item: Option<Item<Node>>,
}

impl GithubClient {
    /// Resolve the repository number for an older request without a number.
    pub(crate) async fn project_target_number(
        &self,
        repository: &GithubRepositoryId,
        change: &ProjectChange,
    ) -> Result<u64, RemoteFailure> {
        let target = GraphQuery {
            query: TARGET,
            variables: NodeVariables {
                id: change.operation.item_id().unwrap_or(&change.content_id),
            },
        };
        remote_result(
            self.send(
                ApiRequest::graphql(repository.hostname(), &target),
                |response| change.verify_target(repository, response),
            )
            .await,
        )
    }

    /// Verify the content's repository and current membership before sending one project edit.
    ///
    /// A lost or mismatched response after dispatch leaves the write unconfirmed.
    /// Refresh the project item before submitting another change.
    pub(crate) async fn project_change(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
        change: ProjectChange,
        mut owner: RemoteOperation,
    ) -> crate::error::Result<ProjectChangeResult> {
        crate::error::ensure!(
            self.project_target_number(repository, &change).await? == number,
            "The project target does not match the selected issue or pull request number"
        );
        let hostname = repository.hostname();
        let mutation_id = uuid::Uuid::new_v4().to_string();
        let mutation = change.operation.mutation();
        let payload = GraphQuery {
            query: &mutation,
            variables: MutationVariables {
                input: MutationInput {
                    project_id: &change.project_id,
                    client_mutation_id: &mutation_id,
                    operation: &change.operation,
                },
            },
        };
        owner.begin_mutation()?;
        match self
            .send(ApiRequest::graphql(hostname, &payload), |response| {
                let data: ChangeData = project_data(response)?;
                change.confirm(&mutation_id, data.change)
            })
            .await
        {
            Ok(Ok(result)) => {
                owner.complete(crate::queue::RemoteCompletion::Confirmed)?;
                Ok(result)
            }
            Ok(Err(failure)) => Err(failure.into()),
            Err(failure) => {
                if super::request_not_sent(&failure) {
                    owner.mutation_not_sent();
                }
                Err(failure)
            }
        }
    }
}

impl ProjectChange {
    pub(crate) fn scope(&self) -> RemoteScope {
        let field = match &self.operation {
            Operation::Set { field_id, .. } | Operation::Clear { field_id, .. } => {
                Some(field_id.as_str().into())
            }
            Operation::Add { .. } | Operation::Remove { .. } => None,
        };
        RemoteScope::Project {
            project: self.project_id.as_str().into(),
            field,
        }
    }

    pub(crate) fn retained_bytes(&self, baseline: Option<&ObservedValue>) -> usize {
        let value_bytes = match &self.operation {
            Operation::Set {
                value: FieldValue::MultiSelectOptionIds(ids),
                ..
            } => ids.iter().map(|id| id.len()).sum(),
            Operation::Set {
                value:
                    FieldValue::Text(value)
                    | FieldValue::Date(value)
                    | FieldValue::SingleSelectOptionId(value)
                    | FieldValue::IterationId(value),
                ..
            } => value.len(),
            Operation::Add { content_id } => content_id.len(),
            _ => 0,
        };
        self.content_id.len()
            + self.project_id.len()
            + value_bytes
            + self.operation.item_id().map_or(0, str::len)
            + match baseline {
                Some(ObservedValue::Scalar(value)) => value.len(),
                Some(ObservedValue::Multiple(ids)) => ids.iter().map(|id| id.len()).sum(),
                None => 0,
            }
    }

    pub(crate) fn observe(
        &self,
        projects: &Projects,
        baseline: Option<&ObservedValue>,
    ) -> Result<ProjectEditOutcome, RemoteFailure> {
        use ProjectEditOutcome::{Applied, Conflict, Unchanged};
        if projects.content_id != self.content_id {
            return Err(invalid(
                "GitHub returned evidence for a different issue or pull request",
            ));
        }
        let membership = projects.membership(&self.project_id);
        match &self.operation {
            Operation::Add { .. } => Ok(match membership {
                Some((_, id)) => Applied {
                    item_id: id.to_owned(),
                },
                None => Unchanged,
            }),
            Operation::Remove { item_id } => Ok(match membership {
                None => Applied {
                    item_id: item_id.clone(),
                },
                Some((_, id)) if id == item_id => Unchanged,
                Some(_) => Conflict,
            }),
            Operation::Set {
                item_id,
                field_id,
                value,
            } => self.observe_field(projects, item_id, field_id, Some(value), baseline),
            Operation::Clear { item_id, field_id } => {
                self.observe_field(projects, item_id, field_id, None, baseline)
            }
        }
    }

    fn observe_field(
        &self,
        projects: &Projects,
        item_id: &str,
        field_id: &str,
        desired: Option<&FieldValue>,
        baseline: Option<&ObservedValue>,
    ) -> Result<ProjectEditOutcome, RemoteFailure> {
        use ProjectEditOutcome::{Applied, Conflict, Unchanged};
        let Some((project, observed_item)) = projects.membership(&self.project_id) else {
            return Ok(Conflict);
        };
        if item_id != observed_item {
            return Ok(Conflict);
        }
        let field = project.field(field_id)?;
        let observed = field.value.as_ref();
        if desired.map_or(observed.is_none(), |value| value.matches(observed)) {
            return Ok(Applied {
                item_id: item_id.to_owned(),
            });
        }
        Ok(if field.same_value(observed, baseline) {
            Unchanged
        } else {
            Conflict
        })
    }

    fn verify_target(
        &self,
        repository: &GithubRepositoryId,
        response: ApiResponse,
    ) -> Result<u64, RemoteFailure> {
        let subject = if let Some(item_id) = self.operation.item_id() {
            let item = project_data::<Target<Item<Subject>>>(response)?.node;
            if item.id != item_id || item.project.id != self.project_id {
                return Err(invalid(
                    "The project item no longer matches the selected project",
                ));
            }
            item.content
        } else {
            project_data::<Target<Subject>>(response)?.node
        };
        if subject.id != self.content_id
            || !subject
                .repository
                .name
                .eq_ignore_ascii_case(&repository.repository_name())
        {
            return Err(invalid(
                "The project target does not match the issue or pull request in this repository",
            ));
        }
        Ok(subject.number)
    }

    fn confirm(
        &self,
        mutation_id: &str,
        receipt: Receipt,
    ) -> Result<ProjectChangeResult, RemoteFailure> {
        if receipt.client_mutation_id != mutation_id {
            return Err(invalid("GitHub did not confirm this project mutation"));
        }
        let item_id = match (&self.operation, receipt.item, receipt.deleted_item_id) {
            (Operation::Remove { item_id }, None, Some(deleted)) if *item_id == deleted => deleted,
            (
                Operation::Add { .. } | Operation::Set { .. } | Operation::Clear { .. },
                Some(item),
                None,
            ) if !item.id.trim().is_empty()
                && item.project.id == self.project_id
                && item.content.id == self.content_id
                && self.operation.item_id().is_none_or(|id| id == item.id) =>
            {
                item.id
            }
            _ => return Err(invalid("GitHub did not confirm the expected project item")),
        };
        Ok(ProjectChangeResult { item_id })
    }
}

fn project_data<T: serde::de::DeserializeOwned>(response: ApiResponse) -> Result<T, RemoteFailure> {
    response
        .into_json::<GraphResponse<T>>()?
        .data
        .ok_or_else(|| invalid("GitHub returned no project data"))
}

fn identifier(id: String) -> Result<String, &'static str> {
    if id.is_empty() || id.chars().any(|c| c.is_whitespace() || c.is_control()) {
        return Err("Missing or invalid GitHub project identifier");
    }
    Ok(id)
}

fn valid_date(value: &str) -> bool {
    if value.len() != 10
        || !value.bytes().enumerate().all(|(index, byte)| match index {
            4 | 7 => byte == b'-',
            _ => byte.is_ascii_digit(),
        })
    {
        return false;
    }
    let year = value[..4].parse::<u16>().unwrap_or_default();
    let day = value[8..].parse::<u8>().unwrap_or_default();
    let leap = year.is_multiple_of(4) && (!year.is_multiple_of(100) || year.is_multiple_of(400));
    let days = match &value[5..7] {
        "02" if leap => 29,
        "02" => 28,
        "04" | "06" | "09" | "11" => 30,
        "01" | "03" | "05" | "07" | "08" | "10" | "12" => 31,
        _ => return false,
    };
    year > 0 && (1..=days).contains(&day)
}

#[cfg(test)]
mod tests {
    use super::*;

    // Only the HTTPS adapter sees receipts. A public test would need a real authenticated
    // write and could not make GitHub echo a stale mutation ID or a different item.
    fn receipt() -> Receipt {
        Receipt {
            client_mutation_id: "current".into(),
            deleted_item_id: None,
            item: Some(Item {
                id: "item".into(),
                project: Node {
                    id: "project".into(),
                },
                content: Node { id: "issue".into() },
            }),
        }
    }

    #[test]
    fn unrelated_receipts_cannot_confirm_a_field_edit() {
        let change = ProjectChange {
            content_id: "issue".into(),
            project_id: "project".into(),
            operation: Operation::Clear {
                item_id: "item".into(),
                field_id: "field".into(),
            },
        };
        assert!(change.confirm("previous", receipt()).is_err());
        let mut stale = receipt();
        stale.item.as_mut().unwrap().id = "old-item".into();
        assert!(change.confirm("current", stale).is_err());
        assert_eq!(
            change.confirm("current", receipt()).unwrap().item_id,
            "item"
        );
    }

    #[test]
    fn addition_binds_the_new_item_to_both_content_and_project() {
        let change = ProjectChange {
            content_id: "issue".into(),
            project_id: "project".into(),
            operation: Operation::Add {
                content_id: "issue".into(),
            },
        };
        let mut other = receipt();
        other.item.as_mut().unwrap().project.id = "another".into();
        assert!(change.confirm("current", other).is_err());
        let mut other = receipt();
        other.item.as_mut().unwrap().content.id = "another".into();
        assert!(change.confirm("current", other).is_err());
        assert_eq!(
            change.confirm("current", receipt()).unwrap().item_id,
            "item"
        );
    }
}
