//! Read complete repository collections for issue and pull request completion.

use serde::Deserialize;

use super::review_mutation::invalid;
use super::{ApiRequest, GithubClient, remote_result};
use crate::model::GithubRepositoryId;
use crate::remote::{ChoiceField, RemoteFailure};

#[derive(Deserialize)]
struct NamedItem {
    name: String,
}

#[derive(Deserialize)]
struct Milestone {
    title: String,
}

impl GithubClient {
    /// Read every page before delivering unescaped values in GitHub's order.
    pub async fn header_choices(
        &self,
        repository: &GithubRepositoryId,
        field: ChoiceField,
    ) -> Result<Vec<String>, RemoteFailure> {
        let collection = match field {
            ChoiceField::Labels => "labels?per_page=100",
            ChoiceField::Milestone => "milestones?state=open&per_page=100",
            ChoiceField::Base => "branches?per_page=100",
        };
        let request = ApiRequest::get(
            repository.hostname(),
            format!("repos/{}/{collection}", repository.repository_name()),
        );
        let values: Vec<String> = match field {
            ChoiceField::Labels | ChoiceField::Base => {
                remote_result(self.pages::<Vec<NamedItem>>(request).await)?
                    .into_iter()
                    .flatten()
                    .map(|item| item.name)
                    .collect()
            }
            ChoiceField::Milestone => remote_result(self.pages::<Vec<Milestone>>(request).await)?
                .into_iter()
                .flatten()
                .map(|item| item.title)
                .collect(),
        };
        if values
            .iter()
            .any(|value| value.is_empty() || value.contains(['\r', '\n', '\0']))
        {
            return Err(invalid("GitHub supplied an invalid field completion"));
        }
        Ok(values)
    }
}
