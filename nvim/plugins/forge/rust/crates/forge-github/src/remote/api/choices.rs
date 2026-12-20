//! Read complete repository collections for issue and pull request completion.

use serde::Deserialize;

use super::review_mutation::invalid;
use super::{ApiRequest, GithubClient, remote_result};
use crate::metadata::{RepositoryUser, validate_user};
use crate::model::GithubRepositoryId;
use crate::remote::{ChoiceField, RemoteFailure, RemoteFailureKind};

#[derive(Deserialize)]
struct Team {
    slug: String,
}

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
    ///
    /// Reviewer choices list logins followed by owner/team slugs. Team discovery
    /// needs additional permissions, so an unavailable team list leaves user choices intact.
    pub async fn header_choices(
        &self,
        repository: &GithubRepositoryId,
        field: ChoiceField,
    ) -> Result<Vec<String>, RemoteFailure> {
        let collection = match field {
            ChoiceField::Assignees => "assignees?per_page=100",
            ChoiceField::Reviewers => "collaborators?affiliation=all&per_page=100",
            ChoiceField::Labels => "labels?per_page=100",
            ChoiceField::Milestone => "milestones?state=open&per_page=100",
            ChoiceField::Base => "branches?per_page=100",
        };
        let request = |collection: &str| {
            ApiRequest::get(
                repository.hostname(),
                format!("repos/{}/{collection}", repository.repository_name()),
            )
        };
        let primary = request(collection);
        let mut values: Vec<String> = match field {
            ChoiceField::Assignees | ChoiceField::Reviewers => {
                let users = remote_result(self.pages::<Vec<RepositoryUser>>(primary).await)?;
                let mut logins = Vec::new();
                for user in users.into_iter().flatten() {
                    validate_user(&user)
                        .map_err(|failure| invalid(failure.to_string()).with_source(failure))?;
                    logins.push(user.login);
                }
                logins
            }
            ChoiceField::Labels | ChoiceField::Base => {
                remote_result(self.pages::<Vec<NamedItem>>(primary).await)?
                    .into_iter()
                    .flatten()
                    .map(|item| item.name)
                    .collect()
            }
            ChoiceField::Milestone => remote_result(self.pages::<Vec<Milestone>>(primary).await)?
                .into_iter()
                .flatten()
                .map(|item| item.title)
                .collect(),
        };
        if matches!(field, ChoiceField::Reviewers) {
            let teams = self.pages::<Vec<Team>>(request("teams?per_page=100")).await;
            // GitHub can deny team discovery even when it lists collaborators.
            // Preserve rate limits, decoding errors and failed connections.
            let pages = match teams {
                Ok(Err(RemoteFailure {
                    kind: RemoteFailureKind::NotFound | RemoteFailureKind::Transport,
                    ..
                })) => Vec::new(),
                result => remote_result(result)?,
            };
            for team in pages.into_iter().flatten() {
                if team.slug.is_empty() || team.slug.contains('/') {
                    return Err(invalid("GitHub supplied an invalid team slug"));
                }
                values.push(format!("{}/{}", repository.owner(), team.slug));
            }
        }
        if values
            .iter()
            .any(|value| value.is_empty() || value.contains(['\r', '\n', '\0']))
        {
            return Err(invalid("GitHub supplied an invalid field completion"));
        }
        Ok(values)
    }
}
