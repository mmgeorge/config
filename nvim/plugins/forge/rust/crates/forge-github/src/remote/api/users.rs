use std::collections::BTreeMap;

use super::{ApiRequest, GithubClient, append_diagnostic, diagnostic, remote_result};
use crate::metadata::{RepositoryUser, RepositoryUsers, validate_user};
use crate::model::GithubRepositoryId;
use crate::remote::{RemoteFailure, RemoteFailureKind};

impl GithubClient {
    pub(super) async fn read_users(
        &self,
        repository: GithubRepositoryId,
    ) -> Result<RepositoryUsers, RemoteFailure> {
        let mut user_map: BTreeMap<String, RepositoryUser> = BTreeMap::new();
        let mut failure = Vec::new();
        let mut successful = 0;
        for source in ["contributors", "collaborators"] {
            let request = ApiRequest::get(
                repository.hostname(),
                format!(
                    "repos/{}/{source}?per_page=100",
                    repository.repository_name()
                ),
            );
            match remote_result(self.pages(request).await).and_then(validate_pages) {
                Ok(users) => {
                    successful += 1;
                    for user in users {
                        let key = user.login.to_lowercase();
                        if let Some(existing) = user_map.get_mut(&key) {
                            if existing.name.is_none() {
                                existing.name = user.name;
                            }
                        } else {
                            user_map.insert(key, user);
                        }
                    }
                }
                Err(mut error) => {
                    error.message = diagnostic(&format!("{source}: {}", error.message));
                    failure.push(error);
                }
            }
        }
        if successful == 0 {
            let mut combined = failure.remove(0);
            for error in failure {
                append_diagnostic(&mut combined.message, &error.to_string());
            }
            return Err(combined);
        }
        Ok(RepositoryUsers {
            contributors: user_map.into_values().collect(),
            failure,
        })
    }
}

fn validate_pages(pages: Vec<Vec<RepositoryUser>>) -> Result<Vec<RepositoryUser>, RemoteFailure> {
    let mut users = Vec::new();
    for page in pages {
        for user in page {
            validate_user(&user)
                .map_err(|failure| invalid(&failure.to_string()).with_source(failure))?;
            users.push(user);
        }
    }
    Ok(users)
}

fn invalid(message: &str) -> RemoteFailure {
    RemoteFailure {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: diagnostic(message),
    }
}
