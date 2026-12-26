use crate::service::not_started;
use std::sync::Arc;

use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};

use crate::pull_request::PullRequestTarget;
use crate::queue::{RemoteIntent, RemoteResource, RemoteScope};
use crate::remote::GithubRemote;
use crate::service::GithubService;

/// Identity of one PR conversation comment.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct CommentTarget {
    pub pull_request: PullRequestTarget,
    pub node_id: String,
    pub database_id: u64,
}

#[derive(Clone, Debug, Deserialize)]
pub struct CommentState {
    pub id: String,
    #[serde(rename = "databaseId", deserialize_with = "database_identity")]
    pub database_id: u64,
    pub body: String,
    pub url: String,
    #[serde(rename = "viewerDidAuthor")]
    pub viewer_did_author: bool,
}

#[derive(Debug, Serialize)]
#[serde(tag = "outcome", rename_all = "snake_case")]
pub enum CommentResult {
    Confirmed {
        #[serde(skip)]
        state: Option<CommentState>,
    },
    Reconciled {
        #[serde(skip)]
        state: Option<CommentState>,
    },
    Rejected {
        message: String,
    },
    OutcomeUnknown {
        message: String,
    },
}

impl CommentTarget {
    pub fn validate(&self) -> Result<()> {
        self.pull_request.validate()?;
        validate_identity(&self.node_id)?;
        ensure!(
            self.database_id > 0 && self.database_id <= 9_007_199_254_740_991,
            "invalid comment database identity"
        );
        Ok(())
    }
}

impl CommentState {
    pub fn validate(&self, target: &CommentTarget) -> Result<()> {
        ensure!(
            self.id == target.node_id && self.database_id == target.database_id,
            "comment observation belongs to another target"
        );
        let prefix = format!(
            "https://{}/{}/pull/{}#",
            target.pull_request.repository.hostname(),
            target.pull_request.repository.repository_name(),
            target.pull_request.number
        );
        ensure!(
            self.url.len() <= 4096
                && !self.url.chars().any(char::is_control)
                && self
                    .url
                    .to_ascii_lowercase()
                    .starts_with(&prefix.to_ascii_lowercase()),
            "comment observation belongs to another PR"
        );
        ensure!(!self.body.contains('\0'), "comment body contains NUL");
        Ok(())
    }
}

impl GithubService {
    /// Read one comment after earlier writes to its pull request settle.
    pub async fn reconcile_comment(
        &self,
        remote: Arc<dyn GithubRemote>,
        target: CommentTarget,
    ) -> Result<CommentResult> {
        target.validate().map_err(not_started)?;
        let resource = RemoteResource::new(
            target.pull_request.repository.clone(),
            target.pull_request.number,
        )
        .map_err(not_started)?;
        let scope = RemoteScope::Comment(target.node_id.clone().into_boxed_str());
        self.run_mutation(
            resource,
            scope,
            RemoteIntent::Reconcile,
            move |operation| async move {
                let state = remote.read_comment(target.clone()).await?;
                if let Some(state) = &state {
                    state.validate(&target)?;
                }
                operation.reconcile()?;
                Ok(CommentResult::Reconciled { state })
            },
        )
        .await
    }
}

fn validate_identity(identity: &str) -> Result<()> {
    ensure!(
        !identity.is_empty()
            && identity.len() <= 256
            && identity.bytes().all(|byte| byte.is_ascii_graphic()),
        "invalid comment identity"
    );
    Ok(())
}

fn database_identity<'input, Input: serde::Deserializer<'input>>(
    input: Input,
) -> Result<u64, Input::Error> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum DatabaseIdentity {
        Number(u64),
        Text(String),
    }
    match DatabaseIdentity::deserialize(input)? {
        DatabaseIdentity::Number(number) => Ok(number),
        DatabaseIdentity::Text(text)
            if !text.is_empty()
                && text.len() <= 16
                && text.bytes().all(|byte| byte.is_ascii_digit()) =>
        {
            text.parse().map_err(serde::de::Error::custom)
        }
        DatabaseIdentity::Text(_) => Err(serde::de::Error::custom(
            "invalid comment database identity",
        )),
    }
}
