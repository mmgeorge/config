use {
  crate::{
    error::{Result, ensure},
    pull_request::PullRequestTarget,
  },
  serde::{Deserialize, Serialize},
};

#[cfg(test)]
mod tests;

/// Identity of one PR conversation comment.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) struct CommentTarget {
  pub(crate) pull_request: PullRequestTarget,
  pub(crate) node_id: String,
  pub(crate) database_id: u64,
}

#[derive(Clone, Debug, Deserialize)]
pub(crate) struct CommentState {
  pub(crate) id: String,
  #[serde(rename = "databaseId", deserialize_with = "database_identity")]
  pub(crate) database_id: u64,
  pub(crate) body: String,
  pub(crate) url: String,
  #[serde(rename = "viewerDidAuthor")]
  pub(crate) viewer_did_author: bool,
}

#[derive(Debug, Serialize)]
#[serde(tag = "outcome", rename_all = "snake_case")]
pub(crate) enum CommentResult {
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
  pub(crate) fn validate(&self) -> Result<()> {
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
  pub(crate) fn validate(&self, target: &CommentTarget) -> Result<()> {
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
      if !text.is_empty() && text.len() <= 16 && text.bytes().all(|byte| byte.is_ascii_digit()) =>
    {
      text.parse().map_err(serde::de::Error::custom)
    },
    DatabaseIdentity::Text(_) => Err(serde::de::Error::custom("invalid comment database identity")),
  }
}
