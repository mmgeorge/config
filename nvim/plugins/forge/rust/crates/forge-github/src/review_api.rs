use {
  crate::error::{Result, ensure},
  serde::{Deserialize, Serialize},
};

mod record;
use crate::model::GithubRepositoryId;
pub(crate) use record::*;

pub(crate) const REVIEW_PAGE_SIZE: usize = 100;

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "section", rename_all = "snake_case", deny_unknown_fields)]
pub(crate) enum ReviewSection {
  Overview,
  /// Initial editable PR fields queried by repository and number.
  EditableFields,
  Commits,
  Files,
  Conversation,
  Checks,
  RequestedReviewers,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ReviewReadRequest {
  pub(crate) repository: GithubRepositoryId,
  pub(crate) number: u64,
  pub(crate) view: ReviewSection,
  pub(crate) cursor: Option<String>,
}

#[derive(Clone, Debug, Serialize)]
pub(crate) struct ReviewPage {
  pub(crate) records: Vec<ReviewRecord>,
  pub(crate) next_cursor: Option<String>,
  pub(crate) complete: bool,
}

impl ReviewPage {
  /// Decode the single complete field observation required to open a pull
  /// request.
  pub(crate) fn into_editable_fields(self) -> Result<crate::pull_request::PullRequestState> {
    ensure!(self.complete && self.records.len() == 1, "PR discovery omitted editable fields");
    match self.records.into_iter().next() {
      Some(ReviewRecord::EditableFields(fields)) => Ok(fields),
      _ => crate::error::bail!("PR discovery omitted editable fields"),
    }
  }
}

impl ReviewReadRequest {
  pub(crate) fn validate(&self) -> Result<()> {
    ensure!(
      self.number > 0 && self.number <= i32::MAX as u64,
      "invalid GitHub document number"
    );
    ensure!(
      self
        .cursor
        .as_ref()
        .is_none_or(|cursor| !cursor.is_empty() && !cursor.contains(['\n', '\r', '\0'])),
      "invalid GitHub document cursor"
    );
    Ok(())
  }
}
