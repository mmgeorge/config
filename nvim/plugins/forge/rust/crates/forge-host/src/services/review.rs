use {
  forge_rpc_macros::commands,
  crate::error::Result,
  forge_buffer::identity::DocumentId,
  forge_github::{model::GithubRepositoryId, remote::GithubClient},
  forge_github_view::{
    review::{ReviewSnapshot, section::ReviewSectionTiming},
    service::{PullRequestSnapshot, ReviewSectionKind, ReviewService},
  },
  serde::{Deserialize, Serialize},
  std::{collections::BTreeMap, path::PathBuf, sync::Arc},
};

type SectionTimings = BTreeMap<String, ReviewSectionTiming>;

/// Connect review document operations to the host's GitHub remote.
pub(crate) struct ReviewHost {
  /// Registry for the current editor's review documents.
  pub(crate) review: Arc<ReviewService>,
  /// Shared GitHub remote for loading reviews.
  pub(crate) remote: Arc<GithubClient>,
}

#[commands]
impl ReviewHost {
  #[command("github.review.document.open")]
  async fn open(&self, params: ReviewOpenParams) -> Result<ReviewSnapshot> {
    let ReviewOpenParams { initial, directory, repository, number } = params;
    let remote = self.remote.clone();
    let snapshot = match initial {
      Some(initial) => self
        .review
        .open_pr_snapshot(directory, remote, repository, number, initial)
        .await?,
      None => self.review.open_repository_pr(directory, remote, repository, number).await?,
    };
    Ok(snapshot)
  }

  #[command("github.review.document.header.load")]
  async fn header_load(&self, params: ReviewLoadParams) -> Result<ReviewHeader> {
    if let Some(initial) = params.initial {
      self.review.retain_pr_snapshot(&params.document, &params.directory, initial)?;
    }
    let comparison_changed = self
      .review
      .header(&params.document, params.directory, self.remote.clone())
      .await?;
    let timing = self.review.section_timings(&params.document)?;
    Ok(ReviewHeader { comparison_changed, timing })
  }

  #[command("github.review.document.load")]
  async fn load(&self, params: ReviewLoadParams) -> Result<ReviewLoad> {
    let diagnostic = self
      .review
      .load(&params.document, params.directory, self.remote.clone())
      .await
      .into_iter()
      .map(|error| error.to_string())
      .collect();
    let timing = self.review.section_timings(&params.document)?;
    Ok(ReviewLoad { diagnostic, timing })
  }

  #[command("github.review.document.section.get")]
  async fn section_get(&self, params: ReviewSectionParams) -> Result<ReviewSection> {
    let section = self
      .review
      .read_section(
        &params.document,
        params.directory,
        self.remote.clone(),
        params.section,
        params.cursor,
      )
      .await?;
    Ok(ReviewSection { timing: section.timing })
  }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewOpenParams {
  initial: Option<PullRequestSnapshot>,
  directory: PathBuf,
  repository: GithubRepositoryId,
  number: u64,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewLoadParams {
  document: DocumentId,
  directory: PathBuf,
  initial: Option<PullRequestSnapshot>,
}

#[derive(Serialize)]
struct ReviewHeader {
  comparison_changed: bool,
  timing: SectionTimings,
}

#[derive(Serialize)]
struct ReviewLoad {
  diagnostic: Vec<String>,
  timing: SectionTimings,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSectionParams {
  document: DocumentId,
  directory: PathBuf,
  section: ReviewSectionKind,
  cursor: Option<String>,
}

/// Durations for one section read. Its rows arrive with the next render.
#[derive(Serialize)]
struct ReviewSection {
  timing: ReviewSectionTiming,
}
