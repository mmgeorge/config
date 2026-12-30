//! Persistent pull request fields and their compatibility decoders.

use {
  crate::{comment::CommentTarget, documents::error::{Result, ensure}, review_mutation::{DiffSide, ReviewSubmissionComment}},
  forge_buffer::{MAX_COUNTER, edit::SaveRestoration, identity::{DocumentId, EditSequence, RegionId, RegionRevision}},
  forge_git::identity::RepositoryPath,
  serde::{Deserialize, Serialize},
};

/// Each outer option identifies a field this patch replaces. Nullable fields
/// use an inner option because a stored null explicitly clears the prior value.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub(crate) struct ReviewFields {
  #[serde(
    default,
    skip_serializing_if = "Option::is_none",
    deserialize_with = "present"
  )]
  pub(crate) pr_fields: Option<PublishedFields>,
  #[serde(
    default,
    skip_serializing_if = "Option::is_none",
    deserialize_with = "present"
  )]
  pub(crate) pr_pending: Option<Vec<PendingPrField>>,
  #[serde(
    default,
    skip_serializing_if = "Option::is_none",
    deserialize_with = "present"
  )]
  pub(crate) pr_operation: Option<Option<String>>,
  #[serde(
    default,
    skip_serializing_if = "Option::is_none",
    deserialize_with = "present"
  )]
  pub(crate) native_comments: Option<Vec<StoredComment>>,
  /// Unsent review summary.
  #[serde(
    default,
    skip_serializing_if = "Option::is_none",
    deserialize_with = "present"
  )]
  pub(crate) review_summary: Option<Option<StoredSummary>>,
  #[serde(
    default,
    skip_serializing_if = "Option::is_none",
    deserialize_with = "saved_progress"
  )]
  pub(crate) review_progress_v2: Option<Option<SavedReviewProgress>>,
  #[serde(
    default,
    skip_serializing_if = "Option::is_none",
    deserialize_with = "walkthrough"
  )]
  pub(crate) walkthrough: Option<ReviewWalkthrough>,
}

impl ReviewFields {
  pub(crate) fn merge(&mut self, incoming: Self) {
    if incoming.pr_fields.is_some() {
      self.pr_fields = incoming.pr_fields
    }
    if incoming.pr_pending.is_some() {
      self.pr_pending = incoming.pr_pending
    }
    if incoming.pr_operation.is_some() {
      self.pr_operation = incoming.pr_operation
    }
    if incoming.native_comments.is_some() {
      self.native_comments = incoming.native_comments
    }
    if incoming.review_summary.is_some() {
      self.review_summary = incoming.review_summary
    }
    if incoming.review_progress_v2.is_some() {
      self.review_progress_v2 = incoming.review_progress_v2
    }
    if incoming.walkthrough.is_some() {
      self.walkthrough = incoming.walkthrough
    }
  }
}

/// Older documents may contain only the PR fields. Preserve any snapshot
/// metadata that was present without inventing a document ID during restore.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) struct PublishedFields {
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) diff_view: Option<forge_diff_view::view::DiffViewOptions>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) document: Option<DocumentId>,
  pub(crate) field: Vec<ReviewField>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) saving: Option<bool>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) uncertain: Option<bool>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct SavedReviewProgress {
  pub(crate) progress: forge_diff_view::presentation::file_review::ReviewProgress,
  pub(crate) comparison: Option<ReviewComparisonIdentity>,
}

/// Saved final review comment. Its presence marks that a review draft exists.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) struct StoredSummary {
  /// Summary text and its edit position.
  pub(crate) summary: ReviewField,
}

#[derive(Clone, Debug, Serialize, serde::Deserialize, Eq, PartialEq)]
pub(crate) struct ReviewField {
  pub(crate) region: RegionId,
  pub(crate) revision: RegionRevision,
  pub(crate) sequence: EditSequence,
  pub(crate) text: String,
  pub(crate) baseline: String,
  pub(crate) dirty: bool,
  pub(crate) uncertain: bool,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub(crate) struct ReviewComparisonIdentity {
  pub(crate) base_commit: String,
  pub(crate) head_commit: String,
}

/// The comparison source that holds a step's rows.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum WalkthroughSide {
  /// The merge base, used for a removed file.
  Before,
  /// The head commit.
  After,
}

/// One validated comment and the zero-based source rows its card anchors to.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct WalkthroughStep {
  /// Changed file, at its path in the head commit.
  pub(crate) path: String,
  /// Qualified declaration name, or empty for a comment on the whole file.
  pub(crate) symbol: String,
  /// Plain-text card heading.
  pub(crate) title: Option<String>,
  /// Markdown card body.
  pub(crate) comment: String,
  /// Source that `anchor`, `first`, and `last` count rows in.
  pub(crate) side: WalkthroughSide,
  /// Last row of the declaration's signature. Absent for a whole-file comment.
  pub(crate) anchor: Option<usize>,
  /// First row of the declaration, or of the file.
  pub(crate) first: usize,
  /// Last row of the declaration, or of the file.
  pub(crate) last: usize,
}

/// Steps resolved against one head commit.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ReviewWalkthrough {
  pub(crate) version: u32,
  pub(crate) head: String,
  pub(crate) step: Vec<WalkthroughStep>,
}

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(transparent)]
pub(crate) struct CommentId(pub u64);

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum CommentSide {
  Left,
  Right,
}

/// Immutable source coordinates, independent of the rows used to render a
/// comment occurrence.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct CommentAnchor {
  pub(crate) revision: String,
  pub(crate) path: String,
  pub(crate) side: CommentSide,
  pub(crate) first_line: u64,
  pub(crate) last_line: u64,
}

impl CommentAnchor {
  pub(crate) fn validate(&self) -> Result<()> {
    ensure!(
      (self.revision.len() == 40 || self.revision.len() == 64)
        && self.revision.bytes().all(|byte| byte.is_ascii_hexdigit()),
      "comment anchor requires a full commit identity"
    );
    RepositoryPath::new(self.path.as_bytes().to_vec())?;
    ensure!(
      self.first_line > 0 && self.first_line <= self.last_line && self.last_line <= MAX_COUNTER,
      "invalid comment source range"
    );
    Ok(())
  }

  /// Build the inline comment GitHub receives for a draft at this anchor.
  pub(crate) fn submission(&self, body: &str) -> Result<ReviewSubmissionComment> {
    let side = match self.side {
      CommentSide::Left => DiffSide::Left,
      CommentSide::Right => DiffSide::Right,
    };
    let start_line = (self.first_line != self.last_line)
      .then(|| u32::try_from(self.first_line))
      .transpose()?;
    Ok(ReviewSubmissionComment {
      body: body.into(),
      path: self.path.clone(),
      line: u32::try_from(self.last_line)?,
      side,
      start_line,
      start_side: start_line.map(|_| side),
    })
  }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub(crate) struct RemoteCommentIdentity {
  pub(crate) node_id: String,
  pub(crate) database_id: u64,
  pub(crate) url: String,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
pub(crate) struct CommentRecord {
  pub(crate) region: RegionId,
  pub(crate) remote: Option<RemoteCommentIdentity>,
  pub(crate) anchor: Option<CommentAnchor>,
  pub(crate) viewer_did_author: bool,
  pub(crate) deleted: bool,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
pub(crate) struct ReviewCommentSnapshot {
  pub(crate) document: DocumentId,
  pub(crate) comment: CommentId,
  pub(crate) region: RegionId,
  pub(crate) revision: RegionRevision,
  pub(crate) sequence: EditSequence,
  pub(crate) text: String,
  pub(crate) baseline: String,
  pub(crate) conflict: Option<String>,
  pub(crate) dirty: bool,
  pub(crate) uncertain: bool,
  pub(crate) saving: bool,
  pub(crate) deleted: bool,
  pub(crate) viewer_did_author: bool,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct StoredComment {
  pub(crate) identity: CommentId,
  pub(crate) record: CommentRecord,
  pub(crate) field: ReviewCommentSnapshot,
  pub(crate) target: Option<CommentTarget>,
}

impl StoredComment {
  /// Identify a local draft independently of its deleted marker.
  pub(crate) fn authored(&self) -> bool {
    self.record.remote.is_none() && self.record.anchor.is_some()
  }

  /// Mark a removed or successfully published draft as deleted.
  pub(crate) fn delete_draft(&mut self) {
    self.record.deleted = true;
    self.field.deleted = true;
  }
}

#[derive(Debug, Serialize, serde::Deserialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct PendingPrField {
  pub(crate) region: RegionId,
  pub(crate) capture: SaveRestoration,
}

impl Clone for PendingPrField {
  fn clone(&self) -> Self {
    Self {
      region: self.region.clone(),
      capture: SaveRestoration {
        revision: self.capture.revision,
        sequence: self.capture.sequence,
        text: self.capture.text.clone(),
        uncertain: self.capture.uncertain,
      },
    }
  }
}

fn present<'de, T: Deserialize<'de>, D: serde::Deserializer<'de>>(
  input: D,
) -> Result<Option<T>, D::Error> {
  T::deserialize(input).map(Some)
}

fn saved_progress<'de, D: serde::Deserializer<'de>>(
  input: D,
) -> Result<Option<Option<SavedReviewProgress>>, D::Error> {
  present(input)
    .map_err(|error| serde::de::Error::custom(format!("decode saved PR review progress: {error}")))
}

// A walkthrough is derived from a commit. Ignore an unreadable one without
// blocking unrelated authored text or preventing a new walkthrough.
fn walkthrough<'de, D: serde::Deserializer<'de>>(
  input: D,
) -> Result<Option<ReviewWalkthrough>, D::Error> {
  #[derive(Deserialize)]
  #[serde(untagged)]
  enum Saved {
    Current(ReviewWalkthrough),
    Obsolete(serde::de::IgnoredAny),
  }
  Ok(match Saved::deserialize(input)? {
    Saved::Current(value) => Some(value),
    Saved::Obsolete(_) => None,
  })
}
