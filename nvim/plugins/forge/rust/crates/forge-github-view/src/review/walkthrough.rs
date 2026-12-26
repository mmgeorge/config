use serde::{Deserialize, Serialize};

/// The comparison source that holds a step's rows.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum WalkthroughSide {
    /// The merge base, used for a removed file.
    Before,
    /// The head commit.
    After,
}

/// One validated comment and the zero-based source rows its card anchors to.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct WalkthroughStep {
    /// Changed file, at its path in the head commit.
    pub(crate) path: String,
    /// Qualified declaration name, or empty for a comment on the whole file.
    pub symbol: String,
    /// Plain-text card heading.
    pub title: Option<String>,
    /// Markdown card body.
    pub(crate) comment: String,
    /// Source that `anchor`, `first`, and `last` count rows in.
    pub side: WalkthroughSide,
    /// Last row of the declaration's signature. Absent for a whole-file comment.
    pub anchor: Option<usize>,
    /// First row of the declaration, or of the file.
    pub first: usize,
    /// Last row of the declaration, or of the file.
    pub last: usize,
}

/// Steps resolved against one head commit.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ReviewWalkthrough {
    pub(crate) version: u32,
    pub(crate) head: String,
    pub(crate) step: Vec<WalkthroughStep>,
}

/// A step with the identity the editor needs to find its file's rows.
#[derive(Debug, Serialize)]
pub struct WalkthroughStepPresentation {
    /// The resolved step.
    #[serde(flatten)]
    pub step: WalkthroughStep,
    /// Block identity prefix shared by every diff row of the step's file.
    pub scope: String,
}

/// The walkthrough of an open pull request as the editor shows it.
#[derive(Debug, Serialize)]
pub struct WalkthroughPresentation {
    /// True when the pull request head moved after the steps were resolved. `step` is then
    /// empty, because the stored rows describe another commit.
    pub stale: bool,
    /// Steps in authored order.
    pub step: Vec<WalkthroughStepPresentation>,
}
