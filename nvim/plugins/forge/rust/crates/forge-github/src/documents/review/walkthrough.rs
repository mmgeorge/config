use serde::Serialize;

pub(crate) use crate::draft::review::{ReviewWalkthrough, WalkthroughSide, WalkthroughStep};

/// A step with the identity the editor needs to find its file's rows.
#[derive(Debug, Serialize)]
pub(crate) struct WalkthroughStepPresentation {
  /// The resolved step.
  #[serde(flatten)]
  pub(crate) step: WalkthroughStep,
  /// Block identity prefix shared by every diff row of the step's file.
  pub(crate) scope: String,
}

/// The walkthrough of an open pull request as the editor shows it.
#[derive(Debug, Serialize)]
pub(crate) struct WalkthroughPresentation {
  /// True when the pull request head moved after the steps were resolved.
  /// `step` is then empty, because the stored rows describe another commit.
  pub(crate) stale: bool,
  /// Steps in authored order.
  pub(crate) step: Vec<WalkthroughStepPresentation>,
}
