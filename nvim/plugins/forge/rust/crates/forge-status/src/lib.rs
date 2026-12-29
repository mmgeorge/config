mod diff_view;
mod ignored;
mod mutation;
mod navigation;
pub(crate) use mutation::StatusOperationTicket;
pub use mutation::StatusUpdate;
pub(crate) use mutation::StatusActionAccepted;
pub mod protocol;
pub mod rpc;
pub use protocol::{StatusDelta, StatusInput, StatusLocation, StatusSelection, StatusSnapshot};
use serde::{Deserialize, Serialize};

mod context;
pub use context::ContextAction;
mod document;
mod reconcile;
mod restore_index;
mod review;
mod selection;
mod service;
mod source;
pub mod stash;
mod watcher;
mod write_selection;

pub use {
  forge_buffer::BodyState,
  service::{
    DiscussionPlacement, DiscussionSource, FileBodyUpdate, SourceLineReply,
    StatusOpenTarget, StatusService,
  },
};
pub(crate) use write_selection::StatusAction;

#[cfg(test)]
mod tests;

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum StatusSection {
  Staged,
  Unstaged,
  Untracked,
  Conflicted,
  Ignored,
}

pub mod error;
pub use error::StatusError;
