mod diff_view;
mod ignored;
mod mutation;
mod navigation;
pub use mutation::{StatusActionAccepted, StatusOperationTicket, StatusUpdate};
pub mod protocol;
pub use protocol::{StatusDelta, StatusInput, StatusLocation, StatusSelection, StatusSnapshot};
use serde::{Deserialize, Serialize};

pub mod context;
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

pub use forge_buffer::BodyState;
pub use service::{
    FileBodyUpdate, DiscussionPlacement, DiscussionSource, NavigationReply, CursorMove,
    StatusOpenTarget, StatusService,
};

pub use write_selection::StatusAction;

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
