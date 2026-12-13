//! Compare host responses with the protocol recordings replayed by the editor.

mod recording;

pub use recording::{
    assert_matches_recording, assert_matches_recording_with_commits, recording_path,
};
