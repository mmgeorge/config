//! Compare host responses with the protocol recordings replayed by the editor.

mod recording;

pub use recording::{assert_matches_recording, recording_path};
