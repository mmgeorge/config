mod gate;

pub(crate) use gate::CheckpointTask;
pub use gate::{CheckpointGateError, ToolGate};

pub(crate) use forge_checkpoint::{
    CheckpointCaptureError, RestoreJournal, RestorePreview, RestoreState, RunningRestoreClaim,
    capture_directory,
};
pub use forge_checkpoint::{
    CheckpointFile, CheckpointRecord, GitCheckpoint, checkpoint_diff,
};
