use forge_checkpoint::CheckpointRecord;
use serde::{Deserialize, Serialize};

/// Read evidence attached to historical check records. New runs do not generate it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckEvidence {
    pub checkpoint: CheckpointRecord,
    pub signature: String,
    pub source_identity: String,
}
