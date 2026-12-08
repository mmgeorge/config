use crate::checkpoint::CheckpointRecord;
use anyhow::Result;
use serde::Deserialize;

/// Read the object references in a historical check baseline for storage retention.
pub(crate) fn read_baseline_checkpoint(reader: impl std::io::Read) -> Result<CheckpointRecord> {
    #[derive(Deserialize)]
    struct HistoricalBaseline {
        checkpoint: CheckpointRecord,
    }
    Ok(serde_json::from_reader::<_, HistoricalBaseline>(reader)?.checkpoint)
}
