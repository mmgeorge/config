use anyhow::{Result, ensure};
use forge_checkpoint::CheckpointRecord;
use forge_exchange::checks::CheckRun;
use serde::Deserialize;

/// Read the object references in a historical check baseline for storage retention.
pub(crate) fn read_baseline_checkpoint(reader: impl std::io::Read) -> Result<CheckpointRecord> {
    #[derive(Deserialize)]
    struct HistoricalBaseline {
        checkpoint: CheckpointRecord,
    }
    Ok(serde_json::from_reader::<_, HistoricalBaseline>(reader)?.checkpoint)
}

/// Decode the saved record for a selected state version and check identity.
pub fn decode_saved_record(
    bytes: &[u8],
    version: u32,
    directory_name: &str,
) -> Result<Option<CheckRun>> {
    let value: serde_json::Value = forge_protocol::codec::from_slice(bytes)?;
    if value["version"] != version {
        return Ok(None);
    }
    let run: CheckRun = forge_protocol::codec::from_value(value["run"].clone())?;
    ensure!(
        directory_name == run.id,
        "check history identity differs from its directory"
    );
    Ok(Some(run))
}
