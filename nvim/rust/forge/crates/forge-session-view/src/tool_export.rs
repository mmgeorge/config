use std::io::Write;
use std::path::Path;
use std::sync::Arc;

use anyhow::{Context, Result};

pub struct OwnedToolExport {
    file: Option<tempfile::NamedTempFile>,
    trace: Arc<forge_trace::TraceStore>,
    session_id: String,
}

impl OwnedToolExport {
    pub fn create(
        saved: &forge_exchange::turn::ToolOutputText,
        trace: Arc<forge_trace::TraceStore>,
        session_id: &str,
    ) -> Result<Self> {
        let mut file = tempfile::Builder::new()
            .prefix("forge-tool-output-")
            .suffix(".txt")
            .tempfile()
            .context("create temporary tool output export")?;
        for chunk in saved.chunks() {
            file.write_all(chunk.as_bytes())?;
        }
        Ok(Self {
            file: Some(file),
            trace,
            session_id: session_id.into(),
        })
    }

    pub fn path(&self) -> Option<&Path> {
        self.file.as_ref().map(tempfile::NamedTempFile::path)
    }

    pub fn close(&mut self) -> Result<()> {
        if let Some(file) = self.file.take() {
            match file.close() {
                Ok(()) => {}
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(error).context("remove temporary tool output export"),
            }
        }
        Ok(())
    }
}

impl Drop for OwnedToolExport {
    fn drop(&mut self) {
        if let Err(error) = self.close() {
            #[derive(serde::Serialize)]
            struct CleanupFailure {
                error: String,
            }
            self.trace.record(
                &self.session_id,
                "tool.export_cleanup_failed",
                CleanupFailure {
                    error: format!("{error:#}"),
                },
            );
        }
    }
}
