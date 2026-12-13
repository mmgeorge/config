use std::io::Write;
use std::path::Path;

use crate::error::{Context, Result};

pub struct OwnedToolExport {
    file: Option<tempfile::NamedTempFile>,
}

impl OwnedToolExport {
    pub fn create(saved: &forge_exchange::turn::ToolOutputText) -> Result<Self> {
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
        let _ = self.close();
    }
}
