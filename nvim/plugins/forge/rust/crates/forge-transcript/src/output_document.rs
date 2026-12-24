use std::io::Write;
use std::path::PathBuf;

use crate::error::{Context, Result, ensure};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock},
    document::BufferDocument,
    identity::{BlockId, DocumentId, DocumentRevision},
    patch::{BufferPatch, BufferSnapshot},
    text::BufferText,
};
use serde::Serialize;

use crate::tool_output::ToolOutputSnapshot;

/// Display a captured tool output with a cursor for loading more rows.
pub struct OutputDocument {
    document: BufferDocument,
    output: ToolOutputSnapshot,
    export: Option<tempfile::NamedTempFile>,
}

/// The next patch and whether more rows remain in the captured output.
#[derive(Serialize)]
pub struct OutputPage {
    /// The visible rows added at the requested revision.
    pub patch: Option<BufferPatch>,
    /// Whether the reader can request another page.
    pub more: bool,
}

impl OutputDocument {
    /// Start an empty output document. Parse the captured bytes on the first page request.
    pub fn new(id: DocumentId, output: ToolOutputSnapshot) -> Result<Self> {
        Ok(Self {
            document: BufferDocument::new(id, Vec::new())?,
            output,
            export: None,
        })
    }

    /// Snapshot the pages already loaded into the editor document.
    pub fn snapshot(&self) -> BufferSnapshot {
        self.document.snapshot()
    }

    /// Append the next rows if the reader still holds the current document revision.
    pub fn demand(&mut self, revision: DocumentRevision) -> Result<OutputPage> {
        ensure!(
            self.document.revision() == revision,
            "tool output document revision changed"
        );
        let Some(batch) = self.output.next_batch(256, 65536)? else {
            return Ok(OutputPage {
                patch: None,
                more: false,
            });
        };
        let text = BufferText::from_rows(&batch.row)?;
        let block = BufferBlock {
            id: BlockId(format!("tool:output:{}", batch.start_row)),
            text,
            metadata: BlockMetadata::default(),
        };
        let end = self.document.block_count();
        let patch = self.document.edit(end..end, vec![block])?;
        self.output.advance(batch.row.len());
        Ok(OutputPage {
            patch,
            more: !batch.complete,
        })
    }

    /// Write the captured bytes to a temporary file scoped to this document.
    pub fn export(&mut self) -> Result<PathBuf> {
        if let Some(file) = &self.export {
            return Ok(file.path().to_path_buf());
        }
        let mut file = tempfile::Builder::new()
            .prefix("forge-tool-output-")
            .suffix(".txt")
            .tempfile()
            .context("create temporary tool output export")?;
        for chunk in self.output.saved().chunks() {
            file.write_all(chunk.as_bytes())?;
        }
        Ok(self.export.insert(file).path().to_path_buf())
    }

    /// Remove this document's exported file and report removal errors.
    pub fn close(&mut self) -> Result<()> {
        let Some(file) = self.export.take() else {
            return Ok(());
        };
        match file.close() {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error).context("remove temporary tool output export"),
        }
    }
}
