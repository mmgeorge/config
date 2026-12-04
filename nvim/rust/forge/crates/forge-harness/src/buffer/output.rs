use std::path::{Path, PathBuf};

use anyhow::{Context, Result, ensure};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock},
    document::BufferDocument,
    identity::{BlockId, DocumentId, DocumentRevision},
    patch::{BufferPatch, BufferSnapshot},
    text::BufferText,
};
use serde::Serialize;

use super::tool::{OwnedToolExport, ToolOutputSnapshot};

pub struct OutputDocument {
    document: BufferDocument,
    output: ToolOutputSnapshot,
    export: Option<OwnedToolExport>,
    complete: bool,
}

#[derive(Serialize)]
pub struct OutputDelivery {
    pub patch: Option<BufferPatch>,
    pub more: bool,
}

impl OutputDocument {
    pub fn new(id: DocumentId, mut output: ToolOutputSnapshot) -> Result<Self> {
        output.expand();
        Ok(Self {
            document: BufferDocument::new(id, Vec::new())?,
            output,
            export: None,
            complete: false,
        })
    }

    pub fn snapshot(&self) -> BufferSnapshot {
        self.document.snapshot()
    }

    pub fn demand(&mut self, revision: DocumentRevision) -> Result<OutputDelivery> {
        ensure!(
            self.document.revision() == revision,
            "tool output document revision changed"
        );
        if self.complete {
            return Ok(OutputDelivery {
                patch: None,
                more: false,
            });
        }
        self.output.prepare_batch()?;
        let Some(batch) = self.output.next_batch(256, 65536)? else {
            self.complete = true;
            return Ok(OutputDelivery {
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
        self.output.accept_batch(&batch)?;
        self.complete = batch.complete;
        Ok(OutputDelivery {
            patch,
            more: !self.complete,
        })
    }

    pub fn export(
        &mut self,
        directory: &Path,
        trace: std::sync::Arc<crate::trace::TraceStore>,
        session_id: &str,
    ) -> Result<PathBuf> {
        ensure!(
            directory.is_absolute(),
            "tool export directory must be absolute"
        );
        let export = match &mut self.export {
            Some(export) => export,
            missing @ None => missing.insert(
                self.output
                    .export_saved_output(directory, trace, session_id)?,
            ),
        };
        Ok(export
            .path()
            .context("owned tool export has already closed")?
            .to_owned())
    }

    pub fn close(&mut self) -> Result<()> {
        if let Some(export) = &mut self.export {
            export.close()?;
        }
        self.export = None;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::super::tool::ToolOutputView;
    use super::*;

    #[test]
    fn rejected_demand_preserves_complete_source_and_export_lifetime() -> Result<()> {
        let source = (0..1001)
            .map(|line| format!("line {line}\n"))
            .collect::<String>();
        let output = ToolOutputView::new(crate::buffer::identity::DisplayId::test(), &source);
        let mut document = OutputDocument::new(DocumentId("tool:test".into()), output.snapshot())?;
        assert!(document.demand(DocumentRevision(1)).is_err());
        let mut revision = DocumentRevision(0);
        loop {
            let delivery = document.demand(revision)?;
            if let Some(patch) = delivery.patch {
                assert!(patch.next_rows - patch.base_rows <= 256);
                revision = patch.next;
            }
            if !delivery.more {
                break;
            }
        }
        assert_eq!(
            document
                .snapshot()
                .block
                .iter()
                .map(|block| block.text.row_count())
                .sum::<usize>(),
            1001
        );
        let directory = tempfile::tempdir()?;
        let path = document.export(
            directory.path(),
            std::sync::Arc::new(crate::trace::TraceStore::open(directory.path())?),
            "output-test",
        )?;
        assert_eq!(std::fs::read_to_string(&path)?, source);
        document.close()?;
        assert!(!path.exists());
        Ok(())
    }

    #[test]
    fn deferred_output_keeps_partial_utf8_rows_and_the_captured_end() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("tool.log");
        let long_row = "a".repeat(65535 - "first\n\u{1b}[31m".len());
        let saved = format!("first\n{long_row}\u{1b}[31mé\u{1b}[0m\nlast\n");
        std::fs::write(&path, &saved)?;
        let output = ToolOutputView::file(
            crate::buffer::identity::DisplayId::test(),
            path.clone(),
            saved.len() as u64,
        );
        let mut snapshot = output.complete_snapshot();
        snapshot.expand();
        std::fs::write(&path, saved + "later output\n")?;

        snapshot.prepare_batch()?;
        let first = snapshot
            .next_batch(256, 65536)?
            .context("first complete row")?;
        assert_eq!(first.row, ["first"]);
        assert!(!first.complete);
        snapshot.accept_batch(&first)?;

        snapshot.prepare_batch()?;
        let middle = snapshot
            .next_batch(1, 65536)?
            .context("completed long row")?;
        assert_eq!(middle.row, [long_row + "é"]);
        assert!(!middle.complete);
        snapshot.accept_batch(&middle)?;

        let final_batch = snapshot
            .next_batch(256, 65536)?
            .context("captured last row")?;
        assert_eq!(final_batch.row, ["last"]);
        assert!(final_batch.complete);
        snapshot.accept_batch(&final_batch)?;
        assert!(snapshot.next_batch(256, 65536)?.is_none());
        Ok(())
    }
}
