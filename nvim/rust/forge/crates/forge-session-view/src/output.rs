use std::path::PathBuf;

use anyhow::{Context, Result, ensure};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock},
    document::BufferDocument,
    identity::{BlockId, DocumentId, DocumentRevision},
    patch::{BufferPatch, BufferSnapshot},
    text::BufferText,
};
use serde::Serialize;

use super::tool_export::OwnedToolExport;
use forge_transcript::tool::ToolOutputSnapshot;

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
        trace: std::sync::Arc<forge_trace::TraceStore>,
        session_id: &str,
    ) -> Result<PathBuf> {
        let export = match &mut self.export {
            Some(export) => export,
            missing @ None => missing.insert(OwnedToolExport::create(
                self.output.saved(),
                trace,
                session_id,
            )?),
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
    use super::*;
    use forge_transcript::tool::ToolOutputView;

    struct Storage(PathBuf);

    impl forge_trace::TraceStorage for Storage {
        fn directory(&self) -> &std::path::Path {
            &self.0
        }
        fn saved_level(&self) -> Option<forge_trace::LogLevel> {
            None
        }
        fn save_level(&self, _: forge_trace::LogLevel) -> forge_trace::TraceResult<()> {
            Ok(())
        }
    }

    #[test]
    fn rejected_demand_preserves_complete_source_and_export_lifetime() -> Result<()> {
        let source = (0..1001)
            .map(|line| format!("line {line}\n"))
            .collect::<String>();
        let output = ToolOutputView::new(forge_transcript::identity::DisplayId::live(0), &source);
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
            std::sync::Arc::new(forge_trace::TraceStore::open(directory.path(), |root| {
                Ok(Storage(root.to_owned()))
            })?),
            "output-test",
        )?;
        assert!(!path.starts_with(directory.path()));
        assert_eq!(std::fs::read_to_string(&path)?, source);
        document.close()?;
        assert!(!path.exists());
        Ok(())
    }

    #[test]
    fn resident_output_snapshot_keeps_utf8_rows_and_the_captured_end() -> Result<()> {
        let long_row = "a".repeat(65535);
        let saved = format!("first\n{long_row}\u{1b}[31mé\u{1b}[0m\nlast\n");
        let mut output =
            ToolOutputView::new(forge_transcript::identity::DisplayId::live(0), &saved);
        let mut snapshot = output.complete_snapshot();
        snapshot.expand();
        output.append("later output\n")?;

        let first = snapshot
            .next_batch(256, 65536)?
            .context("first complete row")?;
        assert_eq!(first.row, ["first"]);
        assert!(!first.complete);
        snapshot.accept_batch(&first)?;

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
