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
