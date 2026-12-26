use super::*;
use crate::issues::render::IssueRows;
use forge_buffer::edit::PreparedFieldMerge;
use forge_buffer::{
    document::PreparedDocumentEdit, identity::DocumentRevision, patch::BufferPatch,
    sequence::SequenceEdit,
};

pub(crate) struct RefreshCapture {
    pub(crate) revision: DocumentRevision,
    pub(crate) fields: Vec<BufferBlock>,
    pub(crate) width: WidthProfile,
}
pub(crate) struct PreparedIssueRefresh<'document> {
    fields: PreparedFieldMerge<'document>,
    buffer: Option<PreparedDocumentEdit<'document>>,
    detail: &'document mut IssueDetail,
    target: &'document mut std::collections::HashMap<forge_buffer::identity::TargetId, String>,
    fresh_required: &'document mut bool,
    source_generation: &'document mut u64,
    next_source_generation: u64,
    incoming: IssueDetail,
    incoming_target: std::collections::HashMap<forge_buffer::identity::TargetId, String>,
    payload: super::DraftFields,
}
impl PreparedIssueRefresh<'_> {
    pub(crate) fn take_draft(&mut self) -> super::DraftFields {
        std::mem::take(&mut self.payload)
    }
    pub(crate) fn commit(self) -> Option<BufferPatch> {
        self.fields.commit();
        let patch = self.buffer.map(PreparedDocumentEdit::commit);
        *self.detail = self.incoming;
        *self.target = self.incoming_target;
        *self.fresh_required = false;
        *self.source_generation = self.next_source_generation;
        patch
    }
}
impl IssueDocument {
    pub(crate) fn capture_refresh(&mut self, detail: &IssueDetail) -> Result<RefreshCapture> {
        validate_detail(&self.repository, &self.node_id, detail)?;
        ensure!(detail.node_id == self.node_id, "issue refresh node changed");
        let revision = self.buffer.revision();
        let merged = self
            .edits
            .prepare_merge(refresh_values(&self.edits, detail)?)?;
        let fields = ISSUE_FIELD
            .into_iter()
            .map(|name| {
                let region = RegionId(name.into());
                field_snapshot_block(region.clone(), merged.snapshot(&region)?)
            })
            .collect::<Result<Vec<_>>>()?;
        Ok(RefreshCapture {
            revision,
            fields,
            width: self.width.clone(),
        })
    }
    pub(crate) fn prepare_refresh(
        &mut self,
        revision: DocumentRevision,
        width: WidthProfile,
        detail: IssueDetail,
        rows: IssueRows,
    ) -> Result<PreparedIssueRefresh<'_>> {
        ensure!(
            self.buffer.revision() == revision && self.width == width,
            "issue changed while rendering refresh rows"
        );
        let next_source_generation = self
            .source_generation
            .checked_add(1)
            .context("issue source generation exhausted")?;
        let mut draft = self.draft_state()?;
        draft.fresh_required = false;
        let merged = self
            .edits
            .prepare_merge(refresh_values(&self.edits, &detail)?)?;
        for name in ISSUE_FIELD {
            let field = merged.snapshot(&RegionId(name.into()))?;
            let saved = draft
                .field
                .get_mut(name)
                .expect("canonical issue draft field");
            saved.text = field.text.to_owned();
            saved.baseline = field.baseline.to_owned();
            saved.revision = field.revision.0;
            saved.sequence = field.sequence.0;
            saved.remote = field.remote.map(str::to_owned);
            saved.uncertain = false;
            saved.pending = None;
        }
        let payload = super::DraftFields::for_issue(&self.repository, self.number, draft);
        let edits = refresh_edits(&self.buffer, rows.block)?;
        let replacement = self.buffer.prepare_edits(edits)?;
        Ok(PreparedIssueRefresh {
            fields: merged,
            buffer: replacement,
            detail: &mut self.detail,
            target: &mut self.target,
            fresh_required: &mut self.fresh_required,
            source_generation: &mut self.source_generation,
            next_source_generation,
            incoming: detail,
            incoming_target: rows.target,
            payload,
        })
    }
}
/// Match remote set ordering to the local draft before comparing field revisions.
fn refresh_values(edits: &EditStore, detail: &IssueDetail) -> Result<Vec<(RegionId, String)>> {
    let mut values = field_values(detail)?;
    for (region, value) in &mut values {
        *value = preserve_spelling(&region.0, edits.snapshot(region)?, std::mem::take(value))?;
    }
    Ok(values)
}

fn refresh_edits(buffer: &BufferDocument, blocks: Vec<BufferBlock>) -> Result<Vec<SequenceEdit>> {
    let mut incoming = blocks.into_iter();
    let mut cursor = 0;
    let mut edits = Vec::new();
    for name in ISSUE_FIELD {
        let id = BlockId(format!("region:{name}"));
        let position = buffer
            .block_index(&id)
            .context("issue refresh field missing")?;
        let mut generated = Vec::new();
        let field = loop {
            let block = incoming
                .next()
                .context("issue field missing from rendered rows")?;
            if block.id == id {
                break block;
            }
            generated.push(block);
        };
        if cursor != position || !generated.is_empty() {
            edits.push(SequenceEdit {
                range: cursor..position,
                block: generated,
            });
        }
        if buffer.block(&id) != Some(&field) {
            edits.push(SequenceEdit {
                range: position..position + 1,
                block: vec![field],
            });
        }
        cursor = position + 1;
    }
    let tail: Vec<_> = incoming.collect();
    if cursor != buffer.block_count() || !tail.is_empty() {
        edits.push(SequenceEdit {
            range: cursor..buffer.block_count(),
            block: tail,
        });
    }
    Ok(edits)
}
