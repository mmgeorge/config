use std::{collections::BTreeMap, sync::Arc};

use forge_buffer::{
    block::BufferBlock,
    document::BufferDocument,
    identity::{BlockId, TargetId},
};

use super::{
    ReviewTarget,
    file::{RetainedFile, ReviewRows},
};
use crate::error::Result;

#[derive(Clone)]
pub(crate) struct RetainedCommit {
    pub(crate) anchor: BlockId,
    pub(crate) file: Vec<CommitFile>,
}

#[derive(Clone)]
pub(crate) enum CommitFile {
    Source {
        status: String,
        file: Box<RetainedFile>,
    },
    Raw(ReviewRows),
}

impl CommitFile {
    pub(crate) fn raw(block: Vec<BufferBlock>) -> Self {
        let mut rows = ReviewRows::default();
        rows.prepare(block);
        Self::Raw(rows)
    }

    pub(crate) fn rows(&self) -> &ReviewRows {
        match self {
            Self::Source { file, .. } => &file.rows,
            Self::Raw(rows) => rows,
        }
    }

    pub(crate) fn rows_mut(&mut self) -> &mut ReviewRows {
        match self {
            Self::Source { file, .. } => &mut file.rows,
            Self::Raw(rows) => rows,
        }
    }

    fn target(&self) -> Option<&Arc<BTreeMap<TargetId, ReviewTarget>>> {
        match self {
            Self::Source { file, .. } => Some(&file.target),
            Self::Raw(_) => None,
        }
    }
}

impl RetainedCommit {
    /// Borrow targets from their individual commit file owners.
    pub(crate) fn targets(&self) -> impl Iterator<Item = (&TargetId, &ReviewTarget)> {
        self.file
            .iter()
            .filter_map(CommitFile::target)
            .flat_map(|target| target.iter())
    }

    /// Capture source and raw file bodies independently for a complete document reflow.
    pub(crate) fn capture_rows(
        &self,
        buffer: Option<&BufferDocument>,
    ) -> Result<Vec<Vec<BufferBlock>>> {
        let mut start = buffer
            .and_then(|document| document.block_index(&self.anchor))
            .map(|index| index + 1);
        self.file
            .iter()
            .map(|file| {
                let rows = file.rows().capture(buffer, start)?;
                start = start.map(|index| index + file.rows().published_count);
                Ok(rows)
            })
            .collect()
    }

    /// Adopt the new layout or keep the captured rows with their file if the heading vanished.
    pub(crate) fn adopt_reflow(
        &mut self,
        counts: Vec<usize>,
        detached: Option<Vec<Vec<BufferBlock>>>,
    ) {
        if let Some(detached) = detached {
            for (file, rows) in self.file.iter_mut().zip(detached) {
                file.rows_mut().detach(rows);
            }
        } else {
            for (file, count) in self.file.iter_mut().zip(counts) {
                file.rows_mut().publish(count);
            }
        }
    }

    /// Keep target actions from unchanged file rows in the document's action table.
    pub(crate) fn update_targets(
        &self,
        previous: Option<&Self>,
        targets: &mut BTreeMap<TargetId, ReviewTarget>,
    ) {
        for (index, current) in self.file.iter().enumerate() {
            let Some(current) = current.target() else {
                continue;
            };
            if let Some(prior) = previous.and_then(|previous| previous.file[index].target()) {
                if Arc::ptr_eq(prior, current) {
                    continue;
                }
                for id in prior.keys() {
                    targets.remove(id);
                }
            }
            targets.extend(
                current
                    .iter()
                    .map(|(id, action)| (id.clone(), action.clone())),
            );
        }
    }
}
