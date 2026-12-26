use super::{ISSUE_FIELD, IssueDocument, field_block};
use crate::error::{Context, Result, ensure};
use forge_buffer::{
    block::TextRange,
    identity::{InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferPatch,
    sequence::SequenceEdit,
    view::DocumentViewChange,
    width::WidthProfile,
};
use serde::Serialize;

/// Ask Neovim to open a URL selected in an issue document.
#[derive(Serialize)]
pub struct IssueBrowserRequest {
    pub(crate) id: String,
    #[serde(flatten)]
    pub(crate) input: DocumentInput,
    kind: &'static str,
    pub(crate) url: String,
}

pub(crate) struct IssueViewCapture {
    change: DocumentViewChange,
    view: ViewId,
    close: bool,
    source_generation: u64,
    pub(crate) width: WidthProfile,
    pub detail: forge_github::model::IssueDetail,
    pub(crate) fields: Vec<forge_buffer::block::BufferBlock>,
}

impl IssueDocument {
    pub(crate) fn prepare_view(
        &mut self,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<Option<IssueViewCapture>> {
        let change = self.views.prepare_open(view.clone(), width)?;
        self.capture_view(change, view, false)
    }
    pub(crate) fn prepare_close_view(&mut self, view: &ViewId) -> Result<Option<IssueViewCapture>> {
        let change = self.views.prepare_close(view);
        self.capture_view(change, view.clone(), true)
    }
    fn capture_view(
        &mut self,
        change: DocumentViewChange,
        view: ViewId,
        close: bool,
    ) -> Result<Option<IssueViewCapture>> {
        let width = self.views.profile_after(&change);
        if width.is_none_or(|width| width == &self.width) {
            self.views.apply(change)?;
            if close {
                self.input.remove(&view);
            } else {
                self.input.entry(view).or_insert(InputSequence(0));
            }
            return Ok(None);
        }
        let width = width.expect("changed profile").clone();
        let fields = ISSUE_FIELD
            .iter()
            .map(|name| field_block(&self.edits, name))
            .collect::<Result<Vec<_>>>()?;
        Ok(Some(IssueViewCapture {
            change,
            view,
            close,
            width,
            source_generation: self.source_generation,
            detail: self.detail.clone(),
            fields,
        }))
    }
    pub(crate) fn adopt_view(
        &mut self,
        capture: IssueViewCapture,
        rows: crate::issues::render::IssueRows,
    ) -> Result<Option<BufferPatch>> {
        ensure!(
            self.source_generation == capture.source_generation
                && self.views.profile_after(&capture.change) == Some(&capture.width),
            "issue source changed during view analysis"
        );
        let mut changes = Vec::new();
        for block in rows.block {
            let current = self
                .buffer
                .block(&block.id)
                .context("issue reflow changed block identity")?;
            if !current.metadata.editable_region.is_empty() {
                ensure!(
                    !block.metadata.editable_region.is_empty(),
                    "issue reflow removed field identity"
                );
                continue;
            }
            ensure!(
                block.metadata.editable_region.is_empty(),
                "issue reflow introduced editable field"
            );
            if current != &block {
                let index = self
                    .buffer
                    .block_index(&block.id)
                    .context("issue reflow omitted block position")?;
                changes.push(SequenceEdit {
                    range: index..index + 1,
                    block: vec![block],
                });
            }
        }
        let patch = if changes.is_empty() {
            None
        } else {
            self.buffer.edit_many(changes)?
        };
        self.target = rows.target;
        self.width = capture.width;
        self.views.apply(capture.change)?;
        if capture.close {
            self.input.remove(&capture.view);
        } else {
            self.input.entry(capture.view).or_insert(InputSequence(0));
        }
        Ok(patch)
    }
    pub(crate) fn act(&mut self, input: DocumentInput) -> Result<IssueBrowserRequest> {
        input.validate()?;
        ensure!(
            &input.document == self.edits.document_id() && input.revision == self.buffer.revision(),
            "stale issue document input"
        );
        let previous = self.input.get(&input.view).context("unknown issue view")?;
        ensure!(input.sequence > *previous, "replayed issue input");
        ensure!(input.action == "browse", "unknown issue action");
        let block = self
            .buffer
            .block(&input.block)
            .context("unknown issue block")?;
        TextRange {
            start: input.position,
            end: input.position,
        }
        .validate(&block.text)?;
        let url = if let Some(target) = &input.target {
            ensure!(
                block.target_at(input.position) == Some(target),
                "issue target differs from captured position"
            );
            self.target
                .get(target)
                .context("unknown issue source target")?
                .clone()
        } else {
            self.detail.url.clone()
        };
        ensure!(
            url.starts_with("https://") || url.starts_with("http://"),
            "issue source is not a browser URL"
        );
        ensure!(
            !url.chars().any(char::is_control),
            "issue source URL contains control characters"
        );
        self.input.insert(input.view.clone(), input.sequence);
        Ok(IssueBrowserRequest {
            id: format!("issue:browse:{}", input.sequence.0),
            input,
            kind: "browser",
            url,
        })
    }
}
