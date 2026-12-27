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

pub(crate) fn prepare_view(
    document: &mut IssueDocument,
    view: ViewId,
    width: WidthProfile,
) -> Result<Option<IssueViewCapture>> {
    let change = document.views.prepare_open(view.clone(), width)?;
    capture_view(document, change, view, false)
}

pub(crate) fn prepare_close_view(document: &mut IssueDocument, view: &ViewId) -> Result<Option<IssueViewCapture>> {
    let change = document.views.prepare_close(view);
    capture_view(document, change, view.clone(), true)
}

fn capture_view(
    document: &mut IssueDocument,
    change: DocumentViewChange,
    view: ViewId,
    close: bool,
) -> Result<Option<IssueViewCapture>> {
    let width = document.views.profile_after(&change);
    if width.is_none_or(|width| width == &document.width) {
        document.views.apply(change)?;
        if close {
            document.input.remove(&view);
        } else {
            document.input.entry(view).or_insert(InputSequence(0));
        }
        return Ok(None);
    }
    let width = width.expect("changed profile").clone();
    let fields = ISSUE_FIELD
        .iter()
        .map(|name| field_block(&document.edits, name))
        .collect::<Result<Vec<_>>>()?;
    Ok(Some(IssueViewCapture {
        change,
        view,
        close,
        width,
        source_generation: document.source_generation,
        detail: document.detail.clone(),
        fields,
    }))
}

pub(crate) fn adopt_view(
    document: &mut IssueDocument,
    capture: IssueViewCapture,
    rows: crate::issues::render::IssueRows,
) -> Result<Option<BufferPatch>> {
    ensure!(
        document.source_generation == capture.source_generation
            && document.views.profile_after(&capture.change) == Some(&capture.width),
        "issue source changed during view analysis"
    );
    let mut changes = Vec::new();
    for block in rows.block {
        let current = document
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
            let index = document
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
        document.buffer.edit_many(changes)?
    };
    document.target = rows.target;
    document.width = capture.width;
    document.views.apply(capture.change)?;
    if capture.close {
        document.input.remove(&capture.view);
    } else {
        document.input.entry(capture.view).or_insert(InputSequence(0));
    }
    Ok(patch)
}

pub(crate) fn act(document: &mut IssueDocument, input: DocumentInput) -> Result<IssueBrowserRequest> {
    input.validate()?;
    ensure!(
        &input.document == document.edits.document_id() && input.revision == document.buffer.revision(),
        "stale issue document input"
    );
    let previous = document.input.get(&input.view).context("unknown issue view")?;
    ensure!(input.sequence > *previous, "replayed issue input");
    ensure!(input.action == "browse", "unknown issue action");
    let block = document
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
        document.target
            .get(target)
            .context("unknown issue source target")?
            .clone()
    } else {
        document.detail.url.clone()
    };
    ensure!(
        url.starts_with("https://") || url.starts_with("http://"),
        "issue source is not a browser URL"
    );
    ensure!(
        !url.chars().any(char::is_control),
        "issue source URL contains control characters"
    );
    document.input.insert(input.view.clone(), input.sequence);
    Ok(IssueBrowserRequest {
        id: format!("issue:browse:{}", input.sequence.0),
        input,
        kind: "browser",
        url,
    })
}
