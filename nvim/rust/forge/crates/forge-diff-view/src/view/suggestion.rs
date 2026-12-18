//! Compare captured text without consulting a live file or granting Git actions.
use forge_diff::source::DocumentPair;
use std::sync::Arc;

use forge_buffer::ContractError;
use forge_buffer::block::{BlockAnchor, BufferBlock, FoldRange, TextPosition};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_markdown::markdown::RenderedMarkdown;
use forge_markdown::suggestion::{SuggestionEdit, SuggestionTarget};

use super::{
    model::*,
    projection::{CapturedComparison, ComparisonProjection, DiffProjection, PageRequest},
    source::{CapturedSource, DiffContent, DiffSource},
};
use forge_buffer::{
    identity::DocumentId,
    region::{Boundary, RegionLayout},
    width::WidthProfile,
};
use forge_syntax::source::{Representation, SourceVersion};

/// Embed a completed reply's validated replacement at its Markdown fence.
pub fn project(
    rendered: &mut RenderedMarkdown,
    target: &SuggestionTarget,
    retained: Option<&SuggestionPages>,
    pages: usize,
) -> Result<Option<SuggestionPages>, ContractError> {
    let mut prepared = None;
    let mut headings = Vec::new();
    forge_markdown::suggestion::project(rendered, target, |edit, id| {
        let mut stream = match retained {
            Some(stream) if stream.id == *id && *stream.edit == *edit => stream.clone(),
            Some(_) => return Err(ContractError("suggestion evidence changed")),
            None => SuggestionPages::new(edit, id)?,
        };
        stream.extend(pages.max(1))?;
        let blocks = stream
            .blocks
            .iter()
            .flat_map(|page| page.iter().cloned())
            .collect::<Vec<_>>();
        prepared = Some(stream);
        let mut row = 0;
        for block in &blocks {
            if block.metadata.gutter.is_empty() {
                headings.push((FoldId(block.id.0.clone()), row));
            }
            row += block.text.row_count();
        }
        Ok(blocks)
    })?;
    if let Some(preview) = &rendered.suggestion {
        if let Some(stream) = &prepared
            && stream.projection.more()
        {
            rendered
                .block
                .metadata
                .section
                .push(forge_buffer::block::DeferredSection {
                    id: FoldId(preview.target.0.clone()),
                    revision: stream.pages() as u64,
                    open: true,
                    more: true,
                });
        }
        let mut end = preview.rows.end;
        for (id, offset) in headings.into_iter().rev() {
            let start = preview.rows.start + offset;
            if offset == 0 {
                end = preview.rows.end;
            }
            if end > start + 1 {
                rendered.block.metadata.fold.push(FoldRange {
                    id,
                    start: TextPosition {
                        row: start,
                        column: 0,
                    },
                    end: BlockAnchor {
                        block: rendered.block.id.clone(),
                        position: TextPosition {
                            row: end,
                            column: 0,
                        },
                    },
                    closed: false,
                    heading_marker: true,
                    heading_start: None,
                    collapsed_suffix: None,
                    collapse_children: false,
                    expand_children: false,
                });
            }
            end = start;
        }
    }
    Ok(prepared)
}

struct SuggestionSource<'a>(&'a SuggestionEdit);

impl super::source::ComparisonSource for SuggestionSource<'_> {
    type Key = ();
    type Error = ContractError;

    fn content(&self, _: &()) -> Result<Option<super::source::Comparison>, ContractError> {
        let edit = self.0;
        let line_offset = usize::try_from(edit.first_line - 1)
            .map_err(|_| ContractError("source offset overflow"))?;
        let start = usize::try_from(edit.start_line - edit.first_line)
            .map_err(|_| ContractError("source start overflow"))?;
        let end = usize::try_from(edit.end_line - edit.first_line)
            .map_err(|_| ContractError("source end overflow"))?;
        let original = &edit.original;
        let source = DocumentPair::Both(
            version(original.iter())?,
            version(
                original[..start]
                    .iter()
                    .chain(&edit.replacement)
                    .chain(&original[end + 1..]),
            )?,
        );
        Ok(Some(super::source::Comparison {
            source,
            line_offset,
            language: None,
            matching: super::source::Matching::Lines,
        }))
    }
}

/// A reply owns its immutable edit and the cursor following the last delivered page.
#[derive(Clone)]
pub struct SuggestionPages {
    id: TargetId,
    edit: Arc<SuggestionEdit>,
    projection: ComparisonProjection,
    content: Arc<DiffContent>,
    request: PageRequest,
    blocks: Vec<Arc<[BufferBlock]>>,
}

impl SuggestionPages {
    fn new(edit: &SuggestionEdit, id: &TargetId) -> Result<Self, ContractError> {
        use super::source::ComparisonSource;
        let comparison = SuggestionSource(edit)
            .content(&())?
            .ok_or(ContractError("missing captured comparison"))?;
        let projection = ComparisonProjection::new(
            BlockId(id.0.clone()),
            comparison.source.clone(),
            comparison.line_offset,
        )?;
        let identity = format!(
            "{:?}/{:?}/{}",
            comparison.source.old().identity(),
            comparison.source.new_side().identity(),
            comparison.line_offset
        );
        let version = FileVersion {
            file: FileId(edit.path.clone()),
            comparison: ComparisonId(identity),
        };
        let view = ViewStamp {
            instance: DiffViewInstance {
                document: DocumentId(id.0.clone()),
                id: DiffViewInstanceId(id.0.clone()),
                scope: ScopeId(id.0.clone()),
            },
            epoch: Epoch(0),
            options: None,
        };
        let source = CapturedSource {
            instance: view.instance.clone(),
            epoch: view.epoch.clone(),
            version: version.clone(),
            evidence: Arc::new(DiffContent::Comparison(comparison)),
        };
        let content = source
            .content(ContentRequest {
                view: view.clone(),
                version: version.clone(),
            })
            .map_err(|_| ContractError("suggestion evidence changed"))?;
        let request = PageRequest {
            view,
            placement: FilePlacement {
                section: SectionId(id.0.clone()),
                file: version.file.clone(),
            },
            version,
            membership: Membership::Whole,
            node: NodeRef {
                id: FoldId(id.0.clone()),
                generation: 0,
            },
            loaded_rows: 0,
            layout: RegionLayout {
                width: WidthProfile::default(),
                indent_cells: 0,
                parent: None,
            },
            limits: super::page_limits(),
        };
        Ok(Self {
            id: id.clone(),
            edit: Arc::new(edit.clone()),
            blocks: vec![Arc::from([projection.heading(&edit.path)?])],
            projection,
            request,
            content,
        })
    }

    /// Exclude the file heading from the source extent.
    pub fn pages(&self) -> usize {
        self.blocks.len() - 1
    }

    /// Advance only the private successor, preserving the last published extent on failure.
    pub fn extend(&mut self, pages: usize) -> Result<(), ContractError> {
        let adapter = CapturedComparison {
            end: Boundary::DocumentEnd,
        };
        while self.pages() < pages && self.projection.more() {
            let page = adapter
                .prepare(&self.content, Some(&self.projection), &self.request)
                .map_err(|_| ContractError("suggestion page preparation failed"))?;
            self.projection = page.successor;
            self.request.loaded_rows = self.projection.loaded_rows();
            for edit in page.edits {
                self.blocks.push(edit.insert.into());
            }
        }
        Ok(())
    }
}

/// Terminate every captured line so deleting a span differs from inserting a blank line.
fn version<'a>(lines: impl Iterator<Item = &'a String>) -> Result<SourceVersion, ContractError> {
    let mut text = String::new();
    for line in lines {
        text.push_str(line);
        text.push('\n');
    }
    SourceVersion::new(text.into_bytes(), Representation::DisplayOnly)
        .map_err(|_| ContractError("invalid suggestion source"))
}
