//! Compare a verified selection against its proposed replacement without granting Git actions.
use forge_diff::engine::DiffEngine;
use forge_diff::source::DocumentPair;
use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use forge_buffer::ContractError;
use forge_buffer::block::{BlockAnchor, BufferBlock, FoldRange, TextPosition};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_markdown::markdown::RenderedMarkdown;
use forge_markdown::suggestion::{SuggestionEdit, SuggestionTarget};

use super::projection::{ComparisonProjection, PageCursor};
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::WorkPriority;

/// Current disposition of a single verified suggestion.
#[derive(Clone)]
pub enum Preview {
    Ready(Box<SuggestionPages>),
    Applied,
    Outdated,
}

impl Preview {
    /// Compare the entire current document while keeping the captured edit for application.
    pub async fn resolve(
        edit: &SuggestionEdit,
        id: &TargetId,
        text: &str,
        syntax: &Arc<SourceAnalysis>,
        diff: &Arc<DiffEngine>,
    ) -> Result<Self, ContractError> {
        let lines: Vec<_> = text.lines().collect();
        if edit.first_line == 0 || edit.start_line < edit.first_line || edit.end_line < edit.start_line
            || edit.end_line - edit.first_line >= edit.original.len() as u64
        {
            return Err(ContractError("invalid suggestion range"));
        }
        let expected = usize::try_from(edit.first_line - 1)
            .map_err(|_| ContractError("source offset overflow"))?;
        let start = usize::try_from(edit.start_line - edit.first_line)
            .map_err(|_| ContractError("source start overflow"))?;
        let end = usize::try_from(edit.end_line - edit.first_line)
            .map_err(|_| ContractError("source end overflow"))? + 1;
        let mut proposed = edit.original.clone();
        proposed.splice(start..end, edit.replacement.iter().cloned());
        let Some(offset) = locate(&lines, &edit.original, expected) else {
            return Ok(if locate(&lines, &proposed, expected).is_some() {
                Self::Applied
            } else {
                Self::Outdated
            });
        };
        if proposed == edit.original {
            return Ok(Self::Applied);
        }

        // Splice at original byte boundaries so unchanged CRLF and final lines stay exact.
        let mut boundaries = text.split_inclusive('\n').scan(0, |offset, line| {
            *offset += line.len();
            Some(*offset)
        });
        let first = offset + start;
        let from = if first == 0 {
            0
        } else {
            boundaries.nth(first - 1).ok_or(ContractError("missing start"))?
        };
        let to = boundaries.nth(end - start - 1).ok_or(ContractError("missing end"))?;
        let newline = if text[from..to].contains("\r\n") { "\r\n" } else { "\n" };
        let mut replacement = edit.replacement.join(newline);
        if !edit.replacement.is_empty() && (text[..to].ends_with('\n') || replacement.is_empty()) {
            replacement.push_str(newline);
        }
        let mut after = text.to_owned();
        after.replace_range(from..to, &replacement);
        let version = |bytes| SourceVersion::new(bytes, Representation::Raw)
            .map_err(|_| ContractError("invalid suggestion document"));
        let pair = DocumentPair::Both(
            version(text.as_bytes().to_vec())?,
            version(after.into_bytes())?,
        );
        let priority = WorkPriority::Visible;
        let mut roots = [None, None];
        if let Some(language) = SyntaxLanguage::for_path(&edit.path) {
            for (slot, source) in roots.iter_mut().zip([pair.old(), pair.new_side()]) {
                let request = ParseRequest {
                    source: source.clone(),
                    language,
                    priority,
                    deadline: None,
                };
                match syntax.analyze(request).await {
                    Ok(root) => *slot = Some(root),
                    Err(_) => {
                        roots = [None, None];
                        break;
                    }
                }
            }
        }
        let parsed = roots.each_ref().map(Option::as_ref);
        let analysis = pair
            .prepare(diff, parsed)
            .analyze_one(priority)
            .await
            .map_err(|_| ContractError("suggestion comparison failed"))?;
        let projection = ComparisonProjection::from_analysis(BlockId(id.0.clone()), analysis, 0, parsed);
        let stream = SuggestionPages::from_projection(edit, id, projection)?;
        Ok(Self::Ready(Box::new(stream)))
    }

    /// Replace a resolved fence with a non-interactive status or its current page.
    pub fn render(
        &self,
        rendered: &mut RenderedMarkdown,
        target: &SuggestionTarget,
        pages: usize,
    ) -> Result<Option<SuggestionPages>, ContractError> {
        let status = match self {
            Self::Ready(stream) => return project(rendered, target, Some(stream), pages),
            Self::Applied => "Diff applied",
            Self::Outdated => "Suggestion outdated",
        };
        let fence = rendered.suggestion_fence.first().ok_or(ContractError("missing suggestion"))?;
        let range = fence.rows.start.saturating_sub(1)..fence.rows.end;
        rendered.code.retain(|code| !code.row.iter().any(|row| range.contains(&row.position.row)));
        forge_markdown::suggestion::replace_rows(rendered, range, vec![status.to_owned()])?;
        Ok(None)
    }
}

fn locate(lines: &[&str], selection: &[String], expected: usize) -> Option<usize> {
    if selection.is_empty() {
        return None;
    }
    if lines
        .get(expected..expected.checked_add(selection.len())?)
        .is_some_and(|span| span == selection)
    {
        return Some(expected);
    }
    let mut matches = lines
        .windows(selection.len())
        .enumerate()
        .filter(|(_, span)| *span == selection);
    let (offset, _) = matches.next()?;
    matches.next().is_none().then_some(offset)
}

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
        Self::from_projection(edit, id, projection)
    }

    fn from_projection(edit: &SuggestionEdit, id: &TargetId, projection: ComparisonProjection) -> Result<Self, ContractError> {
        Ok(Self {
            id: id.clone(),
            edit: Arc::new(edit.clone()),
            blocks: vec![Arc::from([projection.heading(&edit.path)?])],
            projection,
        })
    }

    /// Exclude the file heading from the source extent.
    pub fn pages(&self) -> usize {
        self.blocks.len() - 1
    }

    /// Advance only the private successor, preserving the last published extent on failure.
    pub fn extend(&mut self, pages: usize) -> Result<(), ContractError> {
        while self.pages() < pages && self.projection.more() {
            if let Some(blocks) = self.projection.prepare(super::page_limits())? {
                self.blocks.push(blocks.into());
            }
        }
        Ok(())
    }
}

/// Retain partial comparisons by block and generation until their next page or release.
#[derive(Default)]
pub struct SuggestionStore(Mutex<HashMap<(BlockId, u64), SuggestionPages>>);

impl SuggestionStore {
    /// Clone the page state for rendering without holding the map lock across asynchronous work.
    pub fn snapshot(&self, id: &BlockId, base: u64) -> Option<SuggestionPages> {
        self.0.lock().expect("suggestion pages").get(&(id.clone(), base)).cloned()
    }

    /// Consume the parent once and publish any remaining pages under the new generation.
    pub fn publish(
        &self,
        id: BlockId,
        base: Option<u64>,
        generation: u64,
        stream: Option<SuggestionPages>,
    ) -> Result<(), ContractError> {
        let mut state = self.0.lock().expect("suggestion pages");
        if let Some(previous) = base
            && state.remove(&(id.clone(), previous)).is_none()
        {
            return Err(ContractError("suggestion generation retired during render"));
        }
        if let Some(pages) = stream {
            state.insert((id, generation), pages);
        }
        Ok(())
    }

    /// Retire retained pages for a released generation.
    pub fn release(&self, id: BlockId, generation: u64) {
        self.0.lock().expect("suggestion pages").remove(&(id, generation));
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
