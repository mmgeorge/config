//! Shared multi-file saved diffs retain canonical sources and demand each body independently.

use crate::file_header::FileChange;
use crate::navigation::FileNavigation;
use crate::presentation::{
    DiffPresenter, FoldPolicy, PresentationOptions, patch_rows,
    patch_syntax::{PatchHunkSource, PatchHunkSyntax},
};
use crate::source_projection::{SourceDiffElement, SourceDiffProjection, SourceExpansionState};
use crate::view::DiffViewOptions;
use forge_buffer::{
    ContractError,
    block::{
        BlockAnchor, BlockMetadata, BufferBlock, DeferredSection, TargetRange, TextPosition,
        TextRange,
    },
    identity::{BlockId, FoldId, TargetId},
    text::BufferText,
    width::LayoutWidth,
};
use forge_diff::engine::{DiffEngine, EngineError};
use forge_diff::patch::{PatchFile, PatchHunk, UnifiedPatch};
use forge_diff::saved_source::SavedDiffSource;
use forge_diff::source::DocumentPair;
use forge_diff::{ChunkLimits, DisplayHunk, DisplayRow, DisplaySource, RowCoordinates, RowKind};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::WorkPriority;
use sha2::{Digest, Sha256};
use std::{
    collections::BTreeMap,
    ops::Range,
    sync::{Arc, Mutex},
    time::{Duration, Instant},
};

/// A saved projection failed because its patch was malformed or its captured contract was invalid.
#[derive(Debug, thiserror::Error)]
pub enum SavedDiffProjectionError {
    /// The saved unified patch could not be parsed.
    #[error(transparent)]
    Patch(#[from] forge_diff::patch::PatchParseError),
    /// The saved projection violates a document contract.
    #[error("{0}")]
    Invalid(String),
}

impl From<&str> for SavedDiffProjectionError {
    fn from(message: &str) -> Self {
        Self::Invalid(message.to_owned())
    }
}

#[derive(Clone)]
pub struct SavedDiffProjection {
    text: Arc<String>,
    file: Vec<Arc<SavedFileProjection>>,
    options: DiffViewOptions,
}

/// Per-file display intent retained after releasing captured bytes and rendered blocks.
#[derive(Clone, Default)]
pub struct SavedExpansionState(BTreeMap<String, (SourceExpansionState, usize)>);

#[derive(Clone)]
struct SavedFileProjection {
    key: String,
    navigation: Arc<FileNavigation>,
    path: String,
    display_path: String,
    metadata: Vec<Range<usize>>,
    change: FileChange,
    counts: Option<(u64, u64)>,
    expanded: bool,
    expansion: Option<SourceExpansionState>,
    restore_rows: usize,
    content: Arc<SavedFileContent>,
    formatted: Arc<Mutex<SavedSourceRows>>,
}

#[derive(Default)]
struct SavedSourceRows {
    key: Option<(String, DiffViewOptions)>,
    rows: usize,
    blocks: Vec<BufferBlock>,
}

#[derive(Clone)]
enum SavedFileContent {
    Source {
        source: DocumentPair<forge_syntax::source::SourceVersion>,
        projection: Option<Box<SourceDiffProjection>>,
        diagnostic: Option<String>,
    },
    Raw {
        diagnostic: String,
        coordinates: Arc<[(usize, RowCoordinates)]>,
        source: Range<usize>,
        offset: usize,
        row: Vec<Range<usize>>,
    },
    Hunks {
        diagnostic: String,
        body: SavedPatchBody,
    },
}

/// Presentation for a saved patch when either source version is missing or disagrees with it.
#[derive(Clone, Copy, Eq, PartialEq)]
pub enum SavedPatchPresentation {
    /// Display the original unified patch in the separate saved-diff document.
    Raw,
    /// Format textual hunks for inline display while retaining non-text patches as raw rows.
    Hunks,
}

#[derive(Clone)]
struct SavedPatchBody {
    header_offsets: Arc<[usize]>,
    language: Option<SyntaxLanguage>,
    hunk: Vec<SavedPatchHunk>,
}

#[derive(Clone)]
enum SavedPatchSyntax {
    Pending(PatchHunkSource),
    Loaded(PatchHunkSyntax),
    Unavailable,
}

#[derive(Clone)]
struct SavedPatchHunk {
    display: Arc<SavedPatchHunkDisplay>,
    visible_rows: usize,
    syntax: SavedPatchSyntax,
    formatted: Arc<Mutex<Vec<BufferBlock>>>,
}

struct SavedPatchHunkDisplay {
    group: DisplayHunk,
    rows: Vec<DisplayRow>,
}

#[derive(Clone, Debug)]
pub struct SavedDiffTarget {
    pub file: String,
    pub declaration: Option<String>,
}

pub struct SavedDiffFrame {
    pub block: Vec<BufferBlock>,
    pub target: BTreeMap<TargetId, SavedDiffTarget>,
}

/// Carries exact immutable analysis to the worker that owns projection installation.
pub struct SavedFileAnalysis {
    pub key: String,
    pub projection: SourceDiffProjection,
    pub diagnostic: Option<String>,
}

impl SavedDiffProjection {
    /// Display complete file pairs without first converting them to a unified patch.
    pub fn from_pairs(
        pairs: Vec<(
            String,
            String,
            DocumentPair<forge_syntax::source::SourceVersion>,
        )>,
        hide_rename_references: bool,
    ) -> Self {
        let file = pairs
            .into_iter()
            .enumerate()
            .map(|(index, (old, new, source))| {
                let change = if source.old().text() == source.new_side().text() {
                    FileChange::Unchanged
                } else {
                    FileChange::Modified
                };
                Arc::new(SavedFileProjection {
                    key: format!("{index}:{:x}", Sha256::digest(format!("{old}\0{new}"))),
                    display_path: format!("{old} → {new}"),
                    path: new.clone(),
                    navigation: Arc::new(FileNavigation::from_paths(old, new)),
                    metadata: Vec::new(),
                    change,
                    counts: None,
                    expanded: index == 0,
                    expansion: None,
                    restore_rows: 0,
                    formatted: Default::default(),
                    content: Arc::new(SavedFileContent::Source {
                        source,
                        projection: None,
                        diagnostic: None,
                    }),
                })
            })
            .collect();
        Self {
            text: Arc::new(String::new()),
            file,
            options: DiffViewOptions {
                compact_context: true,
                hide_rename_references,
                ..Default::default()
            },
        }
    }

    /// Parse the saved patch and validate any accompanying source pairs.
    ///
    /// An invalid patch fails construction. Files whose source pair is missing or mismatched
    /// use the selected patch presentation in every diff control state.
    pub fn new(
        source: SavedDiffSource,
        patch_presentation: SavedPatchPresentation,
    ) -> Result<Self, SavedDiffProjectionError> {
        Self::new_with_file_labels(source, patch_presentation, |_| None)
    }

    /// Create a saved comparison with display-only labels for its file paths.
    pub fn new_with_file_labels(
        source: SavedDiffSource,
        patch_presentation: SavedPatchPresentation,
        file_label: impl Fn(&str) -> Option<String>,
    ) -> Result<Self, SavedDiffProjectionError> {
        let patch = UnifiedPatch::parse(&source.text)?;
        let label = |path: &str| file_label(path).unwrap_or_else(|| path.to_owned());
        let mut captured = BTreeMap::new();
        for file in source.file {
            let key = (file.old_path, file.new_path);
            if captured.insert(key.clone(), file.source).is_some() {
                captured.insert(key, Err("captured source identity is duplicated".into()));
            }
        }
        let mut file = Vec::with_capacity(patch.file.len());
        for (index, patch) in patch.file.iter().enumerate() {
            let captured_source = captured
                .remove(&(patch.old_path.clone(), patch.new_path.clone()))
                .unwrap_or_else(|| {
                    Err(source
                        .diagnostic
                        .clone()
                        .unwrap_or_else(|| "complete captured sources are unavailable".into()))
                })
                .and_then(|source| {
                    if patch.matches_source(&source) {
                        Ok(source)
                    } else {
                        Err("captured sources do not match the complete saved comparison".into())
                    }
                });
            let path = patch
                .new_path
                .as_ref()
                .or(patch.old_path.as_ref())
                .ok_or("saved file path is missing")?
                .clone();
            let key = format!(
                "{index}:{:x}",
                Sha256::digest(format!("{:?}:{:?}", patch.old_path, patch.new_path).as_bytes())
            );
            let counts = patch.hunk.iter().flat_map(|hunk| &hunk.row).fold(
                (0, 0),
                |(added, removed), row| {
                    (
                        added + u64::from(row.kind() == RowKind::Added),
                        removed + u64::from(row.kind() == RowKind::Removed),
                    )
                },
            );
            let content = match captured_source {
                Ok(source) => SavedFileContent::Source {
                    source,
                    projection: None,
                    diagnostic: None,
                },
                Err(diagnostic)
                    if patch_presentation == SavedPatchPresentation::Hunks
                        && !patch.binary
                        && !patch.hunk.is_empty() =>
                {
                    SavedFileContent::Hunks {
                        diagnostic,
                        body: SavedPatchBody {
                            // Parsed headers borrow from the original patch held by this model.
                            header_offsets: patch
                                .hunk
                                .iter()
                                .map(|hunk| {
                                    hunk.header.as_ptr() as usize - source.text.as_ptr() as usize
                                })
                                .collect(),
                            language: SyntaxLanguage::for_path(&path),
                            hunk: Vec::new(),
                        },
                    }
                }
                Err(diagnostic) => SavedFileContent::Raw {
                    diagnostic,
                    // Patch rows borrow the exact source bytes after the unified diff sign.
                    coordinates: patch
                        .hunk
                        .iter()
                        .flat_map(|hunk| &hunk.row)
                        .map(|row| {
                            (
                                row.text.as_ptr() as usize - source.text.as_ptr() as usize,
                                row.coordinates(),
                            )
                        })
                        .collect(),
                    source: patch.source_range.clone(),
                    offset: patch.source_range.start,
                    row: Vec::new(),
                },
            };
            file.push(Arc::new(SavedFileProjection {
                key,
                navigation: Arc::new(FileNavigation::from_patch(patch)),
                display_path: match (&patch.old_path, &patch.new_path) {
                    (Some(old), Some(new)) if old != new => {
                        format!("{} \u{2192} {}", label(old), label(new))
                    }
                    _ => label(&path),
                },
                metadata: metadata_ranges(patch, &source.text),
                path,
                counts: Some(counts),
                change: file_change(patch),
                expanded: true,
                expansion: None,
                restore_rows: 0,
                formatted: Default::default(),
                content: Arc::new(content),
            }));
        }
        Ok(Self {
            text: source.text,
            file,
            options: DiffViewOptions::default(),
        })
    }

    pub fn identity(&self) -> String {
        let mut hash = Sha256::new();
        hash.update(self.text.as_bytes());
        for file in &self.file {
            hash.update(file.key.as_bytes());
            match file.content.as_ref() {
                SavedFileContent::Source { source, .. } => {
                    for source in [source.old(), source.new_side()] {
                        let identity = source.identity();
                        hash.update(identity.content_hash);
                        hash.update(format!("{:?}", identity.representation).as_bytes());
                    }
                }
                SavedFileContent::Raw { diagnostic, .. }
                | SavedFileContent::Hunks { diagnostic, .. } => hash.update(diagnostic.as_bytes()),
            }
        }
        format!("{:x}", hash.finalize())
    }

    pub fn options(&self) -> DiffViewOptions {
        self.options
    }

    /// Retain file headings without demanding bodies when embedded in a collapsed timeline tree.
    pub fn collapse_files(&mut self) {
        for file in self.file.iter_mut().filter(|file| file.expanded) {
            Arc::make_mut(file).expanded = false;
        }
    }

    /// Carry file and declaration expansion across new captured sources by unambiguous path.
    /// Old source cursors and formatted rows remain owned by the previous projection.
    pub fn inherit_expansion(&mut self, previous: &Self) {
        for file in &mut self.file {
            let Some(key) = previous.key_for_path(&file.path) else {
                continue;
            };
            let prior = previous
                .file
                .iter()
                .find(|prior| prior.key == key)
                .expect("matched saved file");
            let file = Arc::make_mut(file);
            file.expanded = prior.expanded;
            if let Some((expansion, rows)) = prior.source_expansion() {
                file.expansion = Some(expansion);
                file.restore_rows = rows;
            }
        }
    }

    /// Save source expansion choices while releasing an indexed timeline branch.
    pub fn expansion_state(&self) -> SavedExpansionState {
        SavedExpansionState(
            self.file
                .iter()
                .filter_map(|file| {
                    file.source_expansion()
                        .map(|state| (file.key.clone(), state))
                })
                .collect(),
        )
    }

    /// Defer restoring the indexed branch's context until each file reopens.
    pub fn restore_expansion(&mut self, mut state: SavedExpansionState) {
        for file in &mut self.file {
            if let Some((expansion, rows)) = state.0.remove(&file.key) {
                let file = Arc::make_mut(file);
                file.expansion = Some(expansion);
                file.restore_rows = rows;
            }
        }
    }

    /// Select open files for asynchronous analysis before installing a successor projection.
    pub fn expanded_files(&self) -> impl Iterator<Item = &str> {
        self.file
            .iter()
            .filter(|file| file.expanded)
            .map(|file| file.key.as_str())
    }

    /// Choose a file that still needs a visible source batch. Closed files do no body work.
    pub fn next_file(&self) -> Option<&str> {
        self.file
            .iter()
            .find(|file| file.expanded && file.more())
            .map(|file| file.key.as_str())
    }

    pub fn more(&self) -> bool {
        self.next_file().is_some()
    }

    /// Return immutable source input only until its native analysis has been installed.
    pub fn pending_source(
        &self,
        key: &str,
    ) -> Option<DocumentPair<forge_syntax::source::SourceVersion>> {
        let file = self.file.iter().find(|file| file.key == key)?;
        match file.content.as_ref() {
            SavedFileContent::Source {
                source,
                projection: None,
                ..
            } => Some(source.clone()),
            _ => None,
        }
    }

    pub fn path(&self, key: &str) -> Option<&str> {
        self.file
            .iter()
            .find(|file| file.key == key)
            .map(|file| file.path.as_str())
    }

    /// Resolve an unambiguous captured file path when adopting an existing timeline heading.
    pub fn key_for_path(&self, path: &str) -> Option<&str> {
        let mut matches = self.file.iter().filter(|file| file.path == path);
        let file = matches.next()?;
        matches.next().is_none().then_some(file.key.as_str())
    }

    /// Acquire cached diff and syntax analysis for one immutable file outside document locks.
    /// Syntax failures retain unclassified source rows and a diagnostic for the requested view.
    pub async fn analyze_file(
        &self,
        key: &str,
        diff: &Arc<DiffEngine>,
        syntax: &Arc<SourceAnalysis>,
        priority: WorkPriority,
    ) -> Result<Option<SavedFileAnalysis>, EngineError> {
        let Some(source) = self.pending_source(key) else {
            return Ok(None);
        };
        let mut before = None;
        let mut after = None;
        let mut diagnostic = None;
        if let Some(language) = self.path(key).and_then(SyntaxLanguage::for_path) {
            let (old, new, syntax_diagnostic) = crate::projection::optional_syntax_pair(
                &syntax,
                ParseRequest {
                    source: source.old().clone(),
                    language,
                    priority,
                    deadline: None,
                },
                ParseRequest {
                    source: source.new_side().clone(),
                    language,
                    priority,
                    deadline: None,
                },
            )
            .await;
            before = old;
            after = new;
            diagnostic = syntax_diagnostic;
        }
        let analysis = source
            .prepare(&diff, [before.as_ref(), after.as_ref()])
            .analyze_one(priority)
            .await?;
        let projection = SourceDiffProjection::new(analysis, before, after, Default::default())
            .with_inline_replacements();
        Ok(Some(SavedFileAnalysis {
            key: key.into(),
            projection,
            diagnostic,
        }))
    }

    /// Adopt exact native analysis without replacing source ownership or publishing rows.
    pub fn install(
        &mut self,
        key: &str,
        mut projection: SourceDiffProjection,
        diagnostic: Option<String>,
    ) -> Result<(), ContractError> {
        let file = self
            .file
            .iter_mut()
            .find(|file| file.key == key)
            .ok_or(ContractError("saved source file disappeared"))?;
        let SavedFileContent::Source { source, .. } = file.content.as_ref() else {
            return Err(ContractError("saved file has no complete sources"));
        };
        let compared = projection.analysis().source();
        if source.old().identity() != compared.old().identity()
            || source.new_side().identity() != compared.new_side().identity()
        {
            return Err(ContractError(
                "saved analysis belongs to different captured sources",
            ));
        }
        if let Some(expansion) = &file.expansion {
            projection.restore_expansion(expansion.clone());
        }
        let projection = projection.into_reconfigured(self.options)?;
        let source = source.clone();
        let file = Arc::make_mut(file);
        if file.counts.is_none() {
            let counts = projection.analysis().line_counts();
            file.counts = Some((counts.added, counts.deleted));
        }
        file.expansion = None;
        file.formatted = Default::default();
        file.content = Arc::new(SavedFileContent::Source {
            source,
            projection: Some(Box::new(projection)),
            diagnostic,
        });
        Ok(())
    }

    /// Reuse loaded bodies and immutable analysis while preparing a new control state.
    pub fn reconfigure(
        &self,
        options: DiffViewOptions,
        limits: ChunkLimits,
    ) -> Result<Self, ContractError> {
        self.clone().into_reconfigured(options, limits)
    }

    /// Prepare an owned candidate while sharing unaffected files and their retained bodies.
    /// A failed preparation discards the candidate without changing another projection.
    pub fn into_reconfigured(
        mut self,
        options: DiffViewOptions,
        limits: ChunkLimits,
    ) -> Result<Self, ContractError> {
        self.options = options;
        for file in self.file.iter_mut().filter(|file| file.expanded) {
            if !matches!(
                file.content.as_ref(),
                SavedFileContent::Source { projection: Some(projection), .. }
                    if projection.options() != options
                        || !projection.materialized()
                        || file.restore_rows != 0
            ) {
                continue;
            }
            let file = Arc::make_mut(file);
            let SavedFileContent::Source {
                projection: Some(projection),
                ..
            } = Arc::make_mut(&mut file.content)
            else {
                unreachable!("prepared saved source");
            };
            projection.configure(options)?;
            if !projection.materialized() {
                projection.demand(limits)?;
            }
            while file.restore_rows != 0
                && projection.more()
                && projection.retained_source_rows() < file.restore_rows
            {
                projection.demand(limits)?;
            }
            file.restore_rows = 0;
        }
        Ok(self)
    }

    /// Reveal context from the addressed file's captured source pair.
    pub fn expand_gap(
        &mut self,
        file: &str,
        request: &forge_buffer::block::GapExpansion,
    ) -> Result<(), ContractError> {
        self.edit_projection(file, |projection| projection.expand_gap(request))
    }

    /// Split or recombine a row addressed by its revised source line.
    pub fn toggle_replacement(&mut self, file: &str, line: usize) -> Result<(), ContractError> {
        self.edit_projection(file, |projection| projection.toggle_replacement(line))
    }

    /// Reveal or hide the original statements at a helper call.
    pub fn toggle_extraction(&mut self, file: &str, line: usize) -> Result<(), ContractError> {
        self.edit_projection(file, |projection| projection.toggle_extraction(line))
    }

    fn edit_projection(
        &mut self,
        file: &str,
        edit: impl FnOnce(&mut SourceDiffProjection) -> Result<(), ContractError>,
    ) -> Result<(), ContractError> {
        let file = self
            .file
            .iter_mut()
            .find(|entry| entry.key == file && entry.expanded)
            .ok_or(ContractError("saved source file is no longer open"))?;
        let file = Arc::make_mut(file);
        let SavedFileContent::Source {
            projection: Some(projection),
            ..
        } = Arc::make_mut(&mut file.content)
        else {
            return Err(ContractError(
                "saved diff has no captured source for expansion",
            ));
        };
        edit(projection)?;
        // Earlier rows changed without advancing the page cursor.
        file.formatted = Default::default();
        Ok(())
    }

    pub fn demand(&mut self, key: &str, limits: ChunkLimits) -> Result<(), ContractError> {
        let file = self
            .file
            .iter_mut()
            .find(|file| file.key == key)
            .ok_or(ContractError("saved source file disappeared"))?;
        let file = Arc::make_mut(file);
        file.expanded = true;
        match Arc::make_mut(&mut file.content) {
            SavedFileContent::Source {
                projection: Some(projection),
                ..
            } => {
                if projection.options() != self.options {
                    **projection = projection.reconfigure(self.options)?;
                }

                let mut page = projection.prepare(limits)?;
                while file.restore_rows != 0
                    && page.more
                    && projection.retained_source_rows() < file.restore_rows
                {
                    page = projection.prepare(limits)?;
                }
                file.restore_rows = 0;
                Ok(())
            }
            SavedFileContent::Source {
                projection: None, ..
            } => Err(ContractError("saved source analysis is not prepared")),
            SavedFileContent::Hunks { body, .. } => body.demand(&self.text, limits),
            SavedFileContent::Raw {
                source,
                offset,
                row,
                ..
            } => {
                let mut bytes = 0;
                let mut delivered = 0;
                while *offset < source.end {
                    let remaining = &self.text.as_bytes()[*offset..source.end];
                    let length = memchr::memchr(b'\n', remaining)
                        .map_or(remaining.len(), |position| position + 1);
                    if delivered > 0
                        && (delivered >= limits.rows || bytes + length > limits.text_bytes)
                    {
                        break;
                    }
                    let end = *offset + length;
                    let text_end = end - usize::from(self.text.as_bytes()[end - 1] == b'\n');
                    row.push(*offset..text_end);
                    *offset = end;
                    delivered += 1;
                    bytes += length;
                    if delivered >= limits.rows || bytes >= limits.text_bytes {
                        break;
                    }
                }
                Ok(())
            }
        }
    }

    /// Reuse the cached page when reopening, or extend an already open section by one batch.
    pub fn section(
        &mut self,
        target: &SavedDiffTarget,
        expanded: bool,
        limits: ChunkLimits,
    ) -> Result<(), ContractError> {
        if let Some(identity) = &target.declaration {
            let file = self
                .file
                .iter_mut()
                .find(|file| file.key == target.file)
                .ok_or(ContractError("saved source file disappeared"))?;
            let file = Arc::make_mut(file);
            let SavedFileContent::Source {
                projection: Some(projection),
                ..
            } = Arc::make_mut(&mut file.content)
            else {
                return Err(ContractError("saved declaration has no prepared sources"));
            };
            projection.declaration(identity, expanded, limits)
        } else if expanded {
            let file = self
                .file
                .iter_mut()
                .find(|file| file.key == target.file)
                .ok_or(ContractError("saved source file disappeared"))?;
            let cached = !file.expanded
                && match file.content.as_ref() {
                    SavedFileContent::Source {
                        projection: Some(projection),
                        ..
                    } => projection.options() == self.options && projection.materialized(),
                    SavedFileContent::Raw { source, offset, .. } => {
                        *offset > source.start || *offset == source.end
                    }
                    SavedFileContent::Hunks { body, .. } => !body.hunk.is_empty(),
                    SavedFileContent::Source {
                        projection: None, ..
                    } => false,
                };
            if cached {
                Arc::make_mut(file).expanded = true;
                Ok(())
            } else {
                self.demand(&target.file, limits)
            }
        } else {
            let file = self
                .file
                .iter_mut()
                .find(|file| file.key == target.file)
                .ok_or(ContractError("saved source file disappeared"))?;
            if file.expanded {
                Arc::make_mut(file).expanded = false;
            }
            Ok(())
        }
    }

    /// Load syntax for hunks whose rows are already demanded in an open file.
    ///
    /// Reopening and paging within a parsed hunk reuse its captures. If a language or parser
    /// is unavailable, the hunk retains its line and intraline diff highlights.
    pub async fn highlight_demanded_hunks(&mut self, engine: &Arc<SourceAnalysis>) {
        let deadline = Instant::now() + Duration::from_secs(10);
        for file in self.file.iter_mut().filter(|file| file.expanded) {
            let SavedFileContent::Hunks { body, .. } = file.content.as_ref() else {
                continue;
            };
            if !body
                .hunk
                .iter()
                .take_while(|hunk| hunk.visible_rows > 0)
                .any(|hunk| matches!(hunk.syntax, SavedPatchSyntax::Pending(_)))
            {
                continue;
            }
            let file = Arc::make_mut(file);
            let SavedFileContent::Hunks { body, .. } = Arc::make_mut(&mut file.content) else {
                continue;
            };
            for hunk in body
                .hunk
                .iter_mut()
                .take_while(|hunk| hunk.visible_rows > 0)
            {
                if let SavedPatchSyntax::Pending(source) = &hunk.syntax {
                    hunk.formatted = Default::default();
                    hunk.syntax = match source.analyze(engine, deadline).await {
                        Ok(syntax) => SavedPatchSyntax::Loaded(syntax),
                        Err(_) => SavedPatchSyntax::Unavailable,
                    };
                }
            }
        }
    }

    /// Render shared headings and folds, retaining targets for native on-demand expansion.
    /// Closed files emit their heading and boundary without formatting cached source bodies.
    pub fn render(&self, prefix: &str) -> Result<SavedDiffFrame, ContractError> {
        self.render_files(prefix, &self.file, None)
    }

    /// Fit file headings to the current view without changing captured paths or targets.
    pub fn render_fitted(
        &self,
        prefix: &str,
        width: LayoutWidth<'_>,
    ) -> Result<SavedDiffFrame, ContractError> {
        self.render_files(prefix, &self.file, Some(width))
    }

    /// Project the region between a single saved file heading and its exclusive end.
    pub fn render_file(&self, prefix: &str, key: &str) -> Result<SavedDiffFrame, ContractError> {
        let file = self
            .file
            .iter()
            .find(|file| file.key == key)
            .ok_or(ContractError("saved source file disappeared"))?;
        self.render_files(prefix, std::slice::from_ref(file), None)
    }

    fn render_files(
        &self,
        prefix: &str,
        files: &[Arc<SavedFileProjection>],
        width: Option<LayoutWidth<'_>>,
    ) -> Result<SavedDiffFrame, ContractError> {
        let presenter = DiffPresenter::new(PresentationOptions::default());
        let mut frame = SavedDiffFrame {
            block: Vec::new(),
            target: BTreeMap::new(),
        };
        for file in files {
            let prefix = format!("{prefix}:file:{}", file.key);
            let identity = FoldId(prefix.clone());
            let start = frame.block.len();
            let id = BlockId(prefix.clone());
            let path = file.display_path.replace(['\n', '\r'], " ");
            let mut header = match width {
                Some(width) => presenter.fitted_file(width, id, file.change, &path, file.counts)?,
                None => presenter.file(id, file.change, &path, file.counts)?,
            };
            header.metadata.content_node = Some(identity.clone());
            header.metadata.section.push(DeferredSection {
                id: identity.clone(),
                revision: 0,
                open: file.expanded,
                more: file.more(),
            });
            attach_target_map(
                &mut frame.target,
                &mut header,
                SavedDiffTarget {
                    file: file.key.clone(),
                    declaration: None,
                },
            );
            frame.block.push(header);
            if file.expanded {
                if !matches!(file.content.as_ref(), SavedFileContent::Raw { .. })
                    && !file.metadata.is_empty()
                {
                    frame.block.push(BufferBlock {
                        id: BlockId(format!("{prefix}:metadata")),
                        text: BufferText::from_rows(
                            file.metadata
                                .iter()
                                .map(|range| self.text[range.clone()].trim_end_matches('\r')),
                        )?,
                        metadata: BlockMetadata::default(),
                    });
                }
                match file.content.as_ref() {
                    SavedFileContent::Source {
                        projection: Some(projection),
                        diagnostic,
                        source,
                    } => {
                        let before = source.old().newline().has_final_newline;
                        let after = source.new_side().newline().has_final_newline;
                        if before != after
                            && !source.old().bytes().is_empty()
                            && !source.new_side().bytes().is_empty()
                        {
                            let note = if after {
                                "Final newline added"
                            } else {
                                "Final newline removed"
                            };
                            frame.block.push(BufferBlock {
                                id: BlockId(format!("{prefix}:newline")),
                                text: BufferText::from_rows([note])?,
                                metadata: BlockMetadata::default(),
                            });
                        }
                        if self.options != DiffViewOptions::default()
                            && let Some(diagnostic) = diagnostic
                        {
                            frame.block.push(BufferBlock {
                                id: BlockId(format!("{prefix}:diagnostic")),
                                text: BufferText::from_rows(
                                    format!("Unclassified source changes: {diagnostic}").lines(),
                                )?,
                                metadata: BlockMetadata::default(),
                            });
                        }
                        if projection.options().presentation == crate::view::DiffPresentation::Full
                        {
                            file.append_source(&prefix, projection, &mut frame.block)?;
                        } else {
                            frame
                                .block
                                .extend(projection.render(&prefix, |element, block| {
                                    if let SourceDiffElement::Row(row) = &element {
                                        file.navigation.attach_source(
                                            block,
                                            row,
                                            projection.analysis(),
                                        );
                                    }
                                    if let SourceDiffElement::Declaration(signature) = element {
                                        attach_target_map(
                                            &mut frame.target,
                                            block,
                                            SavedDiffTarget {
                                                file: file.key.clone(),
                                                declaration: Some(signature.identity.clone()),
                                            },
                                        );
                                    }
                                    Ok(())
                                })?);
                        }
                    }
                    SavedFileContent::Source {
                        projection: None, ..
                    } => {}
                    SavedFileContent::Hunks { diagnostic, body } => {
                        if self.options != DiffViewOptions::default() {
                            frame.block.push(unclassified_source(&prefix, diagnostic)?);
                        }
                        body.render(&presenter, &prefix, &file.navigation, &mut frame.block)?;
                    }
                    SavedFileContent::Raw {
                        diagnostic,
                        row,
                        coordinates,
                        ..
                    } => {
                        if self.options != DiffViewOptions::default() {
                            frame.block.push(unclassified_source(&prefix, diagnostic)?);
                        }
                        for (index, batch) in row.chunks(128).enumerate() {
                            let mut block =
                                BufferBlock {
                                    id: BlockId(format!("{prefix}:raw:{index}")),
                                    text: BufferText::from_rows(batch.iter().map(|range| {
                                        self.text[range.clone()].trim_end_matches('\r')
                                    }))?,
                                    metadata: BlockMetadata::default(),
                                };
                            for (physical, range) in batch.iter().enumerate() {
                                let start = range.start + 1;
                                let Ok(index) =
                                    coordinates.binary_search_by_key(&start, |&(offset, _)| offset)
                                else {
                                    continue;
                                };
                                let coordinate = coordinates[index].1;
                                let (side, line) = if let Some(line) = coordinate.new_line() {
                                    (SourceSide::New, line)
                                } else if let Some(line) = coordinate.old_line() {
                                    (SourceSide::Old, line)
                                } else {
                                    continue;
                                };
                                file.navigation.bind(
                                    &mut block,
                                    physical,
                                    side,
                                    line,
                                    self.text[start..range.end].trim_end_matches('\r'),
                                );
                            }
                            frame.block.push(block);
                        }
                    }
                }
                if file.more() {
                    let mut more = BufferBlock {
                        id: BlockId(format!("{prefix}:more")),
                        text: BufferText::from_rows(["Additional diff rows are available"])?,
                        metadata: BlockMetadata {
                            content_node: Some(identity.clone()),
                            ..Default::default()
                        },
                    };
                    attach_target_map(
                        &mut frame.target,
                        &mut more,
                        SavedDiffTarget {
                            file: file.key.clone(),
                            declaration: None,
                        },
                    );
                    frame.block.push(more);
                }
            }
            for block in &mut frame.block[start..] {
                if !block.metadata.gaps.is_empty() {
                    frame.target.insert(
                        TargetId(block.id.0.clone()),
                        SavedDiffTarget {
                            file: file.key.clone(),
                            declaration: None,
                        },
                    );
                }
                if block.metadata.content_node.is_none() {
                    block.metadata.content_node = Some(identity.clone());
                }
            }
            let boundary = BufferBlock {
                id: BlockId(format!("{prefix}:end")),
                text: BufferText::default(),
                metadata: BlockMetadata::default(),
            };
            DiffPresenter::fold(
                &mut frame.block[start],
                identity,
                BlockAnchor {
                    block: boundary.id.clone(),
                    position: TextPosition { row: 0, column: 0 },
                },
                FoldPolicy {
                    closed: !file.expanded,
                    ..Default::default()
                },
            );
            frame.block.push(boundary);
        }
        if frame.block.is_empty() {
            frame.block.push(BufferBlock {
                id: BlockId(format!("{prefix}:empty")),
                text: BufferText::from_rows(["No changed files"])?,
                metadata: BlockMetadata::default(),
            });
        }
        Ok(frame)
    }
}

impl SavedFileProjection {
    fn source_expansion(&self) -> Option<(SourceExpansionState, usize)> {
        if let SavedFileContent::Source {
            projection: Some(projection),
            ..
        } = self.content.as_ref()
        {
            Some((
                projection.expansion_state(),
                projection.retained_source_rows(),
            ))
        } else {
            self.expansion
                .clone()
                .map(|state| (state, self.restore_rows))
        }
    }

    /// Cloned candidates share only deterministic formatting of the same immutable evidence.
    /// A shorter extent or changed layout cannot reuse a later candidate's rows.
    fn append_source(
        &self,
        prefix: &str,
        projection: &SourceDiffProjection,
        output: &mut Vec<BufferBlock>,
    ) -> Result<(), ContractError> {
        let key = (prefix.to_owned(), projection.options());
        let rows = projection.append_start();
        let mut cache = self.formatted.lock().unwrap();
        if cache.key.as_ref() != Some(&key) || cache.rows > rows {
            *cache = SavedSourceRows {
                key: Some(key),
                ..Default::default()
            };
        }
        if cache.rows != rows || cache.blocks.is_empty() {
            let (overlap, blocks) =
                projection.render_from(prefix, cache.rows, |element, block| {
                    if let SourceDiffElement::Row(row) = element {
                        self.navigation
                            .attach_source(block, row, projection.analysis());
                    }
                    Ok(())
                })?;
            let retained = cache
                .blocks
                .len()
                .checked_sub(overlap)
                .ok_or(ContractError("missing saved hunk boundary"))?;
            cache.blocks.truncate(retained);
            cache.blocks.extend(blocks);
            cache.rows = rows;
        }
        output.extend(cache.blocks.iter().cloned());
        Ok(())
    }

    fn more(&self) -> bool {
        match self.content.as_ref() {
            SavedFileContent::Source { projection, .. } => projection
                .as_ref()
                .is_none_or(|projection| projection.more()),
            SavedFileContent::Raw { source, offset, .. } => *offset < source.end,
            SavedFileContent::Hunks { body, .. } => body.more(),
        }
    }
}

impl SavedPatchBody {
    fn more(&self) -> bool {
        self.hunk.len() < self.header_offsets.len()
            || self
                .hunk
                .last()
                .is_some_and(|hunk| hunk.visible_rows < hunk.display.rows.len())
    }

    fn demand(&mut self, text: &str, limits: ChunkLimits) -> Result<(), ContractError> {
        let mut rows = 0;
        let mut bytes = 0;
        let mut decorations = 0;
        while self.more() {
            let next = self.hunk.len();
            if self
                .hunk
                .last()
                .is_none_or(|hunk| hunk.visible_rows == hunk.display.rows.len())
            {
                let hunk = PatchHunk::parse_at_header(&text[self.header_offsets[next]..])
                    .map_err(|failure| ContractError(failure.0))?;
                let (group, rows) = patch_rows(&hunk);
                let syntax = self
                    .language
                    .and_then(|language| PatchHunkSource::capture(&hunk, language).ok())
                    .map_or(SavedPatchSyntax::Unavailable, SavedPatchSyntax::Pending);
                self.hunk.push(SavedPatchHunk {
                    display: Arc::new(SavedPatchHunkDisplay { group, rows }),
                    visible_rows: 0,
                    formatted: Default::default(),
                    syntax,
                });
            }
            let hunk = self.hunk.last_mut().expect("pending hunk has display rows");
            let row = &hunk.display.rows[hunk.visible_rows];
            let length = row.text.len() + 1;
            let row_decorations =
                1 + row.comparison.spans.len() + row.comparison.inline.as_ref().map_or(0, Vec::len);
            if rows > 0
                && (bytes + length > limits.text_bytes
                    || decorations + row_decorations > limits.decorations)
            {
                break;
            }
            hunk.visible_rows += 1;
            rows += 1;
            bytes += length;
            decorations += row_decorations;
            if rows >= limits.rows
                || bytes >= limits.text_bytes
                || decorations >= limits.decorations
            {
                break;
            }
        }
        Ok(())
    }

    fn render(
        &self,
        presenter: &DiffPresenter,
        prefix: &str,
        navigation: &FileNavigation,
        block: &mut Vec<BufferBlock>,
    ) -> Result<(), ContractError> {
        for (index, hunk) in self.hunk.iter().enumerate() {
            if hunk.visible_rows == 0 {
                break;
            }
            let id = format!("{prefix}:hunk:{index}");
            block.push(presenter.hunk(BlockId(id.clone()), hunk.display.group.counts)?);
            let mut formatted = hunk.formatted.lock().unwrap();
            for (index, rows) in hunk.display.rows[..hunk.visible_rows]
                .chunks(128)
                .enumerate()
            {
                let identity = BlockId(format!("{id}:rows:{index}"));
                if let Some(cached) = formatted.get(index)
                    && cached.id == identity
                    && cached.text.row_count() == rows.len()
                {
                    block.push(cached.clone());
                    continue;
                }
                let mut batch = presenter.rows(identity, rows, &hunk.display.group, None, None)?;
                navigation.attach(&mut batch, rows);
                if let SavedPatchSyntax::Loaded(syntax) = &hunk.syntax {
                    for (index, row) in rows.iter().enumerate() {
                        if let DisplaySource::Diff(coordinates) = row.source {
                            syntax.append_row(
                                &mut batch.metadata,
                                coordinates,
                                index,
                                &row.text,
                            )?;
                        }
                    }
                }
                formatted.truncate(index);
                formatted.push(batch.clone());
                block.push(batch);
            }
        }
        Ok(())
    }
}

fn unclassified_source(prefix: &str, diagnostic: &str) -> Result<BufferBlock, ContractError> {
    Ok(BufferBlock {
        id: BlockId(format!("{prefix}:fallback")),
        text: BufferText::from_rows(format!("Unclassified source changes: {diagnostic}").lines())?,
        metadata: BlockMetadata::default(),
    })
}

fn metadata_ranges(file: &PatchFile<'_>, source: &str) -> Vec<Range<usize>> {
    let mut result = Vec::new();
    let mut offset = file.source_range.start;
    for line in source[file.source_range.clone()].split_inclusive('\n') {
        if [
            "old mode ",
            "new mode ",
            "new file mode ",
            "deleted file mode ",
            "similarity index ",
            "dissimilarity index ",
            "copy from ",
            "copy to ",
        ]
        .iter()
        .any(|prefix| line.starts_with(prefix))
        {
            result.push(offset..offset + line.len() - usize::from(line.ends_with('\n')));
        }
        offset += line.len();
    }
    result
}

fn file_change(file: &PatchFile<'_>) -> FileChange {
    if file.old_path.is_none() {
        FileChange::Added
    } else if file.new_path.is_none() {
        FileChange::Deleted
    } else if file.old_path != file.new_path {
        FileChange::Renamed
    } else {
        FileChange::Modified
    }
}

fn attach_target_map(
    target_map: &mut BTreeMap<TargetId, SavedDiffTarget>,
    block: &mut BufferBlock,
    target: SavedDiffTarget,
) {
    let id = TargetId(block.id.0.clone());
    target_map.insert(id.clone(), target);
    block.metadata.target.push(TargetRange {
        id,
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
    });
}
