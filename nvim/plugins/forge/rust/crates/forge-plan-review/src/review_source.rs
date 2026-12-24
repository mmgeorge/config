use super::PlanSection;
use super::review_annotation::AnnotationSession;
use super::review_cache::PlanReviewRevision;
use crate::error::{Context, Result};
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_diff_view::code::MarkdownCodeSource;
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_markdown::markdown::MarkdownRenderer;
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
use std::collections::{BTreeSet, HashMap};
use std::collections::hash_map::Entry;
use std::path::Path;
use std::sync::Arc;
use std::time::{Duration, Instant};

#[derive(Clone)]
/// Native declarations and isolated Algorithm rows for one immutable file side.
pub struct ReviewSyntax {
    /// Native-language analysis of the declaration-only source.
    pub declaration: forge_syntax::syntax::HighlightedSource,
    /// Algorithm analysis with rows aligned to the displayed declaration source.
    pub algorithm: Option<forge_syntax::syntax::HighlightedSource>,
}

/// Retains syntax analysis for the lifetime of an open review revision.
#[derive(Default)]
pub struct ReviewSyntaxCache {
    pub legacy: Option<HighlightedSource>,
    baseline: HashMap<String, ReviewSyntax>,
    proposed: HashMap<String, ReviewSyntax>,
    /// Analysis results retain their source failures while keeping plain styling on failure.
    pub narrative: HashMap<MarkdownCodeSource, Option<HighlightedSource>>,
    /// Retain analysis failures for fragments rendered with plain code styling.
    pub narrative_failure: HashMap<MarkdownCodeSource, crate::error::PlanReviewError>,
}

impl ReviewSyntaxCache {
    pub(super) fn declarations(&self, side: SourceSide) -> &HashMap<String, ReviewSyntax> {
        match side {
            SourceSide::Old => &self.baseline,
            SourceSide::New => &self.proposed,
        }
    }

    pub(super) fn remember(&mut self, path: String, side: SourceSide, syntax: ReviewSyntax) {
        match side {
            SourceSide::Old => self.baseline.insert(path, syntax),
            SourceSide::New => self.proposed.insert(path, syntax),
        };
    }

    /// Analyze the fenced code of one authored narrative region.
    async fn analyze_fences(
        &mut self,
        text: &str,
        engine: &Arc<SourceAnalysis>,
        deadline: Instant,
        check: impl Fn() -> Result<()>,
    ) -> Result<()> {
        if !text.contains("```") && !text.contains("~~~") {
            return Ok(());
        }
        check()?;
        let text = text.lines().collect::<Vec<_>>().join("\n");
        let Ok(rendered) = MarkdownRenderer::render_transcript(
            BlockId("plan:narrative".into()),
            &text,
            &WidthProfile::default(),
        ) else {
            return Ok(());
        };
        for code in &rendered.code {
            if let Some(fragment) = MarkdownCodeSource::capture(code)
                && let Entry::Vacant(entry) = self.narrative.entry(fragment)
            {
                check()?;
                let analysis = entry.key().analyze(engine, deadline).await;
                check()?;
                match analysis {
                    Ok(analysis) => {
                        entry.insert(Some(analysis));
                    }
                    Err(error) => {
                        let fragment = entry.key().clone();
                        entry.insert(None);
                        self.narrative_failure
                            .insert(fragment, crate::error::PlanReviewError::from(error));
                    }
                }
            }
        }
        Ok(())
    }
}

pub enum PlanReviewSource {
    Working(EditableReviewSource),
    Historical(ReviewSourceData),
    Report(ReviewSourceData),
}

pub struct ReviewSourceData {
    pub storage: Arc<dyn ReviewStorage>,
    pub analysis: std::sync::Arc<super::analysis::PlanAnalysisCache>,
    pub files: Option<super::review_files::ReviewFiles>,
    pub execution_review: Option<String>,
    pub resolver: std::sync::Arc<
        tokio::sync::OnceCell<
            std::sync::Mutex<(
                crate::declaration::DeclarationResolver,
                crate::declaration::DeclarationResolver,
            )>,
        >,
    >,
    pub filter: forge_syntax::syntax::DeclarationFilter,
    /// File heading identities marked viewed for this exact review revision.
    pub viewed_files: forge_diff_view::presentation::file_review::ReviewProgress,
    /// Keeps selected reference context visible without changing the public filter.
    pub revealed: std::collections::HashSet<(String, String, u32)>,
    pub collapse: std::collections::HashMap<forge_buffer::identity::FoldId, bool>,
    pub path: std::path::PathBuf,
    pub workspace: std::path::PathBuf,
    pub revision: PlanReviewRevision,
    pub syntax: ReviewSyntaxCache,
}

impl std::ops::Deref for ReviewSourceData {
    type Target = PlanReviewRevision;

    fn deref(&self) -> &Self::Target {
        &self.revision
    }
}

impl ReviewSourceData {
    /// Index file headings and select which bodies need syntax analysis.
    pub fn open_files(&mut self, expanded: &BTreeSet<String>) -> Result<()> {
        if let Some(design) = &self.revision.document.design {
            self.files = Some(self.analysis.clone().run(|| {
                crate::review_files::ReviewFiles::new(design, &self.rendered, expanded)
            })?);
        }
        Ok(())
    }

    /// Analyze visible files and narrative code, rechecking the view between parser requests.
    pub async fn analyze(
        &mut self,
        engine: &Arc<SourceAnalysis>,
        check: impl Fn() -> Result<()> + Send + Sync,
    ) -> Result<()> {
        self.analyze_narrative(engine, &check).await?;
        let Some(design) = &self.revision.document.design else {
            self.syntax.legacy = Some(analyze_markdown(&self.rendered.markdown, engine).await?);
            return Ok(());
        };
        design.parsed()?;
        let paths: BTreeSet<&str> = match &self.files {
            Some(files) => files.files.iter()
                .filter(|file| files.loaded.contains(&file.id))
                .flat_map(|file| [file.before.as_str(), file.after.as_str()])
                .collect(),
            None => design.changed_path_refs().collect(),
        };
        for path in paths {
            for side in [SourceSide::Old, SourceSide::New] {
                if self.syntax.declarations(side).contains_key(path) {
                    continue;
                }
                let Some(source) = self.analysis.clone().run(|| {
                    design.declaration(path, side)
                })? else {
                    continue;
                };
                check()?;
                if let Some(handle) = analyze_review_side(path, &source, engine, &check).await? {
                    self.syntax.remember(path.to_owned(), side, handle);
                }
            }
        }
        Ok(())
    }

    /// Analyze the authored Markdown before publishing a review or refreshing its source.
    async fn analyze_narrative(
        &mut self,
        engine: &Arc<SourceAnalysis>,
        check: impl Fn() -> Result<()> + Send + Sync,
    ) -> Result<()> {
        let deadline = Instant::now() + Duration::from_secs(10);
        if let Some(design) = &self.revision.document.design {
            for section in design.document.sections() {
                if !matches!(section.section, PlanSection::Flows | PlanSection::Tests) {
                    self.syntax
                        .analyze_fences(&section.text, engine, deadline, &check)
                        .await?;
                }
            }
        } else {
            self.syntax
                .analyze_fences(&self.revision.document.overview, engine, deadline, &check)
                .await?;
        }
        Ok(())
    }
}

/// Owns a working review source whose access mode cannot change during analysis.
pub struct EditableReviewSource(pub ReviewSourceData);

impl TryFrom<PlanReviewSource> for EditableReviewSource {
    type Error = crate::PlanReviewError;

    fn try_from(source: PlanReviewSource) -> Result<Self> {
        match source {
            PlanReviewSource::Working(source) => Ok(source),
            PlanReviewSource::Report(_) => crate::error::bail!("execution reports are immutable"),
            PlanReviewSource::Historical(_) => {
                crate::error::bail!("historical plan revisions are read-only")
            }
        }
    }
}

impl std::ops::Deref for EditableReviewSource {
    type Target = ReviewSourceData;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl std::ops::DerefMut for EditableReviewSource {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.0
    }
}

impl EditableReviewSource {
    pub fn into_source(self) -> PlanReviewSource {
        PlanReviewSource::Working(self)
    }
}

impl PlanReviewSource {
    /// Locate review metadata shared by the working and archived copies of a revision.
    pub fn plan_directory(&self) -> Result<&Path> {
        let parent = self
            .path
            .parent()
            .context("physical plan parent is missing")?;
        if self.is_historical() {
            return parent.parent().context("plan revision parent is missing");
        }
        Ok(parent)
    }

    /// Locate hunk progress without opening or replacing the revision's whole-file markers.
    pub fn viewed_path(&self) -> Result<std::path::PathBuf> {
        Ok(self
            .plan_directory()?
            .join(format!("review-viewed-v2-{}.json", self.saved_digest)))
    }

    /// Read the revision's viewed file headings, including changes from other open tabs.
    pub fn read_viewed_files(
        &self,
    ) -> Result<forge_diff_view::presentation::file_review::ReviewProgress> {
        let path = self.viewed_path()?;
        let mut progress = self.storage.progress(&path)?;
        self.translate_progress(&mut progress, false)?;
        Ok(progress)
    }

    /// Persist viewed lines at authored positions, including reconstructed removals.
    pub(super) fn save_viewed_files(&self, progress: &forge_diff_view::presentation::file_review::ReviewProgress) -> Result<()> {
        let mut saved = progress.clone();
        self.translate_progress(&mut saved, true)?;
        self.storage.save_progress(&self.viewed_path()?, &saved)
    }

    fn translate_progress(
        &self,
        progress: &mut forge_diff_view::presentation::file_review::ReviewProgress,
        saving: bool,
    ) -> Result<()> {
        let (Some(files), Some(design)) = (&self.files, &self.document.design) else {
            return Ok(());
        };
        for file in &files.files {
            if !progress.partial(&file.id) {
                continue;
            }
            let comparison = files.comparison(design, file)?;
            if saving {
                progress.remap_lines(&file.id, |line| Some(comparison.saved_change(line)));
            } else {
                progress.remap_lines(&file.id, |line| comparison.current_change(line));
                let total = comparison.handle.hunks().iter()
                    .map(|edit| edit.old_lines.len() + edit.new_lines.len()).sum();
                progress.normalize(&file.id, total);
            }
        }
        Ok(())
    }

    pub fn into_data(self) -> ReviewSourceData {
        match self {
            Self::Working(source) => source.0,
            Self::Historical(source) | Self::Report(source) => source,
        }
    }

    pub fn is_historical(&self) -> bool {
        matches!(self, Self::Historical(_))
    }
}

impl std::ops::Deref for PlanReviewSource {
    type Target = ReviewSourceData;

    fn deref(&self) -> &Self::Target {
        match self {
            Self::Working(source) => &source.0,
            Self::Historical(source) | Self::Report(source) => source,
        }
    }
}

impl std::ops::DerefMut for PlanReviewSource {
    fn deref_mut(&mut self) -> &mut Self::Target {
        match self {
            Self::Working(source) => &mut source.0,
            Self::Historical(source) | Self::Report(source) => source,
        }
    }
}

/// Keep review metadata access with the owner of the captured files.
pub trait ReviewStorage: Send + Sync {
    /// Check the definition file and resolve its physical path and workspace root.
    fn definition_paths(
        &self,
        target: &Path,
        workspace: &Path,
    ) -> Result<(std::path::PathBuf, std::path::PathBuf)>;
    fn workspace_source(&self, workspace: &Path, path: &str) -> Result<Option<String>>;
    /// Open one revision of the saved review thread.
    fn annotations(
        &self,
        source: std::path::PathBuf,
        digest: String,
    ) -> Result<Box<dyn AnnotationSession>>;
    /// Read whole-file and hunk progress at action time.
    fn progress(&self, path: &Path) -> Result<ReviewProgress>;
    /// Commit the changed progress before publishing a new grouping.
    fn save_progress(&self, path: &Path, progress: &ReviewProgress) -> Result<()>;
}

async fn analyze_markdown(text: &str, engine: &Arc<SourceAnalysis>) -> Result<HighlightedSource> {
    let parsed = engine.parse(ParseRequest {
        source: forge_syntax::source::SourceVersion::new(
            text.as_bytes().to_vec(),
            forge_syntax::source::Representation::Raw,
        )?,
        language: SyntaxLanguage::Markdown,
        priority: forge_syntax::workers::WorkPriority::Visible,
        deadline: Some(Instant::now() + Duration::from_secs(10)),
    })
    .await
    .map_err(|error| crate::PlanReviewError::Rejected(format!(
        "PlanReview syntax analysis failed: {error:?}"
    )))?;
    Ok(HighlightedSource::scoped(parsed))
}

pub(super) async fn analyze_review_side(
    path: &str,
    presentation: &forge_plan::calls::CallPresentation,
    syntax: &Arc<SourceAnalysis>,
    check: impl Fn() -> Result<()> + Send + Sync,
) -> Result<Option<ReviewSyntax>> {
    let Some(language) = forge_syntax::syntax::DeclarationOverview::language(path) else {
        return Ok(None);
    };
    let handle = HighlightedSource::scoped(
        syntax
            .parse(ParseRequest {
                source: forge_syntax::source::SourceVersion::new(
                    presentation.plain.as_bytes().to_vec(),
                    forge_syntax::source::Representation::DisplayOnly,
                )?,
                language,
                priority: forge_syntax::workers::WorkPriority::Visible,
                deadline: Some(Instant::now() + Duration::from_secs(10)),
            })
            .await?,
    );
    check()?;
    let algorithm = if let Some(algorithm) = presentation.algorithm_source() {
        Some(HighlightedSource::scoped(
            syntax
                .parse(ParseRequest {
                    source: forge_syntax::source::SourceVersion::new(
                        algorithm.into_bytes(),
                        forge_syntax::source::Representation::DisplayOnly,
                    )?,
                    language: SyntaxLanguage::Algorithm,
                    priority: forge_syntax::workers::WorkPriority::Visible,
                    deadline: Some(Instant::now() + Duration::from_secs(10)),
                })
                .await?,
        ))
    } else {
        None
    };
    check()?;
    Ok(Some(ReviewSyntax {
        declaration: handle,
        algorithm,
    }))
}
