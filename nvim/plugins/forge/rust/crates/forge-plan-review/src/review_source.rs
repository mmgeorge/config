use super::review_annotation::AnnotationSession;
use super::review_cache::PlanReviewRevision;
use super::{PlanDocument, PlanSection, RenderedPlan};
use crate::error::{Context, Result};
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_diff_view::code::{CodeDecorationError, MarkdownCodeSource};
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_markdown::markdown::MarkdownRenderer;
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
use std::collections::hash_map::Entry;
use std::collections::{BTreeSet, HashMap};
use std::path::Path;
use std::sync::Arc;
use std::time::{Duration, Instant};

#[derive(Clone)]
/// Native declarations and isolated Algorithm rows for one immutable file side.
pub(crate) struct ReviewSyntax {
    /// Native-language analysis of the declaration-only source.
    pub(crate) declaration: forge_syntax::syntax::HighlightedSource,
    /// Algorithm analysis with rows aligned to the displayed declaration source.
    pub(crate) algorithm: Option<forge_syntax::syntax::HighlightedSource>,
}

/// Retains syntax analysis for the lifetime of an open review revision.
#[derive(Default)]
pub struct ReviewSyntaxCache {
    baseline: HashMap<String, ReviewSyntax>,
    proposed: HashMap<String, ReviewSyntax>,
    /// Fenced code by source, or none where analysis failed and the code keeps plain styling.
    pub(crate) narrative: HashMap<MarkdownCodeSource, Option<HighlightedSource>>,
    /// Distinct analysis failures of the fenced code, worded for the reviewer.
    narrative_failure: BTreeSet<String>,
}

impl ReviewSyntaxCache {
    /// Get the notice that explains why fenced code shows without highlighting.
    pub(super) fn diagnostic(&self) -> Option<String> {
        let failures: Vec<&str> = self.narrative_failure.iter().map(String::as_str).collect();
        (!failures.is_empty()).then(|| failures.join("\n"))
    }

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
                        entry.insert(None);
                        let reason = match error {
                            CodeDecorationError::SyntaxAnalysis { failure } => {
                                format!("{failure:?}")
                            }
                            error => format!("{error:?}"),
                        };
                        self.narrative_failure
                            .insert(format!("Syntax highlighting unavailable: {reason}"));
                    }
                }
            }
        }
        Ok(())
    }
}

/// The operations a review permits on its captured plan.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReviewAccess {
    /// The current plan, which accepts edits, comments, and submission.
    Working,
    /// A submitted revision, which accepts neither edits nor comments.
    Historical,
    /// A frozen execution report, which accepts comments only.
    Report,
}

/// One captured plan revision with the analysis and view state of its open review.
pub struct PlanReviewSource {
    access: ReviewAccess,
    pub document: PlanDocument,
    pub rendered: RenderedPlan,
    pub saved_digest: String,
    pub storage: Arc<dyn ReviewStorage>,
    pub analysis: Arc<super::analysis::PlanAnalysisCache>,
    pub files: Option<super::review_files::ReviewFiles>,
    pub execution_review: Option<String>,
    pub filter: forge_syntax::syntax::DeclarationFilter,
    /// File heading identities marked viewed for this exact review revision.
    pub viewed_files: forge_diff_view::presentation::file_review::ReviewProgress,
    /// Keeps selected reference context visible without changing the public filter.
    pub revealed: std::collections::HashSet<(String, String, u32)>,
    pub collapse: std::collections::HashMap<forge_buffer::identity::FoldId, bool>,
    pub path: std::path::PathBuf,
    pub workspace: std::path::PathBuf,
    pub syntax: ReviewSyntaxCache,
}

impl PlanReviewSource {
    /// Capture a revision for review. Reports start unfiltered.
    pub fn new(
        access: ReviewAccess,
        storage: Arc<dyn ReviewStorage>,
        analysis: Arc<super::analysis::PlanAnalysisCache>,
        path: std::path::PathBuf,
        workspace: std::path::PathBuf,
        revision: PlanReviewRevision,
    ) -> Self {
        let PlanReviewRevision {
            document,
            rendered,
            saved_digest,
        } = revision;
        Self {
            access,
            document,
            rendered,
            saved_digest,
            storage,
            analysis,
            files: None,
            execution_review: None,
            filter: match access {
                ReviewAccess::Report => forge_syntax::syntax::DeclarationFilter::ALL,
                ReviewAccess::Working | ReviewAccess::Historical => Default::default(),
            },
            viewed_files: Default::default(),
            revealed: Default::default(),
            collapse: Default::default(),
            path,
            workspace,
            syntax: Default::default(),
        }
    }

    /// Reject edits to submitted revisions and execution reports.
    pub fn require_working(&self) -> Result<()> {
        crate::error::ensure!(
            self.access == ReviewAccess::Working,
            "historical plan revisions and execution reports are read-only"
        );
        Ok(())
    }

    pub(crate) fn is_historical(&self) -> bool {
        self.access == ReviewAccess::Historical
    }

    pub(crate) fn is_report(&self) -> bool {
        self.access == ReviewAccess::Report
    }

    /// Index file headings and select which bodies need syntax analysis.
    pub fn open_files(&mut self, expanded: &BTreeSet<String>) -> Result<()> {
        self.files = Some(self.analysis.clone().run(|| {
            crate::review_files::ReviewFiles::new(&self.document.design, &self.rendered, expanded)
        })?);
        Ok(())
    }

    /// Analyze visible files and narrative code, rechecking the view between parser requests.
    pub async fn analyze(
        &mut self,
        engine: &Arc<SourceAnalysis>,
        check: impl Fn() -> Result<()> + Send + Sync,
    ) -> Result<()> {
        self.analyze_narrative(engine, &check).await?;
        let design = &self.document.design;
        design.parsed()?;
        let paths: BTreeSet<&str> = match &self.files {
            Some(files) => files
                .files
                .iter()
                .filter(|file| files.loaded.contains(&file.id))
                .map(|file| file.path.as_str())
                .collect(),
            None => design.changed_path_refs().collect(),
        };
        for path in paths {
            for side in [SourceSide::Old, SourceSide::New] {
                if self.syntax.declarations(side).contains_key(path) {
                    continue;
                }
                let Some(source) = self
                    .analysis
                    .clone()
                    .run(|| design.declaration(path, side))?
                else {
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
        for section in self.document.design.document.sections() {
            if !matches!(section.section, PlanSection::Flows | PlanSection::Tests) {
                self.syntax
                    .analyze_fences(&section.text, engine, deadline, &check)
                    .await?;
            }
        }
        Ok(())
    }

    /// Locate review metadata shared by the working and archived copies of a revision.
    pub(crate) fn plan_directory(&self) -> Result<&Path> {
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
    pub(crate) fn viewed_path(&self) -> Result<std::path::PathBuf> {
        Ok(self
            .plan_directory()?
            .join(format!("review-viewed-v2-{}.json", self.saved_digest)))
    }

    /// Read the revision's viewed file headings, including changes from other open tabs.
    pub(crate) fn read_viewed_files(
        &self,
    ) -> Result<forge_diff_view::presentation::file_review::ReviewProgress> {
        let path = self.viewed_path()?;
        let mut progress = self.storage.progress(&path)?;
        self.translate_progress(&mut progress, false)?;
        Ok(progress)
    }

    /// Persist viewed lines at authored positions, including reconstructed removals.
    pub(super) fn save_viewed_files(
        &self,
        progress: &forge_diff_view::presentation::file_review::ReviewProgress,
    ) -> Result<()> {
        let mut saved = progress.clone();
        self.translate_progress(&mut saved, true)?;
        self.storage.save_progress(&self.viewed_path()?, &saved)
    }

    fn translate_progress(
        &self,
        progress: &mut forge_diff_view::presentation::file_review::ReviewProgress,
        saving: bool,
    ) -> Result<()> {
        let Some(files) = &self.files else {
            return Ok(());
        };
        let design = &self.document.design;
        for file in &files.files {
            if !progress.partial(&file.id) {
                continue;
            }
            let comparison = files.comparison(design, file)?;
            if saving {
                progress.remap_lines(&file.id, |line| Some(comparison.saved_change(line)));
            } else {
                progress.remap_lines(&file.id, |line| comparison.current_change(line));
                let total = comparison
                    .handle
                    .hunks()
                    .iter()
                    .map(|edit| edit.old_lines.len() + edit.new_lines.len())
                    .sum();
                progress.normalize(&file.id, total);
            }
        }
        Ok(())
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
