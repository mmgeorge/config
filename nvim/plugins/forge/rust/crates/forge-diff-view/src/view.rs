//! Document-owned diff controls with atomic publication of prepared presentations.

use forge_diff::DiffVisibility;

pub mod action;
pub mod controller;
pub mod grouping;
/// Render agent-authored examples without attaching repository actions.
pub mod illustration;
pub mod model;
pub mod paging;
pub mod suggestion;

/// Get the common delivery budget for one interactive file page.
pub fn page_limits() -> forge_diff::ChunkLimits {
    forge_diff::ChunkLimits {
        rows: 128,
        ..Default::default()
    }
}

/// Body presentation. Full retains the consumer's existing diff context policy.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffPresentation {
    #[default]
    Full,
    Semantic,
}

/// Presentations admitted by a document throughout its lifetime.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffCapabilities {
    Source,
    SemanticOnly,
}

/// Independent controls published with the corresponding buffer contents.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct DiffViewOptions {
    /// Explicit source filters applied before choosing a presentation.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub filters: Option<crate::source_filter::SourceFilters>,
    /// Limit unchanged source to three lines on either side of edits.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub compact_context: bool,
    /// Use complete syntax units for cross-line comparisons in inline source views.
    #[serde(
        default = "structural_default",
        skip_serializing_if = "structural_enabled"
    )]
    pub tree_sitter_diff: bool,
    /// Neutral display for references to a renamed declaration in the same file.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub hide_rename_references: bool,
    /// Suppress delimiter-only emphasis without changing hunk membership.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub hide_delimiter_changes: bool,
    /// Keep separate source edits even for high-confidence extractions.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub disable_extractions: bool,
    pub visibility: DiffVisibility,
    pub presentation: DiffPresentation,
}

impl DiffViewOptions {
    /// Initialize a document's display preferences for its available presentations.
    fn new(capabilities: DiffCapabilities, visibility: DiffVisibility) -> Self {
        Self {
            filters: None,
            compact_context: false,
            tree_sitter_diff: structural_default(),
            hide_rename_references: false,
            hide_delimiter_changes: false,
            disable_extractions: false,
            visibility,
            presentation: match capabilities {
                DiffCapabilities::Source => DiffPresentation::Full,
                DiffCapabilities::SemanticOnly => DiffPresentation::Semantic,
            },
        }
    }
}

impl Default for DiffViewOptions {
    fn default() -> Self {
        Self::new(DiffCapabilities::Source, DiffVisibility::All)
    }
}

fn structural_default() -> bool {
    true
}

fn structural_enabled(enabled: &bool) -> bool {
    *enabled
}

/// Shared Normal-mode actions, mapped by the editor to ov and ox.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DiffViewAction {
    ToggleContext,
    ToggleVisibility,
    TogglePresentation,
    ToggleAdds,
    ToggleDeletes,
    ToggleModified,
    ToggleImports,
    ToggleComments,
    ToggleTypes,
}

impl DiffViewAction {
    /// Resolve editor commands consistently across repository and saved comparisons.
    pub fn from_command(command: &str) -> Option<Self> {
        Some(match command {
            "toggle_context" => Self::ToggleContext,
            "toggle_visibility" => Self::ToggleVisibility,
            "toggle_presentation" => Self::TogglePresentation,
            "toggle_adds" => Self::ToggleAdds,
            "toggle_deletes" => Self::ToggleDeletes,
            "toggle_modified" => Self::ToggleModified,
            "toggle_imports" => Self::ToggleImports,
            "toggle_comments" => Self::ToggleComments,
            "toggle_types" => Self::ToggleTypes,
            _ => return None,
        })
    }
}

/// Immutable preparation token scoped to its owning document and source comparison.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct DiffViewRequest {
    pub generation: u64,
    pub options: DiffViewOptions,
}

/// Control failures leave both requested and committed state unchanged.
#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum DiffViewError {
    #[error("unsupported diff presentation")]
    UnsupportedPresentation,
    #[error("diff view generation exhausted")]
    GenerationExhausted,
}

/// Retains the usable settings while a successor prepares outside the document lock.
///
/// The document owner serializes access and checks source identity before publication.
/// Requests never perform I/O, syntax analysis, or buffer mutation.
pub struct DiffViewState {
    capabilities: DiffCapabilities,
    committed: DiffViewOptions,
    requested: DiffViewRequest,
}

impl DiffViewState {
    /// Initialize source documents in Full and declaration-only documents in Semantic.
    pub fn new(capabilities: DiffCapabilities, visibility: DiffVisibility) -> Self {
        let options = DiffViewOptions::new(capabilities, visibility);
        Self::with_options(capabilities, options)
    }

    /// Keep a prepared document's initial projection and controls in sync.
    pub fn with_options(capabilities: DiffCapabilities, options: DiffViewOptions) -> Self {
        Self {
            capabilities,
            committed: options,
            requested: DiffViewRequest {
                generation: 0,
                options,
            },
        }
    }

    /// Return controls for the last successfully published buffer.
    pub fn committed(&self) -> DiffViewOptions {
        self.committed
    }

    /// Return the latest desired settings, including changes still preparing.
    pub fn requested(&self) -> DiffViewRequest {
        self.requested
    }

    /// Accept an action against the latest desired state, coalescing rapid toggles.
    ///
    /// Semantic-only documents reject presentation actions. Counter exhaustion also
    /// returns an error without changing either state.
    pub fn request(&mut self, action: DiffViewAction) -> Result<DiffViewRequest, DiffViewError> {
        let mut options = self.requested.options;
        match action {
            DiffViewAction::ToggleAdds
            | DiffViewAction::ToggleDeletes
            | DiffViewAction::ToggleModified
            | DiffViewAction::ToggleImports
            | DiffViewAction::ToggleComments
            | DiffViewAction::ToggleTypes => {
                let f = options
                    .filters
                    .get_or_insert(crate::source_filter::SourceFilters {
                        imports: true,
                        ..Default::default()
                    });
                let value = match action {
                    DiffViewAction::ToggleAdds => &mut f.adds,
                    DiffViewAction::ToggleDeletes => &mut f.deletes,
                    DiffViewAction::ToggleModified => &mut f.modified,
                    DiffViewAction::ToggleImports => &mut f.imports,
                    DiffViewAction::ToggleComments => &mut f.comments,
                    DiffViewAction::ToggleTypes => &mut f.types,
                    _ => unreachable!("source filter command"),
                };
                *value = !*value;
            }
            DiffViewAction::ToggleContext => options.compact_context = !options.compact_context,
            DiffViewAction::ToggleVisibility => {
                options.visibility = match options.visibility {
                    DiffVisibility::All => DiffVisibility::Public,
                    DiffVisibility::Public => DiffVisibility::All,
                };
            }
            DiffViewAction::TogglePresentation => {
                options.presentation = match options.presentation {
                    DiffPresentation::Full => DiffPresentation::Semantic,
                    DiffPresentation::Semantic => DiffPresentation::Full,
                };
            }
        }
        self.request_options(options)
    }

    /// Prepare explicit settings for source views sharing one atomic document update.
    /// Unsupported presentations and counter exhaustion leave the desired settings unchanged.
    pub fn request_options(
        &mut self,
        options: DiffViewOptions,
    ) -> Result<DiffViewRequest, DiffViewError> {
        if self.capabilities == DiffCapabilities::SemanticOnly
            && options.presentation != DiffPresentation::Semantic
        {
            return Err(DiffViewError::UnsupportedPresentation);
        }
        let generation = self
            .requested
            .generation
            .checked_add(1)
            .ok_or(DiffViewError::GenerationExhausted)?;
        self.requested = DiffViewRequest {
            generation,
            options,
        };
        Ok(self.requested)
    }

    /// Publish settings only for the latest successfully prepared request.
    ///
    /// The owner must validate the document and source comparison and apply the buffer
    /// update in the same non-yielding commit. Stale requests return false.
    pub fn commit(&mut self, request: DiffViewRequest) -> bool {
        if request != self.requested {
            return false;
        }
        self.committed = request.options;
        true
    }

    /// Roll a failed current preparation back to the last usable settings.
    /// Superseded failures leave newer requests untouched.
    pub fn fail(&mut self, request: DiffViewRequest) -> bool {
        if request != self.requested {
            return false;
        }
        self.requested.options = self.committed;
        true
    }
}
