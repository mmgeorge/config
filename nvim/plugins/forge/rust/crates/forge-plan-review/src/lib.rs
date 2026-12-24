//! Render and navigate immutable planning revisions. Harness supplies the saved review storage.

use forge_plan::*;
pub mod design_review;
pub mod feedback;
pub mod implementation_report;
mod reference_context;
mod reference_index;
mod render;
mod review_alignment;
pub mod review_annotation;
pub mod review_cache;
mod review_diff;
pub mod review_document;
mod review_file_layout;
pub mod review_files;
mod review_input;
mod review_blocks;
pub mod review_source;
mod review_symbols;
pub mod revision;
mod test_summary;
mod workspace_definition;

pub use render::{
    PlanNavigationIndex, RenderedPlan, render_plan, render_plan_at, render_plan_delta,
};
pub use review_annotation::{ReviewAnnotation, ReviewAnnotationAnchor};
pub use workspace_definition::{DefinitionLocation, WorkspaceDefinition};

#[cfg(test)]
mod fixture;

/// Render the default review of a validated authoring fixture at a specific width.
#[cfg(feature = "test-fixtures")]
pub fn render_fixture(
    document: &PlanDocument,
    width: &forge_buffer::width::WidthProfile,
) -> crate::error::Result<(
    Vec<forge_buffer::block::BufferBlock>,
    std::collections::HashMap<forge_buffer::identity::TargetId, PlanNavigationAnchor>,
)> {
    design_review::render_blocks(
        document,
        width,
        &Default::default(),
        None,
        design_review::ReviewSelection {
            filter: Default::default(),
            revealed: &Default::default(),
            body: None,
        },
    )
}

pub mod error;
pub use error::PlanReviewError;
