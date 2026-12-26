use crate::error::Result;

use crate::plan::{PlanAnnotation, PlanAnnotationInput, RenderedPlan, resolve_annotations};

/// Add the selected sources in the planner's workspace to one feedback body.
pub(crate) fn prepare_body(
    workspace: &std::path::Path,
    body: &str,
    attachments: Vec<crate::attachment::AttachmentSelection>,
) -> Result<String> {
    let mut text = body.to_owned();
    let sources = crate::attachment::render_source_references(workspace, attachments)?;
    if !sources.is_empty() {
        if !text.is_empty() {
            text.push_str("\n\n");
        }
        text.push_str(&sources);
    }
    Ok(text)
}

/// Resolve each planner draft before adding thread context or selected source excerpts.
pub(crate) fn prepare_annotations(
    workspace: &std::path::Path,
    rendered: &RenderedPlan,
    mut annotations: Vec<PlanAnnotationInput>,
) -> Result<Vec<PlanAnnotation>> {
    for annotation in &mut annotations {
        if annotation.review.is_none() {
            annotation.review = Some(forge_plan::PlanReviewComment {
                body: annotation.body.clone(),
                annotation_id: None,
                thread_id: None,
                messages: Vec::new(),
            });
        }
        annotation.body = prepare_body(
            workspace,
            &annotation.body,
            std::mem::take(&mut annotation.attachments),
        )?;
        if let Some(thread) = annotation.thread_context.take() {
            annotation.body = format!(
                "Conversation context:\n{thread}Requested change:\n{}",
                annotation.body
            );
        }
    }
    resolve_annotations(rendered, annotations).map_err(crate::HarnessError::from)
}
