use crate::error::Result;

use crate::plan::{PlanAnnotation, PlanAnnotationInput, RenderedPlan, resolve_annotations};

/// Prepare one feedback body under the planner's workspace and selected skill definitions.
pub(crate) fn prepare_body(
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &std::path::Path,
    session: &crate::session::SessionInfo,
    body: &str,
    attachments: Vec<crate::attachment::AttachmentSelection>,
) -> Result<String> {
    let mut text = crate::skill::expand_text_prompt(
        providers,
        data_root,
        &session.workspace,
        &session.id,
        &session.provider,
        body,
    )?;
    let sources = crate::attachment::render_source_references(
        std::path::Path::new(&session.workspace),
        attachments,
    )?;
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
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &std::path::Path,
    session: &crate::session::SessionInfo,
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
            providers,
            data_root,
            session,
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
