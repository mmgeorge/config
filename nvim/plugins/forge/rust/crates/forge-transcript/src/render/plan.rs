//! Render plan lifecycle records and their captured review changes.
use forge_plan::{ExchangePlanEvent, PlanEventContent, PlanLifecycleKind, PlanLifecycleRecord};

use super::{EntryRenderer, MarkdownRole};
use crate::action::TranscriptAction;
use crate::error::Result;

/// Render planning evidence at its owning exchange position.
pub(super) fn plan_event(
    renderer: &mut EntryRenderer<'_>,
    event: &ExchangePlanEvent,
) -> Result<()> {
    match &event.content {
        PlanEventContent::Lifecycle { title, lifecycle } => {
            plan_lifecycle(renderer, event, title, lifecycle)
        }
        PlanEventContent::Execution { event: lifecycle } => {
            renderer.event_row(&event.id, &lifecycle.heading(), "", None)
        }
    }
}

/// Render resolved review comments at their owning exchange position.
pub(super) fn plan_comment_resolution(
    renderer: &mut EntryRenderer<'_>,
    resolution: &forge_exchange::PlanCommentResolution,
) -> Result<()> {
    for (index, annotation) in resolution.annotation.iter().enumerate() {
        let identity = format!("{}:comment:{index}", resolution.id);
        renderer.literal(&identity, &format!("▸ Resolved {}", annotation.label), None)?;
        let section = renderer.blocks.begin_section(2);
        renderer.blocks.markdown(
            &format!("{identity}:body"),
            &annotation.body,
            MarkdownRole::Detail,
        )?;
        renderer.blocks.finish_section(section, &identity, true);
    }
    Ok(())
}

/// Render the captured changes for a submitted or revised plan.
pub(super) fn artifact_change(
    renderer: &mut EntryRenderer<'_>,
    change: &forge_exchange::ArtifactChange,
) -> Result<()> {
    let declaration = &change.declaration;
    let revision_section = if change.revision_request {
        renderer.literal(
            &format!("{}:request", change.id),
            &format!(
                "▸ Plan revision requested · revision {}",
                declaration.revision
            ),
            None,
        )?;
        Some(renderer.blocks.begin_section(2))
    } else {
        None
    };
    if let Some(reason) = &declaration.reason {
        renderer.literal(&format!("{}:reason", change.id), reason, None)?;
    }
    renderer.revision_changes(
        &change.id,
        if change.revision_request {
            "Changes"
        } else {
            "Proposed changes"
        },
        &change.diff_text,
        "file",
    )?;
    renderer.revision_changes(
        &format!("{}:document", change.id),
        "Plan overview",
        &declaration.document_diff,
        "section",
    )?;
    if let Some(section) = revision_section {
        renderer
            .blocks
            .finish_section(section, &format!("{}:request", change.id), true);
    }
    Ok(())
}

fn plan_lifecycle(
    renderer: &mut EntryRenderer<'_>,
    event: &ExchangePlanEvent,
    title: &str,
    lifecycle: &PlanLifecycleRecord,
) -> Result<()> {
    let (summary, action) = lifecycle_heading(title, lifecycle);
    renderer.literal(&event.id, &summary, action)?;
    let section = renderer.blocks.begin_section(2);
    lifecycle_details(renderer, &event.id, event.node_count, lifecycle)?;
    lifecycle_annotations(renderer, &event.id, lifecycle)?;
    renderer.blocks.finish_section(section, &event.id, true);
    Ok(())
}

fn lifecycle_heading(
    title: &str,
    lifecycle: &PlanLifecycleRecord,
) -> (String, Option<TranscriptAction>) {
    let label = match lifecycle.kind {
        PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated => "Plan submitted",
        PlanLifecycleKind::ChangesRequested => "Plan revision requested",
        PlanLifecycleKind::Accepted => "Plan accepted",
        PlanLifecycleKind::Cancelled => "Plan rejected",
        PlanLifecycleKind::RevisionStopped => "Plan revision stopped",
    };
    let revision = lifecycle.model_revision;
    (
        format!("▸ {label}: {title} · revision {revision}"),
        Some(TranscriptAction::Plan {
            plan_id: lifecycle.plan_id.clone(),
            revision: Some(revision),
        }),
    )
}

fn lifecycle_details(
    renderer: &mut EntryRenderer<'_>,
    id: &str,
    node_count: usize,
    lifecycle: &PlanLifecycleRecord,
) -> Result<()> {
    if let Some(comment) = lifecycle
        .overall_comment
        .as_ref()
        .filter(|_| lifecycle.kind != PlanLifecycleKind::ChangesRequested || node_count == 0)
    {
        renderer
            .blocks
            .markdown(&format!("{}:comment", id), comment, MarkdownRole::Detail)?;
    }
    Ok(())
}

fn lifecycle_annotations(
    renderer: &mut EntryRenderer<'_>,
    id: &str,
    lifecycle: &PlanLifecycleRecord,
) -> Result<()> {
    if lifecycle.kind == PlanLifecycleKind::ChangesRequested {
        super::review::review_comments(
            renderer,
            id,
            &lifecycle.plan_id,
            lifecycle.model_revision,
            &lifecycle.annotation,
        )?;
    } else {
        for (index, annotation) in lifecycle.annotation.iter().enumerate() {
            renderer.blocks.markdown(
                &format!("{}:annotation:{index}", id),
                &format!("{}\n{}", annotation.label, annotation.body),
                MarkdownRole::Comment,
            )?;
        }
    }
    Ok(())
}
