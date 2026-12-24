//! Render plan lifecycle records and their captured review changes.
use forge_buffer::identity::BlockId;
use forge_plan::{ExchangePlanEvent, PlanEventContent, PlanLifecycleKind, PlanLifecycleRecord};

use super::{MarkdownRole, EntryRenderer};
use crate::action::TranscriptAction;
use crate::error::Result;

/// Format a title for the captured changes attached to a submission.
pub(super) fn submitted_artifact_label(event: &ExchangePlanEvent) -> Option<String> {
    match &event.content {
        PlanEventContent::Lifecycle { title, lifecycle }
            if matches!(
                lifecycle.kind,
                PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated
            ) =>
        {
            Some(format!(
                "Artifact: {title} (revision {})",
                lifecycle.model_revision
            ))
        }
        _ => None,
    }
}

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
        PlanEventContent::Resolution { resolution, deviation, audit } => {
            plan_resolution(renderer, resolution, deviation, audit.as_ref())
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
    label: Option<&str>,
) -> Result<()> {
    let Some(declaration) = &change.declaration else {
        return renderer.diff(
            &change.id,
            "Changed",
            &change.diff_text,
            "",
            label.map(|label| (change.path.as_str(), label)),
            None,
        );
    };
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
    renderer.diff(
        &change.id,
        if change.revision_request {
            "Changes"
        } else {
            "Proposed changes"
        },
        &change.diff_text,
        "",
        None,
        Some((declaration, false)),
    )?;
    renderer.diff(
        &format!("{}:document", change.id),
        "Plan overview",
        &declaration.document_diff,
        "",
        None,
        Some((declaration, true)),
    )?;
    if let Some(section) = revision_section {
        renderer.blocks.finish_section(section, &format!("{}:request", change.id), true);
    }
    Ok(())
}

/// Format a clarification answer for a single transcript heading.
pub(super) fn answer_text(text: &str) -> String {
    let text = text.trim();
    text.strip_prefix("Planning feedback:")
        .unwrap_or(text)
        .trim()
        .trim_start_matches("- ")
        .replace("\n- ", ", ")
}

fn plan_lifecycle(
    renderer: &mut EntryRenderer<'_>,
    event: &ExchangePlanEvent,
    title: &str,
    lifecycle: &PlanLifecycleRecord,
) -> Result<()> {
    if lifecycle.kind == PlanLifecycleKind::QuestionAsked
        && let Some(question) = &lifecycle.question
    {
        return renderer.question(&event.id, question, lifecycle.answer.as_deref());
    }
    let (summary, action) = lifecycle_heading(title, lifecycle);
    renderer.literal(&event.id, &summary, action)?;
    let section = renderer.blocks.begin_section(2);
    if lifecycle.kind == PlanLifecycleKind::QuestionAnswered {
        renderer.prompt.push(BlockId(event.id.clone()));
    }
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
        PlanLifecycleKind::QuestionAnswered => {
            let answer = answer_text(lifecycle.answer.as_deref().unwrap_or(""));
            let label = if answer.contains("[automatic timeout]") {
                "Automatic timeout"
            } else {
                "You answered"
            };
            return (format!("● {label}: {answer}"), None);
        }
        PlanLifecycleKind::QuestionAsked => return ("▸ Clarification requested".into(), None),
        PlanLifecycleKind::QuestionWithdrawn => return ("▸ Clarification withdrawn".into(), None),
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
    if let Some(question) = lifecycle.question.as_ref().filter(|_| {
        !matches!(
            lifecycle.kind,
            PlanLifecycleKind::QuestionAnswered | PlanLifecycleKind::QuestionWithdrawn
        )
    }) {
        for (index, question) in question.questions.iter().enumerate() {
            renderer.blocks.markdown(
                &format!("{}:question:{index}", id),
                &question.question,
                MarkdownRole::Detail,
            )?;
            for (option, value) in question.options.iter().enumerate() {
                renderer.literal(
                    &format!("{}:question:{index}:option:{option}", id),
                    &format!("{}: {}", value.label, value.description),
                    None,
                )?;
            }
        }
    }
    if let Some(comment) = lifecycle.overall_comment.as_ref().filter(|_| {
        lifecycle.kind != PlanLifecycleKind::ChangesRequested || node_count == 0
    }) {
        renderer.blocks.markdown(
            &format!("{}:comment", id),
            comment,
            MarkdownRole::Detail,
        )?;
    }
    if let Some(answer) = &lifecycle.answer {
        renderer.blocks.markdown(
            &format!("{}:answer", id),
            answer,
            MarkdownRole::Detail,
        )?;
    }
    Ok(())
}

fn lifecycle_annotations(
    renderer: &mut EntryRenderer<'_>,
    id: &str,
    lifecycle: &PlanLifecycleRecord,
) -> Result<()> {
    if lifecycle.kind == PlanLifecycleKind::ChangesRequested {
        renderer.review_comments(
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

/// Render a persisted plan settlement at its causal position in the execution.
fn plan_resolution(
    renderer: &mut EntryRenderer<'_>,
    resolution: &forge_plan::resolution::PlanResolutionRecord,
    deviation: &[forge_plan::deviation::PlanDeviation],
    audit: Option<&forge_plan::audit::PlanAudit>,
) -> Result<()> {
    let id = &resolution.id;
    let tasks = &resolution.task_summary;
    let tests = &resolution.test_summary;
    renderer.literal(
        id,
        &format!(
            "Plan {:?} · {}/{} tasks completed · {} blocked",
            resolution.kind, tasks.completed, tasks.total, tasks.blocked
        ),
        Some(TranscriptAction::Plan {
            plan_id: resolution.plan_id.clone(),
            revision: None,
        }),
    )?;
    let section = renderer.blocks.begin_section(2);
    renderer.literal(
        &format!("{id}:tests"),
        &format!(
            "Tests: {} passed, {} failed, {} skipped, {} not run",
            tests.passed, tests.failed, tests.skipped, tests.not_run
        ),
        None,
    )?;
    for deviation in deviation {
        renderer.blocks.markdown(
            &format!("{id}:deviation:{}", deviation.id),
            &format!("{}\n{}", deviation.summary, deviation.reason),
            MarkdownRole::Detail,
        )?;
    }
    if let Some(audit) = audit {
        renderer.literal(
            &format!("{id}:audit"),
            &format!(
                "Audit: {} unplanned paths, {} unchanged planned paths",
                audit.unplanned_paths.len(),
                audit.unchanged_planned_paths.len()
            ),
            None,
        )?;
    }
    renderer.blocks.finish_section(section, id, true);
    Ok(())
}
