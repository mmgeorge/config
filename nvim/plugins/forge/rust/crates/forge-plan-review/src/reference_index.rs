use super::{PlanDocument, PlanReviewTarget};
use crate::error::Result;
use forge_plan::{
    declaration::DeclarationResolver,
    references::{PlanReferenceIndex, ReferenceSite},
};
use std::collections::BTreeSet;
/// Resolve saved call and type references without reading uncaptured caller files.
pub fn build(
    document: &PlanDocument,
    workspace: &std::path::Path,
    baseline: bool,
) -> Result<PlanReferenceIndex> {
    let Some(design) = &document.design else {
        return legacy(document, workspace);
    };
    let mut resolver = DeclarationResolver::planned(workspace, design, baseline)?;
    resolver.discard_snapshot_originals();
    PlanReferenceIndex::extract(design, baseline, resolver).map_err(Into::into)
}

fn legacy(document: &PlanDocument, workspace: &std::path::Path) -> Result<PlanReferenceIndex> {
    let rendered = super::render_plan_at(document, workspace)?;
    let mut subtasks = std::collections::BTreeMap::new();
    for entry in document.task_entries() {
        for (file_index, file) in entry.task().files.iter().enumerate() {
            for (subtask_index, subtask) in file.subtasks.iter().enumerate() {
                let path = format!(
                    "{}/files/{file_index}/subtasks/{subtask_index}",
                    entry.path()
                );
                subtasks.insert(path, subtask);
            }
        }
    }
    let mut output = PlanReferenceIndex::default();
    let mut seen = BTreeSet::new();
    for anchor in rendered.navigation.anchor {
        let (name, symbol, usage) = match &anchor.target {
            PlanReviewTarget::Entity { name } | PlanReviewTarget::FileTreeEntity { name, .. } => {
                (name.clone(), format!("planned:{name}"), false)
            }
            PlanReviewTarget::EntityMember { entity, member } => (
                format!("{entity}::{member}"),
                format!("planned:{entity}::{member}"),
                false,
            ),
            PlanReviewTarget::FlowStep {
                target_name,
                reference_kind,
                workspace_path,
                workspace_line,
                ..
            }
            | PlanReviewTarget::FlowEdge {
                target_name,
                reference_kind,
                workspace_path,
                workspace_line,
                ..
            } => {
                let identity = match reference_kind {
                    super::PlanReviewReferenceKind::PlannedEntity => {
                        format!("planned:{target_name}")
                    }
                    super::PlanReviewReferenceKind::WorkspaceEntity => format!(
                        "workspace:{}:{}:{target_name}",
                        workspace_path.as_deref().unwrap_or_default(),
                        workspace_line.unwrap_or_default()
                    ),
                    super::PlanReviewReferenceKind::ExternalEntity => {
                        format!("external:{target_name}")
                    }
                };
                (target_name.clone(), identity, true)
            }
            PlanReviewTarget::Subtask { .. } | PlanReviewTarget::Test { .. } => {
                let Some(subtask) = subtasks.get(&anchor.json_path) else {
                    continue;
                };
                for name in subtask
                    .owned_entities()
                    .iter()
                    .chain(subtask.covered_entities())
                {
                    if !seen.insert((anchor.json_path.clone(), name.to_owned())) {
                        continue;
                    }
                    output.push(
                        ReferenceSite {
                            path: anchor.path.as_deref().unwrap_or("plan"),
                            side: "proposed",
                            owner: &anchor.label,
                            line: anchor.line,
                            column: 0,
                        },
                        name,
                        "task",
                        format!("planned:{name}"),
                        Some(anchor.clone()),
                    );
                }
                continue;
            }
            _ => continue,
        };
        output
            .structured
            .insert(anchor.json_path.clone(), symbol.clone());
        if usage && seen.insert((anchor.json_path.clone(), name.clone())) {
            output.push(
                ReferenceSite {
                    path: anchor.path.as_deref().unwrap_or("plan"),
                    side: "proposed",
                    owner: &anchor.label,
                    line: anchor.line,
                    column: 0,
                },
                &name,
                "flow",
                symbol,
                Some(anchor.clone()),
            );
        }
    }
    Ok(output)
}
