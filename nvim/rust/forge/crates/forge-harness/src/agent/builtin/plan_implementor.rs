use crate::error::{Context, Result, bail};

use super::{AgentContext, BuiltinAgent, BuiltinDefinition};
use crate::{
    agent::AgentProfileAccess,
    session::DirectoryScope,
    task::{TaskLifecycle, WorkflowState},
};

/// Implements one assigned workstream of the parent's accepted plan.
pub(super) struct PlanImplementor;

static DEFINITION: BuiltinDefinition = BuiltinDefinition {
    name: "plan-implementor",
    description: "Implement an assigned part of an accepted Forge plan.",
    default_access: AgentProfileAccess::Write,
};

impl BuiltinAgent for PlanImplementor {
    fn definition(&self) -> &'static BuiltinDefinition {
        &DEFINITION
    }

    fn prompt(&self, context: &AgentContext<'_>) -> Result<String> {
        let Some(TaskLifecycle::Active(WorkflowState::Implement(implementation))) =
            context.parent_task
        else {
            bail!("plan-implementor requires an active Implement task");
        };
        let execution = implementation.execution_record();
        crate::error::ensure!(
            execution.pending_revision_reason.is_none(),
            "plan-implementor requires an Implement task that can accept work"
        );

        let snapshot = context.plan_files.submitted_document_path(
            &execution.session_id,
            &execution.plan_id,
            execution.revision,
        );
        let mut prompt = format!(
            r#"Implement the workstream assigned by your parent.

Plan: {plan}
Accepted revision: {revision}
Submitted plan snapshot: {snapshot}
Workspace: {workspace}

Use the accepted plan's behavior, proposed declarations and configuration,
and planned tests relevant to your assignment. Inspect the current workspace
and implement the assigned changes there. Stay within the files your parent
assigned and preserve concurrent edits.

If implementation requires a change to the accepted plan, report the specific
difference to your parent. Summarize your changes, which planned cases you
covered, and what remains open. Your parent owns project checks, plan
amendments, and conformance."#,
            plan = execution.plan_id,
            revision = execution.revision,
            snapshot = snapshot.display(),
            workspace = context.workspace.display(),
        );
        if context.read_access == DirectoryScope::Workspace {
            // The snapshot can be outside the child's readable roots.
            let document = context.plan_files.read_submitted_document(
                &execution.session_id,
                &execution.plan_id,
                execution.revision,
            )?;
            prompt.push_str("\n\nAccepted plan snapshot contents\n");
            prompt.push_str(&document.execution_json()?);
        } else {
            snapshot.metadata().with_context(|| {
                format!("inspect submitted plan snapshot {}", snapshot.display())
            })?;
            prompt.push_str("\n\nRead the submitted plan snapshot before editing.");
        }
        Ok(prompt)
    }
}
