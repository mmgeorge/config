//! Combine the provider request with the tools and history available to this prompt.

use std::sync::Arc;

use forge_provider_api::forge::{Permissions, ReadAccess, Task, WriteAccess};

use super::ProviderRequest;
use super::accepted_context::StandingSections;

/// Keep tool permissions and the fork handoff with the prompt through retries.
#[derive(Clone, Debug)]
pub(crate) struct ProviderPrompt {
    pub(crate) request: ProviderRequest,
    pub(crate) tools: crate::session::tools::ToolContext,
    pub(crate) handoff: Option<Arc<forge_provider_api::forge::Handoff>>,
}

impl ProviderPrompt {
    #[cfg(test)]
    pub(crate) fn new(
        request: ProviderRequest,
        approvals: Arc<super::approval::Approvals>,
    ) -> Self {
        let tools = crate::session::tools::ToolContext {
            session_permissions: Some(approvals),
            ..crate::session::tools::ToolContext::inactive(request.mode)
        };
        Self {
            request,
            tools,
            handoff: None,
        }
    }

    /// Extend provider access only while the session allows plan amendments.
    pub(super) fn access(&self) -> crate::session::AccessPolicy {
        let mut access = self.request.access.clone();
        if let Some(scope) = self.tools.amendment() {
            scope.include_amendment(&mut access);
        }
        access
    }

    /// Build the current standing sections for this turn.
    ///
    /// Summarize the same catalog the invocation accepts, including on providers that
    /// register a stable superset of tools when the thread opens.
    pub(super) fn standing_sections(
        &self,
        tools: &[forge_tools::ToolDefinition],
        access: &crate::session::AccessPolicy,
    ) -> StandingSections<'_> {
        StandingSections {
            permissions: Some(self.permissions(tools, access)),
            aside: self.tools.aside.as_ref().map(|scope| scope.section()),
            task: Some(self.tools.prompt_task.as_deref().unwrap_or(&Task::None)),
            handoff: self.handoff.as_deref(),
        }
    }

    /// Describe the approval mode, filesystem access, and toggleable toolsets Harness enforces
    /// for this turn.
    ///
    /// An invocation-only write root such as the planning directory replaces the workspace.
    fn permissions(
        &self,
        tools: &[forge_tools::ToolDefinition],
        access: &crate::session::AccessPolicy,
    ) -> Permissions {
        use forge_provider_api::access::{DirectoryScope, WriteScope};
        let read = match access.read_access {
            DirectoryScope::Full => ReadAccess::Full,
            DirectoryScope::Workspace => {
                let mut directories = access.readable_directory.clone();
                if let Some(roots) = &access.effective_read_roots {
                    for root in roots.iter() {
                        if !directories.contains(root) {
                            directories.push(root.clone());
                        }
                    }
                }
                ReadAccess::Workspace { directories }
            }
        };
        let write = match (access.write_access, access.effective_write_roots.as_deref()) {
            (WriteScope::Off, _) => WriteAccess::Off,
            (_, Some(roots)) => WriteAccess::PlanningDirectory {
                directories: roots.clone(),
            },
            (WriteScope::Full, None) => WriteAccess::Full,
            (WriteScope::Workspace, None) => WriteAccess::Workspace {
                directories: access.writable_directory.clone(),
            },
        };
        Permissions {
            approval: self.request.approval_mode,
            read,
            write,
            toolsets: forge_tools::toolsets::list(tools),
        }
    }
}
