//! Track the permissions, aside and task the provider thread accepted.
//!
//! A retry must include unaccepted changes. Compaction, rewind and input removal
//! clear the record so the next prompt sends every section again.

use forge_provider_api::forge::{Aside, Handoff, Permissions, PromptSections, Task};

/// Sections the native thread has accepted.
#[derive(Debug)]
pub(super) struct AcceptedContext {
    /// Random identity that lets the record ignore context another record selected.
    record: String,
    /// Permissions the thread last accepted.
    permissions: Option<Permissions>,
    /// Aside origin the thread last accepted.
    aside: Option<Aside>,
    /// Task the thread last accepted.
    task: Option<Task>,
}

/// Current standing sections for one turn, before omitting accepted sections.
#[derive(Default)]
pub(super) struct StandingSections<'request> {
    pub(super) permissions: Option<Permissions>,
    /// Present only in an aside session.
    pub(super) aside: Option<Aside>,
    pub(super) task: Option<&'request Task>,
    /// Handoff from the original session until a saved turn confirms the fork received it.
    pub(super) handoff: Option<&'request Handoff>,
}

impl AcceptedContext {
    /// Start an empty record with a fresh identity.
    pub(super) fn new() -> Self {
        let mut record = uuid::Uuid::new_v4().simple().to_string();
        record.truncate(12);
        Self {
            record,
            permissions: None,
            aside: None,
            task: None,
        }
    }

    /// Select the sections whose value the conversation has not accepted yet.
    pub(super) fn pending(&self, mut sections: StandingSections<'_>) -> PromptSections {
        sections.permissions = sections
            .permissions
            .filter(|permissions| self.permissions.as_ref() != Some(permissions));
        sections.aside = sections
            .aside
            .filter(|aside| self.aside.as_ref() != Some(aside));
        sections.task = sections
            .task
            .filter(|task| self.task.as_ref() != Some(*task));
        self.all(sections)
    }

    /// Select every section when the provider can discard history without reporting it.
    pub(super) fn all(&self, sections: StandingSections<'_>) -> PromptSections {
        PromptSections {
            record: self.record.clone(),
            permissions: sections.permissions,
            aside: sections.aside,
            task: sections.task.cloned(),
            handoff: sections.handoff.cloned(),
        }
    }

    /// Record the sections of a submission the provider accepted.
    ///
    /// Context another record selected, such as one that existed before a rebind, is ignored.
    pub(super) fn record_accepted(&mut self, context: &PromptSections) {
        if context.record != self.record {
            return;
        }
        if let Some(permissions) = &context.permissions {
            self.permissions = Some(permissions.clone());
        }
        if let Some(aside) = &context.aside {
            self.aside = Some(aside.clone());
        }
        if let Some(task) = &context.task {
            self.task = Some(task.clone());
        }
    }

    /// Replace the record after a history change so acceptance from before it stays stale.
    pub(super) fn clear(&mut self) {
        *self = Self::new();
    }
}
