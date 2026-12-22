//! Select and persist Harness-specific fork metadata.
use super::session::SessionSettings;
use forge_harness_storage::fork::Preparation;
pub(super) use forge_harness_storage::fork::{Boundary, commit, newest_compaction, prepare};
use forge_harness_storage::fork_lineage::{ForkNotice, PreparedLineage};
use forge_harness_storage::session::row::SessionConfiguration;

#[derive(Clone)]
pub(crate) struct PreparedSessionFork(
    pub(in crate::storage) Preparation<crate::task::Task, SessionSettings>,
);

impl PreparedSessionFork {
    /// Remove execution permissions inherited from the source conversation.
    pub(super) fn new(mut preparation: Preparation<crate::task::Task, SessionSettings>) -> Self {
        let overrides = preparation
            .child
            .settings
            .overrides()
            .map(|layer| crate::settings::SessionOverrides::read(layer).for_fork());
        preparation.child.settings.inherit(overrides);
        Self(preparation)
    }

    /// Capture the boundary and display metadata before the child has a saved row.
    pub(crate) fn lineage(&self, notice: Option<ForkNotice>) -> Option<PreparedLineage> {
        if notice.is_none() && self.0.child.source_turn_id.is_none() {
            return None;
        }
        Some(PreparedLineage {
            parent_id: self.0.child.parent.history_source()?.to_owned(),
            source_turn_id: self.0.child.source_turn_id,
            created_at_ms: self.0.child.created_at_ms,
            notice,
        })
    }

    pub(crate) fn overrides(&self) -> Option<crate::settings::PortableSettings> {
        self.0.child.settings.overrides()
    }

    pub(crate) fn apply(&mut self, session: &crate::session::HarnessSession) {
        let overrides = self.overrides();
        let mut settings = SessionSettings::from(session);
        settings.inherit(overrides);
        self.0.child.settings = settings;
    }

    pub(crate) fn rendered_boundary(&self) -> Option<(i64, bool)> {
        self.0
            .rendered_boundary
            .map(|exchange| (exchange, self.0.keep_inherited_prefix))
    }

    pub(crate) fn native(&self) -> Option<&forge_harness_storage::fork::NativeBoundary> {
        self.0.native.as_ref()
    }
}
