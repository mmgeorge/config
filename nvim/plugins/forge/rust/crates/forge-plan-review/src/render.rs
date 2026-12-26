use super::PlanNavigationAnchor;
use serde::{Deserialize, Serialize};

/// Owns exact source-navigation anchors for one rendered plan revision.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanNavigationIndex {
    pub(crate) plan_id: String,
    pub(crate) plan_version: u64,
    pub(crate) anchor: Vec<PlanNavigationAnchor>,
    /// Inspection modes with visible changes, keyed by the proposed review path.
    #[serde(default, skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    pub(crate) file_visibility: std::collections::BTreeMap<String, FileVisibility>,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum FileVisibility {
    Empty,
    Modes([bool; 8]),
}

impl FileVisibility {
    pub(super) fn visible(self, filter: forge_syntax::syntax::DeclarationFilter) -> bool {
        match self {
            Self::Empty => false,
            Self::Modes(modes) => modes[filter.index()],
        }
    }
}

impl PlanNavigationIndex {
    /// Resolve the semantic anchor attached to one reviewer-visible line.
    pub(crate) fn resolve_line(&self, line: u32) -> Option<&PlanNavigationAnchor> {
        self.anchor.iter().rev().find(|anchor| anchor.line == line)
    }
}

/// Deterministic markdown rendering of one canonical plan.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RenderedPlan {
    pub markdown: String,
    pub navigation: PlanNavigationIndex,
}
