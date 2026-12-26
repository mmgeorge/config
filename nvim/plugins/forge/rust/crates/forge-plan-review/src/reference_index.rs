use super::PlanDocument;
use crate::error::Result;
use forge_plan::references::PlanReferenceIndex;
use std::collections::HashMap;

/// Reuse the index for the selected saved side of the review.
pub(super) fn cached<'index>(
    indexes: &'index mut HashMap<bool, PlanReferenceIndex>,
    document: &PlanDocument,
    workspace: &std::path::Path,
    baseline: bool,
) -> Result<&'index PlanReferenceIndex> {
    use std::collections::hash_map::Entry;

    Ok(match indexes.entry(baseline) {
        Entry::Occupied(entry) => entry.into_mut(),
        Entry::Vacant(entry) => entry.insert(PlanReferenceIndex::from_design(
            &document.design,
            workspace,
            baseline,
        )?),
    })
}
