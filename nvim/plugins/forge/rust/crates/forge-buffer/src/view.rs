use std::collections::BTreeMap;

use serde::{Deserialize, Serialize};

use crate::ContractError;
use crate::block::BlockAnchor;
use crate::identity::{InputSequence, ViewId};
use crate::width::WidthProfile;

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct VisibleDemand {
    pub view: ViewId,
    pub sequence: InputSequence,
    pub start: BlockAnchor,
    pub end: BlockAnchor,
    pub lookahead_rows: usize,
}

#[derive(Clone, Debug)]
struct DocumentView {
    admission: u64,
    profile: WidthProfile,
    demand: Option<VisibleDemand>,
}

#[derive(Clone, Default)]
pub struct DocumentViews {
    view: BTreeMap<ViewId, DocumentView>,
    owner: Option<ViewId>,
    next_admission: u64,
}

/// One validated membership or width change under the document's layout owner.
pub struct DocumentViewChange {
    id: ViewId,
    profile: Option<WidthProfile>,
}

impl DocumentViews {
    /// Prepare an open or resize while leaving view membership and demands untouched.
    pub fn prepare_open(
        &self,
        id: ViewId,
        profile: WidthProfile,
    ) -> Result<DocumentViewChange, ContractError> {
        id.validate()?;
        profile.validate()?;
        if !self.view.contains_key(&id) {
            self.next_admission
                .checked_add(1)
                .ok_or(ContractError("view admission identity exhausted"))?;
        }
        Ok(DocumentViewChange {
            id,
            profile: Some(profile),
        })
    }

    /// Prepare a close without removing the current width owner.
    pub fn prepare_close(&self, id: &ViewId) -> DocumentViewChange {
        DocumentViewChange {
            id: id.clone(),
            profile: None,
        }
    }

    /// Borrow the width that would own the layout after this change.
    pub fn profile_after<'view>(
        &'view self,
        change: &'view DocumentViewChange,
    ) -> Option<&'view WidthProfile> {
        match &change.profile {
            Some(profile) if self.owner.as_ref().is_none_or(|owner| owner == &change.id) => {
                Some(profile)
            }
            None if self.owner.as_ref() == Some(&change.id) => self
                .view
                .iter()
                .filter(|(id, _)| *id != &change.id)
                .min_by_key(|(_, entry)| entry.admission)
                .map(|(_, entry)| &entry.profile),
            Some(_) | None => self.profile(),
        }
    }

    /// Check whether the change affects width ownership or the width owner's profile.
    pub fn changes_profile(&self, change: &DocumentViewChange) -> bool {
        match &change.profile {
            Some(profile) if self.owner.as_ref().is_none_or(|owner| owner == &change.id) => {
                self.profile() != Some(profile)
            }
            Some(_) => false,
            None => self.owner.as_ref() == Some(&change.id),
        }
    }

    /// Apply the change after layout preparation while still holding layout ownership.
    pub fn apply(&mut self, change: DocumentViewChange) -> Result<(), ContractError> {
        if let Some(profile) = change.profile {
            self.open(change.id, profile)?;
        } else {
            self.close(&change.id);
        }
        Ok(())
    }

    pub fn open(&mut self, id: ViewId, profile: WidthProfile) -> Result<bool, ContractError> {
        id.validate()?;
        profile.validate()?;
        if self.view.contains_key(&id) {
            return self.resize(&id, profile);
        }
        let admission = self.next_admission;
        self.next_admission = admission
            .checked_add(1)
            .ok_or(ContractError("view admission identity exhausted"))?;
        self.view.insert(
            id.clone(),
            DocumentView {
                admission,
                profile,
                demand: None,
            },
        );
        if self.owner.is_none() {
            self.owner = Some(id);
            return Ok(true);
        }
        Ok(false)
    }

    pub fn resize(&mut self, id: &ViewId, profile: WidthProfile) -> Result<bool, ContractError> {
        profile.validate()?;
        let view = self
            .view
            .get_mut(id)
            .ok_or(ContractError("unknown document view"))?;
        let changed = view.profile != profile;
        view.profile = profile;
        Ok(changed && self.owner.as_ref() == Some(id))
    }

    pub fn close(&mut self, id: &ViewId) -> bool {
        self.view.remove(id);
        if self.owner.as_ref() != Some(id) {
            return false;
        }
        self.owner = self
            .view
            .iter()
            .min_by_key(|(_, view)| view.admission)
            .map(|(id, _)| id.clone());
        true
    }

    pub fn profile(&self) -> Option<&WidthProfile> {
        self.owner
            .as_ref()
            .and_then(|id| self.view.get(id))
            .map(|view| &view.profile)
    }

    pub fn demand(&mut self, demand: VisibleDemand) -> Result<bool, ContractError> {
        demand.sequence.validate()?;
        demand.start.block.validate()?;
        demand.end.block.validate()?;
        if demand.lookahead_rows > 4096 {
            return Err(ContractError(
                "visible lookahead exceeds one bounded viewport",
            ));
        }
        let view = self
            .view
            .get_mut(&demand.view)
            .ok_or(ContractError("unknown demand view"))?;
        if view
            .demand
            .as_ref()
            .is_some_and(|previous| previous.sequence >= demand.sequence)
        {
            return Ok(false);
        }
        view.demand = Some(demand);
        Ok(true)
    }

    pub fn visible(&self) -> impl Iterator<Item = &VisibleDemand> {
        self.view.values().filter_map(|view| view.demand.as_ref())
    }
}
