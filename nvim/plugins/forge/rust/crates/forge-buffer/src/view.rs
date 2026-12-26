use std::collections::BTreeMap;

use crate::ContractError;
use crate::identity::ViewId;
use crate::width::WidthProfile;

#[derive(Clone, Debug)]
struct DocumentView {
    opened_order: u64,
    profile: WidthProfile,
}

#[derive(Clone, Default)]
pub struct DocumentViews {
    view: BTreeMap<ViewId, DocumentView>,
    width_view: Option<ViewId>,
    next_view_order: u64,
}

/// One validated membership or width change under the document's width-setting view.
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
            self.next_view_order
                .checked_add(1)
                .ok_or(ContractError("view order exhausted"))?;
        }
        Ok(DocumentViewChange {
            id,
            profile: Some(profile),
        })
    }

    /// Prepare a close without removing the current width-setting view.
    pub fn prepare_close(&self, id: &ViewId) -> DocumentViewChange {
        DocumentViewChange {
            id: id.clone(),
            profile: None,
        }
    }

    /// Borrow the width the document would use after this change.
    pub fn profile_after<'view>(
        &'view self,
        change: &'view DocumentViewChange,
    ) -> Option<&'view WidthProfile> {
        match &change.profile {
            Some(profile)
                if self
                    .width_view
                    .as_ref()
                    .is_none_or(|view| view == &change.id) =>
            {
                Some(profile)
            }
            None if self.width_view.as_ref() == Some(&change.id) => self
                .view
                .iter()
                .filter(|(id, _)| *id != &change.id)
                .min_by_key(|(_, entry)| entry.opened_order)
                .map(|(_, entry)| &entry.profile),
            Some(_) | None => self.profile(),
        }
    }

    /// Apply the change after updating the document layout.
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
        if self.view.contains_key(&id) {
            return self.resize(&id, profile);
        }
        profile.validate()?;
        let opened_order = self.next_view_order;
        self.next_view_order = opened_order
            .checked_add(1)
            .ok_or(ContractError("view order exhausted"))?;
        self.view.insert(
            id.clone(),
            DocumentView {
                opened_order,
                profile,
            },
        );
        if self.width_view.is_none() {
            self.width_view = Some(id);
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
        Ok(changed && self.width_view.as_ref() == Some(id))
    }

    pub fn close(&mut self, id: &ViewId) -> bool {
        self.view.remove(id);
        if self.width_view.as_ref() != Some(id) {
            return false;
        }
        self.width_view = self
            .view
            .iter()
            .min_by_key(|(_, view)| view.opened_order)
            .map(|(id, _)| id.clone());
        true
    }

    pub fn profile(&self) -> Option<&WidthProfile> {
        self.width_view
            .as_ref()
            .and_then(|id| self.view.get(id))
            .map(|view| &view.profile)
    }
}
