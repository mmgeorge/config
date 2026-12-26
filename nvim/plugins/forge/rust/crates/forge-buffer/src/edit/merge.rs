use super::*;

pub struct PreparedFieldMerge<'store> {
    store: &'store mut EditStore,
    fields: BTreeMap<RegionId, (EditableField, MergeOutcome)>,
}
impl PreparedFieldMerge<'_> {
    pub fn snapshot(&self, region: &RegionId) -> Result<FieldSnapshot<'_>, EditError> {
        let (field, _) = self.fields.get(region).ok_or(EditError::UnknownRegion)?;
        Ok(FieldSnapshot {
            text: &field.current.value,
            baseline: &field.baseline.value,
            revision: field.revision,
            sequence: field.sequence,
            dirty: field.current.value != field.baseline.value,
            pending_saves: 0,
            uncertain: false,
            remote: field.remote.as_ref().map(|text| text.value.as_ref()),
        })
    }
    pub(crate) fn outcome(&self, region: &RegionId) -> Result<&MergeOutcome, EditError> {
        let (_, outcome) = self.fields.get(region).ok_or(EditError::UnknownRegion)?;
        Ok(outcome)
    }
    pub fn commit(self) {
        for (region, (field, _)) in self.fields {
            *self
                .store
                .field
                .get_mut(&region)
                .expect("prepared merge region") = field;
        }
    }
}
impl EditStore {
    pub fn prepare_merge(
        &mut self,
        remote_fields: Vec<(RegionId, String)>,
    ) -> Result<PreparedFieldMerge<'_>, EditError> {
        if remote_fields.is_empty() {
            return Err(EditError::Capacity("merge field admission is full"));
        }
        let mut fields = BTreeMap::new();
        for (region, remote_text) in remote_fields {
            self.validate_text(&remote_text)?;
            if fields.contains_key(&region) {
                return Err(EditError::Invalid("duplicate merge region"));
            }
            let current = self.field.get(&region).ok_or(EditError::UnknownRegion)?;
            if self
                .pending
                .values()
                .any(|pending| pending.record.region == region)
            {
                return Err(EditError::AlreadySaving);
            }
            let mut field = current.clone();
            let result = if current.baseline.value.as_ref() == remote_text {
                field.remote = None;
                MergeOutcome::Unchanged
            } else if current.current.value.as_ref() == remote_text {
                field.baseline = Arc::clone(&field.current);
                field.remote = None;
                MergeOutcome::Converged
            } else {
                let clean =
                    current.current.value == current.baseline.value && current.remote.is_none();
                let text = self.retain_text(current, remote_text)?;
                if clean {
                    field.revision = current.revision.next()?;
                    field.current = Arc::clone(&text);
                    field.baseline = text;
                    MergeOutcome::Updated {
                        revision: field.revision,
                    }
                } else {
                    field.remote = Some(text);
                    MergeOutcome::Conflict
                }
            };
            fields.insert(region, (field, result));
        }
        Ok(PreparedFieldMerge {
            store: self,
            fields,
        })
    }
}
