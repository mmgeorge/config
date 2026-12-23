//! Compare reported transitions with the selected restore boundaries. Only the
//! checkpoint preview decides which files the restore can write.
use super::{CheckpointRecord, CompletedExchangeSummary, RestorePreview};
use forge_checkpoint::ObjectStore;
use forge_exchange::change::replay::{EditRecord, identity};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Default)]
struct EditRange {
    current: BTreeMap<String, Option<String>>,
    differences: BTreeSet<String>,
    incomplete: bool,
    discrepancy: bool,
}

pub(super) fn warn(
    preview: &mut RestorePreview,
    objects: &ObjectStore,
    target: &CheckpointRecord,
    expected: &CheckpointRecord,
    summaries: Vec<Option<CompletedExchangeSummary>>,
) {
    let mut range = EditRange::default();
    for summary in summaries {
        if let Some(summary) = summary {
            range.discrepancy |= summary.edit_comparison.as_deref() == Some("differs");
            if range.advance(objects, target, summary).is_some() {
                continue;
            }
        }
        // An unknown exchange could explain any subsequent gap. Resume checking
        // once the next reported endpoint gives us a known version of a path.
        range.current.clear();
        range.incomplete = true;
    }
    range.compare(objects, target, expected);
    range.append_warnings(preview);
}

impl EditRange {
    fn advance(
        &mut self,
        objects: &ObjectStore,
        target: &CheckpointRecord,
        summary: CompletedExchangeSummary,
    ) -> Option<()> {
        if !matches!(
            summary.edit_comparison.as_deref(),
            Some("matches" | "differs")
        ) {
            return None;
        }
        let baseline = summary.file_checkpoint_before_id?;
        let count = summary.edit_file_count?;
        let additions = summary.edit_added_line_count?;
        let deletions = summary.edit_deleted_line_count?;
        if count == 0 {
            return (summary.edit_object_id.is_none() && additions == 0 && deletions == 0)
                .then_some(());
        }
        let bytes = objects.get(&summary.edit_object_id?).ok()?;
        let record: EditRecord = serde_json::from_slice(&bytes).ok()?;
        if record.exchange_id != summary.exchange_id.to_string()
            || record.baseline_id != baseline
            || !record.unresolved.is_empty()
            || u64::try_from(record.endpoints.len()).ok()? != count
            || record.patch.is_empty()
        {
            return None;
        }
        for (path, (original, updated)) in record.endpoints {
            let previous = match self.current.insert(path.clone(), updated) {
                Some(previous) => previous,
                None if self.incomplete => continue,
                None => identity(target, objects, &path).ok()?,
            };
            if original != previous {
                self.differences.insert(path);
            }
        }
        Some(())
    }

    fn compare(
        &mut self,
        objects: &ObjectStore,
        target: &CheckpointRecord,
        expected: &CheckpointRecord,
    ) {
        if !self.incomplete {
            match target.captured_changes(expected) {
                Ok(paths) => self.differences.extend(
                    paths
                        .into_iter()
                        .filter(|path| !self.current.contains_key(path)),
                ),
                Err(_) => self.incomplete = true,
            }
        }
        for (path, reported) in &self.current {
            match identity(expected, objects, path) {
                Ok(actual) if &actual != reported => {
                    self.differences.insert(path.clone());
                }
                Err(_) => self.incomplete = true,
                _ => {}
            }
        }
    }

    fn append_warnings(self, preview: &mut RestorePreview) {
        let restored = preview
            .path
            .iter()
            .map(|file| &file.path)
            .collect::<BTreeSet<_>>();
        if self.discrepancy && self.differences.is_empty() {
            preview
                .warning
                .push("A checkpoint in this range differed from reported edits.".into());
        }
        for path in self.differences {
            preview.warning.push(if restored.contains(&path) {
                format!("Changes outside reported edits will be overwritten in {path}.")
            } else {
                format!("Reported edits differ from the checkpoint history for {path}.")
            });
        }
        if self.incomplete {
            preview
                .warning
                .push("Could not verify all reported edits for this range.".into());
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn missing_or_invalid_edit_records_do_not_verify_a_range() -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let objects = crate::history::objects::open(root.path())?;
        let checkpoint = forge_checkpoint::capture_directory(
            workspace.path(),
            root.path(),
            &objects,
            "session".into(),
            0,
        )?;
        let mut summary =
            CompletedExchangeSummary::new(1, forge_exchange::ExchangeOutcome::Complete);
        summary.file_checkpoint_before_id = Some(checkpoint.id.clone());
        summary.edit_comparison = Some("matches".into());
        summary.edit_file_count = Some(1);
        summary.edit_added_line_count = Some(1);
        summary.edit_deleted_line_count = Some(0);
        for object_id in [
            None,
            Some(forge_checkpoint::digest(b"missing")),
            Some(objects.put(b"invalid")?),
        ] {
            summary.edit_object_id = object_id;
            assert!(
                EditRange::default()
                    .advance(&objects, &checkpoint, summary.clone())
                    .is_none()
            );
        }
        Ok(())
    }
}
