//! Replay successful structured edits without consulting the live worktree.

use super::authoring_suffix;
use forge_checkpoint::{CheckpointRecord, ObjectStore, error::Result};
use forge_diff::patch::{PatchHunk, PatchStats, UnifiedPatch};
use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

const EMPTY_STATS: PatchStats = PatchStats {
    file_count: 0,
    additions: 0,
    deletions: 0,
};

/// None denotes an absent path, distinct from the digest of an empty file.
type Endpoint = (Option<String>, Option<String>);

type FileVersion = (u32, Arc<String>);

/// Relationship between the edits and the full checkpoint comparison.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum EditComparison {
    #[default]
    Pending,
    Matches,
    Differs,
    Incomplete,
}

enum Applied {
    Written(FileVersion),
    Deleted,
}

/// Net patch, line counts and checkpoint comparison for one exchange.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Edits {
    pub stats: PatchStats,
    pub patch: Arc<String>,
    pub comparison: EditComparison,
    pub object_id: Option<String>,
}

/// The retained net patch and ordered before/after identities for range verification.
#[derive(Debug, Clone, Deserialize, Serialize, Eq, PartialEq)]
pub struct EditRecord {
    pub exchange_id: String,
    pub baseline_id: String,
    pub patch: String,
    pub endpoints: BTreeMap<String, Endpoint>,
    pub unresolved: BTreeSet<String>,
}

/// One root exchange's working files. The broker orders and deduplicates operations.
#[derive(Clone, Debug)]
pub struct EditLedger {
    baseline_id: Option<String>,
    files: BTreeMap<String, EditFile>,
    unresolved: BTreeSet<String>,
    last_write: BTreeMap<String, usize>,
    view: Arc<Edits>,
}

impl Default for EditLedger {
    fn default() -> Self {
        Self {
            baseline_id: None,
            files: BTreeMap::new(),
            unresolved: BTreeSet::new(),
            last_write: BTreeMap::new(),
            view: Arc::new(Edits {
                stats: EMPTY_STATS,
                patch: Arc::default(),
                comparison: EditComparison::Pending,
                object_id: None,
            }),
        }
    }
}

impl EditLedger {
    /// Apply each operation atomically, preserving the provider's order within the call.
    pub fn record(
        &mut self,
        objects: &ObjectStore,
        before: Option<&CheckpointRecord>,
        changes: &ProviderChangeSet,
    ) {
        self.record_ordered(objects, before, changes, 0, 0);
    }

    /// A call cannot establish a preimage for a path another call wrote while it ran.
    pub fn record_ordered(
        &mut self,
        objects: &ObjectStore,
        before: Option<&CheckpointRecord>,
        changes: &ProviderChangeSet,
        started: usize,
        revision: usize,
    ) {
        if changes.is_empty() {
            self.mark_incomplete();
            return;
        }
        for change in changes.files() {
            if authoring_suffix(&change.path.replace('\\', "/")).is_some()
                && change
                    .move_path
                    .as_deref()
                    .is_none_or(|path| authoring_suffix(&path.replace('\\', "/")).is_some())
            {
                continue;
            }
            let Some(before) = before else {
                self.mark_incomplete();
                return;
            };
            let baseline = self.baseline_id.get_or_insert_with(|| before.id.clone());
            if baseline != &before.id {
                self.mark_incomplete();
                return;
            }
            let source = relative_path(before, &change.path);
            let destination = change
                .move_path
                .as_deref()
                .and_then(|path| relative_path(before, path));
            let mut overlaps = false;
            for path in source.iter().chain(&destination) {
                if let Some(last) = self.last_write.insert(path.clone(), revision) {
                    overlaps |= last > started && last != revision;
                }
            }
            if !overlaps
                && let Some(path) = source.as_deref()
                && self
                    .apply(objects, before, change, path, destination.as_deref())
                    .is_some()
            {
                continue;
            }
            self.mark_incomplete();
            for path in source.into_iter().chain(destination) {
                self.remove(&path);
                self.unresolved.insert(path);
            }
        }
        self.refresh();
    }

    /// Flag missing operation evidence without losing independent verified contributions.
    pub fn mark_incomplete(&mut self) {
        Arc::make_mut(&mut self.view).comparison = EditComparison::Incomplete;
    }

    /// Share the current result across views until another operation commits.
    pub fn view(&self) -> Arc<Edits> {
        self.view.clone()
    }

    /// Compare endpoint identities, then retain one immutable patch for deferred expansion.
    pub fn seal(
        &self,
        objects: &ObjectStore,
        before: &CheckpointRecord,
        after: &CheckpointRecord,
        exchange_id: &str,
    ) -> Arc<Edits> {
        let mut result = (*self.view).clone();
        let endpoints = self
            .files
            .iter()
            .filter(|(_, file)| !file.patch.is_empty())
            .map(|(path, file)| (path.clone(), file.endpoints()))
            .collect::<BTreeMap<_, _>>();
        result.comparison = if result.comparison == EditComparison::Incomplete
            || self.baseline_id.as_ref().is_some_and(|id| id != &before.id)
            || before.session_id != after.session_id
            || before.workspace != after.workspace
        {
            EditComparison::Incomplete
        } else {
            compare(before, after, objects, &endpoints).unwrap_or(EditComparison::Incomplete)
        };
        if !endpoints.is_empty() || result.comparison == EditComparison::Incomplete {
            let record = EditRecord {
                exchange_id: exchange_id.to_owned(),
                baseline_id: before.id.clone(),
                patch: (*result.patch).clone(),
                endpoints,
                unresolved: self.unresolved.clone(),
            };
            result.object_id = serde_json::to_vec(&record)
                .ok()
                .and_then(|bytes| objects.put(&bytes).ok());
            if result.object_id.is_none() {
                result.comparison = EditComparison::Incomplete;
            }
        }
        Arc::new(result)
    }

    fn apply(
        &mut self,
        objects: &ObjectStore,
        before: &CheckpointRecord,
        change: &ProviderFileChange,
        path: &str,
        destination: Option<&str>,
    ) -> Option<()> {
        let moving = change.kind == ProviderChangeKind::Move;
        if moving != change.move_path.is_some() || moving != destination.is_some() {
            return None;
        }
        let mut file = self.load(objects, before, path)?;
        let current = file.current.as_ref();
        if current.is_none() != (change.kind == ProviderChangeKind::Add) {
            return None;
        }
        let updated = match transform(before, change, path, destination, current)? {
            Applied::Written(version) => Some(version),
            Applied::Deleted => None,
        };
        if let Some(destination) = destination {
            if path == destination || (cfg!(windows) && path.eq_ignore_ascii_case(destination)) {
                return None;
            }
            let mut target = self.load(objects, before, destination)?;
            if target.current.is_some() {
                return None;
            }
            target.replace(destination, updated)?;
            file.replace(path, None)?;
            self.install(destination, target);
        } else {
            file.replace(path, updated)?;
        }
        self.install(path, file);
        Some(())
    }

    fn load(
        &self,
        objects: &ObjectStore,
        before: &CheckpointRecord,
        path: &str,
    ) -> Option<EditFile> {
        if self.unresolved.contains(path) {
            return None;
        }
        if let Some(file) = self.files.get(path) {
            return Some(file.clone());
        }
        let original = match before.captured_file(objects, path).ok()? {
            Some((mode @ (0o100644 | 0o100755), bytes)) if !bytes.contains(&0) => {
                Some((mode, Arc::new(String::from_utf8(bytes).ok()?)))
            }
            Some(_) => return None,
            None => None,
        };
        Some(EditFile {
            current: original.clone(),
            original,
            patch: Arc::default(),
            stats: EMPTY_STATS,
        })
    }

    fn remove(&mut self, path: &str) {
        if let Some(file) = self.files.remove(path) {
            let stats = &mut Arc::make_mut(&mut self.view).stats;
            stats.file_count -= file.stats.file_count;
            stats.additions -= file.stats.additions;
            stats.deletions -= file.stats.deletions;
        }
    }

    fn install(&mut self, path: &str, file: EditFile) {
        self.remove(path);
        let stats = &mut Arc::make_mut(&mut self.view).stats;
        stats.file_count += file.stats.file_count;
        stats.additions += file.stats.additions;
        stats.deletions += file.stats.deletions;
        self.files.insert(path.to_owned(), file);
    }

    fn refresh(&mut self) {
        let view = Arc::make_mut(&mut self.view);
        view.patch = Arc::new(
            self.files
                .values()
                .map(|file| file.patch.as_str())
                .collect(),
        );
    }
}

#[derive(Clone, Debug)]
struct EditFile {
    original: Option<FileVersion>,
    current: Option<FileVersion>,
    patch: Arc<String>,
    stats: PatchStats,
}

impl EditFile {
    fn replace(&mut self, path: &str, current: Option<FileVersion>) -> Option<()> {
        let patch =
            forge_checkpoint::text_patch(path, self.original.clone(), current.clone()).ok()?;
        let stats = UnifiedPatch::parse(&patch).ok()?.display().ok()?.stats();
        self.current = current;
        self.patch = Arc::new(patch);
        self.stats = stats;
        Some(())
    }

    fn endpoints(&self) -> Endpoint {
        let encode = |(mode, text): &FileVersion| file_identity(*mode, text.as_bytes());
        (
            self.original.as_ref().map(encode),
            self.current.as_ref().map(encode),
        )
    }
}

/// Resolve a retained path for undo using the same identity as a reconstructed file.
pub fn identity(
    checkpoint: &CheckpointRecord,
    objects: &ObjectStore,
    path: &str,
) -> Result<Option<String>> {
    Ok(checkpoint
        .captured_file(objects, path)?
        .map(|(mode, bytes)| file_identity(mode, &bytes)))
}

fn file_identity(mode: u32, bytes: &[u8]) -> String {
    format!("{mode:o}:{}", forge_checkpoint::digest(bytes))
}

fn compare(
    before: &CheckpointRecord,
    after: &CheckpointRecord,
    objects: &ObjectStore,
    endpoints: &BTreeMap<String, Endpoint>,
) -> Result<EditComparison> {
    if endpoints.keys().any(|path| after.excluded.contains(path)) {
        return Ok(EditComparison::Incomplete);
    }
    let paths = before.captured_changes(after)?;
    if !paths.iter().eq(endpoints.keys()) {
        return Ok(EditComparison::Differs);
    }
    for (path, (_, expected)) in endpoints {
        if &identity(after, objects, path)? != expected {
            return Ok(EditComparison::Differs);
        }
    }
    Ok(EditComparison::Matches)
}

fn relative_path(before: &CheckpointRecord, raw: &str) -> Option<String> {
    let normalized = raw.replace('\\', "/");
    let root = before.workspace.replace('\\', "/");
    let path = normalized
        .strip_prefix(root.trim_end_matches('/'))
        .and_then(|rest| rest.strip_prefix('/'))
        .unwrap_or(&normalized);
    let path = path.strip_prefix("./").unwrap_or(path);
    if authoring_suffix(&normalized).is_some()
        || path.contains([':', '\0', '\n', '\r'])
        || path
            .split('/')
            .any(|part| matches!(part, "" | "." | "..") || part.eq_ignore_ascii_case(".git"))
    {
        return None;
    }
    Some(path.to_owned())
}

fn transform(
    before: &CheckpointRecord,
    change: &ProviderFileChange,
    path: &str,
    destination: Option<&str>,
    current: Option<&FileVersion>,
) -> Option<Applied> {
    let input = current.map_or("", |(_, text)| text.as_str());
    let mode = current.map_or(0o100644, |(mode, _)| *mode);
    let diff = change.diff.as_str();
    if diff.is_empty() {
        return match change.kind {
            ProviderChangeKind::Move => current.cloned().map(Applied::Written),
            ProviderChangeKind::Delete if input.is_empty() => Some(Applied::Deleted),
            _ => None,
        };
    }
    let framed;
    let source = if diff.starts_with("@@ ") {
        framed = format!("--- a/file\n+++ b/file\n{diff}");
        framed.as_str()
    } else if diff.starts_with("diff --git ") || diff.starts_with("--- ") {
        diff
    } else {
        // Some adapters supply complete contents instead of hunks for additions and deletions.
        return match change.kind {
            ProviderChangeKind::Add => Some(Applied::Written((mode, Arc::new(diff.to_owned())))),
            ProviderChangeKind::Delete if diff == input => Some(Applied::Deleted),
            _ => None,
        };
    };
    let mut parsed = UnifiedPatch::parse(source).ok()?;
    let [file] = parsed.file.as_mut_slice() else {
        return None;
    };
    if file.binary {
        return None;
    }
    if !diff.starts_with("@@ ") {
        let matches_path = |reported: Option<&str>, expected: &str, absent: bool| {
            reported.map_or(absent, |reported| {
                relative_path(before, reported).as_deref() == Some(expected)
            })
        };
        if !matches_path(
            file.old_path.as_deref(),
            path,
            change.kind == ProviderChangeKind::Add,
        ) || !matches_path(
            file.new_path.as_deref(),
            destination.unwrap_or(path),
            change.kind == ProviderChangeKind::Delete,
        ) {
            return None;
        }
    }
    // A whole-file creation may number the empty source side from one. The absent
    // side has exactly one possible offset, unlike an insertion into existing text.
    if let [hunk] = file.hunk.as_mut_slice() {
        if change.kind == ProviderChangeKind::Add && hunk.old_lines == (1..1) {
            hunk.old_lines = 0..0;
        }
        if change.kind == ProviderChangeKind::Delete && hunk.new_lines == (1..1) {
            hunk.new_lines = 0..0;
        }
    }
    let mut new_mode = mode;
    let mut metadata = false;
    for line in source.lines().take_while(|line| !line.starts_with("@@ ")) {
        if let Some(value) = line.strip_prefix("old mode ") {
            if current.is_none() || u32::from_str_radix(value, 8).ok()? != mode {
                return None;
            }
        } else if let Some(value) = line
            .strip_prefix("new mode ")
            .or_else(|| line.strip_prefix("new file mode "))
        {
            if line.starts_with("new file mode ") != current.is_none()
                || change.kind == ProviderChangeKind::Delete
            {
                return None;
            }
            new_mode = u32::from_str_radix(value, 8).ok()?;
            if !matches!(new_mode, 0o100644 | 0o100755) {
                return None;
            }
            metadata = true;
        } else if let Some(value) = line.strip_prefix("deleted file mode ") {
            if change.kind != ProviderChangeKind::Delete
                || u32::from_str_radix(value, 8).ok()? != mode
            {
                return None;
            }
            metadata = true;
        }
    }
    if file.hunk.is_empty() && !metadata && change.kind != ProviderChangeKind::Move {
        return None;
    }
    let output = apply_hunks(input, &file.hunk)?;
    if change.kind == ProviderChangeKind::Delete {
        return output.is_empty().then_some(Applied::Deleted);
    }
    Some(Applied::Written((new_mode, Arc::new(output))))
}

/// Copy untouched spans exactly. Both hunk coordinates and every consumed row must agree.
fn apply_hunks(input: &str, hunks: &[PatchHunk<'_>]) -> Option<String> {
    let mut lines = input.split_inclusive('\n');
    let mut output = String::new();
    let mut old = 0;
    let mut new = 0;
    for hunk in hunks {
        let gap = hunk.old_lines.start.checked_sub(old)?;
        if hunk.new_lines.start.checked_sub(new)? != gap {
            return None;
        }
        for _ in 0..gap {
            append_line(&mut output, lines.next()?)?;
        }
        for row in &hunk.row {
            if row.old_line().is_some() {
                let line = lines.next()?;
                let expected = if row.no_newline {
                    line
                } else {
                    line.strip_suffix('\n')?
                };
                if expected != row.text {
                    return None;
                }
            }
            if row.new_line().is_some() {
                append_line(&mut output, row.text)?;
                if !row.no_newline {
                    output.push('\n');
                }
            }
        }
        old = hunk.old_lines.end;
        new = hunk.new_lines.end;
    }
    for line in lines {
        append_line(&mut output, line)?;
    }
    Some(output)
}

fn append_line(output: &mut String, line: &str) -> Option<()> {
    if !output.is_empty() && !output.ends_with('\n') {
        return None;
    }
    output.push_str(line);
    Some(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_checkpoint::{CheckpointFile, ObjectLease};
    use forge_provider_api::ProviderChangeKind::{Add, Delete, Move, Update};
    use std::path::{Path, PathBuf};

    struct TestLease(PathBuf);

    impl ObjectLease for TestLease {
        fn directory(&self) -> &Path {
            &self.0
        }
    }

    impl Drop for TestLease {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    fn fixture() -> Result<(ObjectStore, CheckpointRecord)> {
        let root = std::env::temp_dir().join(uuid::Uuid::new_v4().to_string());
        std::fs::create_dir(&root)?;
        let objects = ObjectStore::with_lease(TestLease(root))?;
        let before = CheckpointRecord {
            id: "before".into(),
            session_id: "session".into(),
            workspace: "/fixture".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: vec![CheckpointFile {
                directory_link: false,
                path: "a/notes".into(),
                mode: 0o100644,
                object_id: objects.put(b"one\r\ntwo\r\nlast")?,
            }],
            deleted: Vec::new(),
            checkout: BTreeMap::new(),
            excluded: BTreeSet::from(["excluded".into()]),
            created_at_ms: 0,
        };
        Ok((objects, before))
    }

    fn change(path: &str, kind: ProviderChangeKind, diff: &str) -> ProviderFileChange {
        ProviderFileChange {
            path: path.into(),
            move_path: None,
            kind,
            diff: diff.into(),
        }
    }

    #[test]
    fn overlapping_calls_retire_only_the_uncertain_path() -> Result<()> {
        let (objects, before) = fixture()?;
        let mut ledger = EditLedger::default();
        let first = change(
            "/fixture/a/notes",
            Update,
            "@@ -2 +2 @@\n-two\r\n+first\r\n",
        );
        ledger.record_ordered(&objects, Some(&before), &vec![first].into(), 0, 1);
        let second = change("a/notes", Update, "@@ -2 +2 @@\n-first\r\n+second\r\n");
        let other = change("other", Add, "independent\n");
        ledger.record_ordered(&objects, Some(&before), &vec![second, other].into(), 0, 2);
        let result = ledger.seal(&objects, &before, &before, "exchange");
        assert_eq!(result.comparison, EditComparison::Incomplete);
        assert_eq!(result.stats.file_count, 1);
        assert!(result.patch.contains("+independent"));
        assert!(!result.patch.contains("notes"));
        Ok(())
    }

    #[test]
    fn replay_replaces_contributions_and_compares_exact_endpoints() -> Result<()> {
        let (objects, before) = fixture()?;
        let mut ledger = EditLedger::default();
        let first = change(
            "/fixture/a/notes",
            Update,
            "@@ -1,2 +1,2 @@\n one\r\n-two\r\n+first\r\n",
        );
        ledger.record(&objects, Some(&before), &vec![first].into());
        let earlier = ledger.view();
        let second = change("a/notes", Update, "@@ -2 +2 @@\n-first\r\n+second\r\n");
        ledger.record(&objects, Some(&before), &vec![second].into());
        assert!(earlier.patch.contains("+first\r\n"));
        assert!(!ledger.view().patch.contains("first"));
        assert_eq!(
            ledger.view().stats,
            PatchStats {
                file_count: 1,
                additions: 1,
                deletions: 1
            }
        );
        let mut after = before.clone();
        after.file[0].object_id = objects.put(b"one\r\nsecond\r\nlast")?;
        let result = ledger.seal(&objects, &before, &after, "exchange");
        assert_eq!(result.comparison, EditComparison::Matches);
        let record: EditRecord =
            serde_json::from_slice(&objects.get(result.object_id.as_ref().unwrap())?)?;
        assert_eq!(
            record.endpoints["a/notes"],
            (
                identity(&before, &objects, "a/notes")?,
                identity(&after, &objects, "a/notes")?,
            )
        );
        after.file[0].object_id = objects.put(b"one\r\nother\r\nlast")?;
        assert_eq!(
            ledger
                .seal(&objects, &before, &after, "exchange")
                .comparison,
            EditComparison::Differs
        );
        let revert = change("a/notes", Update, "@@ -2 +2 @@\n-second\r\n+two\r\n");
        ledger.record(&objects, Some(&before), &vec![revert].into());
        assert_eq!(ledger.view().stats, EMPTY_STATS);
        assert!(ledger.view().patch.is_empty());
        assert_eq!(
            ledger
                .seal(&objects, &before, &after, "exchange")
                .comparison,
            EditComparison::Differs
        );
        Ok(())
    }

    #[test]
    fn moves_and_recreations_preserve_presence_modes_and_missing_newlines() -> Result<()> {
        let (objects, before) = fixture()?;
        let mut ledger = EditLedger::default();
        let mut rename = change(
            "a/notes",
            Move,
            "@@ -3 +3 @@\n-last\n\\ No newline at end of file\n+end\n\\ No newline at end of file\n",
        );
        rename.move_path = Some("destination".into());
        let create = change(
            "a/notes",
            Add,
            "diff --git a/a/notes b/a/notes\nnew file mode 100755\n",
        );
        ledger.record(&objects, Some(&before), &vec![rename, create].into());
        let mut after = before.clone();
        after.file[0].object_id = objects.put(b"")?;
        after.file[0].mode = 0o100755;
        after.file.push(CheckpointFile {
            directory_link: false,
            path: "destination".into(),
            object_id: objects.put(b"one\r\ntwo\r\nend")?,
            mode: 0o100644,
        });
        assert_eq!(
            ledger
                .seal(&objects, &before, &after, "exchange")
                .comparison,
            EditComparison::Matches
        );
        after.file[0].mode = 0o100644;
        assert_eq!(
            ledger
                .seal(&objects, &before, &after, "exchange")
                .comparison,
            EditComparison::Differs
        );
        let delete = change("destination", Delete, "one\r\ntwo\r\nend");
        ledger.record(&objects, Some(&before), &vec![delete].into());
        assert_eq!(ledger.view().stats.file_count, 1);
        assert!(!ledger.view().patch.contains("destination"));
        Ok(())
    }

    #[test]
    fn creation_uses_the_only_offset_on_an_absent_side() -> Result<()> {
        let (objects, before) = fixture()?;
        let mut ledger = EditLedger::default();
        ledger.record(
            &objects,
            Some(&before),
            &vec![
                change("new", Add, "@@ -1,0 +1,2 @@\n+one\n+two\n"),
                change(
                    "empty",
                    Add,
                    "diff --git a/empty b/empty\nnew file mode 100644\n",
                ),
            ]
            .into(),
        );
        assert_eq!(ledger.view().comparison, EditComparison::Pending);
        assert_eq!(
            ledger.view().stats,
            PatchStats {
                file_count: 2,
                additions: 2,
                deletions: 0
            }
        );
        for (source, destination) in [("new", "draft"), ("draft", "catalog")] {
            let mut rename = change(source, Move, "");
            rename.move_path = Some(destination.into());
            ledger.record(&objects, Some(&before), &vec![rename].into());
            let view = ledger.view();
            assert_eq!(view.comparison, EditComparison::Pending);
            assert_eq!(
                view.stats,
                PatchStats {
                    file_count: 2,
                    additions: 2,
                    deletions: 0
                }
            );
            assert!(view.patch.contains(destination));
        }
        let remove = change(
            "catalog",
            Delete,
            "--- a/catalog\n+++ /dev/null\n@@ -1,2 +0,0 @@\n-one\n-two\n",
        );
        ledger.record(&objects, Some(&before), &vec![remove].into());
        assert_eq!(
            ledger.view().stats,
            PatchStats {
                file_count: 1,
                additions: 0,
                deletions: 0
            }
        );
        let empty = change(
            "empty",
            Add,
            "diff --git a/empty b/empty\nnew file mode 100644\n",
        );
        let patch = crate::change::ProviderDiffBuilder::build_changes(&vec![empty].into()).unwrap();
        assert!(!patch.contains("+new file mode"), "{patch}");
        Ok(())
    }

    #[test]
    fn metadata_only_edits_require_the_reported_mode_and_path() -> Result<()> {
        let (objects, before) = fixture()?;
        let mut ledger = EditLedger::default();
        let patch = "diff --git a/a/notes b/a/notes\nold mode 100644\nnew mode 100755\n";
        ledger.record(
            &objects,
            Some(&before),
            &vec![change("a/notes", Update, patch)].into(),
        );
        assert_eq!(
            ledger.view().stats,
            PatchStats {
                file_count: 1,
                additions: 0,
                deletions: 0
            }
        );
        let mut after = before.clone();
        after.file[0].mode = 0o100755;
        assert_eq!(
            ledger
                .seal(&objects, &before, &after, "exchange")
                .comparison,
            EditComparison::Matches
        );
        let mut unrelated = EditLedger::default();
        let foreign = patch.replace("a/notes", "elsewhere");
        unrelated.record(
            &objects,
            Some(&before),
            &vec![change("a/notes", Update, &foreign)].into(),
        );
        assert_eq!(unrelated.view().comparison, EditComparison::Incomplete);
        ledger.record(
            &objects,
            Some(&before),
            &vec![change("a/notes", Update, patch)].into(),
        );
        assert_eq!(ledger.view().comparison, EditComparison::Incomplete);
        assert_eq!(ledger.view().stats, EMPTY_STATS);
        Ok(())
    }

    #[test]
    fn collision_and_unavailable_baselines_never_claim_a_verified_match() -> Result<()> {
        let (objects, before) = fixture()?;
        let mut ledger = EditLedger::default();
        let mut rename = change("source", Move, "");
        rename.move_path = Some("a/notes".into());
        ledger.record(
            &objects,
            Some(&before),
            &vec![change("source", Add, "text\n"), rename].into(),
        );
        assert_eq!(ledger.view().stats, EMPTY_STATS);
        assert_eq!(
            ledger
                .seal(&objects, &before, &before, "exchange")
                .comparison,
            EditComparison::Incomplete
        );

        let mut without_capture = EditLedger::default();
        let change_set = vec![change("source", Add, "text\n")].into();
        without_capture.record(&objects, None, &change_set);
        assert_eq!(
            without_capture.view().comparison,
            EditComparison::Incomplete
        );
        Ok(())
    }

    #[test]
    fn invalid_operations_drop_only_their_own_chain() -> Result<()> {
        let (objects, before) = fixture()?;
        for diff in [
            "",
            "@@ -1 +1 @@\n-wrong\n+one\n",
            "@@ -2 +1 @@\n-two\r\n+one\n",
            "@@ -3 +3 @@\n-last\n+new\n",
            "@@ -1 +1 @@\n-one\r\n",
        ] {
            let mut ledger = EditLedger::default();
            let changes = vec![
                change("keep", Add, "verified\n"),
                change("a/notes", Update, "@@ -2 +2 @@\n-two\r\n+changed\r\n"),
                change("a/notes", Update, diff),
                change("a/notes", Update, "@@ -1 +1 @@\n-one\r\n+later\r\n"),
                change("excluded", Add, "not absent"),
                change("../escape", Add, "invalid"),
            ];
            ledger.record(&objects, Some(&before), &changes.into());
            assert_eq!(ledger.view().comparison, EditComparison::Incomplete);
            assert_eq!(ledger.view().stats.file_count, 1);
            assert!(ledger.view().patch.contains("+verified"));
        }
        Ok(())
    }

    #[test]
    fn hunk_offsets_follow_only_the_preceding_replacements() {
        let patch = "--- a/p\n+++ b/p\n@@ -1 +1,2 @@\n-a\n+b\n+c\n@@ -3 +4 @@\n-e\n+f\n";
        let parsed = UnifiedPatch::parse(patch).unwrap();
        let hunks = &parsed.file[0].hunk;
        assert_eq!(
            apply_hunks("a\nd\ne\n", hunks).as_deref(),
            Some("b\nc\nd\nf\n")
        );
        assert_eq!(apply_hunks("a\nd\nx\n", hunks), None);
    }
}
