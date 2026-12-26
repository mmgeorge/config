use forge_diff::{
    comparison::{Diff, DiffOptions, MatchingScope, Relationship},
    edit::{EditDirection, EditSelection},
    engine::DiffEngine,
    source::{Document, DocumentId, DocumentPair, PairId, Snapshot},
};
use forge_syntax::{syntax::SyntaxLanguage, workers::WorkPriority};
use std::{collections::BTreeMap, fs, path::Path, sync::Arc};

#[derive(Default)]
struct File {
    before: Option<String>,
    after: Option<String>,
}

pub(crate) struct Project {
    files: BTreeMap<String, File>,
    ids: BTreeMap<String, PairId>,
    pub diff: Diff,
}

impl Project {
    pub(crate) fn load(root: &Path) -> Self {
        let mut files = BTreeMap::<String, File>::new();
        for side in ["before", "after"] {
            let base = root.join(side);
            let mut folders = vec![base.clone()];
            while let Some(directory) = folders.pop() {
                for entry in fs::read_dir(directory).unwrap() {
                    let path = entry.unwrap().path();
                    if path.is_dir() {
                        folders.push(path);
                        continue;
                    }
                    let name = path
                        .strip_prefix(&base)
                        .unwrap()
                        .to_str()
                        .unwrap()
                        .replace('\\', "/");
                    let file = files.entry(name).or_default();
                    let text = fs::read_to_string(path).unwrap();
                    if side == "before" {
                        file.before = Some(text);
                    } else {
                        file.after = Some(text);
                    }
                }
            }
        }
        assert!(files.len() > 1);
        let ids = files
            .keys()
            .enumerate()
            .map(|(i, path)| (path.clone(), PairId(i as u64)))
            .collect();
        Self {
            files,
            ids,
            diff: Diff::default(),
        }
    }

    pub(crate) async fn analyze(
        &self,
        engine: &Arc<DiffEngine>,
        scope: MatchingScope,
        reverse: bool,
    ) -> Diff {
        let mut before = Vec::new();
        let mut after = Vec::new();
        let mut pairs = Vec::new();
        for (path, file) in &self.files {
            let pair = self.ids[path];
            let id = DocumentId(pair.0);
            let document = |text: &str| {
                (
                    id,
                    Document::from_text(text, SyntaxLanguage::for_path(path)).unwrap(),
                )
            };
            if let Some(text) = &file.before {
                before.push(document(text));
            }
            if let Some(text) = &file.after {
                after.push(document(text));
            }
            let membership = match (&file.before, &file.after) {
                (Some(_), Some(_)) => DocumentPair::Both(id, id),
                (None, Some(_)) => DocumentPair::Created(id),
                (Some(_), None) => DocumentPair::Deleted(id),
                _ => unreachable!(),
            };
            pairs.push((pair, membership));
        }
        if reverse {
            pairs.reverse();
        }
        let selected: Vec<_> = pairs.iter().map(|(id, _)| *id).collect();
        let request = engine
            .prepare(
                Snapshot::new(before).unwrap(),
                Snapshot::new(after).unwrap(),
                pairs,
                DiffOptions {
                    scope,
                    ..Default::default()
                },
            )
            .unwrap();
        let result = request
            .analyze(&selected, WorkPriority::Visible)
            .await
            .unwrap();
        assert_eq!(
            forge_diff::test_support::scope(&result),
            request.documents()
        );
        result
    }

    pub(crate) fn files(&self) -> impl Iterator<Item = (&str, PairId)> {
        self.ids.iter().map(|(path, &id)| (path.as_str(), id))
    }

    pub(crate) fn create(&mut self, path: &str, content: String) {
        let id = PairId(self.ids.len() as u64);
        assert!(self.ids.insert(path.to_owned(), id).is_none());
        self.files.insert(
            path.to_owned(),
            File {
                before: None,
                after: Some(content),
            },
        );
    }

    pub(crate) fn check_edits(&self) {
        for (path, id) in self.files() {
            let file = &self.files[path];
            let raw = self.diff.document(id).unwrap();
            let before = file.before.as_deref().unwrap_or_default();
            let after = file.after.as_deref().unwrap_or_default();
            assert_eq!(raw.source().old().text(), before, "{path}");
            assert_eq!(raw.source().new_side().text(), after, "{path}");
            assert_eq!(raw.hunks().is_empty(), before == after, "{path}");
            let hunks: Vec<_> = raw.hunks().iter().map(|h| h.id).collect();
            // Staging a single edit must not drag in neighboring edits,
            // even when a move connects them to another document.
            for hunk in raw.hunks() {
                let edit = EditSelection::capture(raw, &[hunk.id], EditDirection::Forward).unwrap();
                let applied = edit.apply().unwrap();
                let mut expected = before.to_owned();
                expected.replace_range(hunk.old_bytes.clone(), &after[hunk.new_bytes.clone()]);
                assert_eq!(applied.after().text(), expected, "{path}");
                assert_eq!(
                    applied.inverse().apply().unwrap().after().text(),
                    before,
                    "{path}"
                );
            }
            for (direction, expected) in [
                (EditDirection::Forward, after),
                (EditDirection::Reverse, before),
            ] {
                let edit = EditSelection::capture(raw, &hunks, direction).unwrap();
                assert_eq!(edit.apply().unwrap().after().text(), expected, "{path}");
            }
        }
    }

    fn fragment(&self, path: &str, text: &str, old: bool, changed: bool) {
        let raw = self.diff.document(self.ids[path]).unwrap();
        let source = if old {
            raw.source().old()
        } else {
            raw.source().new_side()
        };
        let mut occurrences = source.text().match_indices(text);
        let (start, _) = occurrences
            .next()
            .unwrap_or_else(|| panic!("{path}: missing {text}"));
        assert!(occurrences.next().is_none(), "{path}: ambiguous {text}");
        let touched = raw.hunks().iter().any(|h| {
            let range = if old { &h.old_bytes } else { &h.new_bytes };
            !range.is_empty() && range.start < start + text.len() && start < range.end
        });
        assert_eq!(touched, changed, "{path}: {text}");
    }

    pub(crate) fn replace(&self, path: &str, old: &str, new: &str) {
        self.fragment(path, old, true, true);
        self.fragment(path, new, false, true);
    }

    pub(crate) fn insert(&self, path: &str, new: &str) {
        self.fragment(path, new, false, true);
        assert!(
            !self
                .diff
                .document(self.ids[path])
                .unwrap()
                .source()
                .old()
                .text()
                .contains(new),
            "{path}: {new}"
        );
    }

    pub(crate) fn delete(&self, path: &str, old: &str) {
        self.fragment(path, old, true, true);
        assert!(
            !self
                .diff
                .document(self.ids[path])
                .unwrap()
                .source()
                .new_side()
                .text()
                .contains(old),
            "{path}: {old}"
        );
    }

    pub(crate) fn preserve_block(&self, path: &str, owner: &str, boundary: &str, block: &str) {
        let raw = self.diff.document(self.ids[path]).unwrap();
        for source in [raw.source().old(), raw.source().new_side()] {
            let text = source.text();
            assert_eq!(text.matches(owner).count(), 1, "{path}: {owner}");
            let section = text
                .split_once(owner)
                .unwrap()
                .1
                .split(boundary)
                .next()
                .unwrap();
            assert_eq!(text.matches(block).count(), 1, "{path}: {block}");
            assert!(section.contains(block), "{path}: {block} left {owner}");
        }
    }

    pub(crate) fn keep(&self, path: &str, text: &str) {
        self.fragment(path, text, true, false);
        self.fragment(path, text, false, false);
    }

    pub(crate) fn cross_links(&self) -> Vec<&Relationship> {
        self.diff
            .relationships()
            .iter()
            .filter(|link| match link {
                Relationship::Move(a, b) | Relationship::Rename(a, b) => a.document != b.document,
                Relationship::Extraction(a, b, call) => {
                    a.document != b.document || a.document != call.document
                }
            })
            .collect()
    }

    pub(crate) fn renamed_move(&self, from: &str, to: &str, old: &str, new: &str) {
        let links = self.cross_links();
        let [
            Relationship::Move(a, b),
            Relationship::Rename(name, replacement),
        ] = links.as_slice()
        else {
            panic!("expected a move and rename, got {links:?}");
        };
        assert_eq!(a.document.0, self.ids[from].0);
        assert_eq!(b.document.0, self.ids[to].0);
        let left = self
            .diff
            .document(self.ids[from])
            .unwrap()
            .source()
            .old()
            .text();
        let right = self
            .diff
            .document(self.ids[to])
            .unwrap()
            .source()
            .new_side()
            .text();
        assert_eq!(name.document, a.document);
        assert_eq!(replacement.document, b.document);
        assert_eq!(&left[name.bytes.clone()], old);
        assert_eq!(&right[replacement.bytes.clone()], new);
        assert_eq!(
            left[a.bytes.clone()].replacen(old, new, 1),
            right[b.bytes.clone()]
        );
    }

    pub(crate) fn extraction(
        &self,
        caller: &str,
        destination: &str,
        body: &str,
        call: &str,
        helper: &str,
    ) {
        let links = self.cross_links();
        let [Relationship::Extraction(original, target, invocation)] = links.as_slice() else {
            panic!("expected one extraction, got {links:?}");
        };
        assert_eq!(original.document.0, self.ids[caller].0);
        assert_eq!(invocation.document, original.document);
        assert_eq!(target.document.0, self.ids[destination].0);
        let source = self.diff.document(self.ids[caller]).unwrap().source();
        let extracted = self
            .diff
            .document(self.ids[destination])
            .unwrap()
            .source()
            .new_side();
        assert_eq!(source.old().text()[original.bytes.clone()].trim(), body);
        assert_eq!(
            source.new_side().text()[invocation.bytes.clone()].trim(),
            call
        );
        assert_eq!(&extracted.text()[target.bytes.clone()], helper);
    }

    pub(crate) fn moved(&self, from: &str, to: &str, signature: &str) {
        let (before, after) = self.transfer(from, to, signature);
        assert_eq!(before, after, "changed body of {signature}");
    }

    pub(crate) fn transfer(&self, from: &str, to: &str, signature: &str) -> (&str, &str) {
        let links = self.cross_links();
        let [Relationship::Move(a, b)] = links.as_slice() else {
            panic!("expected only the move of {signature}, got {links:?}");
        };
        use forge_syntax::source::SourceSide::{New, Old};
        assert_eq!((a.side, b.side), (Old, New));
        assert_eq!(a.document.0, self.ids[from].0);
        assert_eq!(b.document.0, self.ids[to].0);
        let old = self
            .diff
            .document(self.ids[from])
            .unwrap()
            .source()
            .old()
            .text();
        let new = self
            .diff
            .document(self.ids[to])
            .unwrap()
            .source()
            .new_side()
            .text();
        let before = &old[a.bytes.clone()];
        let after = &new[b.bytes.clone()];
        for text in [before, after] {
            assert!(
                text.contains(signature) && text.lines().count() > 1,
                "{signature}: {text}"
            );
        }
        (before, after)
    }
}
