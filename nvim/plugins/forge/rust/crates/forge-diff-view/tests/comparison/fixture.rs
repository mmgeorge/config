//! Independent Git ranges, comparison records and rendered row expectations.

use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};

use forge_diff::test_support::fixture_path;
use serde::Deserialize;

type Coordinate = Option<usize>;

#[derive(Deserialize)]
struct Case {
    case: String,
    path: String,
    ranges: Vec<[usize; 4]>,
    rows: Vec<(Coordinate, Coordinate, char)>,
}

pub(super) struct Fixture {
    pub input: forge_diff::test_support::ComparisonFixture,
    pub expected: String,
    pub rows: Vec<Row>,
    pub old_lines: BTreeSet<usize>,
    pub new_lines: BTreeSet<usize>,
}

#[derive(Debug, PartialEq)]
pub(super) struct Row {
    pub old: Coordinate,
    pub new: Coordinate,
    pub kind: char,
    pub text: String,
    pub removed: Vec<(usize, String)>,
    pub added: Vec<(usize, String)>,
}

#[derive(Deserialize)]
struct Index {
    before: String,
    after: String,
    files: Vec<Case>,
}

struct Fragment<'a> {
    line: usize,
    start: usize,
    text: &'a str,
}

impl Case {
    fn dir(&self) -> PathBuf {
        let language = forge_syntax::syntax::SyntaxLanguage::for_path(&self.path)
            .map_or("text", |language| language.name());
        fixture_path(language).join(&self.case)
    }

    /// Validate the source pairs and align the two independent expectation files.
    fn load(&self) -> Fixture {
        let dir = self.dir();
        let path = dir
            .strip_prefix(fixture_path(""))
            .unwrap()
            .to_str()
            .unwrap();
        let input = forge_diff::test_support::fixture(path);
        let old: Vec<_> = input.before.lines().collect();
        let new: Vec<_> = input.after.lines().collect();
        let mut old_lines = BTreeSet::new();
        let mut new_lines = BTreeSet::new();
        let (mut left, mut right) = (0, 0);
        for &[a, removed, b, added] in &self.ranges {
            let i = a - usize::from(removed != 0);
            let j = b - usize::from(added != 0);
            assert_eq!(old[left..i], new[right..j], "{} context", self.path);
            left = i + removed;
            right = j + added;
            old_lines.extend(i + 1..=left);
            new_lines.extend(j + 1..=right);
        }
        assert_eq!(old[left..], new[right..], "{} suffix", self.path);

        // Git leaves two closing braces outside its edit ranges. Keep its ranges
        // intact and account for the syntax owners in the display expectations.
        if self.path == "src/operations-report.ts" {
            assert!(old_lines.insert(43));
            assert!(new_lines.insert(57));
            assert!(self.rows.contains(&(Some(43), Some(50), '=')));
            assert!(old_lines.insert(158));
            assert!(self.rows.contains(&(Some(158), Some(119), '=')));
        }
        let mut remaining = (old_lines.clone(), new_lines.clone());
        let mut records = self.rows.iter();
        let mut rows: Vec<Row> = Vec::new();
        let expected = fs::read_to_string(dir.join("expected.diff")).unwrap();
        for record in expected.lines() {
            let mut fields = record.split_whitespace();
            let action = fields.next().unwrap();
            let a = fragment(fields.next().unwrap(), &old);
            let b = fragment(fields.next().unwrap(), &new);
            assert!(fields.next().is_none());
            match action {
                "line" | "hide" => {
                    if let Some(source) = &a {
                        assert!(remaining.0.remove(&source.line), "{} {record}", self.path);
                        assert_eq!(source.text, old[source.line - 1]);
                    }
                    if let Some(source) = &b {
                        assert!(remaining.1.remove(&source.line), "{} {record}", self.path);
                        assert_eq!(source.text, new[source.line - 1]);
                    }
                    if action == "hide" {
                        assert_eq!(self.path, "src/warehouse.ts");
                        let a = a.unwrap();
                        let b = b.unwrap();
                        assert!((75..=88).contains(&a.line));
                        // The blank separator precedes the old method and follows the new one.
                        assert_eq!(b.line, if a.line == 75 { 64 } else { a.line - 25 });
                        assert_eq!(a.text, b.text);
                        continue;
                    }
                    let &(old, new, kind) = records.next().unwrap();
                    assert_eq!(a.as_ref().map(|r| r.line), old);
                    assert_eq!(b.as_ref().map(|r| r.line), new);
                    let text = b.or(a).unwrap().text.to_owned();
                    rows.push(Row {
                        old,
                        new,
                        kind,
                        text,
                        removed: Vec::new(),
                        added: Vec::new(),
                    });
                }
                "insert" | "remove" | "extract" => {
                    let row = rows.last_mut().unwrap();
                    let target = b.unwrap();
                    assert_eq!(row.new, Some(target.line));
                    assert_eq!(row.kind, '~');
                    if action == "insert" {
                        assert!(a.is_none());
                        row.added.push((target.start, target.text.into()));
                    } else {
                        assert!(target.text.is_empty());
                        let old = a.unwrap();
                        let text = if action == "extract" {
                            "<inline>"
                        } else {
                            old.text
                        };
                        row.removed.push((target.start, text.into()));
                    }
                }
                _ => panic!("unknown operation {record}"),
            }
        }
        assert!(records.next().is_none());
        assert!(
            remaining.0.is_empty() && remaining.1.is_empty(),
            "{} {remaining:?}",
            self.path
        );
        let markup = fs::read_to_string(dir.join("expected.rows")).unwrap();
        assert_eq!(markup.lines().count(), rows.len());
        for (markup, row) in markup.lines().zip(&rows) {
            assert_eq!(markup, row.markup(), "{} {row:?}", self.path);
        }
        Fixture {
            input,
            expected,
            rows,
            old_lines,
            new_lines,
        }
    }
}

impl Row {
    /// Reconstruct human-readable markup from the byte intervals in expected.diff.
    pub(super) fn markup(&self) -> String {
        let label = |line: Coordinate| line.map_or_else(|| "-".into(), |n| n.to_string());
        let mut result = format!("{} {} {}", label(self.old), label(self.new), self.kind);
        if self.text.is_empty() {
            return result;
        }
        result.push(' ');
        if matches!(self.kind, '+' | '-') {
            let (start, end) = if self.kind == '+' {
                ("{+", "+}")
            } else {
                ("[-", "-]")
            };
            let body = self.text.trim_start();
            result.push_str(&self.text[..self.text.len() - body.len()]);
            result.push_str(start);
            result.push_str(body);
            result.push_str(end);
        } else {
            let mut marked = self.text.clone();
            let mut changes = Vec::new();
            for (at, text) in &self.removed {
                changes.push((*at..*at, format!("[-{text}-]")));
            }
            for (at, text) in &self.added {
                changes.push((*at..at + text.len(), format!("{{+{text}+}}")));
            }
            changes.sort_by_key(|(range, _)| range.start);
            for (range, value) in changes.into_iter().rev() {
                marked.replace_range(range, &value);
            }
            result.push_str(&marked);
        }
        result
    }
}

/// Read one reviewed comparison by behavior.
pub(super) fn fixture(name: &str) -> Fixture {
    index()
        .files
        .into_iter()
        .chain(focused())
        .find(|file| file.case == name)
        .unwrap()
        .load()
}

fn focused() -> [Case; 2] {
    [
        Case {
            path: "quote.ts".into(),
            case: "tax_rate".into(),
            ranges: vec![[2, 1, 2, 1]],
            rows: vec![(Some(2), Some(2), '~')],
        },
        Case {
            path: "counter.rs".into(),
            case: "function_rename".into(),
            ranges: vec![[1, 1, 1, 1], [6, 1, 6, 1]],
            rows: vec![(Some(1), Some(1), '~'), (Some(6), Some(6), '~')],
        },
    ]
}

/// Reject orphan cases, overlapping claims, incomplete fixtures and drift from the reviewed totals.
pub(super) fn verify_index() {
    let index = index();
    assert_eq!(index.before, "231ab858cdf27298065e2d4999168c4a67a97018");
    assert_eq!(index.after, "654b94af215028a5b18eddd94611c92d40934abb");
    let mut paths = BTreeSet::new();
    let mut sources = BTreeSet::new();
    let mut totals = [0; 4];
    for case in index.files {
        assert!(paths.insert(case.dir()));
        assert!(sources.insert(case.path.clone()));
        let ext = case.path.rsplit_once('.').unwrap().1;
        assert_eq!(
            names(&case.dir()),
            BTreeSet::from([
                format!("case.before.{ext}"),
                format!("case.after.{ext}"),
                "expected.diff".into(),
                "expected.rows".into(),
            ])
        );
        let fixture = case.load();
        totals[0] += case.ranges.len();
        totals[1] += case.ranges.iter().map(|r| r[1]).sum::<usize>();
        totals[2] += case.ranges.iter().map(|r| r[3]).sum::<usize>();
        totals[3] += fixture.rows.len();
    }
    for case in focused() {
        assert!(paths.insert(case.dir()));
        case.load();
    }
    for language in forge_diff::test_support::fixture_languages() {
        for dir in fs::read_dir(fixture_path(&language)).unwrap() {
            let path = dir.unwrap().path();
            if path.join("expected.rows").exists() || path.join("expected.diff").exists() {
                assert!(paths.contains(&path), "orphan fixture {path:?}");
            }
        }
    }
    assert_eq!(totals, [95, 167, 424, 424]);
}

fn names(path: &Path) -> BTreeSet<String> {
    fs::read_dir(path)
        .unwrap()
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .collect()
}

fn index() -> Index {
    let index: Index =
        serde_json::from_slice(&fs::read(fixture_path("cases.json")).unwrap()).unwrap();
    assert_eq!(index.files.len(), 14);
    index
}

fn fragment<'a>(value: &str, source: &[&'a str]) -> Option<Fragment<'a>> {
    if value == "-" {
        return None;
    }
    let (line, range) = value.split_once(':').unwrap();
    let (start, end) = range.split_once("..").unwrap();
    let line = line.parse::<usize>().unwrap();
    let start = start.parse().unwrap();
    let text = &source[line - 1][start..end.parse::<usize>().unwrap()];
    Some(Fragment { line, start, text })
}
