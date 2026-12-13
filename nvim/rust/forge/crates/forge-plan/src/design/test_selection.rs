use std::collections::BTreeSet;

use anyhow::{Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Identifies the planned change to a test, independently of execution results.
pub enum DesignTestChange {
    New,
    Modified,
    Removed,
    Reused,
}

impl DesignTestChange {
    /// Supplies the review marker and shared foreground highlight.
    pub fn presentation(self) -> (&'static str, &'static str) {
        match self {
            Self::New => ("+ ", "ForgeStatusFileNew"),
            Self::Modified => ("~ ", "ForgeStatusFileModified"),
            Self::Removed => ("− ", "ForgeStatusFileDeleted"),
            Self::Reused => ("", "Normal"),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Groups planned tests by source file, including inline test modules.
pub struct DesignTestFile {
    /// Names a project-relative file with forward slash separators.
    pub file: String,
    /// Lists each changed or reused test once within this file.
    pub cases: Vec<DesignTestCase>,
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Specifies a named test and its observable contract without requiring source parsing.
pub struct DesignTestCase {
    /// Includes the module qualification when needed to identify the test.
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Names the test check that owns this test, by the check's ID or label, when the name
    /// alone matches cases in several test checks.
    pub target: Option<String>,
    /// Distinguishes additions, edits, removals, and unchanged coverage.
    pub change: DesignTestChange,
    /// Describes the scenario and expected result, or the reason for removal.
    pub description: String,
}

#[derive(Clone, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(deny_unknown_fields)]
/// Identifies one inventory entry independently of its rendered row or array index.
pub struct DesignTestSelection {
    pub file: String,
    pub name: String,
}

/// Match a test to its declaration while rejecting ambiguous module suffixes.
pub fn declaration_line(
    functions: &[forge_syntax::syntax::DeclarationCallable],
    name: &str,
) -> Option<u32> {
    if let Some(function) = functions.iter().find(|function| function.owner == name) {
        return Some(function.line);
    }
    let mut matching = functions.iter().filter(|function| {
        name.strip_suffix(&function.owner)
            .is_some_and(|prefix| prefix.ends_with("::"))
            || function
                .owner
                .strip_suffix(name)
                .is_some_and(|prefix| prefix.ends_with("::"))
    });
    let line = matching.next()?.line;
    matching.next().is_none().then_some(line)
}

/// Remove exactly the reviewed entries, rejecting stale or ambiguous selections before mutation.
pub fn remove(files: &mut Vec<DesignTestFile>, selected: &[DesignTestSelection]) -> Result<()> {
    ensure!(!selected.is_empty(), "select at least one planned test");
    let selection: BTreeSet<_> = selected.iter().collect();
    ensure!(selection.len() == selected.len(), "duplicate selected test");
    for test in &selection {
        ensure!(
            files.iter().any(|file| file.file == test.file
                && file.cases.iter().any(|case| case.name == test.name)),
            "selected test no longer exists: {}: {}",
            test.file,
            test.name
        );
    }
    for file in files.iter_mut() {
        file.cases.retain(|case| {
            !selection.contains(&DesignTestSelection {
                file: file.file.clone(),
                name: case.name.clone(),
            })
        });
    }
    files.retain(|file| !file.cases.is_empty());
    Ok(())
}

/// Validate unique file and test identities before committing a plan edit.
pub fn validate(files: &[DesignTestFile]) -> Result<()> {
    let mut paths = BTreeSet::new();
    for file in files {
        crate::design::validate_relative_path(&file.file)?;
        ensure!(
            file.file.trim() == file.file && !file.file.chars().any(char::is_control),
            "plan test file must have a printable, unpadded path"
        );
        ensure!(
            paths.insert(&file.file),
            "duplicate plan test file: {}",
            file.file
        );
        ensure!(
            !file.cases.is_empty(),
            "plan test file requires at least one case: {}",
            file.file
        );
        let mut names = BTreeSet::new();
        for case in &file.cases {
            ensure!(
                case.target.as_ref().is_none_or(
                    |target| !target.is_empty() && !target.chars().any(char::is_control)
                ),
                "invalid planned test target"
            );
            ensure!(
                !case.name.is_empty()
                    && case.name.trim() == case.name
                    && !case.name.chars().any(char::is_control),
                "plan test requires a nonempty, single-line name"
            );
            ensure!(
                names.insert(&case.name),
                "duplicate plan test: {}: {}",
                file.file,
                case.name
            );
            ensure!(
                !case.description.trim().is_empty(),
                "plan test requires a description: {}: {}",
                file.file,
                case.name
            );
        }
    }
    Ok(())
}

/// Projects the complete inventory for section reads and revision diffs.
pub fn text(files: &[DesignTestFile]) -> String {
    if files.is_empty() {
        return "None planned".into();
    }
    files
        .iter()
        .map(|file| {
            let cases = file
                .cases
                .iter()
                .map(|case| {
                    format!(
                        "  {}{}\n    {}",
                        case.change.presentation().0,
                        case.name,
                        case.description.replace('\n', "\n    ")
                    )
                })
                .collect::<Vec<_>>()
                .join("\n");
            format!("{}\n{cases}", file.file)
        })
        .collect::<Vec<_>>()
        .join("\n\n")
}
