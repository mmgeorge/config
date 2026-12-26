use super::ArtifactReport;
use crate::test_selection::{PlanTestCase, PlanTestChange, PlanTestFile};
use std::collections::BTreeSet;

/// Render the planned tests as one `## file` section per file with one item per test.
pub(super) fn render(files: &[PlanTestFile]) -> String {
    let blocks = files
        .iter()
        .map(|file| {
            let mut lines = vec![format!("## {}", file.file)];
            for case in &file.cases {
                let target = case
                    .target
                    .as_ref()
                    .map(|target| format!(" [target: {target}]"))
                    .unwrap_or_default();
                lines.push(format!(
                    "- {} `{}`{target}: {}",
                    change_word(case.change),
                    case.name,
                    case.description.replace('\n', "\n  ")
                ));
            }
            lines.join("\n")
        })
        .collect::<Vec<_>>();
    if blocks.is_empty() {
        String::new()
    } else {
        format!("{}\n", blocks.join("\n\n"))
    }
}

fn change_word(change: PlanTestChange) -> &'static str {
    match change {
        PlanTestChange::New => "new",
        PlanTestChange::Modified => "modified",
        PlanTestChange::Removed => "removed",
        PlanTestChange::Reused => "reused",
    }
}

/// Parse one `- change \`name\` [target: t]: description` item.
fn test_case(item: &str) -> Option<PlanTestCase> {
    let (change, rest) = item.split_once(' ')?;
    let change = match change {
        "new" => PlanTestChange::New,
        "modified" => PlanTestChange::Modified,
        "removed" => PlanTestChange::Removed,
        "reused" => PlanTestChange::Reused,
        _ => return None,
    };
    let (name, rest) = rest.trim_start().strip_prefix('`')?.split_once('`')?;
    let mut rest = rest.trim_start();
    let mut target = None;
    if let Some(tagged) = rest.strip_prefix("[target:") {
        let (value, after) = tagged.split_once(']')?;
        target = Some(value.trim().to_owned());
        rest = after.trim_start();
    }
    Some(PlanTestCase {
        name: name.into(),
        target,
        change,
        description: rest.strip_prefix(':')?.trim().into(),
    })
}

/// Parse `## file` sections of test items, reporting malformed items and invalid inventories.
///
/// With a configuration, each target must name a configured test check.
/// Parse planned tests and report malformed entries at their authored lines.
pub(super) fn parse(
    text: &str,
    definitions: Option<&[forge_checks::explicit::Definition]>,
    report: &mut ArtifactReport<'_>,
) -> Vec<PlanTestFile> {
    const SHAPE: &str = "tests are `- new|modified|removed|reused `name` [target: check]: \
                         scenario`, where the optional target names a test check";
    let mut files: Vec<(usize, PlanTestFile, Vec<usize>)> = Vec::new();
    for (index, line) in text.lines().enumerate() {
        let number = index + 1;
        if line.trim().is_empty() {
            continue;
        }
        if let Some(file) = line.strip_prefix("## ") {
            files.push((
                number,
                PlanTestFile {
                    file: file.trim().into(),
                    cases: Vec::new(),
                },
                Vec::new(),
            ));
            continue;
        }
        let Some((_, file, lines)) = files.last_mut() else {
            report.syntax(
                number,
                line.trim(),
                "tests are grouped under a `## path/to/file` heading".into(),
            );
            continue;
        };
        if let Some(item) = line.strip_prefix("- ") {
            match test_case(item) {
                Some(case) => {
                    file.cases.push(case);
                    lines.push(number);
                }
                None => report.syntax(number, item.trim(), SHAPE.into()),
            }
        } else if let (Some(continuation), Some(case)) =
            (line.strip_prefix("  "), file.cases.last_mut())
        {
            case.description.push('\n');
            case.description.push_str(continuation.trim_end());
        } else {
            report.syntax(number, line.trim(), SHAPE.into());
        }
    }
    let mut paths = BTreeSet::new();
    for (heading, file, lines) in &files {
        let reference = format!("## {}", file.file);
        if let Err(error) = crate::design::validate_relative_path(&file.file) {
            report.content(*heading, &reference, error.to_string());
        } else if file.file.chars().any(char::is_control) {
            report.content(*heading, &reference, "the path must be printable".into());
        }
        if !paths.insert(file.file.as_str()) {
            report.content(
                *heading,
                &reference,
                "another section lists the same file; merge them".into(),
            );
        }
        if file.cases.is_empty() {
            report.content(*heading, &reference, "the file lists no tests".into());
        }
        let mut names = BTreeSet::new();
        for (case, line) in file.cases.iter().zip(lines) {
            let reference = format!("`{}`", case.name);
            if case.name.is_empty()
                || case.name.trim() != case.name
                || case.name.chars().any(char::is_control)
            {
                report.content(
                    *line,
                    &reference,
                    "the test needs a nonempty, unpadded name".into(),
                );
            }
            if !names.insert(case.name.as_str()) {
                report.content(*line, &reference, "the file lists this test twice".into());
            }
            if case
                .target
                .as_ref()
                .is_some_and(|target| target.is_empty() || target.chars().any(char::is_control))
            {
                report.content(
                    *line,
                    &reference,
                    "the target must name a test check".into(),
                );
            } else if let (Some(definitions), Some(target)) = (definitions, case.target.as_deref())
                && let Err(reason) = forge_checks::explicit::test_target(definitions, target)
            {
                report.check(*line, &reference, reason);
            }
            if case.description.trim().is_empty() {
                report.content(
                    *line,
                    &reference,
                    "the test needs a scenario and expected result".into(),
                );
            }
        }
    }
    files.into_iter().map(|(_, file, _)| file).collect()
}
