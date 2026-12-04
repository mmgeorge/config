use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet, HashSet};

use anyhow::Result;
use forge_diff::source::{Representation, SourcePair, SourceVersion};

use super::review_file_layout::ReviewFileRef;
use super::{DeclarationDesign, FunctionBody, PlanDocument};

struct BaselineFile<'revision> {
    declarations: &'revision str,
    editable: &'revision str,
}

/// Compares submitted declaration snapshots independently of their review projection.
pub(crate) struct DeclarationDelta {
    pub files: String,
    pub document: String,
    pub baseline_paths: std::collections::BTreeSet<String>,
}

impl DeclarationDelta {
    /// Use the previous proposal as the baseline, or source declarations for the first submission.
    pub(crate) fn between(
        previous: Option<&PlanDocument>,
        design: &DeclarationDesign,
    ) -> Result<Self> {
        let previous = previous.and_then(|document| document.design.as_ref());
        let previous_parsed = previous.map(DeclarationDesign::parsed).transpose()?;
        let parsed = design.parsed()?;
        let mut baseline: BTreeMap<&str, BaselineFile<'_>> = match (previous, previous_parsed) {
            (Some(previous), Some(previous_parsed)) => previous_parsed
                .proposed
                .iter()
                .map(|(path, text)| {
                    (
                        path.as_str(),
                        BaselineFile {
                            declarations: text,
                            editable: previous
                                .proposed_source
                                .get(path)
                                .map(String::as_str)
                                .unwrap_or_default(),
                        },
                    )
                })
                .collect(),
            _ => design
                .baseline
                .iter()
                .map(|(path, file)| {
                    (
                        path.as_str(),
                        BaselineFile {
                            declarations: &file.text,
                            editable: &file.editable_text,
                        },
                    )
                })
                .collect(),
        };
        let mut introduced = BTreeSet::new();
        let baseline_calls = previous_parsed
            .map(|previous| &previous.proposed_calls)
            .unwrap_or(&design.baseline_calls);
        if let Some(previous) = previous {
            for (path, file) in &design.baseline {
                if !previous.baseline.contains_key(path)
                    && !previous.proposed_source.contains_key(path)
                {
                    baseline.insert(
                        path.as_str(),
                        BaselineFile {
                            declarations: &file.text,
                            editable: &file.editable_text,
                        },
                    );
                    introduced.insert(path.as_str());
                }
            }
        }
        let mut moved = BTreeMap::new();
        for original in design.baseline.keys() {
            let before = previous
                .and_then(|design| design.moved.get(original))
                .unwrap_or(original);
            let after = design.moved.get(original).unwrap_or(original);
            if before != after
                && baseline.contains_key(before.as_str())
                && design.proposed_source.contains_key(after)
                && !design.proposed_source.contains_key(before)
            {
                moved.insert(before.as_str(), after.as_str());
            }
        }

        // Order changed endpoints against proposed declarations and retained baseline dependencies.
        let mut source: BTreeMap<_, _> = parsed
            .proposed
            .iter()
            .map(|(path, text)| (path.as_str(), text.as_str()))
            .collect();
        for (&path, file) in &baseline {
            if !moved.contains_key(path) {
                source.entry(path).or_insert(file.declarations);
            }
        }
        let destinations = moved.values().copied().collect::<HashSet<_>>();
        let paths = baseline
            .keys()
            .copied()
            .chain(design.proposed_source.keys().map(String::as_str))
            .collect::<BTreeSet<_>>();
        let files = paths
            .into_iter()
            .filter(|path| {
                !destinations.contains(*path)
                    && baseline.get(*path).map(|file| file.editable)
                        != design.proposed_source.get(*path).map(String::as_str)
            })
            .map(|path| ReviewFileRef {
                baseline: path,
                proposed: moved.get(path).copied().unwrap_or(path),
            });

        let mut patch = Vec::new();
        for file in super::review_file_layout::order_files(&source, files, []) {
            let before_calls = introduced
                .contains(file.baseline)
                .then(|| design.baseline_calls.get(file.baseline))
                .flatten()
                .or_else(|| baseline_calls.get(file.baseline));
            let before = baseline
                .get(file.baseline)
                .map(|source| {
                    combined(
                        file.baseline,
                        source.declarations,
                        before_calls.map(Vec::as_slice).unwrap_or_default(),
                    )
                })
                .transpose()?;
            let after = parsed
                .proposed
                .get(file.proposed)
                .map(|text| {
                    combined(
                        file.proposed,
                        text,
                        parsed
                            .proposed_calls
                            .get(file.proposed)
                            .map(Vec::as_slice)
                            .unwrap_or_default(),
                    )
                })
                .transpose()?;
            write_file(
                file.baseline,
                file.proposed,
                before.as_deref(),
                after.as_deref(),
                &mut patch,
            )?;
        }
        let mut document = Vec::new();
        let previous_sections = previous
            .map(|design| design.document.sections())
            .unwrap_or_default();
        for section in design.document.sections() {
            let before = previous_sections
                .iter()
                .find(|previous| previous.path == section.path)
                .map(|previous| previous.text.as_str())
                .filter(|text| !text.trim().is_empty());
            let after = (!section.text.trim().is_empty()).then_some(section.text.as_str());
            write_file(section.title, section.title, before, after, &mut document)?;
        }
        Ok(Self {
            files: String::from_utf8(patch)?,
            document: String::from_utf8(document)?,
            baseline_paths: introduced.into_iter().map(str::to_owned).collect(),
        })
    }
}

fn combined<'revision>(
    path: &str,
    text: &'revision str,
    calls: &[FunctionBody],
) -> Result<Cow<'revision, str>> {
    if calls.is_empty() {
        return Ok(Cow::Borrowed(text));
    }
    Ok(Cow::Owned(super::calls::combined(path, text, calls)?))
}

pub(crate) fn write_file(
    before_path: &str,
    after_path: &str,
    before: Option<&str>,
    after: Option<&str>,
    patch: &mut Vec<u8>,
) -> Result<()> {
    if before == after && before_path == after_path {
        return Ok(());
    }
    let diff = forge_diff::raw::compute_hunks(SourcePair {
        old: SourceVersion::new(
            before.unwrap_or_default().as_bytes().to_vec(),
            Representation::DisplayOnly,
        )?,
        new: SourceVersion::new(
            after.unwrap_or_default().as_bytes().to_vec(),
            Representation::DisplayOnly,
        )?,
    });
    let before_name = format!("a/{before_path}");
    let after_name = format!("b/{after_path}");
    forge_diff::unified::write_file_header(&before_name, &after_name, patch)?;
    if diff.hunks().is_empty() {
        if before.is_none() {
            patch.extend_from_slice(b"new file mode 100644\n");
        } else if after.is_none() {
            patch.extend_from_slice(b"deleted file mode 100644\n");
        }
    } else {
        forge_diff::unified::write_unified(
            &diff,
            if before.is_some() {
                &before_name
            } else {
                "/dev/null"
            },
            if after.is_some() {
                &after_name
            } else {
                "/dev/null"
            },
            3,
            patch,
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::{DeclarationFile, FunctionBehavior};

    #[test]
    fn revision_delta_pairs_renames_and_overlays_new_captures() -> Result<()> {
        let declaration = "fn save(value: u32);\n";
        let make_revision = |path: &str, behavior: &str| -> Result<DeclarationDesign> {
            let mut design = DeclarationDesign::default();
            design.baseline.insert(
                "original.rs".into(),
                DeclarationFile::new("original.rs", declaration.into(), "before".into(), &[])?,
            );
            design.moved.insert("original.rs".into(), path.into());
            design.parsed_insert(
                path,
                declaration.into(),
                vec![FunctionBody {
                    owner: "save".into(),
                    behavior: Some(FunctionBehavior::Change(behavior.into())),
                }],
            )?;
            Ok(design)
        };
        let before = make_revision("first.rs", "- return value\n+ return keep_old(value)")?;
        let before: PlanDocument = serde_json::from_value(serde_json::json!({
            "schema_version": 1, "version": 1, "plan_id": "plan", "title": "Revision",
            "overview": "Compare revisions", "design": before,
        }))?;
        let mut after = make_revision("second.rs", "- return value\n+ return keep_new(value)")?;
        let captured = "fn untouched();\n";
        after.baseline.insert(
            "captured.rs".into(),
            DeclarationFile::new("captured.rs", captured.into(), "captured".into(), &[])?,
        );
        after.parsed_insert("captured.rs", captured.into(), Vec::new())?;

        let delta = DeclarationDelta::between(Some(&before), &after)?;
        assert_eq!(delta.baseline_paths, BTreeSet::from(["captured.rs".into()]));
        assert!(
            delta.files.contains("a/first.rs b/second.rs"),
            "{}",
            delta.files
        );
        assert!(delta.files.contains("keep_old(value)") && delta.files.contains("keep_new(value)"));
        assert!(!delta.files.contains("captured.rs"));
        Ok(())
    }
}
