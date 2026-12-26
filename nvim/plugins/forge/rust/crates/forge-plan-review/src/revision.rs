use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet};

use crate::error::Result;
pub use forge_plan::revision::write_file;

use super::{DeclarationDesign, FunctionBody, PlanDocument};

/// Compares submitted declaration snapshots independently of their rendered review.
pub struct DeclarationDelta {
    pub files: String,
    pub document: String,
    pub baseline_paths: std::collections::BTreeSet<String>,
}

impl DeclarationDelta {
    /// Use the previous proposal as the baseline, or source declarations for the first submission.
    pub fn between(previous: Option<&PlanDocument>, design: &DeclarationDesign) -> Result<Self> {
        let previous = previous.map(|document| &document.design);
        let previous_parsed = previous.map(DeclarationDesign::parsed).transpose()?;
        let parsed = design.parsed()?;
        let captured = design
            .baseline
            .iter()
            .map(|(path, file)| (path.as_str(), file.text.as_str()));
        let mut baseline: BTreeMap<&str, &str> = match previous_parsed {
            Some(previous) => previous
                .proposed
                .iter()
                .map(|(path, text)| (path.as_str(), text.as_str()))
                .collect(),
            None => captured.collect(),
        };
        let mut introduced = BTreeSet::new();
        if let Some(previous) = previous {
            for (path, file) in &design.baseline {
                if !previous.baseline.contains_key(path)
                    && !previous.proposed_source.contains_key(path)
                {
                    baseline.insert(path.as_str(), file.text.as_str());
                    introduced.insert(path.as_str());
                }
            }
        }

        // Order changed files against proposed declarations and retained baseline dependencies.
        let mut source: BTreeMap<_, _> = parsed
            .proposed
            .iter()
            .map(|(path, text)| (path.as_str(), text.as_str()))
            .collect();
        for (&path, &declarations) in &baseline {
            source.entry(path).or_insert(declarations);
        }
        let paths = baseline
            .keys()
            .copied()
            .chain(design.proposed_source.keys().map(String::as_str))
            .collect::<BTreeSet<_>>();
        // A previous proposal compares as authored, so an edited behavior block counts as a change.
        let authored = |path: &str| {
            previous
                .and_then(|design| design.proposed_source.get(path))
                .map(String::as_str)
                .or_else(|| baseline.get(path).copied())
        };
        let files = paths
            .into_iter()
            .filter(|path| authored(path) != design.proposed_source.get(*path).map(String::as_str));

        let mut patch = Vec::new();
        for path in super::review_file_layout::order_files(&source, files, []) {
            let before_calls = previous_parsed.and_then(|parsed| parsed.proposed_calls.get(path));
            let before = baseline
                .get(path)
                .map(|declarations| {
                    combined(
                        path,
                        declarations,
                        before_calls.map(Vec::as_slice).unwrap_or_default(),
                    )
                })
                .transpose()?;
            let after = parsed
                .proposed
                .get(path)
                .map(|text| {
                    combined(
                        path,
                        text,
                        parsed
                            .proposed_calls
                            .get(path)
                            .map(Vec::as_slice)
                            .unwrap_or_default(),
                    )
                })
                .transpose()?;
            write_file(path, path, before.as_deref(), after.as_deref(), &mut patch)?;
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
