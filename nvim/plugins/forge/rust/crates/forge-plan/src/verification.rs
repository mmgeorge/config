use crate::error::Result;
use crate::implementation_report::{FileDifference, ImplementationFile};
use forge_syntax::syntax::ConfigurationFormat;
use std::path::Path;
use super::conformance;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
/// Retains source identities and comparison findings without claiming behavioral proof.
pub struct SemanticProgress {
    pub matched: Vec<String>,
    pub missing: Vec<String>,
    pub different: Vec<String>,
    pub unverified: Vec<String>,
    pub warning: Vec<String>,
    pub source_digest: BTreeMap<String, String>,
}


/// Pair the expected contents with the current workspace source for one path.
pub struct FileComparison<'a> {
    pub path: &'a str,
    pub planned: bool,
    pub accepted: Option<String>,
    pub source: Option<&'a str>,
}

impl FileComparison<'_> {
    /// Derive progress and optional report differences from a single file pair.
    pub fn inspect(
        self,
        workspace: &Path,
        progress: &mut SemanticProgress,
        source_at: &impl Fn(&str) -> Result<Option<String>>,
        reporting: bool,
    ) -> Result<Option<FileDifference>> {
        let FileComparison {
            path,
            planned,
            accepted,
            source,
        } = self;
        let configuration = ConfigurationFormat::for_path(path).is_some();
        let mut file = ImplementationFile {
            path: path.into(),
            internal: Vec::new(),
            contract: Vec::new(),
        };
        match (accepted.as_deref(), source) {
            (None, None) => {
                progress.matched.push(path.into());
                return Ok(None);
            }
            (None, Some(_)) => {
                file.contract.push("Added file".into());
                if planned {
                    progress
                        .different
                        .push(format!("{path}: planned deletion still exists"));
                } else if configuration {
                    progress
                        .warning
                        .push(format!("{path}: additional configuration artifact"));
                }
            }
            (Some(_), None) => {
                file.contract.push("Removed file".into());
                if planned {
                    progress.missing.push(path.into());
                } else {
                    progress
                        .different
                        .push(format!("{path}: unplanned deletion"));
                }
            }
            (Some(expected), Some(source)) if configuration => {
                let differences = conformance::compare(path, expected, source)?;
                if let Some(message) = differences.first() {
                    progress.different.push(format!("{path}: {message}"));
                    file.contract.push("Configuration changed".into());
                } else if planned {
                    progress.matched.push(path.into());
                }
            }
            _ => {}
        }
        let compare_contract = source.is_some() && (!planned || accepted.is_some());
        if !reporting && (configuration || !compare_contract) {
            return Ok(None);
        }
        let implemented = source.map(|text| comparison_text(path, text)).transpose()?;
        if !configuration {
            let delta = conformance::delta(
                workspace,
                path,
                accepted.as_deref().unwrap_or(""),
                implemented.as_deref().unwrap_or(""),
                source_at,
            )?;
            if compare_contract {
                if planned && delta.changes.is_empty() {
                    progress.matched.push(path.into());
                }
                for change in &delta.changes {
                    progress
                        .different
                        .push(format!("{path}: {}", change.message));
                }
            }
            if reporting {
                file.internal = delta.internal;
                for change in delta.changes {
                    file.contract.push(if change.expected.is_empty() {
                        format!("Added {}", change.identity)
                    } else if change.actual.is_empty() {
                        format!("Removed {}", change.identity)
                    } else {
                        format!("{} → {}", change.expected.trim(), change.actual.trim())
                    });
                }
            }
        }
        if reporting
            && accepted != implemented
            && (!file.internal.is_empty() || !file.contract.is_empty())
        {
            return Ok(Some(FileDifference {
                file,
                accepted,
                implemented,
            }));
        }
        Ok(None)
    }
}

/// Keep full configuration contents and declaration-only source text.
pub fn comparison_text(path: &str, source: &str) -> Result<String> {
    if ConfigurationFormat::for_path(path).is_some() {
        return Ok(super::design_artifact::lf_line_endings(source));
    }
    Ok((*super::analysis::overview(path, source)?).clone())
}
