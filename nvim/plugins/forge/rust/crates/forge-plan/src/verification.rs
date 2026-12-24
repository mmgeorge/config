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
    #[serde(default)]
    pub declaration_changes: Vec<DeclarationMismatch>,
}

impl SemanticProgress {
    /// Report whether every comparable planned file satisfies the accepted target.
    pub fn conforms(&self) -> bool {
        self.missing.is_empty() && self.different.is_empty() && self.unverified.is_empty()
    }

    /// Return corrective findings without presenting warnings as mismatches.
    pub fn findings(&self) -> Vec<String> {
        self.missing
            .iter()
            .map(|path| format!("{path}: missing planned file"))
            .chain(self.different.iter().cloned())
            .chain(self.unverified.iter().cloned())
            .collect()
    }
}
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// States whether a manual check, or the Verify phase as a whole, passed, failed, or could not run.
pub enum VerificationStatus {
    Passed,
    Failed,
    Blocked,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
/// Holds a submitted Verify report: one result per manual check, the defects found, and the
/// overall status Harness derives from them.
pub struct VerificationReport {
    pub status: VerificationStatus,
    #[serde(default)]
    pub manual_checks: Vec<ManualCheckResult>,
    /// Cites the evidence behind the findings.
    #[serde(default, rename = "observed_in")]
    pub evidence: Vec<String>,
    #[serde(default)]
    pub findings: Vec<String>,
    #[serde(default)]
    pub reason: Option<String>,
    #[serde(default)]
    pub reuse_reason: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
/// Record a manual check result and references to the supporting evidence.
pub struct ManualCheckResult {
    /// Holds the accepted manual check text from `## Manual checks`.
    pub label: String,
    pub status: VerificationStatus,
    /// Describe the result of performing the check.
    pub note: String,
    /// Cites the tool results and passed checks that show the result.
    #[serde(default, rename = "observed_in")]
    pub evidence: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Retain a patch from the accepted declaration to the implementation.
pub struct DeclarationMismatch {
    pub path: String,
    pub name: String,
    pub diff: String,
    pub finding: String,
}
