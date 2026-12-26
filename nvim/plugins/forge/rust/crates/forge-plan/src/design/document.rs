use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};

/// Defines one reviewer-visible section in the rendered plan.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanSection {
    Overview,
    Flows,
    Files,
    Tests,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Own the reviewed intent and implementation guidance rendered in the plan artifacts.
pub struct DesignDocument {
    /// Markdown of `plan:overview.md`, including the `## Manual checks` section.
    pub overview: String,
    /// Holds the runtime flows as the Markdown of `plan:flows.md`: one `## Title` heading per
    /// flow with a short description and a Mermaid diagram.
    #[serde(default)]
    pub flows: String,
    /// Inventories changed and reused tests by file, independently of source language.
    pub tests: Vec<crate::test_selection::PlanTestFile>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// Adds configured checks explicitly, independently of automatic triggers.
    pub checks: Vec<String>,
    /// Ordered, explicit commands to execute during Checking.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub check_invocations: Vec<forge_checks::explicit::Invocation>,
    /// Ordered, authored comments anchored to the declaration diff.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub walkthrough: Vec<DesignWalkthroughComment>,
}

/// One read-only step in the plan's declaration review.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DesignWalkthroughComment {
    /// Repository-relative review path.
    pub path: String,
    /// Qualified declaration name that anchors the comment.
    pub symbol: String,
    /// Plain-text label displayed in the walkthrough frame's top border.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub title: Option<String>,
    /// Markdown displayed after the declaration and before its pseudocode.
    pub comment: String,
}

impl DesignDocument {
    /// List sections in the order shared by review, revision diffs, and section reads.
    pub fn sections(&self) -> Vec<DesignSection> {
        vec![
            DesignSection {
                path: "overview",
                title: "Overview",
                section: PlanSection::Overview,
                text: self.overview.clone(),
            },
            DesignSection {
                path: "flows",
                title: "Flows",
                section: PlanSection::Flows,
                text: self.flows.trim_end_matches('\n').to_owned(),
            },
            DesignSection {
                path: "tests",
                title: "Tests",
                section: PlanSection::Tests,
                text: crate::test_selection::text(&self.tests),
            },
        ]
    }

    /// List the actions Verify performs by hand after automated checks pass.
    pub fn manual_checks(&self) -> Vec<String> {
        crate::design_artifact::manual_checks(&self.overview)
    }

    /// Validate metadata while allowing incomplete drafts.
    pub fn validate(&self) -> Result<()> {
        ensure!(
            self.checks.iter().all(|id| !id.is_empty()),
            "invalid planned check id"
        );
        crate::test_selection::validate(&self.tests)?;
        for step in &self.walkthrough {
            ensure!(
                !step.path.trim().is_empty() && !step.path.contains('\0'),
                "walkthrough path must contain text and no NUL bytes"
            );
            ensure!(
                !step.comment.trim().is_empty() && !step.comment.contains('\0'),
                "walkthrough comment must contain text and no NUL bytes"
            );
            ensure!(
                !step.symbol.trim().is_empty() && !step.symbol.contains('\0'),
                "walkthrough symbol must contain text and no NUL bytes"
            );
        }
        for section in self
            .sections()
            .into_iter()
            .filter(|section| matches!(section.path, "flows" | "tests" | "checks"))
        {
            ensure!(
                !section.text.contains('\0'),
                "plan {} contains a NUL byte",
                section.path
            );
        }
        Ok(())
    }
}

/// Associates display metadata with its canonical edit and navigation identity.
pub struct DesignSection {
    pub path: &'static str,
    pub title: &'static str,
    pub section: PlanSection,
    pub text: String,
}
