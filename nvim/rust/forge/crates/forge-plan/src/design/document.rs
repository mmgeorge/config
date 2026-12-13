use anyhow::{Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// Defines one reviewer-visible section in the rendered plan.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanSection {
    Title,
    Objective,
    Requirements,
    Background,
    Decisions,
    Design,
    Flows,
    Overview,
    Verification,
    AutomatedVerification,
    ManualVerification,
    Usage,
    Diagrams,
    ObjectModel,
    Files,
    Dependencies,
    Tasks,
    Tests,
    Assumptions,
}

/// Select the test coverage requested by the reviewer for one plan.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanTestScope {
    /// Run the required-present planned tests owned by the check.
    #[default]
    Planned,
    /// Run every test while still enforcing each planned test's outcome.
    WholeSuite,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Owns the reviewed intent and implementation guidance that the `plan:` artifacts project.
pub struct DesignDocument {
    /// Submitted overview Markdown. Older revisions carry their narrative in the fields below.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub overview_markdown: Option<String>,
    /// States the requested outcome and scope.
    pub objective: String,
    /// Illustrates successful use when an observable interaction clarifies the change.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub usage: Option<String>,
    /// Records key acceptance criteria when they need a separate review section.
    pub requirements: Vec<String>,
    /// Describes inspected existing behavior and integration points needed by a new implementer.
    pub background: String,
    /// Preserves consequential choices and the reasons for selecting them.
    pub decisions: Vec<DesignDecision>,
    /// Explains the proposed solution and ownership boundaries.
    pub design: String,
    /// Holds the runtime flows as the Markdown of `plan:flows.md`: one `## Title` heading per
    /// flow with a short description and a Mermaid diagram.
    #[serde(default)]
    pub flows: String,
    /// Lists the manual checks Verify performs after automated checks pass, from
    /// `## Manual checks`.
    pub manual_checks: Vec<String>,
    /// Inventories changed and reused tests by file, independently of source language.
    pub tests: Vec<crate::test_selection::PlanTestFile>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// Adds configured checks explicitly, independently of automatic triggers.
    pub checks: Vec<String>,
    /// Ordered, explicit commands to execute during Checking.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub check_invocations: Vec<forge_checks::explicit::Invocation>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// Exclude these checks from this plan, including planned test discovery.
    pub disabled_checks: Vec<String>,
    /// Retain reviewer-owned test coverage choices independently of project defaults.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub test_scopes: BTreeMap<String, PlanTestScope>,
    /// Ordered, authored comments anchored to the declaration diff.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub walkthrough: Vec<DesignWalkthroughComment>,
}

/// One read-only step in the plan's declaration review.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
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
    /// Applies plan-only choices, enabling prerequisites and disabling dependent checks together.
    pub fn set_checks(
        &mut self,
        config: &forge_checks::CheckConfig,
        changes: &std::collections::BTreeMap<String, bool>,
        test_scopes: &BTreeMap<String, PlanTestScope>,
    ) -> Result<()> {
        ensure!(
            !changes.is_empty() || !test_scopes.is_empty(),
            "select at least one check"
        );
        Self::validate_test_scopes(config, test_scopes)?;
        for (id, enabled) in changes {
            let check = config
                .definitions
                .iter()
                .find(|check| &check.id == id)
                .ok_or_else(|| anyhow::anyhow!("unknown planned check: {id}"))?;
            ensure!(
                !enabled || check.enabled,
                "configured check is disabled: {id}"
            );
        }
        let mut resolved = changes.clone();
        loop {
            let mut added = false;
            for check in &config.definitions {
                if resolved.get(&check.id) == Some(&true) {
                    for dependency in &check.depends_on {
                        ensure!(
                            resolved.get(dependency) != Some(&false),
                            "conflicting choices for prerequisite {dependency}"
                        );
                        ensure!(
                            config
                                .definitions
                                .iter()
                                .any(|candidate| &candidate.id == dependency && candidate.enabled),
                            "configured prerequisite is disabled: {dependency}"
                        );
                        added |= resolved.insert(dependency.clone(), true).is_none();
                    }
                }
                if check
                    .depends_on
                    .iter()
                    .any(|dependency| resolved.get(dependency) == Some(&false))
                {
                    ensure!(
                        resolved.get(&check.id) != Some(&true),
                        "conflicting choices for dependent {}",
                        check.id
                    );
                    added |= resolved.insert(check.id.clone(), false).is_none();
                }
            }
            if !added {
                break;
            }
        }
        for (id, enabled) in resolved {
            self.checks.retain(|selected| selected != &id);
            self.disabled_checks.retain(|selected| selected != &id);
            if enabled {
                self.checks.push(id);
            } else {
                self.disabled_checks.push(id);
            }
        }
        self.test_scopes.extend(test_scopes.clone());
        self.validate()
    }

    /// Reject stale coverage choices without dropping the reviewer's authored setting.
    pub fn validate_test_scopes(
        config: &forge_checks::CheckConfig,
        scopes: &BTreeMap<String, PlanTestScope>,
    ) -> Result<()> {
        for id in scopes.keys() {
            ensure!(
                config.definitions.iter().any(|check| &check.id == id
                    && check.category == forge_checks::CheckCategory::Test
                    && matches!(check.runner, forge_checks::CheckRunner::Adapter(_))),
                "test scope requires an existing test adapter check: {id}"
            );
        }
        Ok(())
    }

    /// Projects metadata into one shared order for review, revision diffs, and section reads.
    pub fn sections(&self) -> Vec<DesignSection> {
        let mut sections = match &self.overview_markdown {
            Some(markdown) => vec![DesignSection {
                path: "overview_markdown",
                title: "Overview",
                section: PlanSection::Overview,
                text: markdown.clone(),
            }],
            None => self.legacy_overview_sections(),
        };
        sections.extend([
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
        ]);
        if self.overview_markdown.is_none() {
            sections.push(DesignSection {
                path: "verification",
                title: "Verification",
                section: PlanSection::ManualVerification,
                text: self
                    .manual_checks
                    .iter()
                    .map(|item| format!("- {item}"))
                    .collect::<Vec<_>>()
                    .join("\n"),
            });
        }
        sections
    }

    /// Project the fixed narrative fields of a revision saved before authored overview rendering.
    fn legacy_overview_sections(&self) -> Vec<DesignSection> {
        vec![
            DesignSection {
                path: "objective",
                title: "Objective",
                section: PlanSection::Objective,
                text: self.objective.clone(),
            },
            DesignSection {
                path: "usage",
                title: "Usage",
                section: PlanSection::Usage,
                text: self.usage.clone().unwrap_or_default(),
            },
            DesignSection {
                path: "requirements",
                title: "Requirements",
                section: PlanSection::Requirements,
                text: self
                    .requirements
                    .iter()
                    .map(|requirement| format!("- {}", requirement.replace('\n', "\n  ")))
                    .collect::<Vec<_>>()
                    .join("\n"),
            },
            DesignSection {
                path: "background",
                title: "Background",
                section: PlanSection::Background,
                text: self.background.clone(),
            },
            DesignSection {
                path: "decisions",
                title: "Decisions",
                section: PlanSection::Decisions,
                text: self
                    .decisions
                    .iter()
                    .map(|decision| {
                        format!(
                            "- **{}** {}",
                            decision
                                .decision
                                .split_whitespace()
                                .collect::<Vec<_>>()
                                .join(" "),
                            decision
                                .rationale
                                .split_whitespace()
                                .collect::<Vec<_>>()
                                .join(" ")
                        )
                    })
                    .collect::<Vec<_>>()
                    .join("\n"),
            },
            DesignSection {
                path: "design",
                title: "Design",
                section: PlanSection::Design,
                text: self.design.clone(),
            },
        ]
    }

    /// Validate metadata while allowing incomplete drafts.
    pub fn validate(&self) -> Result<()> {
        ensure!(
            self.test_scopes.keys().all(|id| !id.is_empty()),
            "invalid test scope check id"
        );
        ensure!(
            self.checks.iter().all(|id| !id.is_empty()),
            "invalid planned check id"
        );
        ensure!(
            self.disabled_checks.iter().all(|id| !id.is_empty()),
            "invalid disabled plan checks"
        );
        ensure!(
            self.checks
                .iter()
                .all(|id| !self.disabled_checks.contains(id)),
            "plan check cannot be enabled and disabled"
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

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Records one consequential design choice and its justification.
pub struct DesignDecision {
    /// Names the selected approach.
    pub decision: String,
    /// Explains the constraints or tradeoffs that justify the choice.
    pub rationale: String,
}

/// Associates projected metadata with its canonical edit and navigation identity.
pub struct DesignSection {
    pub path: &'static str,
    pub title: &'static str,
    pub section: PlanSection,
    pub text: String,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Preserve disabled Whole-suite choices and reject stale keys without mutating the document.
    #[test]
    fn test_scopes_are_review_owned_and_require_test_adapters() -> Result<()> {
        let mut tests =
            crate::design::review_check("tests", "tests", forge_checks::CheckCategory::Test);
        tests.enabled = false;
        let config = forge_checks::CheckConfig {
            version: 2,
            definitions: vec![
                crate::design::review_check(
                    "custom",
                    "custom",
                    forge_checks::CheckCategory::Custom,
                ),
                tests,
            ],
        };
        let scopes = BTreeMap::from([("tests".into(), PlanTestScope::WholeSuite)]);
        let mut document = DesignDocument::default();
        document.set_checks(&config, &BTreeMap::new(), &scopes)?;
        assert!(document.checks.is_empty());
        assert_eq!(document.test_scopes, scopes);
        let restored: DesignDocument = serde_json::from_value(serde_json::to_value(&document)?)?;
        assert_eq!(restored, document);
        let mut design = crate::DeclarationDesign {
            document: document.clone(),
            ..Default::default()
        };
        let parsed = crate::design_artifact::parse_authored("Scope", &design, &config)?;
        assert_eq!(parsed.document.test_scopes, scopes);
        let mut snapshot = forge_checks::ConfigSnapshot {
            digest: "legacy-checks".into(),
            config: config.clone(),
            helper_digest: BTreeMap::new(),
            explicit: None,
        };
        let test_check = snapshot
            .config
            .definitions
            .iter_mut()
            .find(|check| check.id == "tests")
            .unwrap();
        test_check.enabled = true;
        test_check.auto = false;
        design.check_configuration = Some(snapshot);
        let option = design
            .check_options()?
            .into_iter()
            .find(|option| option.id == "tests")
            .unwrap();
        assert!(option.enabled);
        design.document.disabled_checks.push("tests".into());
        let option = design
            .check_options()?
            .into_iter()
            .find(|option| option.id == "tests")
            .unwrap();
        assert!(!option.enabled);
        for id in ["custom", "missing"] {
            assert!(
                document
                    .set_checks(
                        &config,
                        &BTreeMap::new(),
                        &BTreeMap::from([(id.into(), PlanTestScope::WholeSuite)])
                    )
                    .is_err()
            );
            assert_eq!(document, restored);
        }
        let mut legacy = serde_json::to_value(&document)?;
        legacy.as_object_mut().unwrap().remove("test_scopes");
        assert!(
            serde_json::from_value::<DesignDocument>(legacy)?
                .test_scopes
                .is_empty()
        );
        Ok(())
    }
}
