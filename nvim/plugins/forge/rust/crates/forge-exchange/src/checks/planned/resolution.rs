//! Match planned tests across all participating checks without interpreting adapter IDs.

use super::discovery::{DiscoveryResult, CheckDiscovery, SourceLocation};
use forge_checks::discovery::{DiscoverMode, TestItem, TestItemId};
use forge_plan::{PlanTestChange, PlanTestFile};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// Keep adapter-local identity qualified by its configured check.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct TestMatch {
    pub(super) check: String,
    pub(super) id: TestItemId,
    pub(super) name: String,
    pub(super) source: SourceLocation,
}

/// Bind one authored entry to a single resolution outcome.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct Resolution {
    pub(super) file: String,
    pub(super) name: String,
    pub(super) change: PlanTestChange,
    pub(super) outcome: Outcome,
}

impl Resolution {
    /// Explain unresolved entries and inferred ownership without claiming static execution evidence.
    pub(super) fn warning(&self) -> Option<String> {
        let problem = match &self.outcome {
            Outcome::Resolved(candidate) if candidate.source == SourceLocation::Unverified => format!(
                "matches {} in check {} without a source location; the source path is unverified",
                candidate.name, candidate.check,
            ),
            Outcome::Resolved(_) | Outcome::Absent => return None,
            Outcome::Problem(problem) => match problem {
                Problem::FileNotDiscovered => "no enabled test check discovered this file or a matching locationless case".into(),
                Problem::NotFound => "the file has an enabled test check, but the named test was not found".into(),
                Problem::Ambiguous(candidates) => format!(
                    "ambiguous across {}; qualify the name or disable an unintended check",
                    describe(candidates),
                ),
                Problem::DiscoveryFailed { check, message } => format!(
                    "check {check} could not establish its test discovery: {message}",
                ),
                Problem::StillPresent(candidates) => format!(
                    "planned removal still matches {}; exact discovery after implementation must prove absence",
                    describe(candidates),
                ),
                Problem::UnverifiedAbsence => "static discovery cannot verify removal; exact discovery is required after implementation".into(),
                Problem::InvalidTarget { target, reason } => format!("target {target:?}: {reason}"),
                Problem::Duplicate(candidate) => format!(
                    "duplicates another planned entry for {} in check {}",
                    candidate.id.as_str(), candidate.check,
                ),
            },
        };
        Some(format!(
            "planned test {} in {}: {problem}",
            self.name, self.file
        ))
    }
}

/// Presence, exact absence, and resolution problems are disjoint outcomes.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum Outcome {
    Resolved(TestMatch),
    Absent,
    Problem(Problem),
}

/// Preserve the reason a planned entry cannot yet be certified.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum Problem {
    #[serde(rename = "NoOwner")]
    FileNotDiscovered,
    NotFound,
    Ambiguous(Vec<TestMatch>),
    DiscoveryFailed { check: String, message: String },
    StillPresent(Vec<TestMatch>),
    UnverifiedAbsence,
    InvalidTarget { target: String, reason: String },
    Duplicate(TestMatch),
}

/// Match the planned tests against the saved discovery results.
///
/// A case's target restricts its candidates to the test check `config` resolves it to.
pub(super) fn resolve(
    planned: &[PlanTestFile],
    mode: DiscoverMode,
    discoveries: &[CheckDiscovery],
    config: &crate::checks::CheckConfig,
) -> Vec<Resolution> {
    let failure = discoveries
        .iter()
        .find_map(|saved| match saved.discovery() {
            DiscoveryResult::Failed { reason } => {
                Some((saved.check().to_owned(), reason.clone()))
            }
            DiscoveryResult::Available(discovery)
                if mode == DiscoverMode::Exact && discovery.mode() != DiscoverMode::Exact =>
            {
                Some((
                    saved.check().to_owned(),
                    format!(
                        "expected {mode:?} discovery, received {:?}",
                        discovery.mode()
                    ),
                ))
            }
            DiscoveryResult::Available(_) => None,
        });
    let mut cases = Vec::new();
    let mut discovered_files = std::collections::BTreeSet::new();
    for saved in discoveries {
        if let DiscoveryResult::Available(discovery) = saved.discovery() {
            let mut locations = saved.locations();
            let parents: BTreeMap<_, _> = discovery
                .items()
                .iter()
                .map(|item| (&item.id, item))
                .collect();
            for item in discovery.items() {
                let location = locations
                    .remove(&item.id)
                    .expect("every primary item has an indexed location");
                if let Some(path) = location.path() {
                    discovered_files.insert(path.to_owned());
                }
                if item.case {
                    cases.push(DiscoveredCase {
                        check: saved.check(),
                        item,
                        labels: label_chain(item, &parents),
                        mode: discovery.mode(),
                        source: location,
                    });
                }
            }
        }
    }
    let mut resolutions = Vec::new();
    for file in planned {
        for test in &file.cases {
            if mode == DiscoverMode::Static && test.change == PlanTestChange::New {
                continue;
            }
            let target = test.target.as_deref().map(|target| {
                config
                    .test_target(target)
                    .map(|definition| (target, definition))
            });
            let outcome = if let Some(Err(reason)) = &target {
                Outcome::Problem(Problem::InvalidTarget {
                    target: test.target.clone().unwrap_or_default(),
                    reason: reason.clone(),
                })
            } else if let Some((check, message)) = &failure {
                Outcome::Problem(Problem::DiscoveryFailed {
                    check: check.clone(),
                    message: message.clone(),
                })
            } else {
                let mut candidates = candidates(&cases, &file.file, &test.name);
                if let Some(Ok((_, definition))) = &target {
                    candidates.retain(|candidate| candidate.check == definition.id);
                }
                candidates
                    .sort_by(|left, right| (&left.check, &left.id).cmp(&(&right.check, &right.id)));
                if test.change == PlanTestChange::Removed {
                    if !candidates.is_empty() {
                        Outcome::Problem(Problem::StillPresent(candidates))
                    } else if mode == DiscoverMode::Exact && !discoveries.is_empty() {
                        Outcome::Absent
                    } else {
                        Outcome::Problem(Problem::UnverifiedAbsence)
                    }
                } else {
                    match candidates.as_slice() {
                        [candidate] => Outcome::Resolved(candidate.clone()),
                        [] if discovered_files.contains(&file.file) => {
                            Outcome::Problem(Problem::NotFound)
                        }
                        [] => Outcome::Problem(Problem::FileNotDiscovered),
                        _ => Outcome::Problem(Problem::Ambiguous(candidates)),
                    }
                }
            };
            resolutions.push(Resolution {
                file: file.file.clone(),
                name: test.name.clone(),
                change: test.change,
                outcome,
            });
        }
    }

    // Mark every conflicting entry, including the first, so array order cannot pick a winner.
    let mut claimants = BTreeMap::<(String, TestItemId), Vec<usize>>::new();
    for (index, resolution) in resolutions.iter().enumerate() {
        if let Outcome::Resolved(candidate) = &resolution.outcome {
            claimants
                .entry((candidate.check.clone(), candidate.id.clone()))
                .or_default()
                .push(index);
        }
    }
    for indices in claimants.values().filter(|indices| indices.len() > 1) {
        for &index in indices {
            let Outcome::Resolved(candidate) = &resolutions[index].outcome else {
                unreachable!()
            };
            resolutions[index].outcome = Outcome::Problem(Problem::Duplicate(candidate.clone()));
        }
    }
    resolutions
}

/// Retain one discovered case with the titles of its enclosing groups, outermost first.
struct DiscoveredCase<'discovery> {
    check: &'discovery str,
    item: &'discovery TestItem,
    labels: Vec<&'discovery str>,
    mode: DiscoverMode,
    source: SourceLocation,
}

/// Collect a case's own label after its ancestors' labels; validated trees have no cycles.
fn label_chain<'item>(
    item: &'item TestItem,
    parents: &BTreeMap<&TestItemId, &'item TestItem>,
) -> Vec<&'item str> {
    let mut labels = vec![item.label.as_str()];
    let mut parent = item.parent.as_ref();
    while let Some(ancestor) = parent.and_then(|id| parents.get(id)) {
        labels.push(ancestor.label.as_str());
        parent = ancestor.parent.as_ref();
    }
    labels.reverse();
    labels
}

/// Prefer file-owned cases globally, then permit locationless names only with exact discovery.
///
/// A case in the planned file also matches by its own label or by trailing group labels, so a
/// plan can name a test by the title its source declares rather than an adapter's full name.
fn candidates(cases: &[DiscoveredCase<'_>], file: &str, name: &str) -> Vec<TestMatch> {
    let qualified = |case: &&DiscoveredCase<'_>| {
        case.item
            .name
            .as_deref()
            .is_some_and(|found| names_match(found, name))
    };
    let located = cases
        .iter()
        .filter(|case| case.source.path() == Some(file))
        .filter(|case| qualified(case) || labels_match(&case.labels, name))
        .collect::<Vec<_>>();
    let chosen = if located.is_empty() {
        cases
            .iter()
            .filter(qualified)
            .filter(|case| case.source.path().is_none() && case.mode == DiscoverMode::Exact)
            .collect()
    } else {
        located
    };
    chosen
        .into_iter()
        .map(|case| TestMatch {
            check: case.check.into(),
            id: case.item.id.clone(),
            name: case
                .item
                .name
                .clone()
                .unwrap_or_else(|| case.item.label.clone()),
            source: case.source.clone(),
        })
        .collect()
}

/// Match a planned name against trailing group and case labels joined by a common separator.
fn labels_match(labels: &[&str], planned: &str) -> bool {
    (1..=labels.len()).any(|count| {
        let trailing = &labels[labels.len() - count..];
        [" > ", " ", "::"]
            .iter()
            .any(|separator| trailing.join(separator) == planned)
    })
}

/// Render qualified candidate identity without assigning semantics to the opaque item ID.
fn describe(candidates: &[TestMatch]) -> String {
    candidates
        .iter()
        .map(|candidate| format!("{} ({})", candidate.check, candidate.id.as_str()))
        .collect::<Vec<_>>()
        .join(", ")
}

/// Match qualified names only at complete namespace boundaries, never arbitrary suffixes.
fn names_match(discovered: &str, planned: &str) -> bool {
    discovered == planned
        || discovered
            .strip_suffix(planned)
            .is_some_and(|prefix| prefix.ends_with("::"))
        || planned
            .strip_suffix(discovered)
            .is_some_and(|prefix| prefix.ends_with("::"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_checks::discovery::Discovery;

    /// Configure the test check `test`, labelled `Vitest`, that case targets may name.
    fn config() -> crate::checks::CheckConfig {
        use forge_checks::*;
        CheckConfig {
            version: 2,
            definitions: vec![CheckDefinition {
                id: "test".into(),
                name: "Vitest".into(),
                category: CheckCategory::Test,
                enabled: true,
                auto: true,
                area: "tests".into(),
                trigger: CheckTrigger::AnyChange,
                scope: CheckScope::All,
                directory: ".".into(),
                runner: CheckRunner::Adapter(adapter::AdapterConfig::Script(
                    adapter::ScriptAdapterConfig {
                        command: vec!["unused".into()],
                    },
                )),
                depends_on: Vec::new(),
            }],
        }
    }

    /// Resolve against the fixture configuration.
    fn resolve(
        planned: &[PlanTestFile],
        mode: DiscoverMode,
        discoveries: &[CheckDiscovery],
    ) -> Vec<Resolution> {
        super::resolve(planned, mode, discoveries, &config())
    }

    /// Construct a discovered case with opaque identity and optional source ownership.
    fn item(id: &str, name: &str, path: Option<&str>) -> TestItem {
        TestItem {
            id: id.to_owned().try_into().unwrap(),
            parent: None,
            label: name.into(),
            case: true,
            name: Some(name.into()),
            path: path.map(str::to_owned),
            line: None,
        }
    }

    /// Construct one successful check discovery at the requested accuracy.
    fn discovery(check: &str, mode: DiscoverMode, items: Vec<TestItem>) -> CheckDiscovery {
        CheckDiscovery::new::<crate::ExchangeError>(
            check.into(),
            Ok(Discovery::new(items, mode).unwrap()),
        )
        .unwrap()
    }

    /// Preserve valid authored test grammar without exposing plan implementation fields.
    fn planned(entries: &[(&str, &str, PlanTestChange)]) -> Vec<PlanTestFile> {
        entries
            .iter()
            .map(|(file, name, change)| PlanTestFile {
                file: (*file).into(),
                cases: vec![forge_plan::design::test_selection::PlanTestCase {
                    name: (*name).into(),
                    change: *change,
                    target: None,
                    description: "scenario".into(),
                }],
            })
            .collect()
    }

    /// Check identities qualify equal adapter IDs, and a failed peer cannot hide ambiguity.
    #[test]
    fn cross_check_candidates_are_ambiguous_and_failures_block_partial_evidence() {
        let planned = planned(&[("tests.rs", "works", PlanTestChange::Modified)]);
        let mut discoveries = vec![
            discovery(
                "a",
                DiscoverMode::Exact,
                vec![item("same-id", "module::works", Some("tests.rs"))],
            ),
            discovery(
                "b",
                DiscoverMode::Exact,
                vec![item("same-id", "works", Some("tests.rs"))],
            ),
        ];
        let result = resolve(&planned, DiscoverMode::Exact, &discoveries);
        let Outcome::Problem(Problem::Ambiguous(candidates)) = &result[0].outcome else {
            panic!("ambiguous checks were selected")
        };
        assert_eq!(candidates.len(), 2);
        assert_eq!(describe(candidates), "a (same-id), b (same-id)");
        discoveries[1] = CheckDiscovery::new::<crate::ExchangeError>(
            "b".into(),
            Err(crate::checks::CheckRequestError::Worker(
                crate::error::rejected!("native list failed"),
            )),
        )
        .unwrap();
        let result = resolve(&planned, DiscoverMode::Exact, &discoveries);
        assert!(
            matches!(&result[0].outcome, Outcome::Problem(Problem::DiscoveryFailed { check, message }) if check == "b" && message.contains("native list failed"))
        );
    }

    /// Prefer known file ownership globally and use locationless names only in exact results.
    #[test]
    fn source_matching_respects_files_accuracy_and_namespace_boundaries() {
        let planned = planned(&[("tests.rs", "works", PlanTestChange::Reused)]);
        let discoveries = vec![
            discovery(
                "a",
                DiscoverMode::Exact,
                vec![
                    item("located", "module::works", Some("tests.rs")),
                    item("elsewhere", "works", Some("other.rs")),
                    item("substring", "notworks", Some("tests.rs")),
                ],
            ),
            discovery(
                "b",
                DiscoverMode::Exact,
                vec![item("generated", "works", None)],
            ),
        ];
        let result = resolve(&planned, DiscoverMode::Exact, &discoveries);
        assert!(
            matches!(&result[0].outcome, Outcome::Resolved(candidate) if candidate.id.as_str() == "located" && matches!(&candidate.source, SourceLocation::Exact { .. }))
        );
        let generated = vec![discovery(
            "b",
            DiscoverMode::Exact,
            vec![item("generated", "qualified::works", None)],
        )];
        let result = resolve(&planned, DiscoverMode::Exact, &generated);
        assert!(
            matches!(&result[0].outcome, Outcome::Resolved(candidate) if candidate.source == SourceLocation::Unverified)
        );
        assert!(result[0].warning().unwrap().contains("qualified::works"));
        assert!(matches!(
            &resolve(&planned, DiscoverMode::Static, &generated)[0].outcome,
            Outcome::Resolved(candidate) if candidate.source == SourceLocation::Unverified
        ));
        let static_items = vec![discovery(
            "b",
            DiscoverMode::Static,
            vec![item("generated", "works", None)],
        )];
        assert_eq!(
            resolve(&planned, DiscoverMode::Static, &static_items)[0].outcome,
            Outcome::Problem(Problem::FileNotDiscovered)
        );
        let mut file = item("file", "file", Some("tests.rs"));
        file.case = false;
        let check_discovery = vec![discovery("a", DiscoverMode::Static, vec![file])];
        assert_eq!(
            resolve(&planned, DiscoverMode::Static, &check_discovery)[0].outcome,
            Outcome::Problem(Problem::NotFound)
        );
    }

    /// Only complete exact discoveries can verify removal; static absence remains a warning.
    #[test]
    fn removal_requires_all_participating_exact_inventories() {
        let planned = planned(&[("tests.rs", "gone", PlanTestChange::Removed)]);
        let exact = vec![discovery("a", DiscoverMode::Exact, Vec::new())];
        assert_eq!(
            resolve(&planned, DiscoverMode::Exact, &exact)[0].outcome,
            Outcome::Absent
        );
        assert_eq!(
            resolve(&planned, DiscoverMode::Static, &exact)[0].outcome,
            Outcome::Problem(Problem::UnverifiedAbsence)
        );
        assert_eq!(
            resolve(&planned, DiscoverMode::Exact, &[])[0].outcome,
            Outcome::Problem(Problem::UnverifiedAbsence)
        );
        let static_items = vec![discovery("a", DiscoverMode::Static, Vec::new())];
        assert_eq!(
            resolve(&planned, DiscoverMode::Static, &static_items)[0].outcome,
            Outcome::Problem(Problem::UnverifiedAbsence)
        );
        assert!(matches!(
            &resolve(&planned, DiscoverMode::Exact, &static_items)[0].outcome,
            Outcome::Problem(Problem::DiscoveryFailed { .. })
        ));
        let present = vec![discovery(
            "a",
            DiscoverMode::Exact,
            vec![item("existing", "gone", None)],
        )];
        assert!(
            matches!(&resolve(&planned, DiscoverMode::Exact, &present)[0].outcome, Outcome::Problem(Problem::StillPresent(candidates)) if candidates.len() == 1)
        );
    }

    /// Construct a located group or case whose name joins its suite titles with spaces.
    fn titled(id: &str, parent: Option<&str>, label: &str, case: bool, path: &str) -> TestItem {
        TestItem {
            id: id.to_owned().try_into().unwrap(),
            parent: parent.map(|parent| parent.to_owned().try_into().unwrap()),
            label: label.into(),
            case,
            name: case.then(|| format!("money {label}")),
            path: Some(path.into()),
            line: None,
        }
    }

    /// A planned leaf title or trailing suite titles match inside the planned file only.
    #[test]
    fn leaf_and_suite_labels_resolve_within_the_planned_file() {
        let file = "tests/money.test.ts";
        let mut items = vec![
            titled(file, None, "money.test.ts", false, file),
            titled("money", Some(file), "money", false, file),
            titled("money > splits", Some("money"), "splits", true, file),
            titled("other.ts", None, "other.ts", false, "tests/other.ts"),
            titled(
                "other > rounds",
                Some("other.ts"),
                "rounds",
                true,
                "tests/other.ts",
            ),
        ];
        let exact =
            |items: &[TestItem]| vec![discovery("test", DiscoverMode::Exact, items.to_vec())];
        for name in ["splits", "money > splits", "money splits"] {
            let planned = planned(&[(file, name, PlanTestChange::New)]);
            assert!(
                matches!(&resolve(&planned, DiscoverMode::Exact, &exact(&items))[0].outcome,
                    Outcome::Resolved(candidate) if candidate.id.as_str() == "money > splits"),
                "{name} did not resolve"
            );
        }
        let elsewhere = planned(&[(file, "rounds", PlanTestChange::New)]);
        assert_eq!(
            resolve(&elsewhere, DiscoverMode::Exact, &exact(&items))[0].outcome,
            Outcome::Problem(Problem::NotFound)
        );
        items.push(titled("second", Some(file), "second", false, file));
        items.push(titled(
            "second > splits",
            Some("second"),
            "splits",
            true,
            file,
        ));
        let planned = planned(&[(file, "splits", PlanTestChange::New)]);
        assert!(matches!(
            &resolve(&planned, DiscoverMode::Exact, &exact(&items))[0].outcome,
            Outcome::Problem(Problem::Ambiguous(candidates)) if candidates.len() == 2
        ));
    }

    /// A target given as a test check's label selects that check's cases, as its ID does.
    #[test]
    fn a_target_label_selects_its_test_check() {
        let file = "tests/money.test.ts";
        let mut planned = planned(&[(file, "money splits", PlanTestChange::New)]);
        planned[0].cases[0].target = Some("Vitest".into());
        let discoveries = vec![discovery(
            "test",
            DiscoverMode::Exact,
            vec![item("money > splits", "money splits", Some(file))],
        )];
        assert!(matches!(
            &resolve(&planned, DiscoverMode::Exact, &discoveries)[0].outcome,
            Outcome::Resolved(candidate) if candidate.check == "test"
        ));
    }

    /// Report all duplicate entries and reject unknown targets rather than silently dropping them.
    #[test]
    fn duplicate_entries_and_unsupported_targets_are_not_execution_selections() {
        let mut planned = planned(&[
            ("tests.rs", "works", PlanTestChange::Modified),
            ("tests.rs", "module::works", PlanTestChange::Reused),
        ]);
        let discoveries = vec![discovery(
            "a",
            DiscoverMode::Exact,
            vec![item("case", "module::works", Some("tests.rs"))],
        )];
        let result = resolve(&planned, DiscoverMode::Exact, &discoveries);
        assert!(
            result
                .iter()
                .all(|result| matches!(&result.outcome, Outcome::Problem(Problem::Duplicate(_))))
        );
        planned.truncate(1);
        planned[0].cases[0].target = Some("legacy-binary".into());
        assert_eq!(
            resolve(&planned, DiscoverMode::Exact, &discoveries)[0].outcome,
            Outcome::Problem(Problem::InvalidTarget {
                target: "legacy-binary".into(),
                reason:
                    "the target names no configured test check; valid targets are `test` (Vitest)"
                        .into(),
            })
        );
    }
}
