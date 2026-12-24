//! Retain discovered cases and any additional source locations for a saved check.

#[cfg(any(test, feature = "test-fixtures"))]
use crate::checks::CheckRequestError;
use crate::error::{Result, ensure};
use forge_checks::discovery::{DiscoverMode, Discovery, TestItemId};
use serde::{Deserialize, Serialize};

/// Retain a discovery result without assigning execution evidence to an unavailable inventory.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum DiscoveryResult {
    Available(Discovery),
    Failed { reason: String },
}

/// Distinguish a skipped supplementary request from an attempted request's diagnostic.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
enum SupplementaryResult {
    NotRequested,
    Available(Discovery),
    Failed { reason: String },
}

/// Keep source provenance distinct from the exact inventory that proves a case exists.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) enum SourceLocation {
    Exact { path: String, line: Option<u32> },
    Static { path: String, line: Option<u32> },
    Unverified,
}

impl SourceLocation {
    /// Get the normalized source path without discarding its provenance.
    pub(super) fn path(&self) -> Option<&str> {
        match self {
            Self::Exact { path, .. } | Self::Static { path, .. } => Some(path),
            Self::Unverified => None,
        }
    }
}

/// Bind both inventories to one configured check; only the primary inventory defines existence.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "RawCheckDiscovery")]
pub(super) struct CheckDiscovery {
    check: String,
    discovery: DiscoveryResult,
    supplementary: SupplementaryResult,
}

impl CheckDiscovery {
    /// Build a fixture from the check's primary discovery result.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub(super) fn new<E: std::fmt::Display>(
        check: String,
        result: Result<Discovery, CheckRequestError<E>>,
    ) -> Result<Self> {
        RawCheckDiscovery {
            check,
            discovery: match result {
                Ok(discovery) => DiscoveryResult::Available(discovery),
                Err(error) => DiscoveryResult::Failed {
                    reason: format!("{error:#}"),
                },
            },
            supplementary: SupplementaryResult::NotRequested,
        }
        .try_into()
    }

    /// Get the configured check qualifying every item in both inventories.
    pub(super) fn check(&self) -> &str {
        &self.check
    }

    /// Get the primary test discovery result.
    pub(super) fn discovery(&self) -> &DiscoveryResult {
        &self.discovery
    }

    /// Retain supplementary source locations or their diagnostic.
    #[cfg(test)]
    pub(super) fn supplement<E: std::fmt::Display>(
        &mut self,
        result: Result<Discovery, CheckRequestError<E>>,
    ) {
        self.supplementary = match result {
            Ok(discovery) => SupplementaryResult::Available(discovery),
            Err(error) => SupplementaryResult::Failed {
                reason: format!("{error:#}"),
            },
        };
    }

    /// Index locations by authoritative item identity without adding static-only cases.
    pub(super) fn locations(&self) -> std::collections::BTreeMap<TestItemId, SourceLocation> {
        let DiscoveryResult::Available(primary) = &self.discovery else {
            return Default::default();
        };
        let mut locations = primary
            .items()
            .iter()
            .map(|item| {
                (
                    item.id.clone(),
                    match &item.path {
                        Some(path) => match primary.mode() {
                            DiscoverMode::Exact => SourceLocation::Exact {
                                path: path.clone(),
                                line: item.line,
                            },
                            DiscoverMode::Static => SourceLocation::Static {
                                path: path.clone(),
                                line: item.line,
                            },
                        },
                        None => SourceLocation::Unverified,
                    },
                )
            })
            .collect::<std::collections::BTreeMap<_, _>>();
        if let SupplementaryResult::Available(discovery) = &self.supplementary {
            let cases = primary
                .items()
                .iter()
                .filter(|item| item.case)
                .map(|item| &item.id)
                .collect::<std::collections::BTreeSet<_>>();
            for source in discovery
                .items()
                .iter()
                .filter(|item| item.case && cases.contains(&item.id))
            {
                if let Some(path) = &source.path
                    && let Some(location @ SourceLocation::Unverified) =
                        locations.get_mut(&source.id)
                {
                    *location = SourceLocation::Static {
                        path: path.clone(),
                        line: source.line,
                    };
                }
            }
        }
        locations
    }
}

/// Require a check name and a diagnostic for each saved discovery failure.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawCheckDiscovery {
    check: String,
    discovery: DiscoveryResult,
    supplementary: SupplementaryResult,
}

impl TryFrom<RawCheckDiscovery> for CheckDiscovery {
    type Error = crate::ExchangeError;

    /// Reject missing check identities and unusable diagnostics before resolving restored entries.
    fn try_from(raw: RawCheckDiscovery) -> Result<Self> {
        let RawCheckDiscovery {
            check,
            discovery,
            supplementary,
        } = raw;
        ensure!(!check.trim().is_empty(), "planned inventory check is empty");
        if let DiscoveryResult::Failed { reason } = &discovery {
            ensure!(
                !reason.trim().is_empty(),
                "planned inventory failure has no cause"
            );
        }
        if let SupplementaryResult::Failed { reason } = &supplementary {
            ensure!(
                !reason.trim().is_empty(),
                "supplementary discovery failure has no cause"
            );
        }
        Ok(Self {
            check,
            discovery,
            supplementary,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_checks::discovery::{DiscoverMode, TestItem};

    /// Construct a protocol item with independent identity, name, and source metadata.
    fn item(id: &str, name: &str, path: Option<&str>, line: Option<u32>) -> TestItem {
        TestItem {
            id: id.to_owned().try_into().unwrap(),
            parent: None,
            label: name.into(),
            case: true,
            name: Some(name.into()),
            path: path.map(str::to_owned),
            line,
        }
    }

    /// Join only equal case IDs within one check and preserve every exact location as returned.
    #[test]
    fn supplemental_locations_do_not_widen_or_replace_exact_inventory() {
        let primary = Discovery::new(
            vec![
                item("located", "works", Some("exact.rs"), None),
                item("missing", "works", None, None),
                item("same-name", "name_only", None, None),
                item("group-in-static", "case", None, None),
            ],
            DiscoverMode::Exact,
        )
        .unwrap();
        let mut discovery =
            CheckDiscovery::new::<crate::ExchangeError>("first".into(), Ok(primary)).unwrap();
        let mut group = item("group-in-static", "group", Some("wrong.rs"), Some(1));
        group.case = false;
        let extra = Discovery::new(
            vec![
                item("located", "works", Some("wrong.rs"), Some(9)),
                item(
                    "missing",
                    "different_display_name",
                    Some("static.rs"),
                    Some(4),
                ),
                item("different-id", "name_only", Some("wrong.rs"), Some(1)),
                item("static-only", "extra", Some("extra.rs"), Some(1)),
                group,
            ],
            DiscoverMode::Static,
        )
        .unwrap();
        discovery.supplement::<crate::ExchangeError>(Ok(extra));
        let locations = discovery.locations();
        let id = |id: &str| TestItemId::try_from(id.to_owned()).unwrap();
        assert_eq!(locations.len(), 4);
        assert_eq!(
            locations[&id("located")],
            SourceLocation::Exact {
                path: "exact.rs".into(),
                line: None
            }
        );
        assert_eq!(
            locations[&id("missing")],
            SourceLocation::Static {
                path: "static.rs".into(),
                line: Some(4)
            }
        );
        assert_eq!(locations[&id("same-name")], SourceLocation::Unverified);
        assert_eq!(
            locations[&id("group-in-static")],
            SourceLocation::Unverified
        );
        let peer = CheckDiscovery::new::<crate::ExchangeError>(
            "second".into(),
            Ok(Discovery::new(
                vec![item("missing", "works", None, None)],
                DiscoverMode::Exact,
            )
            .unwrap()),
        )
        .unwrap();
        assert_eq!(peer.locations()[&id("missing")], SourceLocation::Unverified);
    }

    /// Failed supplementation stays diagnostic while exact discovery remains available.
    #[test]
    fn failed_supplementation_preserves_primary_cases_and_actual_cause() {
        let primary = Discovery::new(
            vec![item("missing", "works", None, None)],
            DiscoverMode::Exact,
        )
        .unwrap();
        let mut discovery =
            CheckDiscovery::new::<crate::ExchangeError>("tests".into(), Ok(primary)).unwrap();
        discovery.supplement(Err(CheckRequestError::Worker(
            crate::error::rejected!("native static list unavailable").context("read source index"),
        )));
        let SupplementaryResult::Failed { reason: diagnostic } = &discovery.supplementary else {
            panic!("expected a retained discovery failure")
        };
        assert!(diagnostic.contains("read source index"));
        assert!(diagnostic.contains("native static list unavailable"));
        assert_eq!(discovery.locations().len(), 1);
    }

    /// Rejected discoveries must identify the check and explain the failure.
    #[test]
    fn saved_discovery_rejects_an_empty_check_or_missing_failure_cause() {
        let empty = Discovery::new(Vec::new(), DiscoverMode::Exact).unwrap();
        assert!(
            CheckDiscovery::new::<crate::ExchangeError>(String::new(), Ok(empty.clone()))
                .is_err()
        );
        let invalid = RawCheckDiscovery {
            check: "tests".into(),
            discovery: DiscoveryResult::Available(empty),
            supplementary: SupplementaryResult::Failed {
                reason: String::new(),
            },
        };
        assert!(CheckDiscovery::try_from(invalid).is_err());
    }
}
