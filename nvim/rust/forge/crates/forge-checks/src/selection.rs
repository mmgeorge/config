use super::{CheckConfig, CheckScope, explicit::ScopeBinding};
use crate::error::{Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
/// Selects coverage without allowing the caller to replace configured commands.
pub enum CheckSelection {
    #[default]
    All,
    Inputs {
        inputs: super::CheckInputValues,
    },
    Files {
        files: Vec<String>,
    },
    Tests {
        tests: super::adapter::TestSelection,
    },
    Paths {
        paths: super::adapter::PathSelection,
    },
    /// One explicitly configured invocation, retained with its run.
    Explicit {
        invocation: super::explicit::Invocation,
    },
}

impl CheckSelection {
    /// Canonicalizes repeated selectors and rejects paths outside the project.
    pub fn normalize(&mut self) -> Result<()> {
        match self {
            Self::All => {}
            Self::Inputs { .. } => {}
            Self::Explicit { invocation } => invocation.select.validate()?,
            Self::Tests { tests } => tests.normalize()?,
            Self::Paths { paths } => paths.normalize()?,
            Self::Files { files } => {
                for file in files.iter() {
                    super::config::relative_path(file)?;
                }
                files.sort();
                files.dedup();
            }
        }
        Ok(())
    }

    pub fn empty(&self) -> bool {
        match self {
            Self::All => false,
            Self::Inputs { .. } => false,
            Self::Files { files } => files.is_empty(),
            Self::Tests { .. } => false,
            Self::Paths { .. } => false,
            Self::Explicit { .. } => false,
        }
    }

    /// Recognize no applicable work in an implicit default without changing explicit all semantics.
    pub fn default_empty(&self) -> bool {
        match self {
            Self::Tests { tests } => tests.is_all(),
            Self::Paths { paths } => paths.paths.is_empty(),
            Self::All | Self::Inputs { .. } | Self::Files { .. } | Self::Explicit { .. } => {
                self.empty()
            }
        }
    }
}

impl From<super::explicit::Invocation> for RunRequest {
    /// Preserve the requested operation and scope through owner admission.
    fn from(invocation: super::explicit::Invocation) -> Self {
        let purpose = if invocation.operation == super::explicit::Operation::Fix {
            super::CheckPurpose::Prepare
        } else {
            super::CheckPurpose::Verify
        };
        let name = invocation.check.clone();
        Self::Selected(SelectedChecks {
            purpose,
            ids: vec![name.clone()],
            include: Vec::new(),
            selections: BTreeMap::from([(name, CheckSelection::Explicit { invocation })]),
        })
    }
}

#[derive(Clone, Debug, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
/// Runs one saved check, with at most one explicit coverage override.
pub struct CheckRunRequest {
    pub check: CheckNames,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub inputs: Option<super::CheckInputValues>,
    /// Explicit adapter item IDs and affected paths; empty arrays select all tests.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tests: Option<super::adapter::TestSelection>,
    /// Explicit paths for a diagnostic or formatting adapter; empty selects all.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub paths: Option<Vec<String>>,
    /// Request format apply or lint fix instead of read-only verification.
    #[serde(default)]
    pub apply: bool,
    #[serde(default)]
    pub all: bool,
}

#[derive(Clone, Debug, Deserialize, JsonSchema, Serialize)]
#[serde(untagged)]
pub enum CheckNames {
    One(String),
    Many(Vec<String>),
}

impl TryFrom<CheckRunRequest> for RunRequest {
    type Error = crate::CheckError;

    fn try_from(request: CheckRunRequest) -> Result<Self> {
        let names = match request.check {
            CheckNames::One(name) => vec![name],
            CheckNames::Many(names) => names,
        };
        ensure!(
            !names.is_empty() && names.iter().all(|name| !name.is_empty()),
            "check is required"
        );
        ensure!(
            usize::from(request.inputs.is_some())
                + usize::from(request.tests.is_some())
                + usize::from(request.paths.is_some())
                + usize::from(request.all)
                <= 1,
            "choose inputs, tests, paths, or all, not more than one"
        );
        let selection = if let Some(inputs) = request.inputs {
            Some(CheckSelection::Inputs { inputs })
        } else if let Some(tests) = request.tests {
            Some(CheckSelection::Tests { tests })
        } else if let Some(paths) = request.paths {
            Some(CheckSelection::Paths {
                paths: super::adapter::PathSelection { paths },
            })
        } else if request.all {
            Some(CheckSelection::All)
        } else {
            None
        };
        let mut result = RunRequestWire {
            ids: names.clone(),
            apply: request.apply,
            ..RunRequestWire::default()
        };
        if let Some(mut selection) = selection {
            selection.normalize()?;
            ensure!(
                !selection.empty(),
                "explicit check selection cannot be empty"
            );
            for name in names {
                result.selections.insert(name, selection.clone());
            }
        }
        Self::try_from(result)
    }
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(try_from = "RunRequestWire", into = "RunRequestWire")]
#[schemars(with = "RunRequestWire")]
pub enum RunRequest {
    All,
    Selected(SelectedChecks),
}

#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SelectedChecks {
    #[serde(default)]
    pub purpose: super::CheckPurpose,
    #[serde(default)]
    pub ids: Vec<String>,
    #[serde(default)]
    /// Additional explicitly requested check IDs.
    pub include: Vec<String>,
    #[serde(default)]
    pub selections: BTreeMap<String, CheckSelection>,
}

#[derive(Clone, Debug, Default, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
/// Specify a check run before validating the combination of explicit and implicit targets.
pub struct RunRequestWire {
    #[serde(default)]
    pub apply: bool,
    #[serde(default)]
    pub all: bool,
    #[serde(default)]
    pub ids: Vec<String>,
    #[serde(default)]
    pub include: Vec<String>,
    #[serde(default)]
    pub selections: BTreeMap<String, CheckSelection>,
}

impl TryFrom<RunRequestWire> for RunRequest {
    type Error = crate::CheckError;

    fn try_from(request: RunRequestWire) -> Result<Self> {
        if request.all {
            ensure!(
                request.ids.is_empty()
                    && request.include.is_empty()
                    && request.selections.is_empty()
                    && !request.apply,
                "choose all checks or explicit selections, not both"
            );
            Ok(Self::All)
        } else {
            ensure!(
                !request.apply || (!request.ids.is_empty() && request.include.is_empty()),
                "apply requires explicitly named checks"
            );
            Ok(Self::Selected(SelectedChecks {
                purpose: if request.apply {
                    super::CheckPurpose::Prepare
                } else {
                    super::CheckPurpose::Verify
                },
                ids: request.ids,
                include: request.include,
                selections: request.selections,
            }))
        }
    }
}

impl From<RunRequest> for RunRequestWire {
    fn from(request: RunRequest) -> Self {
        match request {
            RunRequest::All => Self {
                all: true,
                ..Self::default()
            },
            RunRequest::Selected(selection) => Self {
                apply: selection.purpose == super::CheckPurpose::Prepare,
                all: false,
                ids: selection.ids,
                include: selection.include,
                selections: selection.selections,
            },
        }
    }
}

impl Default for RunRequest {
    fn default() -> Self {
        Self::Selected(SelectedChecks::default())
    }
}

impl std::ops::Deref for RunRequest {
    type Target = SelectedChecks;

    fn deref(&self) -> &Self::Target {
        static EMPTY: SelectedChecks = SelectedChecks {
            purpose: super::CheckPurpose::Verify,
            ids: Vec::new(),
            include: Vec::new(),
            selections: BTreeMap::new(),
        };
        match self {
            Self::All => &EMPTY,
            Self::Selected(selection) => selection,
        }
    }
}

impl RunRequest {
    pub fn is_all(&self) -> bool {
        matches!(self, Self::All)
    }
    /// Resolve category defaults from the task's changed paths and explicit adapter selectors.
    pub fn selections(
        &self,
        config: &CheckConfig,
        inventory: &super::ChangeInventory,
    ) -> Result<BTreeMap<String, CheckSelection>> {
        let known: BTreeSet<_> = config
            .definitions
            .iter()
            .map(|definition| definition.id.as_str())
            .collect();
        ensure!(
            self.ids.iter().all(|id| known.contains(id.as_str())),
            "unknown check id"
        );
        ensure!(
            self.selections
                .keys()
                .all(|id| known.contains(id.as_str())
                    && (self.ids.is_empty() || self.ids.contains(id))),
            "selection is outside the requested checks"
        );
        let mut result = BTreeMap::new();
        for definition in &config.definitions {
            if !self.ids.is_empty() && !self.ids.contains(&definition.id) {
                continue;
            }
            if !definition.enabled {
                result.insert(definition.id.clone(), CheckSelection::All);
                continue;
            }
            let mut selection = if self.is_all() {
                CheckSelection::All
            } else if let Some(selection) = self.selections.get(&definition.id) {
                selection.clone()
            } else {
                match definition.scope {
                    CheckScope::All => CheckSelection::All,
                    CheckScope::Paths | CheckScope::Tests => {
                        ensure!(
                            inventory.tracked(),
                            "{} requires declared inputs or full context outside a task execution",
                            definition.id
                        );
                        let paths = inventory
                            .files()
                            .iter()
                            .filter(|file| definition.trigger.matches_path(file))
                            .cloned()
                            .collect();
                        match definition.scope {
                            CheckScope::Tests => CheckSelection::Tests {
                                tests: super::adapter::TestSelection {
                                    ids: Vec::new(),
                                    affected: paths,
                                },
                            },
                            CheckScope::Paths if definition.runner.command().is_some() => {
                                CheckSelection::Files { files: paths }
                            }
                            CheckScope::Paths => CheckSelection::Paths {
                                paths: super::adapter::PathSelection { paths },
                            },
                            CheckScope::All => {
                                unreachable!("all scope is handled before path selection")
                            }
                        }
                    }
                }
            };
            selection.normalize()?;
            match (&definition.runner, &selection) {
                (
                    super::CheckRunner::Command(_),
                    CheckSelection::Tests { .. } | CheckSelection::Paths { .. },
                ) => {
                    crate::error::bail!(
                        "{}: structured selection requires an adapter",
                        definition.id
                    )
                }
                (super::CheckRunner::Adapter(_), CheckSelection::Inputs { .. }) => {
                    crate::error::bail!(
                        "{}: adapter checks require tests or all, not custom inputs",
                        definition.id
                    )
                }
                (super::CheckRunner::Adapter(_), CheckSelection::Files { .. }) => {
                    crate::error::bail!(
                        "{}: adapter checks require tests, paths, or all",
                        definition.id
                    )
                }
                _ => {}
            }
            match (&selection, definition.category) {
                (CheckSelection::Tests { .. }, category)
                    if matches!(definition.runner, super::CheckRunner::Adapter(_))
                        && category != super::CheckCategory::Test =>
                {
                    crate::error::bail!(
                        "{}: test selection requires the test category",
                        definition.id
                    )
                }
                (
                    CheckSelection::Paths { .. },
                    super::CheckCategory::Test | super::CheckCategory::Custom,
                ) => crate::error::bail!(
                    "{}: paths selection requires a path-category adapter",
                    definition.id
                ),
                _ => {}
            }
            result.insert(definition.id.clone(), selection);
        }
        Ok(result)
    }
}
