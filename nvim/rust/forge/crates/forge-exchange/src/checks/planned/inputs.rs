//! Freeze planned ownership decisions independently of later configuration changes.

use crate::checks::CheckCategory;
use crate::checks::model::CheckRunContext;
use crate::checks::verification::ResolutionRequirements;
use crate::error::{Result, ensure};
use forge_checks::DiscoveryInputs;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// Bind source, configuration, task and reviewer choices, and run ownership.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "RawInputs")]
pub struct ResolutionInputs {
    source_snapshot: String,
    discovery: DiscoveryInputs,
    context: CheckRunContext,
    test_scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    verification: ResolutionRequirements,
}

impl ResolutionInputs {
    /// Bind discovery to the run rather than the contents of the checkout.
    pub fn capture(
        session_id: &str,
        workspace: &std::path::Path,
        run: &crate::checks::PreparedCheckRun,
        discovery: DiscoveryInputs,
        test_scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    ) -> Result<Self> {
        let verification = ResolutionRequirements::capture(session_id, workspace, &run.id)?;
        RawInputs {
            // Older records use a checkpoint ID in this field. It only correlates the
            // retained input and resolution, so new records use the run ID directly.
            source_snapshot: run.id.clone(),
            discovery,
            context: run.context.clone(),
            test_scopes,
            verification,
        }
        .try_into()
    }

    /// Get the captured configuration that resolves planned test targets.
    pub(super) fn config(&self) -> &crate::checks::CheckConfig {
        &self.context.snapshot.config
    }

    /// Get the exact enabled test checks, independent of triggers and automatic selection.
    pub fn participants(&self) -> Vec<&str> {
        self.context
            .snapshot
            .config
            .definitions
            .iter()
            .filter(|definition| {
                definition.category == CheckCategory::Test
                    && self
                        .context
                        .overrides
                        .get(&definition.id)
                        .copied()
                        .unwrap_or(definition.enabled)
            })
            .map(|definition| definition.id.as_str())
            .collect()
    }

    /// Get the retained source owner for this run.
    pub(super) fn verification(&self) -> &ResolutionRequirements {
        &self.verification
    }

    /// Reject changed run inputs before accepting more evidence.
    pub fn validated_discovery(&self, context: &CheckRunContext) -> Result<&DiscoveryInputs> {
        self.validate_context(context, &self.test_scopes)?;
        Ok(&self.discovery)
    }

    /// Require the enclosing run and planned choices to describe this captured input.
    pub(super) fn validate_context(
        &self,
        context: &CheckRunContext,
        scopes: &BTreeMap<String, forge_plan::PlanTestScope>,
    ) -> Result<()> {
        ensure!(
            &self.context == context && &self.test_scopes == scopes,
            "planned resolution input differs from its run context or reviewer choices"
        );
        Ok(())
    }

    /// Require exact inventories to share this input's captured source identity.
    pub(super) fn validate_snapshot(&self, snapshot: &str) -> Result<()> {
        ensure!(
            self.source_snapshot == snapshot,
            "planned resolution source differs from its captured input"
        );
        Ok(())
    }
}

/// Decode all required input fields before establishing their cross-field invariants.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawInputs {
    source_snapshot: String,
    discovery: DiscoveryInputs,
    context: CheckRunContext,
    test_scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    verification: ResolutionRequirements,
}

impl TryFrom<RawInputs> for ResolutionInputs {
    type Error = crate::ExchangeError;

    /// Reject snapshots and reviewer overrides that cannot describe one admitted configuration.
    fn try_from(raw: RawInputs) -> Result<Self> {
        let RawInputs {
            source_snapshot,
            discovery,
            context,
            test_scopes,
            verification,
        } = raw;
        ensure!(
            !source_snapshot.is_empty(),
            "planned resolution source identity is empty"
        );
        discovery.snapshot.config.validate()?;
        ensure!(
            discovery.snapshot.digest
                == forge_plan::digest_serialized(&(
                    &discovery.snapshot.config,
                    &discovery.snapshot.helper_digest
                ))?,
            "planned discovery configuration digest is inconsistent"
        );
        validate_context(&discovery, &context)?;
        let mut enabled = context.task_overrides.enabled.clone();
        for (check, selected) in &context.overrides {
            if !selected {
                enabled.insert(check.clone(), false);
            }
        }
        ensure!(
            enabled == context.overrides,
            "reviewer choices cannot enable a check outside the captured task settings"
        );
        for id in test_scopes.keys() {
            ensure!(
                context
                    .snapshot
                    .config
                    .definitions
                    .iter()
                    .any(|definition| &definition.id == id
                        && definition.category == CheckCategory::Test),
                "planned scope does not name a captured test check"
            );
        }
        Ok(Self {
            source_snapshot,
            discovery,
            context,
            test_scopes,
            verification,
        })
    }
}

/// Require a retained run to describe this configuration and task-preference namespace.
pub fn validate_context(inputs: &DiscoveryInputs, context: &CheckRunContext) -> Result<()> {
    ensure!(
        inputs
            .snapshot
            .matches_preferences(&context.snapshot, &inputs.overrides)
            && inputs.overrides == context.task_overrides
            && inputs.task_id == context.task_id,
        "check configuration, helpers, or task settings changed since preparation"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Detect discovery evidence borrowed from another task or a changed configuration.
    #[test]
    fn restored_discovery_must_match_the_verified_snapshot() {
        let execution = crate::checks::PlannedTestExecution::resolved_fixture(&["new_case"]);
        let reject = |edit: fn(&mut DiscoveryInputs)| {
            let ResolutionInputs {
                source_snapshot,
                mut discovery,
                context,
                test_scopes,
                verification,
            } = execution.inputs().unwrap().clone();
            edit(&mut discovery);
            let raw = RawInputs {
                source_snapshot,
                discovery,
                context,
                test_scopes,
                verification,
            };
            assert!(ResolutionInputs::try_from(raw).is_err());
        };
        reject(|discovery| discovery.task_id = Some("other-task".into()));
        reject(|discovery| discovery.snapshot.digest = "wrong".into());
    }
}
