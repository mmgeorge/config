use super::{
    CheckRun, CommandCheck, PreparedCheckRun,
    model::{CheckCommand, CheckRunContext},
};
use crate::checkpoint::CheckpointRecord;
use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CheckEvidence {
    pub checkpoint: CheckpointRecord,
    pub signature: String,
    pub source_identity: String,
}

/// Borrow the execution inputs used to identify check evidence.
pub(super) struct CheckInputs<'run> {
    command: &'run str,
    context: &'run CheckRunContext,
    selected: &'run CheckCommand,
    definition: &'run super::CheckDefinition,
    shell: crate::session::CheckShell,
    environment_digest: &'run str,
}

impl<'run> CheckInputs<'run> {
    /// Borrow a retained command's original execution inputs.
    pub(super) fn retained(run: &'run CheckRun, command: &'run CommandCheck) -> Result<Self> {
        Self::new(
            run.context
                .as_ref()
                .context("legacy check run has no execution context")?,
            command
                .context
                .as_ref()
                .context("legacy command has no execution context")?,
            &command.command,
            run.shell,
            &run.environment_digest,
        )
    }

    /// Borrow the inputs of an admitted command.
    pub(super) fn admitted(
        run: &'run PreparedCheckRun,
        command: &'run CommandCheck<CheckCommand>,
    ) -> Result<Self> {
        Self::new(
            &run.context,
            &command.context,
            &command.command,
            run.shell,
            &run.environment_digest,
        )
    }

    fn new(
        context: &'run CheckRunContext,
        selected: &'run CheckCommand,
        command: &'run str,
        shell: crate::session::CheckShell,
        environment_digest: &'run str,
    ) -> Result<Self> {
        let definition = context
            .snapshot
            .config
            .definitions
            .iter()
            .find(|definition| definition.id == selected.definition_id)
            .context("check evidence has no captured definition")?;
        Ok(Self {
            command,
            context,
            selected,
            definition,
            shell,
            environment_digest,
        })
    }

    /// Preserve command reuse while adapters await a complete dependency identity.
    pub(super) fn reusable(&self) -> bool {
        match &self.definition.runner {
            super::CheckRunner::Command(_) => true,
            // Script argv does not identify tools launched from inside the script.
            super::CheckRunner::Adapter(
                super::adapter::AdapterConfig::Script(_)
                | super::adapter::AdapterConfig::RustFormat(_)
                | super::adapter::AdapterConfig::RustNextest(_)
                | super::adapter::AdapterConfig::Vitest,
            ) => false,
        }
    }

    /// Hash the captured definition, invocation, and execution environment.
    pub(super) fn signature(&self) -> Result<String> {
        Ok(crate::plan::digest(&serde_json::to_vec(&(
            self.definition,
            &self.context.snapshot.helper_digest,
            self.command,
            self.selected.purpose,
            &self.selected.directory,
            &self.selected.selection,
            self.selected
                .invocation
                .as_ref()
                .map(|invocation| &invocation.inputs),
            self.shell,
            self.environment_digest,
        ))?))
    }
}

impl CheckEvidence {
    /// Capture source and invocation evidence for the admitted check.
    pub(super) fn capture(
        objects: &crate::storage::objects::ObjectStore,
        inputs: &CheckInputs<'_>,
        before: CheckpointRecord,
        after: &CheckpointRecord,
    ) -> Result<Self> {
        let preparation = inputs.selected.purpose == super::CheckPurpose::Prepare;
        let checkpoint = if preparation { after.clone() } else { before };
        let source_identity = checkpoint.check_identity(objects, None, &[])?;
        Ok(Self {
            checkpoint,
            signature: inputs.signature()?,
            source_identity,
        })
    }

    /// Match the captured inputs for cancellation suppression, independently of result reuse.
    pub(super) fn matches_inputs(
        &self,
        signature: &str,
        checkpoint: &CheckpointRecord,
    ) -> Result<bool> {
        Ok(self.signature == signature && self.checkpoint.changed_paths(checkpoint)?.is_empty())
    }
}
