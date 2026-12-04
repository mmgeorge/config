use super::*;
use std::collections::BTreeSet;

/// Capture final workspace evidence without retaining mutable host state.
pub(crate) struct FinalCheckpointJob {
    checkpoint: GitCheckpoint,
    objects: crate::storage::objects::ObjectStore,
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    session_id: String,
    exchange_id: String,
    owner: CaptureOwner,
    before: Option<crate::checkpoint::CheckpointRecord>,
    paths: BTreeSet<String>,
    outcome: crate::exchange::ExchangeOutcome,
    captured_at_ms: i64,
}

enum CaptureOwner {
    BeforeSubmission,
    Invocation {
        scope: crate::provider::InvocationScope,
    },
}

impl FinalCheckpointJob {
    /// Collect checkpoint and diff evidence from the captured immutable inputs.
    pub(crate) async fn run(self) -> Result<FinalCheckpointResult> {
        let checkpoint = self
            .checkpoint
            .capture(
                &self.objects,
                &self.repositories,
                &self.session_id,
                self.captured_at_ms,
            )
            .await?;
        let expected_before = self.before.as_ref().map(|before| before.id.clone());
        let before = match self.before {
            Some(before) => before,
            None => {
                anyhow::ensure!(
                    self.outcome != crate::exchange::ExchangeOutcome::Complete,
                    "completed interaction has no initial checkpoint"
                );
                checkpoint.clone()
            }
        };
        let checkpoint_diff_text = checkpoint_diff(
            &self.objects,
            &self.repositories.reads,
            &self.diff,
            &before,
            &checkpoint,
        )
        .await?;
        let attributed_diff_text = if self.paths.is_empty() {
            None
        } else {
            Some(
                checkpoint_diff_for_paths(
                    &self.objects,
                    &self.repositories.reads,
                    &self.diff,
                    &before,
                    &checkpoint,
                    &self.paths,
                )
                .await?,
            )
        };
        Ok(FinalCheckpointResult {
            session_id: self.session_id,
            exchange_id: self.exchange_id,
            owner: self.owner,
            expected_before,
            baseline: before.id,
            paths: self.paths,
            outcome: self.outcome,
            checkpoint,
            checkpoint_diff_text,
            attributed_diff_text,
        })
    }
}

/// Retain final workspace evidence until its authorizing host revision is validated.
pub(crate) struct FinalCheckpointResult {
    session_id: String,
    exchange_id: String,
    owner: CaptureOwner,
    expected_before: Option<String>,
    baseline: String,
    paths: BTreeSet<String>,
    outcome: crate::exchange::ExchangeOutcome,
    checkpoint: crate::checkpoint::CheckpointRecord,
    checkpoint_diff_text: String,
    attributed_diff_text: Option<String>,
}

/// Distinguish committed workspace evidence from a capture invalidated by newer work.
pub(crate) enum FinalCheckpointCommit {
    /// The captured checkpoint and complete exchange were committed together.
    Committed(String),
    /// Newer host or native state requires a fresh capture.
    Stale,
}

struct CheckpointFields {
    before: Option<String>,
    after: Option<String>,
    attributed_diff: Option<String>,
    checkpoint_diff: Option<String>,
    attributed_matches_checkpoint: bool,
    finalization_error: Option<String>,
}

impl CheckpointFields {
    fn swap_into(&mut self, exchange: &mut Exchange) {
        std::mem::swap(&mut self.before, &mut exchange.checkpoint_before);
        std::mem::swap(&mut self.after, &mut exchange.checkpoint_after);
        std::mem::swap(&mut self.attributed_diff, &mut exchange.attributed_diff_text);
        std::mem::swap(&mut self.checkpoint_diff, &mut exchange.checkpoint_diff_text);
        std::mem::swap(&mut self.attributed_matches_checkpoint, &mut exchange.attributed_matches_checkpoint);
        std::mem::swap(&mut self.finalization_error, &mut exchange.finalization_error);
    }
}

impl HarnessBroker {
    /// Freeze the exchange for checkpoint capture and persist the transition.
    pub(crate) fn persist_finalization_entry(
        &mut self,
        exchange: &mut Exchange,
        outcome: crate::exchange::ExchangeOutcome,
        now_ms: i64,
    ) -> Result<()> {
        exchange.commit_begin_finalization(outcome, now_ms, |staged, receipt| {
            if let Some(receipt) = receipt {
                self.store.save_finalization_entry(staged, &receipt)
            } else {
                self.store.commit_exchange_history(staged)
            }
        })?;
        self.store.publish_checkpoint_exchange(exchange)
    }

    /// Capture final-checkpoint authority and inputs after initial checkpoint collection.
    pub(crate) fn prepare_final_checkpoint(
        &self,
        interaction: &Exchange,
        outcome: crate::exchange::ExchangeOutcome,
    ) -> Result<FinalCheckpointJob> {
        anyhow::ensure!(
            interaction.session_id == self.session.id,
            "checkpoint capture crosses session ownership"
        );
        anyhow::ensure!(
            interaction.finalization_outcome() == Some(outcome),
            "checkpoint capture requires the admitted finalization outcome"
        );
        self.store
            .require_settled_descendants(interaction)
            .context("checkpoint capture requires settled child work")?;
        let owner = match interaction
            .turn
            .last()
            .map(|turn| turn.provider().scope.clone())
        {
            Some(scope) => {
                anyhow::ensure!(
                    scope.owner().session_id().as_str() == self.session.id
                        && scope.owner().agent_id().as_str() == interaction.agent_id
                        && scope.exchange_id
                            == forge_provider_api::ExchangeId::from(interaction.id.as_str()),
                    "checkpoint capture crosses invocation ownership"
                );
                anyhow::ensure!(
                    interaction.turn.last().is_some_and(|turn| matches!(
                        turn.state(),
                        crate::turn::TurnState::Finished { .. }
                    )),
                    "checkpoint capture requires terminal native work"
                );
                CaptureOwner::Invocation { scope }
            }
            None => CaptureOwner::BeforeSubmission,
        };
        let before = interaction
            .checkpoint_before
            .as_deref()
            .map(|id| {
                self.store
                    .load_checkpoint(id)
                    .and_then(|record| record.context("interaction before checkpoint is missing"))
            })
            .transpose()?;
        Ok(FinalCheckpointJob {
            checkpoint: self
                .checkpoint
                .clone()
                .context("Git checkpoint adapter is missing")?,
            objects: self.store.objects.clone(),
            repositories: self.repositories.clone(),
            diff: self.diff.clone(),
            session_id: self.session.id.clone(),
            exchange_id: interaction.id.clone(),
            owner,
            before,
            paths: self
                .interaction_provider_change_index(interaction)?
                .paths()
                .clone(),
            outcome,
            captured_at_ms: self.clock.now_ms(),
        })
    }

    /// Commit captured evidence only when the baseline, ownership and native revision remain current.
    pub(crate) fn commit_final_checkpoint(
        &mut self,
        interaction: &mut Exchange,
        captured: FinalCheckpointResult,
    ) -> Result<FinalCheckpointCommit> {
        anyhow::ensure!(
            captured.session_id == self.session.id
                && captured.exchange_id == interaction.id
                && interaction.session_id == self.session.id,
            "checkpoint result crosses exchange ownership"
        );
        let current_scope = interaction.turn.last().map(|turn| &turn.provider().scope);
        let owner_current = match &captured.owner {
            CaptureOwner::BeforeSubmission => current_scope.is_none(),
            CaptureOwner::Invocation { scope } => {
                current_scope == Some(scope)
                    && interaction.turn.last().is_some_and(|turn| {
                        matches!(turn.state(), crate::turn::TurnState::Finished { .. })
                    })
            }
        };
        if !owner_current
            || interaction.checkpoint_before != captured.expected_before
            || interaction
                .finalization_outcome()
                .is_some_and(|outcome| outcome != captured.outcome)
            || self.interaction_provider_change_index(interaction)?.paths() != &captured.paths
        {
            return Ok(FinalCheckpointCommit::Stale);
        }
        self.store
            .require_settled_descendants(interaction)
            .context("checkpoint save requires settled child work")?;
        let mut fields = CheckpointFields {
            before: Some(captured.baseline),
            after: Some(captured.checkpoint.id.clone()),
            attributed_matches_checkpoint: captured.attributed_diff_text.as_deref()
                .is_some_and(|diff| diff == captured.checkpoint_diff_text),
            attributed_diff: captured.attributed_diff_text,
            checkpoint_diff: Some(captured.checkpoint_diff_text),
            finalization_error: None,
        };
        let now = self.clock.now_ms();
        fields.swap_into(interaction);
        let committed = interaction.commit_finish(captured.outcome, now, |settled, receipt| {
            if let Some(receipt) = receipt {
                self.store.save_final_checkpoint(
                    &captured.checkpoint,
                    settled,
                    fields.before.as_deref(),
                    fields.after.as_deref(),
                    &receipt,
                )
            } else {
                self.store.save_checkpoint_exchange(&captured.checkpoint, settled)
            }
        });
        if committed.is_err() {
            fields.swap_into(interaction);
        }
        committed?;
        self.store.publish_checkpoint_exchange(interaction)?;
        Ok(FinalCheckpointCommit::Committed(captured.checkpoint.id))
    }
}
