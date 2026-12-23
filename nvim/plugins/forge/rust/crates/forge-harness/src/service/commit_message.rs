//! Prepare repository prompts and run isolated utility generations.

mod context;
mod excerpt;

use super::HarnessHost;
use forge_protocol::RpcRequest;

use std::time::Duration;
use std::{
    collections::HashMap,
    sync::{Arc, Mutex},
};

use crate::error::{Context, Result, ensure};
use crate::{
    generation::{CancellationToken, TextGenerationConfig},
    provider::TextGeneration,
};
use serde::{Deserialize, Serialize};
use tokio::sync::{Notify, OwnedSemaphorePermit, Semaphore};

pub(crate) struct GenerationLease {
    request_id: u64,
    cancellation: CancellationToken,
    registry: Arc<Mutex<HashMap<u64, CancellationToken>>>,
}

impl Drop for GenerationLease {
    fn drop(&mut self) {
        self.registry
            .lock()
            .expect("generation cancellation registry poisoned")
            .remove(&self.request_id);
    }
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum GenerationRequest {
    WorktreeBranch(BranchInput),
    Generate(GenerationInput),
    Preview(GenerationInput),
    Cancel { request_id: u64 },
}

/// Admission registers cancellation before the host schedules asynchronous work.
pub struct AdmittedGeneration(GenerationWork);

enum GenerationWork {
    WorktreeBranch(BranchInput, GenerationLease),
    Generate(GenerationInput, GenerationLease),
    Preview(GenerationInput),
    Cancelled,
}

pub(super) struct GenerationPermit {
    permit: Option<OwnedSemaphorePermit>,
    completed: Arc<Notify>,
}

impl Drop for GenerationPermit {
    fn drop(&mut self) {
        drop(self.permit.take());
        self.completed.notify_waiters();
    }
}

#[derive(Clone, Copy, Deserialize, Serialize, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum Comparison {
    /// Staged changes when present, otherwise non-ignored worktree changes.
    Status,
    Head,
    Staged,
    LatestCommit,
}

/// Describe work for a branch without opening the source conversation.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct BranchInput {
    workspace: String,
    prompt: String,
    generation: TextGenerationConfig,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct GenerationInput {
    pub workspace: String,
    pub comparison: Comparison,
    #[serde(default)]
    pub ignored_paths: Vec<String>,
    pub generation: Option<TextGenerationConfig>,
}

#[derive(Clone, Serialize)]
/// Exact model input prepared without selecting or contacting a provider.
pub struct PromptPreview {
    pub system: &'static str,
    pub user: String,
    pub input_bytes: usize,
    pub limit_bytes: usize,
}

#[derive(Clone, Serialize)]
pub struct GenerationResponse {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub session_id: Option<String>,
    pub state: String,
    pub message: Option<String>,
    pub source_requests: usize,
    pub diff_pairs: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prompt: Option<PromptPreview>,
}

/// Read the generation status and any generated message.
#[derive(Deserialize)]
pub struct GeneratedMessage {
    pub state: String,
    pub message: Option<String>,
}

impl RpcRequest for GenerationRequest {
    const METHOD: &'static str = "repository.generation";
    type Response = GeneratedMessage;
}

const UTILITY_CONCURRENCY: usize = 4;

pub(super) struct UtilityAdmission {
    admission: Arc<Semaphore>,
    completed: Arc<Notify>,
    cancellation: Arc<Mutex<HashMap<u64, CancellationToken>>>,
}

impl Default for UtilityAdmission {
    fn default() -> Self {
        Self {
            admission: Arc::new(Semaphore::new(UTILITY_CONCURRENCY)),
            completed: Arc::default(),
            cancellation: Arc::default(),
        }
    }
}

impl HarnessHost {
    /// Register or cancel generation in transport order before request tasks can run.
    pub fn admit_generation(&self, id: u64, request: GenerationRequest) -> Result<AdmittedGeneration> {
        let reserve = || -> Result<GenerationLease> {
            let mut registry = self
                .utility.cancellation
                .lock()
                .expect("generation cancellation registry poisoned");
            let cancellation = CancellationToken::new();
            ensure!(
                !registry.contains_key(&id),
                "duplicate generation request identity"
            );
            registry.insert(id, cancellation.clone());
            Ok(GenerationLease {
                request_id: id,
                cancellation,
                registry: Arc::clone(&self.utility.cancellation),
            })
        };
        let work = match request {
            GenerationRequest::Cancel { request_id } => {
                let registry = self
                    .utility.cancellation
                    .lock()
                    .expect("generation cancellation registry poisoned");
                if let Some(cancellation) = registry.get(&request_id) {
                    cancellation.cancel();
                }
                GenerationWork::Cancelled
            }
            GenerationRequest::Generate(input) => {
                GenerationWork::Generate(input, reserve()?)
            }
            GenerationRequest::WorktreeBranch(input) => {
                ensure!(
                    !input.prompt.trim().is_empty(),
                    "Describe the work after /worktree"
                );
                GenerationWork::WorktreeBranch(input, reserve()?)
            }
            GenerationRequest::Preview(input) => GenerationWork::Preview(input),
        };
        Ok(AdmittedGeneration(work))
    }

    /// Bound concurrent Utility work independently of the session that requested it.
    fn utility_permit(&self) -> Result<GenerationPermit> {
        Ok(GenerationPermit {
            permit: Some(
                Arc::clone(&self.utility.admission)
                    .try_acquire_owned()
                    .context("detached generation admission is full or closed")?,
            ),
            completed: Arc::clone(&self.utility.completed),
        })
    }

    /// Execute admitted work using shared repository and provider services.
    pub async fn dispatch_generation(
        &self,
        admitted: AdmittedGeneration,
    ) -> Result<GenerationResponse> {
        let (request, lease) = match admitted.0 {
            GenerationWork::WorktreeBranch(input, lease) => {
                let _permit = self.utility_permit()?;
                let purpose = TextGeneration::WorktreeBranch;
                let name = self
                    .generate_text(
                        input.generation,
                        &input.workspace,
                        purpose,
                        &input.prompt,
                        lease.cancellation.clone(),
                    )
                    .await?;
                return Ok(GenerationResponse {
                    session_id: None,
                    state: "ready".into(),
                    message: Some(name),
                    source_requests: 0,
                    diff_pairs: 0,
                    prompt: None,
                });
            }
            GenerationWork::Generate(input, lease) => (input, Some(lease)),
            GenerationWork::Preview(input) => (input, None),
            GenerationWork::Cancelled => {
                return Ok(GenerationResponse {
                    session_id: None,
                    state: "none".into(),
                    message: None,
                    source_requests: 0,
                    diff_pairs: 0,
                    prompt: None,
                });
            }
        };
        let preview = lease.is_none();
        let cancellation = lease
            .as_ref()
            .map(|lease| lease.cancellation.clone())
            .unwrap_or_default();
        ensure!(
            !cancellation.is_cancelled(),
            "Background generation cancelled"
        );
        ensure!(
            preview || request.generation.is_some(),
            "generation requires Harness provider configuration"
        );
        ensure!(
            !preview || request.generation.is_none(),
            "prompt preview does not accept provider configuration"
        );
        let _permit = self.utility_permit()?;
        let context =
            match context::collect(&self.repositories, &self.diff, &self.syntax, &request).await {
                Ok(context) => context,
                Err(failure) if context::generation_was_superseded(&failure) => {
                    return Ok(GenerationResponse {
                        session_id: None,
                        state: "retry".into(),
                        message: None,
                        source_requests: 0,
                        diff_pairs: 0,
                        prompt: None,
                    });
                }
                Err(failure) => return Err(failure),
            };
        let mut response = GenerationResponse {
            session_id: None,
            state: if context.prompt.is_some() {
                "ready"
            } else {
                "none"
            }
            .into(),
            message: None,
            source_requests: context.source_requests,
            diff_pairs: context.diff_pairs,
            prompt: None,
        };
        if context.prompt.is_none() {
            return Ok(response);
        }
        let prompt = context.prompt.as_deref().unwrap_or_default();
        if preview {
            let system = TextGeneration::CommitMessage.instructions();
            let user = prompt.to_owned();
            response.prompt = Some(PromptPreview {
                system,
                input_bytes: system.len() + user.len(),
                user,
                limit_bytes: excerpt::MAX_INPUT_BYTES,
            });
            return Ok(response);
        }
        response.message = Some(
            self
                .generate_text(
                    request
                        .generation
                        .context("Missing commit provider configuration")?,
                    &request.workspace,
                    TextGeneration::CommitMessage,
                    prompt,
                    cancellation,
                )
                .await?,
        );
        Ok(response)
    }

    /// Close utility admission before draining outstanding requests.
    pub fn close_generation(&self) {
        self.utility.admission.close();
    }

    /// Wait for utility jobs to release their permits.
    pub async fn drain_generation(&self, timeout: Duration) -> Result<()> {
        self.close_generation();
        let deadline = tokio::time::Instant::now() + timeout;
        loop {
            let completed = self.utility.completed.notified();
            tokio::pin!(completed);
            completed.as_mut().enable();
            if self.utility.admission.available_permits() == UTILITY_CONCURRENCY {
                return Ok(());
            }
            tokio::time::timeout_at(deadline, completed)
                .await
                .context("detached generation drain deadline exceeded")?;
        }
    }
}

#[cfg(test)]
#[allow(clippy::disallowed_methods)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_git::store::RepositoryStore;

    /// Commit and PR requests complete in isolated sessions and verify their Git evidence.
    #[tokio::test]
    async fn commit_generation_is_isolated() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let workspace = directory.path().join("workspace");
        std::fs::create_dir_all(&workspace)?;
        forge_git::test_support::init_repository(&workspace);
        std::fs::write(workspace.join("change.txt"), "before")?;
        forge_git::test_support::stage_and_commit(&workspace, &["change.txt"], "Before");
        std::fs::write(workspace.join("change.txt"), "new content")?;
        let data = directory.path().join("data");
        let repositories = Arc::new(RepositoryStore::default());
        let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
            forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
                workers: 1,
                jobs: 1,
            }),
        ));
        let diff = forge_diff::engine::DiffEngine::new(
            std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
            syntax.clone(),
            syntax.pool(),
            1,
        );
        let service = HarnessHost::new(
            forge_test::provider::catalog(),
            repositories,
            diff,
            syntax,
        );
        for id in 1..=2 {
            let request = GenerationRequest::Generate(GenerationInput {
                workspace: workspace.to_string_lossy().into_owned(),
                comparison: Comparison::Status,
                ignored_paths: Vec::new(),
                generation: Some(TextGenerationConfig {
                    provider: crate::provider::ProviderLaunch {
                        kind: forge_test::provider::catalog()
                            .nonselectable_id()
                            .context("missing mock")?,
                        command: Vec::new(),
                    },
                    model: "mock-model".into(),
                    data_root: data.clone(),
                    reasoning_effort: None,
                    service_tier: Default::default(),
                    auto_compaction: crate::session::AutoCompaction {
                        enabled: true,
                        ..Default::default()
                    },
                }),
            });
            let admitted = service.admit_generation(id, request)?;
            let response = service.dispatch_generation(admitted).await?;
            assert_eq!(response.state, "ready");
            assert!(response.message.is_some());
            assert!(response.session_id.is_none());
        }
        assert!(
            crate::storage::SqliteStore::open(&data)?
                .list_session(None)?
                .is_empty()
        );
        Ok(())
    }
}
