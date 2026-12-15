// This fixture builds storage through a handle of its own, outside any running host.
#![allow(clippy::disallowed_methods)]
use forge_git::store::RepositoryStore;
use forge_harness::error::{Context, Result, ensure};
use forge_harness::session::{HarnessSession, SessionStore};
use forge_harness::{checkpoint::GitCheckpoint, storage::SqliteStore};
use std::{
    path::PathBuf,
    sync::Arc,
    time::{Duration, Instant},
};

#[tokio::main]
async fn main() -> Result<()> {
    let workspace = PathBuf::from(
        std::env::args_os()
            .nth(1)
            .context("usage: checkpoint_latency <repository>")?,
    );
    let data = tempfile::tempdir()?;
    let repositories = Arc::new(RepositoryStore::default());
    let mut store = SqliteStore::open(data.path())?;
    let checkpoint = GitCheckpoint::new(&workspace);
    for session in ["first", "second"] {
        store.save_session(&HarnessSession {
            id: session.into(),
            primary_agent_id: forge_thread_identity::primary_agent_id(session),
            name: "Checkpoint latency".into(),
            workspace: workspace
                .to_str()
                .context("checkpoint workspace must be UTF-8")?
                .into(),
            provider: "benchmark".into(),
            provider_label: String::new(),
            model: String::new(),
            effort: String::new(),
            aside: None,
            purpose: Default::default(),
            background: false,
            git_checkpoints_disabled: false,
            auto_compaction: Default::default(),
            last_compaction_turn: None,
            provider_session_id: None,
            provider_checkpoint_id: None,
            provider_fork_state: Default::default(),
            model_label: None,
            resolved_model: None,
            plan_executor: Default::default(),
            plan_compact: false,
            approval_timeout: Default::default(),
            tool_timeout: Default::default(),
            context_window: None,
            service_tier: forge_harness::provider::ServiceTier::Standard,
            access: Default::default(),
            shell: Default::default(),
            approval_mode: Default::default(),
            active_task: None,
            created_at_ms: 0,
            updated_at_ms: 0,
            lease_owner: None,
            native_fork: false,
            native_compact: false,
            context_usage: None,
        })?;
    }
    let mut exceeded = false;
    for (iteration, label) in ["cold", "reuse", "new-session"].into_iter().enumerate() {
        let session = if iteration == 2 { "second" } else { "first" };
        let started = Instant::now();
        let record = checkpoint
            .capture(&store.objects, &repositories, session, iteration as i64)
            .await?;
        store.save_checkpoint(&record)?;
        let metadata = serde_json::to_vec(&record)?;
        let elapsed = started.elapsed();
        println!(
            "{label}: {} ms, {} raw overrides, {} Git references, {} exclusions, {} metadata bytes",
            elapsed.as_millis(),
            record.file.len(),
            record.retained.as_ref().map_or(0, |r| r.files.len()),
            record.excluded.len(),
            metadata.len()
        );
        ensure!(
            store.load_checkpoint(&record.id)?.is_some(),
            "checkpoint was not persisted"
        );
        exceeded |= elapsed >= Duration::from_secs(1);
    }
    ensure!(!exceeded, "checkpoint exceeded the one-second requirement");
    Ok(())
}
