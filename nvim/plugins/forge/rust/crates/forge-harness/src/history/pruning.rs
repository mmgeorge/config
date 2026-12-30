use {
  super::HistoryStore,
  crate::{
    error::Result,
    plan::{
      capture_store::visit_objects, remove_session_plan_files,
      remove_unreachable_submitted_revision,
    },
    task::{Task, WorkflowSnapshot},
  },
  forge_history::{
    retention::{objects, objects::WorkflowObjects, sweep},
    state::{self, IdleVersion},
  },
  forge_protocol::RpcRequest,
  std::{
    collections::BTreeSet,
    path::Path,
    sync::atomic::{AtomicBool, Ordering},
  },
};

/// Prune the history root configured by the editor handshake.
#[derive(serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct PruneHistory {}

impl RpcRequest for PruneHistory {
  type Response = PruneReport;

  const METHOD: &'static str = "history.prune";
}

/// Report the outcome of current and obsolete history reclamation.
#[derive(Debug, serde::Deserialize, serde::Serialize)]
pub struct PruneReport {
  /// Obsolete versions removed completely.
  pub removed_versions: Vec<u32>,
  /// Obsolete versions retained because maintenance could not proceed.
  pub skipped_versions: Vec<u32>,
  /// Errors that prevented removal of individual obsolete versions.
  pub version_failures: Vec<forge_history::state::VersionPruneFailure>,
  /// Current-version objects removed, or absent when the sweep did not
  /// complete.
  pub removed_objects: Option<u64>,
  /// Current-version sweep error, when one occurred.
  pub current_failure: Option<String>,
}

struct TaskObjects;
impl WorkflowObjects for TaskObjects {
  fn task_report(task: &str) -> forge_history::Result<Option<String>> {
    let task: Task = crate::codec::from_str(task)?;
    if let WorkflowSnapshot::Implement { execution } = &task.workflow {
      return Ok(
        execution
          .record
          .implementation_report
          .as_ref()
          .map(|report| report.object_id.clone()),
      );
    }
    Ok(None)
  }

  fn visit_captures(
    directory: &Path,
    check: &mut dyn FnMut() -> forge_history::Result<()>,
    mut mark: impl FnMut(&str) -> forge_history::Result<()>,
  ) -> forge_history::Result<()> {
    visit_objects(directory, &mut || check().map_err(Into::into), |key| {
      mark(key).map_err(Into::into)
    })
    .map_err(Into::into)
  }
}

/// Prune idle history versions and return the outcome for each kind of
/// reclamation.
pub fn prune_history(root: &Path) -> Result<PruneReport> {
  prune_history_until(root, &AtomicBool::new(false))
}

/// Prune without opening live history, stopping at safe boundaries after
/// cancellation.
pub fn prune_history_until(root: &Path, cancelled: &AtomicBool) -> Result<PruneReport> {
  let obsolete = state::prune_obsolete(root, cancelled, |version| {
    crate::workspace_lock::reserve_version_cleanup(version)
      .map_err(forge_history::StorageError::from)
  })?;
  let (removed_objects, current_failure) = match prune_current(root, cancelled) {
    Ok(removed) => (removed, None),
    Err(error) => (None, Some(format!("{error:#}"))),
  };
  Ok(PruneReport {
    removed_versions: obsolete.removed_versions,
    skipped_versions: obsolete.skipped_versions,
    version_failures: obsolete.version_failures,
    removed_objects,
    current_failure,
  })
}

fn prune_current(root: &Path, cancelled: &AtomicBool) -> Result<Option<u64>> {
  if cancelled.load(Ordering::Acquire) {
    return Ok(None);
  }
  let Some(lease) = IdleVersion::try_open(root, state::VERSION)?
  else {
    return match state::directory(root).symlink_metadata() {
      Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(Some(0)),
      Err(error) => Err(error.into()),
      Ok(_) => Ok(None),
    };
  };
  let mut preempted = false;
  let mut check = || {
    if cancelled.load(Ordering::Acquire) || !lease.admission_available()? {
      preempted = true;
      forge_history::bail!("Forge pruning stopped before completing the current version");
    }
    Ok(())
  };
  let result: forge_history::Result<u64> = (|| {
    check()?;
    let version_root = lease.directory();
    let mut connection = sweep::open_history(&lease)?;
    let tombstones = forge_history::session::metadata::tombstones(&connection)?;
    if !tombstones.is_empty() {
      check()?;
      sweep::sweep(
        &mut connection,
        tombstones.into_iter().map(|id| {
          let session = id.clone();
          (id, move || {
            remove_session_plan_files(version_root, &session).map_err(Into::into)
          })
        }),
        task_checkpoints,
        |session, plan, revision| {
          remove_unreachable_submitted_revision(version_root, session, plan, revision)
            .map_err(Into::into)
        },
      )?;
    }
    drop(connection);
    let removed = objects::collect::<TaskObjects>(&lease, &mut check)?;
    check()?;
    Ok(removed)
  })();
  if preempted {
    return Ok(None);
  }
  result.map(Some).map_err(crate::HarnessError::from)
}

/// Commit the deletion marker before any dependent work can be reclaimed.
pub(in crate::history) fn mark_session_deleted(
  store: &HistoryStore,
  session_id: &str,
  now_ms: i64,
) -> Result<()> {
  super::session::mark_deleted(&store.connection, session_id, now_ms)?;
  Ok(())
}

fn task_checkpoints(json: &str, checkpoints: &mut BTreeSet<String>) -> forge_history::Result<()> {
  let task: Task = crate::codec::from_str(json)?;
  match &task.workflow {
    WorkflowSnapshot::Goal { goal } => {
      checkpoints.extend(goal.workspace_checkpoint.iter().cloned());
    },
    WorkflowSnapshot::Implement { execution } => {
      checkpoints.extend(execution.record.baseline_checkpoint.iter().cloned());
    },
    WorkflowSnapshot::Plan { .. } => {},
  }
  Ok(())
}

#[cfg(test)]
mod tests;
