use {
  super::{CHECK_CONFIG_PATH, CheckSupervisor, ConfigureChecks, configuration},
  crate::{
    error::{Context, Result, ensure},
    history::preferences::WorkspaceExclusion,
    session::{
      ApprovalMode,
      approvals::matcher::PermissionTarget,
      provider::{HarnessEventSink, PromptMode, ThreadScope},
    },
  },
  forge_checks::{
    config::SavedChecks,
    explicit::{Operation, SelectorCapability},
    request::{DefinitionDetails, DefinitionList, RunToolRequest},
  },
  serde::Deserialize,
  std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
    sync::{
      Arc,
      atomic::{AtomicBool, Ordering},
    },
  },
};
#[derive(Deserialize)]
struct RunQuery<'a> {
  run_id: &'a str,
  #[serde(default)]
  wait_ms: u64,
}

type Operations<'a> = BTreeMap<Operation, Vec<SelectorCapability<'a>>>;

#[derive(serde::Serialize)]
struct DefinitionSummary<'a> {
  name: &'a str,
  #[serde(rename = "type")]
  category: super::CheckCategory,
  operations: Operations<'a>,
  #[serde(skip_serializing_if = "Option::is_none")]
  serial_group: Option<&'a str>,
}

#[derive(serde::Serialize)]
#[serde(untagged)]
enum ToolResult<'a> {
  Definitions {
    revision: String,
    definitions: Vec<DefinitionSummary<'a>>,
    builtins: &'static [super::Builtin],
    check_editing: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    workspace: Option<&'a Path>,
  },
  Details {
    revision: String,
    definition: &'a super::Definition,
    operations: Operations<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    workspace: Option<&'a Path>,
  },
  Edited {
    revision: String,
    changed_checks: Vec<String>,
    changed_helpers: Vec<String>,
    checks_executed: bool,
  },
  Started {
    #[serde(flatten)]
    ids: super::tool_runs::CheckRunIds,
    #[serde(skip_serializing_if = "Option::is_none")]
    workspace: Option<&'a Path>,
  },
  Status(Box<super::response::Summary>),
  Active(super::response::ActiveRuns),
  Detail(Box<super::response::Detail>),
  Cancelled {
    run_id: &'a str,
    cancellation_requested: bool,
  },
}

#[derive(serde::Serialize)]
struct ToolResponse<'a> {
  #[serde(flatten)]
  result: ToolResult<'a>,
  #[serde(skip_serializing_if = "Option::is_none")]
  stopped_runs: Option<StoppedRuns>,
}

#[derive(serde::Serialize)]
struct StoppedRuns {
  run_ids: Vec<String>,
  note: &'static str,
}

/// Restricts provider check tools to one authenticated root interaction and
/// captured task.
pub(crate) struct CheckToolScope {
  runner: Arc<CheckSupervisor>,
  task_id: Option<String>,
  mode: PromptMode,
  permission: ApprovalMode,
  permissions: Arc<crate::session::provider::approval::Approvals>,
  /// File access of the bound invocation. Absent until a provider turn binds
  /// the tools.
  directory_policy: Option<Arc<crate::session::approvals::directory::DirectoryPolicy>>,
  scope: crate::session::provider::InvocationScope,
  editing: Arc<AtomicBool>,
  check_setup_active: bool,
  cancelled: tokio::sync::watch::Receiver<bool>,
  authorization: HarnessEventSink,
  /// Cleared when the turn's lease ends.
  active: Arc<AtomicBool>,
  callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
}

/// Settings, permissions, and cancellation for check tools in the live root
/// turn.
pub(crate) struct CheckToolContext {
  pub(crate) callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
  pub(crate) task_id: Option<String>,
  pub(crate) mode: PromptMode,
  pub(crate) permission: ApprovalMode,
  pub(crate) permissions: Arc<crate::session::provider::approval::Approvals>,
  pub(crate) scope: crate::session::provider::InvocationScope,
  pub(crate) authorization_sink: HarnessEventSink,
  pub(crate) editing: Arc<AtomicBool>,
  pub(crate) check_setup_active: bool,
  pub(crate) cancelled: tokio::sync::watch::Receiver<bool>,
}

/// Allow model-owned checks outside check setup and planning modes.
fn permits_model_run(mode: &PromptMode, check_setup_active: bool) -> bool {
  !check_setup_active && !matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
}

/// Keep the turn's check tools callable until dropped.
pub(crate) struct CheckToolLease(Arc<AtomicBool>);

impl Drop for CheckToolLease {
  fn drop(&mut self) {
    self.0.store(false, Ordering::Release);
  }
}

impl CheckToolScope {
  /// Bind an authenticated invocation to the existing interaction's lifetime.
  pub(crate) fn bind_invocation(
    &self,
    scope: crate::session::provider::InvocationScope,
    directory_policy: Arc<crate::session::approvals::directory::DirectoryPolicy>,
    authorization: HarnessEventSink,
  ) -> Result<Arc<Self>> {
    self.validate_live()?;
    ensure!(
      scope.thread_id() == self.scope.thread_id()
        && scope.exchange_id == self.scope.exchange_id
        && authorization.invocation_scope()? == &scope,
      "check invocation belongs to another interaction"
    );
    Ok(Arc::new(Self {
      runner: Arc::clone(&self.runner),
      task_id: self.task_id.clone(),
      mode: self.mode,
      permission: self.permission,
      permissions: Arc::clone(&self.permissions),
      directory_policy: Some(directory_policy),
      scope,
      editing: Arc::clone(&self.editing),
      check_setup_active: self.check_setup_active,
      cancelled: self.cancelled.clone(),
      authorization,
      active: Arc::clone(&self.active),
      callback_permit: self.callback_permit.clone(),
    }))
  }

  /// Reads live permission so an existing turn observes user revocation.
  pub(crate) fn editing_enabled(&self) -> bool {
    self.editing.load(Ordering::Acquire)
  }

  /// Reject discovery after its requesting invocation loses ownership or is
  /// cancelled.
  fn validate_live(&self) -> Result<()> {
    if let Some(task) = &self.callback_permit {
      task.validate_scope()?;
    }
    ensure!(self.is_live(), "check tools belong to an inactive interaction");
    Ok(())
  }

  /// Report whether the turn still holds its lease and was not cancelled.
  fn is_live(&self) -> bool {
    self.active.load(Ordering::Acquire) && !*self.cancelled.borrow()
  }

  pub(crate) fn open(
    runner: Arc<CheckSupervisor>,
    context: CheckToolContext,
  ) -> (Arc<Self>, CheckToolLease) {
    let CheckToolContext {
      callback_permit,
      task_id,
      mode,
      permission,
      permissions,
      scope,
      authorization_sink,
      editing,
      check_setup_active,
      cancelled,
    } = context;
    let active = Arc::new(AtomicBool::new(true));
    let scope = Arc::new(Self {
      runner,
      task_id,
      mode,
      permission,
      permissions,
      directory_policy: None,
      scope,
      editing,
      check_setup_active,
      cancelled,
      authorization: authorization_sink,
      active: Arc::clone(&active),
      callback_permit,
    });
    (scope, CheckToolLease(active))
  }

  pub(crate) async fn invoke<'de, D>(&self, name: &str, arguments: D) -> Result<String>
  where
    D: serde::Deserializer<'de> + Send,
    D::Error: Send + Sync + 'static,
    crate::HarnessError: From<D::Error>,
  {
    if let Some(task) = &self.callback_permit {
      task.validate_scope()?;
      if !forge_tools::is_read_only(name) {
        task.admit_mutation()?;
      }
    }
    ensure!(self.is_live(), "check tools belong to an inactive interaction");
    let result = match name {
      "check_definition_list" => {
        let query = DefinitionList::deserialize(arguments)?;
        let workspace = self.target_workspace(query.workspace).await?;
        let (document, ignored) = self.read_catalog(workspace.as_deref()).await?;
        let definitions = visible_checks(&document.checks, &ignored)?;
        return self.respond(ToolResult::Definitions {
          revision: document.source_revision,
          definitions: definitions
            .into_iter()
            .map(|definition| DefinitionSummary {
              name: definition.name(),
              category: definition.category(),
              operations: definition.capabilities(),
              serial_group: definition.serial_group(),
            })
            .collect(),
          builtins: &super::Builtin::ALL,
          check_editing: workspace.is_none() && self.editing_enabled(),
          workspace: workspace.as_deref(),
        });
      },
      "check_definition_details" => {
        let DefinitionDetails { check, workspace } = DefinitionDetails::deserialize(arguments)?;
        let workspace = self.target_workspace(workspace).await?;
        let (document, ignored) = self.read_catalog(workspace.as_deref()).await?;
        let definition = visible_checks(&document.checks, &ignored)?
          .into_iter()
          .find(|definition| definition.name() == check)
          .with_context(|| format!("unknown check definition: {check}"))?;
        return self.respond(ToolResult::Details {
          revision: document.source_revision,
          definition,
          operations: definition.capabilities(),
          workspace: workspace.as_deref(),
        });
      },
      forge_tools::toolsets::CHECK_DEFINITION_EDIT => {
        ensure!(
          self.editing_enabled(),
          "{}",
          forge_tools::toolsets::unavailable_reason(forge_tools::toolsets::CHECK_DEFINITION_EDIT)
        );
        let request = ConfigureChecks::deserialize(arguments)?;
        let workspace = &self.runner.workspace;
        let ignored = self.runner.ignored_checks()?;
        let directory = super::config::checks_directory(workspace)?;
        let review = configuration::review(&request, workspace, &directory, &ignored)?;
        let original = super::config::read_document_at(&directory)?;
        let visible = visible_checks(&original.checks, &ignored)?;
        let before: BTreeMap<_, _> = visible
          .iter()
          .map(|definition| (definition.name(), *definition))
          .collect();
        let after: BTreeMap<_, _> = request
          .config
          .iter()
          .map(|definition| (definition.name(), definition))
          .collect();
        let names: std::collections::BTreeSet<_> = before.keys().chain(after.keys()).collect();
        let changed_checks: Vec<_> = names
          .into_iter()
          .filter(|name| before.get(*name) != after.get(*name))
          .map(|name| (*name).to_owned())
          .collect();
        let changed_helpers: Vec<_> = request
          .helpers
          .iter()
          .map(|helper| helper.path.clone())
          .collect();
        let destinations = request
          .helpers
          .iter()
          .map(|helper| super::config::helper_destination(&directory, &helper.path))
          .collect::<std::result::Result<Vec<_>, forge_checks::CheckError>>()?;
        let target_list = std::iter::once(directory.join("checks.toml"))
          .chain(destinations)
          .map(|path| crate::session::approvals::matcher::PermissionTarget::Write {
            path: path.to_string_lossy().into_owned(),
          })
          .collect();
        self
          .authorize(self.approval_mode()?, target_list, &self.authorization)
          .await?;
        let mode = self.approval_mode()?;
        ensure!(
          mode != ApprovalMode::Deny,
          "check configuration review is denied by the selected approval policy"
        );
        if mode == ApprovalMode::Ask {
          let resolution = self
            .permissions
            .review("Update project checks".into(), review, &self.authorization)
            .await?;
          ensure!(
            resolution == crate::session::provider::approval::ApprovalResolution::AllowOnce,
            "check configuration update was not approved"
          );
        }
        ensure!(self.is_live(), "check configuration was interrupted during review");
        let published = self
          .runner
          .replace_definitions(
            self.scope.exchange_id.as_str(),
            request,
            directory,
            &self.editing,
            self.callback_permit.as_ref(),
          )
          .await?;
        ToolResult::Edited {
          revision: published.revision,
          changed_checks,
          changed_helpers,
          checks_executed: false,
        }
      },
      "check_run" => {
        let RunToolRequest {
          check,
          operation,
          select,
          workspace,
        } = RunToolRequest::deserialize(arguments)?;
        let workspace = self.target_workspace(workspace).await?;
        ensure!(
          workspace.is_none() || self.task_id.is_none(),
          "cross-workspace checks can run only outside Harness tasks"
        );
        if workspace.is_some() {
          ensure!(
            self.approval_mode()? != ApprovalMode::Deny,
            "cross-workspace check execution is denied by the selected approval policy"
          );
        }
        let invocation = super::explicit::Invocation {
          check,
          operation,
          select,
        };
        ensure!(
          permits_model_run(&self.mode, self.check_setup_active),
          "this check operation is unavailable during check setup or plan execution"
        );
        if let Some(workspace) = &workspace {
          let (document, ignored) = self.read_catalog(Some(workspace)).await?;
          let definition = visible_checks(&document.checks, &ignored)?
            .into_iter()
            .find(|definition| definition.name() == invocation.check)
            .with_context(|| format!("unknown check: {}", invocation.check))?;
          definition.validate_invocation(&invocation)?;
          self
            .authorize(
              self.approval_mode()?,
              vec![PermissionTarget::Write {
                path: workspace.display().to_string(),
              }],
              &self.authorization,
            )
            .await?;
        }
        let prepared = self.runner.prepare_invocation(
          workspace.as_deref().unwrap_or(&self.runner.workspace),
          self.scope.exchange_id.as_str(),
          invocation,
          self.task_id.clone(),
        )?;

        if let Some(workspace) = &workspace {
          self.review_external_run(workspace, &prepared.run).await?;
        }
        return self.respond(ToolResult::Started {
          ids: self
            .runner
            .requests()?
            .start(
              self.scope.clone(),
              self.callback_permit.clone(),
              prepared,
              self.cancelled.clone(),
            )
            .await?,
          workspace: workspace.as_deref(),
        });
      },
      "check_status" => {
        let RunQuery {
          run_id: id,
          wait_ms,
        } = RunQuery::deserialize(arguments)?;
        let run = self.runner.status(id, wait_ms).await?;
        ToolResult::Status(Box::new(super::response::summary(&run)))
      },
      "check_list" => ToolResult::Active(self.runner.active_summaries()?),
      "check_detail" => {
        let request = super::DetailRequest::deserialize(arguments)?;
        // A run another session in this workspace saved, such as one a handoff
        // cites, is readable too.
        let run = self.runner.detail_run(&request.run_id)?;
        ToolResult::Detail(Box::new(
          tokio::task::spawn_blocking(move || super::response::detail(&run, &request))
            .await
            .context("read completed check details")??,
        ))
      },
      "check_cancel" => {
        let id = RunQuery::deserialize(arguments)?.run_id;
        self
          .runner
          .requests()?
          .cancel(self.scope.clone(), id.to_owned())
          .await?;
        ToolResult::Cancelled {
          run_id: id,
          cancellation_requested: true,
        }
      },
      _ => crate::error::bail!("unknown checks tool"),
    };
    self.respond(result)
  }

  /// Encode the result under the still-current task scope.
  fn respond(&self, result: ToolResult<'_>) -> Result<String> {
    if let Some(task) = &self.callback_permit {
      task.validate_scope()?;
    }
    let stopped_runs = if matches!(
      result,
      ToolResult::Started { .. } | ToolResult::Status(_) | ToolResult::Active(_)
    ) {
      let run_ids = self.runner.retired_runs()?;
      (!run_ids.is_empty()).then_some(StoppedRuns{
                run_ids,
                note:"A user interrupt stopped these runs. No check_result will be delivered for them, so do not wait for one. Run a check again when its result is still needed.",
            })
    }
    else {
      None
    };
    Ok(crate::codec::to_string(&ToolResponse {
      result,
      stopped_runs,
    })?)
  }

  /// Resolve an explicit root without changing the workspace that owns the
  /// session.
  async fn target_workspace(&self, requested: Option<PathBuf>) -> Result<Option<PathBuf>> {
    let Some(requested) = requested
    else {
      return Ok(None);
    };
    ensure!(requested.is_absolute(), "workspace must be an absolute path");
    let resolved = dunce::canonicalize(&requested).context("resolve check workspace")?;
    ensure!(resolved.is_dir(), "check workspace must be a directory");
    ensure!(resolved.to_str().is_some(), "check workspace must be UTF-8");
    if resolved == dunce::canonicalize(&self.runner.workspace)? {
      return Ok(None);
    }
    self
      .authorize(
        self.approval_mode()?,
        vec![PermissionTarget::Read {
          path: requested.display().to_string(),
        }],
        &self.authorization,
      )
      .await?;
    Ok(Some(resolved))
  }

  /// Read the target's configuration and apply its own check exclusions.
  async fn read_catalog(
    &self,
    target: Option<&Path>,
  ) -> Result<(super::config::CheckDocument, std::collections::BTreeSet<String>)> {
    let Some(workspace) = target
    else {
      let document = super::config::read_document(&self.runner.workspace)?;
      super::explicit::validate_definitions(document.checks.entries()?)?;
      return Ok((document, self.runner.ignored_checks()?));
    };
    let directory = super::config::checks_directory(workspace)?;
    self
      .authorize(
        self.approval_mode()?,
        vec![PermissionTarget::Read {
          path: workspace.join(CHECK_CONFIG_PATH).display().to_string(),
        }],
        &self.authorization,
      )
      .await?;
    ensure!(
      directory == super::config::checks_directory(workspace)?,
      "check configuration directory changed during authorization"
    );
    let document = super::config::read_document_at(&directory)?;
    super::explicit::validate_definitions(document.checks.entries()?)?;
    Ok((document, WorkspaceExclusion::Check.load(&self.runner.data_root, workspace)?))
  }

  /// Bind an Ask-mode decision to the exact invocation and setup accepted by
  /// the queue.
  async fn review_external_run(&self, workspace: &Path, run: &super::CheckRun) -> Result<()> {
    let mode = self.approval_mode()?;
    ensure!(
      mode != ApprovalMode::Deny,
      "cross-workspace check execution is denied by the selected approval policy"
    );
    if mode == ApprovalMode::Allow {
      return Ok(());
    }
    let command = run.commands.first().context("check command is missing")?;
    let definition = run
      .context
      .snapshot
      .definition(&command.context.definition_id)
      .context("check definition is missing")?;
    let mut detail = format!(
      "Workspace: {}\nCheck: {}\nDirectory: {}\n{}\n",
      workspace.display(),
      command.context.label(),
      definition.directory(),
      command.command,
    );
    for (argv, directory) in definition.before() {
      use std::fmt::Write as _;
      let _ = writeln!(detail, "Setup in {directory}: {argv:?}");
    }
    let resolution = self
      .permissions
      .review("Run check in another workspace".into(), detail, &self.authorization)
      .await?;
    ensure!(
      resolution == crate::session::provider::approval::ApprovalResolution::AllowOnce,
      "cross-workspace check execution was not approved"
    );
    self.validate_live()
  }

  /// Resolve the requesting owner's current approval mode before external
  /// authorization.
  fn approval_mode(&self) -> Result<ApprovalMode> {
    Ok(
      self
        .permissions
        .approval_mode(&self.scope.thread())?
        .unwrap_or(self.permission),
    )
  }

  async fn authorize(
    &self,
    mode: ApprovalMode,
    target_list: Vec<crate::session::approvals::matcher::PermissionTarget>,
    authorization: &HarnessEventSink,
  ) -> Result<()> {
    if target_list.is_empty() {
      return Ok(());
    }
    let directory_policy = self
      .directory_policy
      .as_ref()
      .context("check permissions are not bound to an invocation")?;
    let resolution = self
      .permissions
      .authorize(
        mode,
        crate::session::approvals::matcher::PermissionRequest {
          id: uuid::Uuid::new_v4().to_string(),
          provider: forge_provider_api::ProviderId::new("harness-checks")
            .expect("static provider identity is valid"),
          subject: forge_provider_api::permissions::PermissionSubject::Unattached,
          reason: Some("Configured project checks".into()),
          target_list,
        },
        Arc::clone(directory_policy),
        crate::session::provider::approval::ApprovalRequester::managed(Some(authorization)),
      )
      .await?;
    ensure!(
      resolution == crate::session::provider::approval::ApprovalResolution::AllowOnce,
      "check operation was not authorized"
    );
    ensure!(self.is_live(), "check operation was interrupted during authorization");
    Ok(())
  }
}

fn visible_checks<'a>(
  checks: &'a SavedChecks,
  ignored: &std::collections::BTreeSet<String>,
) -> Result<Vec<&'a super::Definition>> {
  Ok(
    checks
      .entries()?
      .iter()
      .filter(|entry| !ignored.contains(entry.name()))
      .collect(),
  )
}

#[cfg(test)]
mod tests {
  use super::{PromptMode, permits_model_run};

  #[test]
  fn check_setup_still_blocks_model_owned_check_operations() {
    assert!(!permits_model_run(&PromptMode::Chat, true));
    assert!(!permits_model_run(&PromptMode::Plan, false));
    assert!(!permits_model_run(&PromptMode::PlanDiscussion, false));
  }
}
