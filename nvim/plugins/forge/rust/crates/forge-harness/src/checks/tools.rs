use super::CheckOverrides;
use super::{CHECK_CONFIG_PATH, CheckSupervisor, ConfigSnapshot, RunRequest};
use crate::error::{Context, Result, ensure};
use crate::permissions::matcher::PermissionTarget;
use crate::provider::ScopeOwner;
use crate::storage::preferences::WorkspaceExclusion;
use crate::{
    provider::{HarnessEventSink, PromptMode},
    session::{ApprovalMode, CheckShell},
};
use forge_checks::config::SavedChecks;
use forge_checks::explicit::{Operation, SelectorCapability};
use forge_checks::request::{DefinitionDetails, DefinitionList, RunToolRequest};
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    io::Write,
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
};

use super::ConfigureChecks;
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
        admission: super::owner::ToolCheckAdmission,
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

#[derive(Clone, Debug, serde::Serialize)]
struct CatalogDefinition {
    #[serde(flatten)]
    definition: super::Definition,
    ignore: bool,
}

#[derive(Clone, Debug, serde::Serialize)]
pub(crate) struct Catalog {
    pub(crate) configured: bool,
    pub(crate) revision: String,
    history: Vec<super::CheckRun>,
    active_run: Option<String>,
    task_id: Option<String>,
    overrides: CheckOverrides,
    #[serde(flatten)]
    configuration: CatalogConfiguration,
}

#[derive(Clone, Debug, serde::Serialize)]
#[serde(untagged)]
enum CatalogConfiguration {
    Ready {
        snapshot: ConfigSnapshot,
        definitions: Vec<CatalogDefinition>,
        error: (),
    },
    Invalid {
        snapshot: (),
        error: String,
        changed_files: (),
        applicability: [(); 0],
    },
}

impl Catalog {
    pub(crate) fn error(&self) -> Option<&str> {
        match &self.configuration {
            CatalogConfiguration::Ready { .. } => None,
            CatalogConfiguration::Invalid { error, .. } => Some(error),
        }
    }
}

enum DefinitionEdit {
    Replace {
        request: ConfigureChecks,
        directory: PathBuf,
    },
    EditOne {
        check_id: String,
        expected_revision: String,
        change: UserDefinitionChange,
    },
}

/// An editor action that changes one saved check without replacing the catalog.
pub(crate) enum UserDefinitionChange {
    /// Remove the selected definition.
    Delete,
}

/// Restricts provider check tools to one authenticated root interaction and captured task.
pub(crate) struct CheckToolScope {
    runner: Arc<CheckSupervisor>,
    task_id: Option<String>,
    shell: CheckShell,
    mode: PromptMode,
    permission: ApprovalMode,
    permissions: Arc<crate::provider::approval::PermissionCoordinator>,
    scope: crate::provider::InvocationScope,
    editing: Arc<AtomicBool>,
    operations: CheckToolOperations,
    cancelled: tokio::sync::watch::Receiver<bool>,
    authorization: HarnessEventSink,
    delivery: Arc<Mutex<Option<CheckDelivery>>>,
    task_authority: Option<crate::tools::TaskAuthority>,
}

#[derive(Clone)]
struct CheckDelivery {
    lifecycle: Option<crate::broker::publication::SessionUpdateSink>,
}

/// Binds check operations to the live root turn and its setup/write authority.
pub(crate) struct CheckAuthority {
    pub task_authority: Option<crate::tools::TaskAuthority>,
    pub task_id: Option<String>,
    pub shell: CheckShell,
    pub mode: PromptMode,
    pub permission: ApprovalMode,
    pub permissions: Arc<crate::provider::approval::PermissionCoordinator>,
    pub scope: crate::provider::InvocationScope,
    pub authorization_sink: HarnessEventSink,
    pub editing: Arc<AtomicBool>,
    pub operations: CheckToolOperations,
    pub cancelled: tokio::sync::watch::Receiver<bool>,
    pub sink: Option<crate::broker::publication::SessionUpdateSink>,
}

/// Decide whether a foreground model may start `check_run` itself.
///
/// Verify permits read-only checks, Resolve permits explicit fixes, and ordinary chat permits
/// both. Check setup excludes model-owned check operations.
pub(crate) fn model_check_operations(check_setup_active: bool) -> CheckToolOperations {
    if check_setup_active {
        return CheckToolOperations::Unavailable;
    }
    CheckToolOperations::Both
}

/// Restrict verification and source-changing operations independently by execution phase.
#[derive(Clone, Copy)]
pub(crate) enum CheckToolOperations {
    Unavailable,
    Both,
}

impl CheckToolOperations {
    /// Check the requested command purpose without granting another operation's authority.
    fn allows(self, _purpose: super::CheckPurpose) -> bool {
        matches!(self, Self::Both)
    }
}

pub(crate) struct CheckToolLease(Arc<CheckToolScope>);

impl CheckToolLease {
    /// Rebind presentation without replacing the invocation's tool authority.
    pub(crate) fn bind_lifecycle(
        &self,
        sink: Option<crate::broker::publication::SessionUpdateSink>,
    ) -> Result<()> {
        let mut delivery =
            self.0.delivery.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("check delivery lock poisoned")
            })?;
        let delivery = delivery
            .as_mut()
            .context("check tools belong to an inactive interaction")?;
        delivery.lifecycle = sink;
        Ok(())
    }
}

impl Drop for CheckToolLease {
    fn drop(&mut self) {
        self.0
            .delivery
            .lock()
            .expect("check delivery lock poisoned")
            .take();
    }
}

impl CheckToolScope {
    /// Get the data root for workspace check preferences.
    pub(crate) fn settings_root(&self) -> &std::path::Path {
        &self.runner.data_root
    }

    /// Bind immutable invocation authority while retaining the foreground owner's revocation lease.
    pub(crate) fn bind_invocation(
        &self,
        scope: crate::provider::InvocationScope,
        authorization: HarnessEventSink,
    ) -> Result<Arc<Self>> {
        self.validate_live()?;
        ensure!(
            scope.owner() == self.scope.owner()
                && scope.exchange_id == self.scope.exchange_id
                && authorization.invocation_scope()? == &scope,
            "check invocation belongs to another interaction"
        );
        Ok(Arc::new(Self {
            runner: Arc::clone(&self.runner),
            task_id: self.task_id.clone(),
            shell: self.shell,
            mode: self.mode,
            permission: self.permission,
            permissions: Arc::clone(&self.permissions),
            scope,
            editing: Arc::clone(&self.editing),
            operations: self.operations,
            cancelled: self.cancelled.clone(),
            authorization,
            delivery: Arc::clone(&self.delivery),
            task_authority: self.task_authority.clone(),
        }))
    }

    /// Reads live permission so an existing turn observes user revocation.
    pub(crate) fn editing_enabled(&self) -> bool {
        self.editing.load(Ordering::Acquire)
    }

    /// Reject discovery after its requesting invocation loses ownership or is cancelled.
    fn validate_live(&self) -> Result<()> {
        if let Some(authority) = &self.task_authority {
            authority.validate_scope()?;
        }
        ensure!(
            !*self.cancelled.borrow()
                && self
                    .delivery
                    .lock()
                    .map_err(|_| crate::error::HarnessError::Poisoned(
                        "check delivery lock poisoned"
                    ))?
                    .is_some(),
            "check tools belong to an inactive interaction"
        );
        Ok(())
    }

    pub(crate) fn open(
        runner: Arc<CheckSupervisor>,
        authority: CheckAuthority,
    ) -> (Arc<Self>, CheckToolLease) {
        let CheckAuthority {
            task_authority,
            task_id,
            shell,
            mode,
            permission,
            permissions,
            scope,
            authorization_sink,
            editing,
            operations,
            cancelled,
            sink,
        } = authority;
        let scope = Arc::new(Self {
            runner,
            task_id,
            shell,
            mode,
            permission,
            permissions,
            scope,
            editing,
            operations,
            cancelled,
            authorization: authorization_sink,
            delivery: Arc::new(Mutex::new(Some(CheckDelivery { lifecycle: sink }))),
            task_authority,
        });
        (Arc::clone(&scope), CheckToolLease(scope))
    }

    pub(crate) async fn invoke<'de, D>(&self, name: &str, arguments: D) -> Result<String>
    where
        D: serde::Deserializer<'de> + Send,
        D::Error: Send + Sync + 'static,
        crate::HarnessError: From<D::Error>,
    {
        self.invoke_inner(name, arguments, None).await
    }

    /// Preserve authenticated host tool identity when requesting owner-controlled check work.
    pub(crate) async fn invoke_with_identity<'de, D>(
        &self,
        name: &str,
        arguments: D,
        identity: forge_provider_api::control::ToolCallId,
    ) -> Result<String>
    where
        D: serde::Deserializer<'de> + Send,
        D::Error: Send + Sync + 'static,
        crate::HarnessError: From<D::Error>,
    {
        self.invoke_inner(name, arguments, Some(identity)).await
    }

    async fn invoke_inner<'de, D>(
        &self,
        name: &str,
        arguments: D,
        identity: Option<forge_provider_api::control::ToolCallId>,
    ) -> Result<String>
    where
        D: serde::Deserializer<'de> + Send,
        D::Error: Send + Sync + 'static,
        crate::HarnessError: From<D::Error>,
    {
        if let Some(authority) = &self.task_authority {
            authority.validate_scope()?;
            if !crate::tools::is_read_only(name) {
                authority.admit_mutation()?;
            }
        }
        let delivery = self
            .delivery
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check delivery lock poisoned"))?
            .clone()
            .context("check tools belong to an inactive interaction")?;
        ensure!(
            !*self.cancelled.borrow(),
            "check tools belong to an inactive interaction"
        );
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
            }
            "check_definition_details" => {
                let DefinitionDetails { check, workspace } =
                    DefinitionDetails::deserialize(arguments)?;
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
            }
            crate::tools::CHECK_DEFINITION_EDIT => {
                ensure!(
                    self.editing_enabled(),
                    "{}",
                    crate::tools::unavailable_tool_reason(crate::tools::CHECK_DEFINITION_EDIT)
                );
                let request = ConfigureChecks::deserialize(arguments)?;
                let workspace = &self.runner.workspace;
                let ignored = self.runner.ignored_checks()?;
                let directory = super::config::checks_directory(workspace)?;
                let review = request.review(workspace, &directory, &ignored)?;
                let original = super::config::read_document_at(workspace, &directory)?;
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
                let names: std::collections::BTreeSet<_> =
                    before.keys().chain(after.keys()).collect();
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
                    .map(
                        |path| crate::permissions::matcher::PermissionTarget::Write {
                            path: path.to_string_lossy().into_owned(),
                        },
                    )
                    .collect();
                self.authorize(self.permission, target_list, &self.authorization)
                    .await?;
                ensure!(
                    self.permission != ApprovalMode::Deny,
                    "check configuration review is denied by the selected approval policy"
                );
                if self.permission == ApprovalMode::Ask {
                    let resolution = self
                        .permissions
                        .review(
                            "Update project checks".into(),
                            review,
                            self.scope.clone(),
                            &self.authorization,
                        )
                        .await?;
                    ensure!(
                        resolution == crate::provider::approval::ApprovalResolution::AllowOnce,
                        "check configuration update was not approved"
                    );
                }
                ensure!(
                    !*self.cancelled.borrow()
                        && self
                            .delivery
                            .lock()
                            .map_err(|_| crate::error::HarnessError::Poisoned(
                                "check delivery lock poisoned"
                            ))?
                            .is_some(),
                    "check configuration was interrupted during review"
                );
                let published = self
                    .runner
                    .configure_with_authority(
                        self.runner
                            .exchange_owner(self.scope.exchange_id.as_str())?,
                        request,
                        directory,
                        delivery.lifecycle.as_ref(),
                        Some(&self.editing),
                        self.task_authority.as_ref(),
                    )
                    .await?;
                ToolResult::Edited {
                    revision: published.revision,
                    changed_checks,
                    changed_helpers,
                    checks_executed: false,
                }
            }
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
                let request = RunRequest::from(invocation.clone());
                ensure!(
                    self.operations.allows(request.purpose)
                        && !matches!(self.mode, PromptMode::Plan | PromptMode::PlanDiscussion),
                    "this check operation is unavailable during check setup or plan execution"
                );
                let call_id = identity
                    .clone()
                    .context("check_run requires authenticated tool-call identity")?;
                let (document, ignored) = self.read_catalog(workspace.as_deref()).await?;
                let definition = visible_checks(&document.checks, &ignored)?
                    .into_iter()
                    .find(|definition| definition.name() == invocation.check)
                    .with_context(|| format!("unknown check: {}", invocation.check))?;
                definition.validate_invocation(&invocation)?;
                if let Some(workspace) = &workspace {
                    self.authorize(
                        self.approval_mode()?,
                        vec![PermissionTarget::Write {
                            path: workspace.display().to_string(),
                        }],
                        &self.authorization,
                    )
                    .await?;
                }
                let retained_request = request.clone();
                let run = self.runner.prepare_request_at(
                    self.runner
                        .exchange_owner(self.scope.exchange_id.as_str())?,
                    request,
                    self.task_id.clone(),
                    self.shell,
                    "Agent requested".into(),
                    workspace.as_deref(),
                )?;
                let run = self.runner.resolve(run).await?;
                ensure!(
                    run.commands
                        .iter()
                        .filter(|command| command.selected)
                        .count()
                        == 1,
                    "an explicit invocation must select exactly one check"
                );
                if let Some(workspace) = &workspace {
                    self.review_external_run(workspace, &run).await?;
                }
                return self.respond(ToolResult::Started {
                    admission: self
                        .runner
                        .owner_sender()?
                        .start(
                            self.scope.clone(),
                            self.task_authority.clone(),
                            call_id,
                            retained_request,
                            run,
                            delivery.lifecycle,
                            self.cancelled.clone(),
                        )
                        .await?,
                    workspace: workspace.as_deref(),
                });
            }
            "check_status" => {
                let RunQuery {
                    run_id: id,
                    wait_ms,
                } = RunQuery::deserialize(arguments)?;
                ToolResult::Status(Box::new(self.runner.status_summary(id, wait_ms).await?))
            }
            "check_list" => ToolResult::Active(self.runner.active_summaries()?),
            "check_detail" => {
                let request = super::DetailRequest::deserialize(arguments)?;
                // A run another session in this workspace saved, such as one a handoff cites, is readable too.
                let run = self.runner.detail_run(&request.run_id).await?;
                ToolResult::Detail(Box::new(
                    tokio::task::spawn_blocking(move || super::response::detail(&run, &request))
                        .await
                        .context("read completed check details")??,
                ))
            }
            "check_cancel" => {
                let id = RunQuery::deserialize(arguments)?.run_id;
                self.runner
                    .owner_sender()?
                    .cancel(self.scope.clone(), id.to_owned())
                    .await?;
                ToolResult::Cancelled {
                    run_id: id,
                    cancellation_requested: true,
                }
            }
            _ => crate::error::bail!("unknown checks tool"),
        };
        self.respond(result)
    }

    /// Encode the result under the still-current task scope.
    fn respond(&self, result: ToolResult<'_>) -> Result<String> {
        if let Some(authority) = &self.task_authority {
            authority.validate_scope()?;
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
        } else {
            None
        };
        Ok(crate::codec::to_string(&ToolResponse {
            result,
            stopped_runs,
        })?)
    }

    /// Resolve an explicit root without changing the workspace that owns the session.
    async fn target_workspace(&self, requested: Option<PathBuf>) -> Result<Option<PathBuf>> {
        let Some(requested) = requested else {
            return Ok(None);
        };
        ensure!(
            requested.is_absolute(),
            "workspace must be an absolute path"
        );
        let resolved = dunce::canonicalize(&requested).context("resolve check workspace")?;
        ensure!(resolved.is_dir(), "check workspace must be a directory");
        ensure!(resolved.to_str().is_some(), "check workspace must be UTF-8");
        if resolved == dunce::canonicalize(&self.runner.workspace)? {
            return Ok(None);
        }
        self.authorize(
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
    ) -> Result<(
        super::config::CheckDocument,
        std::collections::BTreeSet<String>,
    )> {
        let Some(workspace) = target else {
            let document = super::config::read_document(&self.runner.workspace)?;
            super::explicit::validate_definitions(document.checks.entries()?)?;
            return Ok((document, self.runner.ignored_checks()?));
        };
        let directory = super::config::checks_directory(workspace)?;
        let sources = [
            workspace.join(CHECK_CONFIG_PATH),
            workspace.join(".forge/checks.json"),
            workspace.join(".forge.json"),
        ];
        self.authorize(
            self.approval_mode()?,
            sources
                .into_iter()
                .map(|path| PermissionTarget::Read {
                    path: path.display().to_string(),
                })
                .collect(),
            &self.authorization,
        )
        .await?;
        ensure!(
            directory == super::config::checks_directory(workspace)?,
            "check configuration directory changed during authorization"
        );
        let document = super::config::read_document_at(workspace, &directory)?;
        super::explicit::validate_definitions(document.checks.entries()?)?;
        Ok((
            document,
            WorkspaceExclusion::Check.load(&self.runner.data_root, workspace)?,
        ))
    }

    /// Bind an Ask-mode decision to the exact invocation and setup accepted by the queue.
    async fn review_external_run(
        &self,
        workspace: &Path,
        run: &super::PreparedCheckRun,
    ) -> Result<()> {
        let mode = self.approval_mode()?;
        ensure!(
            mode != ApprovalMode::Deny,
            "cross-workspace check execution is denied by the selected approval policy"
        );
        if mode == ApprovalMode::Allow {
            return Ok(());
        }
        let command = run
            .commands
            .iter()
            .find(|command| command.selected)
            .context("selected check is missing")?;
        let definition = run
            .context
            .snapshot
            .explicit
            .as_ref()
            .and_then(|definitions| {
                definitions
                    .iter()
                    .find(|definition| definition.name() == command.context.definition_id)
            })
            .context("selected check definition is missing")?;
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
            .review(
                "Run check in another workspace".into(),
                detail,
                self.scope.clone(),
                &self.authorization,
            )
            .await?;
        ensure!(
            resolution == crate::provider::approval::ApprovalResolution::AllowOnce,
            "cross-workspace check execution was not approved"
        );
        self.validate_live()
    }

    /// Resolve the requesting owner's current approval mode before external authorization.
    fn approval_mode(&self) -> Result<ApprovalMode> {
        Ok(self
            .permissions
            .approval_mode(&self.scope.owner())?
            .unwrap_or(self.permission))
    }

    async fn authorize(
        &self,
        mode: ApprovalMode,
        target_list: Vec<crate::permissions::matcher::PermissionTarget>,
        authorization: &HarnessEventSink,
    ) -> Result<()> {
        if target_list.is_empty() {
            return Ok(());
        }
        let resolution = self
            .permissions
            .authorize(
                mode,
                crate::permissions::matcher::PermissionRequest {
                    id: uuid::Uuid::new_v4().to_string(),
                    provider: forge_provider_api::ProviderId::new("harness-checks")
                        .expect("static provider identity is valid"),
                    subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                    reason: Some("Configured project checks".into()),
                    target_list,
                },
                None,
                Some(authorization),
            )
            .await?;
        ensure!(
            matches!(
                resolution,
                crate::provider::approval::ApprovalResolution::AllowOnce
                    | crate::provider::approval::ApprovalResolution::AllowExact
                    | crate::provider::approval::ApprovalResolution::AllowBroad
            ),
            "check operation was not authorized"
        );
        ensure!(
            self.delivery
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("check delivery lock poisoned"))?
                .is_some()
                && !*self.cancelled.borrow(),
            "check operation was interrupted during authorization"
        );
        Ok(())
    }
}

/// Apply the workspace policy to a validated configuration edit.
trait ConfigurationEdit {
    fn review(
        &self,
        workspace: &Path,
        directory: &Path,
        ignored: &std::collections::BTreeSet<String>,
    ) -> Result<String>;
    fn replacement(
        &self,
        original: &SavedChecks,
        ignored: &std::collections::BTreeSet<String>,
    ) -> Result<Vec<super::Definition>>;
}

impl ConfigurationEdit for ConfigureChecks {
    fn review(
        &self,
        workspace: &Path,
        directory: &Path,
        ignored: &std::collections::BTreeSet<String>,
    ) -> Result<String> {
        let document = super::config::read_document_at(workspace, directory)?;
        ensure!(
            document.source_revision == self.expected_revision,
            "{CHECK_CONFIG_PATH} configuration changed since setup began"
        );
        let definitions = self.replacement(&document.checks, ignored)?;
        let before = read_toml_source(directory)?;
        let after = render_toml(&before, &document.checks, &definitions)?;
        let mut detail = String::from(
            "Approve these project check changes and managed helper updates. No checks will run.\n\n",
        );
        if directory != workspace.join(".forge") {
            detail.push_str(&format!(
                "Shared configuration directory: `{}`\n",
                directory.display()
            ));
        }
        detail.push_str("\n### Raw configuration diff\n");
        detail.push_str(&super::review::fenced(
            "raw-diff",
            &similar::TextDiff::from_lines(&before, &after)
                .unified_diff()
                .header(
                    &format!("{CHECK_CONFIG_PATH} (current)"),
                    &format!("{CHECK_CONFIG_PATH} (proposed)"),
                )
                .to_string(),
        ));
        if before == after {
            detail.push_str("Check definitions are unchanged.\n");
        }
        for helper in &self.helpers {
            let destination = super::config::helper_destination(directory, &helper.path)?;
            let previous = match std::fs::read(&destination) {
                Ok(source) => Some(source),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
                Err(error) => return Err(error.into()),
            };
            ensure!(
                previous.as_ref().map(|source| crate::plan::digest(source))
                    == helper.expected_digest,
                "helper changed since setup began: {}",
                helper.path
            );
            let before = previous
                .as_deref()
                .map(std::str::from_utf8)
                .transpose()?
                .unwrap_or("");
            detail.push_str(&format!("\n### Helper: {:?}\n", helper.path));
            detail.push_str(&super::review::fenced(
                "diff",
                &similar::TextDiff::from_lines(before, &helper.source)
                    .unified_diff()
                    .header(
                        &format!("{} (current)", helper.path),
                        &format!("{} (proposed)", helper.path),
                    )
                    .to_string(),
            ));
        }
        Ok(detail)
    }

    /// Preserve user-ignored entries when a model replaces the visible definitions.
    fn replacement(
        &self,
        original: &SavedChecks,
        ignored: &std::collections::BTreeSet<String>,
    ) -> Result<Vec<super::Definition>> {
        ensure!(
            self.config
                .iter()
                .all(|definition| !ignored.contains(definition.name())),
            "check name is reserved by an ignored definition"
        );
        let mut replacement = self.config.clone();
        for (index, entry) in original.entries()?.iter().enumerate() {
            if ignored.contains(entry.name()) {
                replacement.insert(index.min(replacement.len()), entry.clone());
            }
        }
        super::explicit::validate_definitions(&replacement)?;
        Ok(replacement)
    }
}

fn read_toml_source(directory: &Path) -> Result<String> {
    let path = directory.join("checks.toml");
    super::config::reject_links(directory, &path)?;
    match std::fs::read_to_string(&path) {
        Ok(source) => Ok(source),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(String::new()),
        Err(error) => Err(error).context(format!("read {}", path.display())),
    }
}

fn render_toml(
    source: &str,
    saved: &SavedChecks,
    definitions: &[super::Definition],
) -> Result<String> {
    use toml_edit::{Array, DocumentMut, Item, Value};
    if !source.is_empty() && matches!(saved, SavedChecks::List(entries) if entries == definitions) {
        return Ok(source.to_owned());
    }
    let mut document: DocumentMut = source.parse()
        .map_err(|error: toml_edit::TomlError| crate::HarnessError::Rejected(error.to_string()))?;
    let existing = document.remove("checks").and_then(|item| item.into_array_of_tables().ok());
    document["checks"] = if definitions.is_empty() {
        Item::Value(Value::Array(Array::new()))
    } else {
        Item::ArrayOfTables(render_definitions(existing, saved.entries()?, definitions)?)
    };
    Ok(document.to_string())
}

fn render_definitions(
    existing: Option<toml_edit::ArrayOfTables>,
    saved: &[super::Definition],
    definitions: &[super::Definition],
) -> Result<toml_edit::ArrayOfTables> {
    use toml_edit::{ArrayOfTables, Item, visit_mut::VisitMut};
    let mut previous = existing.unwrap_or_default();
    let position = previous.get(0).and_then(toml_edit::Table::position).unwrap_or(isize::MAX);
    let mut replacement = ArrayOfTables::new();
    for definition in definitions {
        let index = previous.iter().position(|entry| {
            entry.get("name").and_then(Item::as_str) == Some(definition.name())
        });
        let mut entry = if let Some(index) = index {
            let mut table = previous.remove(index);
            if !saved.contains(definition) {
                let next = definition_table(definition)?;
                forge_harness_storage::config_file::reconcile(&mut table, &next);
            }
            table
        } else {
            definition_table(definition)?
        };
        DefinitionPosition(position).visit_table_mut(&mut entry);
        replacement.push(entry);
    }
    Ok(replacement)
}

fn definition_table(definition: &super::Definition) -> Result<toml_edit::Table> {
    toml_edit::ser::to_document(definition)
        .map(toml_edit::DocumentMut::into_table)
        .map_err(|error| crate::HarnessError::Rejected(error.to_string()))
}

struct DefinitionPosition(isize);

impl toml_edit::visit_mut::VisitMut for DefinitionPosition {
    fn visit_table_mut(&mut self, table: &mut toml_edit::Table) {
        table.set_position(self.0);
        toml_edit::visit_mut::visit_table_mut(self, table);
    }
}

fn visible_checks<'a>(
    checks: &'a SavedChecks,
    ignored: &std::collections::BTreeSet<String>,
) -> Result<Vec<&'a super::Definition>> {
    Ok(checks
        .entries()?
        .iter()
        .filter(|entry| !ignored.contains(entry.name()))
        .collect())
}

impl CheckSupervisor {
    /// Get check names hidden by this worktree's personal preferences.
    fn ignored_checks(&self) -> Result<std::collections::BTreeSet<String>> {
        WorkspaceExclusion::Check
            .load(&self.data_root, &self.workspace)
            .map_err(crate::HarnessError::from)
    }

    /// Projects saved configuration, task controls, and history without inventing defaults.
    pub(crate) fn catalog(&self, task_id: Option<&str>) -> Result<Catalog> {
        let document = super::config::read_document(&self.workspace)?;
        let revision = document.source_revision.clone();
        let overrides = self.overrides(task_id)?;
        let ignored = self.ignored_checks()?;
        let snapshot = super::explicit::definitions(&document).and_then(|definitions| {
            let mut snapshot = ConfigSnapshot::from_definitions(&self.workspace, &definitions)?;
            snapshot.exclude_checks(&ignored);
            let definitions = definitions
                .into_iter()
                .map(|definition| CatalogDefinition {
                    ignore: ignored.contains(definition.name()),
                    definition,
                })
                .collect();
            Ok((snapshot, definitions))
        });
        let configured = !document.checks.missing();
        let (configuration, overrides) = match snapshot {
            Ok((snapshot, definitions)) => (
                CatalogConfiguration::Ready {
                    snapshot,
                    definitions,
                    error: (),
                },
                CheckOverrides::default(),
            ),
            Err(error) => (
                CatalogConfiguration::Invalid {
                    snapshot: (),
                    error: format!("{error:#}"),
                    changed_files: (),
                    applicability: [],
                },
                overrides,
            ),
        };
        Ok(Catalog {
            configured,
            revision,
            history: self.history()?,
            active_run: self.active()?,
            task_id: task_id.map(str::to_owned),
            overrides,
            configuration,
        })
    }

    fn override_path(&self, task_id: Option<&str>) -> PathBuf {
        self.root.join(format!(
            "overrides-{}.json",
            crate::plan::digest(task_id.unwrap_or("conversation").as_bytes())
        ))
    }

    pub(crate) fn overrides(&self, task_id: Option<&str>) -> Result<CheckOverrides> {
        match std::fs::read(self.override_path(task_id)) {
            Ok(source) => Ok(serde_json::from_slice(&source)?),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(Default::default()),
            Err(error) => Err(error.into()),
        }
    }

    /// Saves temporary states only for the captured task or ad hoc conversation.
    pub(crate) fn set_overrides(
        &self,
        task_id: Option<&str>,
        overrides: CheckOverrides,
    ) -> Result<Catalog> {
        ensure!(
            self.active()?.is_none(),
            "check settings cannot change while a run is active"
        );
        let snapshot = super::load_effective(&self.workspace, &self.data_root)?;
        for id in overrides
            .enabled
            .keys()
            .chain(overrides.scopes.keys())
            .chain(overrides.auto.keys())
        {
            let definition = snapshot
                .config
                .definitions
                .iter()
                .find(|definition| &definition.id == id)
                .context("unknown check id")?;
            if let Some(scope) = overrides.scopes.get(id) {
                ensure!(
                    scope.supports(definition.category),
                    "scope is incompatible with the check category"
                );
            }
        }
        let path = self.override_path(task_id);
        let temporary = path.with_extension("tmp");
        std::fs::write(&temporary, serde_json::to_vec(&overrides)?)?;
        std::fs::rename(temporary, path)?;
        self.catalog(task_id)
    }

    pub(crate) fn prepare_request(
        &self,
        owner: crate::timeline::TimelineOwner,
        request: RunRequest,
        task_id: Option<String>,
        shell: CheckShell,
        trigger: String,
    ) -> Result<super::model::PreparedCheckRun> {
        self.prepare_request_at(owner, request, task_id, shell, trigger, None)
    }

    /// Prepare a tool invocation against its target without rebinding the session owner.
    fn prepare_request_at(
        &self,
        owner: crate::timeline::TimelineOwner,
        request: RunRequest,
        task_id: Option<String>,
        shell: CheckShell,
        trigger: String,
        workspace: Option<&Path>,
    ) -> Result<super::model::PreparedCheckRun> {
        let workspace = workspace.unwrap_or(&self.workspace);
        let mut snapshot = super::load_effective(workspace, &self.data_root)?;
        if snapshot.explicit.is_some() {
            return self.prepare_selection(
                workspace,
                snapshot,
                super::CheckAdmission {
                    owner,
                    request,
                    overrides: BTreeMap::new(),
                    task_overrides: CheckOverrides::default(),
                    inventory: super::ChangeInventory::Untracked,
                    shell,
                    trigger,
                    task_id,
                    revision: 0,
                },
                false,
            );
        }
        let overrides = self.overrides(task_id.as_deref())?;
        for definition in &mut snapshot.config.definitions {
            if let Some(auto) = overrides.auto.get(&definition.id) {
                definition.auto = *auto;
            }
            if let Some(scope) = overrides.scopes.get(&definition.id) {
                definition.scope = *scope;
            }
        }
        self.prepare(
            snapshot,
            super::CheckAdmission {
                owner,
                request,
                overrides: overrides.enabled.clone(),
                task_overrides: overrides,
                inventory: super::ChangeInventory::Untracked,
                shell,
                trigger,
                task_id,
                revision: 0,
            },
        )
    }

    pub(super) async fn configure_with_authority(
        &self,
        owner: crate::timeline::TimelineOwner,
        request: ConfigureChecks,
        directory: PathBuf,
        sink: Option<&crate::broker::publication::SessionUpdateSink>,
        editing: Option<&AtomicBool>,
        authority: Option<&crate::tools::TaskAuthority>,
    ) -> Result<Catalog> {
        self.publish_definitions(
            owner,
            DefinitionEdit::Replace { request, directory },
            sink,
            editing,
            authority,
        )
        .await
    }

    /// Edit one saved check at the configuration revision seen by the editor.
    pub(crate) async fn edit_definition(
        &self,
        check_id: String,
        expected_revision: String,
        change: UserDefinitionChange,
        sink: Option<&crate::broker::publication::SessionUpdateSink>,
    ) -> Result<Catalog> {
        let reservation = match change {
            UserDefinitionChange::Delete => Some(super::CheckReservation::acquire(
                &self.data_root,
                &self.workspace,
                super::CheckPurpose::Prepare,
            )?),
        };
        let result = self
            .publish_definitions(
                self.session_owner(),
                DefinitionEdit::EditOne {
                    check_id,
                    expected_revision,
                    change,
                },
                sink,
                None,
                None,
            )
            .await?;
        if let Some(reservation) = reservation {
            reservation.published()?;
        }
        Ok(result)
    }

    /// Apply a check picker toggle without waiting for provider or check execution.
    pub(crate) fn set_definition_ignore(
        &self,
        params: crate::protocol::settings::SetCheckIgnored,
    ) -> Result<Catalog> {
        let check_id = params.check_id.as_str();
        let expected = params.expected_revision;
        let ignore = params.ignore;
        let document = super::config::read_document(&self.workspace)?;
        ensure!(
            document.source_revision == expected,
            "{CHECK_CONFIG_PATH} configuration changed since it was loaded"
        );
        ensure!(
            super::explicit::definitions(&document)?
                .iter()
                .any(|definition| definition.name() == check_id),
            "unknown check: {check_id}"
        );
        WorkspaceExclusion::Check.set(&self.data_root, &self.workspace, check_id, ignore)?;
        self.catalog(None)
    }

    async fn publish_definitions(
        &self,
        owner: crate::timeline::TimelineOwner,
        edit: DefinitionEdit,
        sink: Option<&crate::broker::publication::SessionUpdateSink>,
        editing: Option<&AtomicBool>,
        authority: Option<&crate::tools::TaskAuthority>,
    ) -> Result<Catalog> {
        if let Some(authority) = authority {
            authority.validate_scope()?;
            authority.admit_mutation()?;
        }
        ensure!(
            owner.session_id() == self.session_id,
            "check configuration crosses sessions"
        );
        crate::storage::writer::HistoryWriter::lease_for(&self.data_root)?
            .validate_timeline_owner(&owner)?;
        ensure!(
            self.active()?.is_none(),
            "check setup cannot change an active run"
        );
        let directory = match &edit {
            DefinitionEdit::Replace { directory, .. } => directory.clone(),
            DefinitionEdit::EditOne { .. } => self.workspace.join(".forge"),
        };
        let validate_directory = || -> Result<()> {
            ensure!(
                super::config::checks_directory(&self.workspace)? == directory,
                "check configuration directory changed or is not local to this editor"
            );
            Ok(())
        };
        validate_directory()?;
        let config_lock = crate::workspace_lock::lock_check_config(&directory)?;
        validate_directory()?;
        let destination = directory.join("checks.toml");
        let original = super::config::read_document_at(&self.workspace, &directory)?;
        let expected_revision = match &edit {
            DefinitionEdit::Replace { request, .. } => &request.expected_revision,
            DefinitionEdit::EditOne {
                expected_revision, ..
            } => expected_revision,
        };
        ensure!(
            original.source_revision == *expected_revision,
            "{CHECK_CONFIG_PATH} configuration changed since it was loaded"
        );
        let mut document = original.clone();
        let (definition_count, captured_helpers) = match edit {
            DefinitionEdit::Replace { request, .. } => {
                let checks = request.replacement(&document.checks, &self.ignored_checks()?)?;
                let definition_count = checks.len();
                document.checks = SavedChecks::List(checks);
                (definition_count, request.helpers)
            }
            DefinitionEdit::EditOne {
                check_id, change, ..
            } => {
                super::explicit::definitions(&document)?;
                let SavedChecks::List(checks) = &mut document.checks else {
                    crate::error::bail!("checks are not configured");
                };
                let index = checks
                    .iter()
                    .position(|entry| entry.name() == check_id.as_str())
                    .with_context(|| format!("unknown check: {check_id}"))?;
                match change {
                    UserDefinitionChange::Delete => {
                        checks.remove(index);
                    }
                }
                (checks.len(), Vec::new())
            }
        };
        let mut helpers = Vec::new();
        let mut helper_path = std::collections::BTreeSet::new();
        for helper in captured_helpers {
            let destination = super::config::helper_destination(&directory, &helper.path)?;
            ensure!(
                helper_path.insert(destination.clone()),
                "duplicate helper path: {}",
                helper.path
            );
            let previous = match std::fs::read(&destination) {
                Ok(source) => Some(source),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
                Err(error) => return Err(error.into()),
            };
            ensure!(
                previous.as_ref().map(|source| crate::plan::digest(source))
                    == helper.expected_digest,
                "helper changed since setup began: {}",
                helper.path
            );
            helpers.push((destination, previous, helper.source.into_bytes()));
        }
        let replacement = render_toml(
            &read_toml_source(&directory)?,
            &original.checks,
            document.checks.entries()?,
        )?.into_bytes();
        ensure!(
            super::config::read_document_at(&self.workspace, &directory)? == original,
            "{CHECK_CONFIG_PATH} configuration changed during validation"
        );
        for (path, previous, _) in &helpers {
            super::config::reject_links(&directory, path)?;
            ensure!(
                std::fs::read(path).ok().as_ref() == previous.as_ref(),
                "helper changed during validation"
            );
        }
        ensure!(
            editing.is_none_or(|permission| permission.load(Ordering::Acquire)),
            "Check editing was disabled before configuration publication"
        );
        let commit = |written_helpers: &mut usize| {
            validate_directory()?;
            ensure!(
                editing.is_none_or(|permission| permission.load(Ordering::Acquire)),
                "Check editing was disabled before configuration publication"
            );
            ensure!(
                super::config::read_document_at(&self.workspace, &directory)? == original,
                "{CHECK_CONFIG_PATH} configuration changed before setup publication"
            );
            for (path, previous, _) in &helpers {
                super::config::reject_links(&directory, path)?;
                ensure!(
                    std::fs::read(path).ok().as_ref() == previous.as_ref(),
                    "helper changed before setup publication"
                );
            }
            std::fs::create_dir_all(&directory)?;
            let mut temporary = tempfile::NamedTempFile::new_in(&directory)?;
            temporary.write_all(&replacement)?;
            for (path, _, source) in &helpers {
                validate_directory()?;
                super::config::reject_links(&directory, path)?;
                std::fs::create_dir_all(path.parent().unwrap())?;
                std::fs::write(path, source)?;
                *written_helpers += 1;
            }
            validate_directory()?;
            ensure!(
                super::config::read_document_at(&self.workspace, &directory)? == original,
                "{CHECK_CONFIG_PATH} configuration changed before setup publication"
            );
            temporary
                .persist(&destination)
                .map_err(|error| error.error)?;
            Ok::<_, crate::error::HarnessError>(())
        };
        let publication = || {
            let mut written_helpers = 0;
            let result = commit(&mut written_helpers);
            if result.is_err() {
                for (path, previous, source) in &helpers[..written_helpers] {
                    super::config::reject_links(&directory, path)?;
                    if std::fs::read(path).ok().as_ref() == Some(source) {
                        if let Some(previous) = previous {
                            std::fs::write(path, previous)?;
                        } else {
                            std::fs::remove_file(path)?;
                        }
                    }
                }
            }
            result
        };
        match authority {
            Some(authority) => authority.commit(publication)?,
            None => publication()?,
        }
        drop(config_lock);
        let snapshot = super::load_effective(&self.workspace, &self.data_root)?;
        let mut run = self.prepare(
            snapshot,
            super::CheckAdmission {
                owner,
                request: Default::default(),
                overrides: BTreeMap::new(),
                task_overrides: Default::default(),
                inventory: super::ChangeInventory::Known(Vec::new()),
                shell: CheckShell::default(),
                trigger: "Configuration saved".into(),
                task_id: None,
                revision: 0,
            },
        )?;
        run.commands.clear();
        run.lifecycle.clear();
        run.state = super::CheckState::Skipped;
        run.completed_at_ms = Some(super::supervisor::now_ms());
        run.record(
            super::CheckEventKind::ConfigurationSaved,
            None,
            format!("Check configuration saved · {definition_count} definitions"),
        );
        let run = run.into_record();
        if let Some(authority) = authority {
            self.publish_with_authority(&run, sink, authority)?;
        } else {
            self.publish(&run, sink).await?;
        }
        self.catalog(None)
    }
}

#[cfg(test)]
mod tests {
    use super::model_check_operations;
    use crate::checks::CheckPurpose;

    #[test]
    fn model_check_access_is_not_frozen_by_agents_active_at_turn_start() {
        let operations = model_check_operations(false);
        assert!(operations.allows(CheckPurpose::Verify));
        assert!(operations.allows(CheckPurpose::Prepare));
    }

    #[test]
    fn check_setup_still_blocks_model_owned_check_operations() {
        let operations = model_check_operations(true);
        assert!(!operations.allows(CheckPurpose::Verify));
        assert!(!operations.allows(CheckPurpose::Prepare));
    }
}
