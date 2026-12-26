use super::{CHECK_CONFIG_PATH, CheckSupervisor, ConfigSnapshot};
use crate::error::{Context, Result, ensure};
use crate::history::preferences::WorkspaceExclusion;
use crate::session::approvals::matcher::PermissionTarget;
use crate::session::provider::ThreadScope;
use crate::{
    session::ApprovalMode,
    session::provider::{HarnessEventSink, PromptMode},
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
        Arc,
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

#[derive(Clone, Debug, serde::Serialize)]
struct CatalogDefinition {
    #[serde(flatten)]
    definition: super::Definition,
    ignore: bool,
}

#[derive(Clone, Debug, serde::Serialize)]
pub struct Catalog {
    pub(crate) configured: bool,
    pub(crate) revision: String,
    history: Vec<super::CheckRun>,
    active_run: Option<String>,
    task_id: Option<String>,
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
    },
}

/// Restricts provider check tools to one authenticated root interaction and captured task.
pub(crate) struct CheckToolScope {
    runner: Arc<CheckSupervisor>,
    task_id: Option<String>,
    mode: PromptMode,
    permission: ApprovalMode,
    permissions: Arc<crate::session::provider::approval::Approvals>,
    /// File access of the bound invocation. Absent until a provider turn binds the tools.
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

/// Settings, permissions, and cancellation for check tools in the live root turn.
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

    /// Reject discovery after its requesting invocation loses ownership or is cancelled.
    fn validate_live(&self) -> Result<()> {
        if let Some(task) = &self.callback_permit {
            task.validate_scope()?;
        }
        ensure!(
            self.is_live(),
            "check tools belong to an inactive interaction"
        );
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
        ensure!(
            self.is_live(),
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
            forge_tools::toolsets::CHECK_DEFINITION_EDIT => {
                ensure!(
                    self.editing_enabled(),
                    "{}",
                    forge_tools::toolsets::unavailable_reason(
                        forge_tools::toolsets::CHECK_DEFINITION_EDIT
                    )
                );
                let request = ConfigureChecks::deserialize(arguments)?;
                let workspace = &self.runner.workspace;
                let ignored = self.runner.ignored_checks()?;
                let directory = super::config::checks_directory(workspace)?;
                let review = request.review(workspace, &directory, &ignored)?;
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
                        |path| crate::session::approvals::matcher::PermissionTarget::Write {
                            path: path.to_string_lossy().into_owned(),
                        },
                    )
                    .collect();
                self.authorize(self.approval_mode()?, target_list, &self.authorization)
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
                        resolution
                            == crate::session::provider::approval::ApprovalResolution::AllowOnce,
                        "check configuration update was not approved"
                    );
                }
                ensure!(
                    self.is_live(),
                    "check configuration was interrupted during review"
                );
                let published = self
                    .runner
                    .replace_definitions(
                        self.runner
                            .exchange_placement(self.scope.exchange_id.as_str())?,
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
                ensure!(
                    permits_model_run(&self.mode, self.check_setup_active),
                    "this check operation is unavailable during check setup or plan execution"
                );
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
                let requested = invocation.clone();
                let run = self.runner.prepare_invocation(
                    workspace.as_deref().unwrap_or(&self.runner.workspace),
                    self.runner
                        .exchange_placement(self.scope.exchange_id.as_str())?,
                    invocation,
                    self.task_id.clone(),
                )?;

                if let Some(workspace) = &workspace {
                    self.review_external_run(workspace, &run).await?;
                }
                return self.respond(ToolResult::Started {
                    ids: self
                        .runner
                        .requests()?
                        .start(
                            self.scope.clone(),
                            self.callback_permit.clone(),
                            requested,
                            run,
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
                let run = self.runner.status(id, wait_ms).await?;
                ToolResult::Status(Box::new(super::response::summary(&run)))
            }
            "check_list" => ToolResult::Active(self.runner.active_summaries()?),
            "check_detail" => {
                let request = super::DetailRequest::deserialize(arguments)?;
                // A run another session in this workspace saved, such as one a handoff cites, is readable too.
                let run = self.runner.detail_run(&request.run_id)?;
                ToolResult::Detail(Box::new(
                    tokio::task::spawn_blocking(move || super::response::detail(&run, &request))
                        .await
                        .context("read completed check details")??,
                ))
            }
            "check_cancel" => {
                let id = RunQuery::deserialize(arguments)?.run_id;
                self.runner
                    .requests()?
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
        self.authorize(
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
        Ok((
            document,
            WorkspaceExclusion::Check.load(&self.runner.data_root, workspace)?,
        ))
    }

    /// Bind an Ask-mode decision to the exact invocation and setup accepted by the queue.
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
            .review(
                "Run check in another workspace".into(),
                detail,
                &self.authorization,
            )
            .await?;
        ensure!(
            resolution == crate::session::provider::approval::ApprovalResolution::AllowOnce,
            "cross-workspace check execution was not approved"
        );
        self.validate_live()
    }

    /// Resolve the requesting owner's current approval mode before external authorization.
    fn approval_mode(&self) -> Result<ApprovalMode> {
        Ok(self
            .permissions
            .approval_mode(&self.scope.thread())?
            .unwrap_or(self.permission))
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
        ensure!(
            self.is_live(),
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
        let document = super::config::read_document_at(directory)?;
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
    let mut document: DocumentMut = source
        .parse()
        .map_err(|error: toml_edit::TomlError| crate::HarnessError::Rejected(error.to_string()))?;
    let existing = document
        .remove("checks")
        .and_then(|item| item.into_array_of_tables().ok());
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
    let position = previous
        .get(0)
        .and_then(toml_edit::Table::position)
        .unwrap_or(isize::MAX);
    let mut replacement = ArrayOfTables::new();
    for definition in definitions {
        let index = previous
            .iter()
            .position(|entry| entry.get("name").and_then(Item::as_str) == Some(definition.name()));
        let mut entry = if let Some(index) = index {
            let mut table = previous.remove(index);
            if !saved.contains(definition) {
                let next = definition_table(definition)?;
                forge_history::config_file::reconcile(&mut table, &next);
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
    pub fn catalog(&self, task_id: Option<&str>) -> Result<Catalog> {
        let document = super::config::read_document(&self.workspace)?;
        let revision = document.source_revision.clone();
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
        let configuration = match snapshot {
            Ok((snapshot, definitions)) => CatalogConfiguration::Ready {
                snapshot,
                definitions,
                error: (),
            },
            Err(error) => CatalogConfiguration::Invalid {
                snapshot: (),
                error: format!("{error:#}"),
            },
        };
        Ok(Catalog {
            configured,
            revision,
            history: self.history()?,
            active_run: self.active()?,
            task_id: task_id.map(str::to_owned),
            configuration,
        })
    }

    /// Replace the check definitions and their helpers, and record the new configuration.
    pub(super) async fn replace_definitions(
        self: &Arc<Self>,
        placement: crate::session::timeline::TimelinePlacement,
        request: ConfigureChecks,
        directory: PathBuf,
        editing: &AtomicBool,
        task: Option<&crate::session::tasks::TaskCallbackPermit>,
    ) -> Result<Catalog> {
        if let Some(task) = task {
            task.validate_scope()?;
            task.admit_mutation()?;
        }
        self.validate_placement(&placement)?;
        let expected_revision = request.expected_revision.clone();
        let ignored = self.ignored_checks()?;
        let count = self.write_definitions(
            &directory,
            &expected_revision,
            Some(editing),
            task,
            |saved| {
                let checks = request.replacement(saved, &ignored)?;
                Ok((checks, request.helpers))
            },
        )?;
        self.record_configuration(placement, count, task).await?;
        self.catalog(None)
    }

    /// Delete one saved check at the configuration revision seen by the editor.
    pub(crate) fn delete_definition(
        &self,
        check_id: &str,
        expected_revision: &str,
    ) -> Result<Catalog> {
        let reservation = super::CheckReservation::acquire(
            &self.data_root,
            &self.workspace,
            crate::workspace_lock::RepositoryAccess::Write,
        )?;
        let directory = self.workspace.join(".forge");
        self.write_definitions(&directory, expected_revision, None, None, |saved| {
            let mut checks = saved.entries()?.to_vec();
            super::explicit::validate_definitions(&checks)?;
            let index = checks
                .iter()
                .position(|entry| entry.name() == check_id)
                .with_context(|| format!("unknown check: {check_id}"))?;
            checks.remove(index);
            Ok((checks, Vec::new()))
        })?;
        reservation.published()?;
        self.catalog(None)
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

    /// Publish changed definitions and helpers together, and get the new definition count.
    fn write_definitions(
        &self,
        directory: &Path,
        expected_revision: &str,
        editing: Option<&AtomicBool>,
        task: Option<&crate::session::tasks::TaskCallbackPermit>,
        change: impl FnOnce(
            &SavedChecks,
        ) -> Result<(
            Vec<super::Definition>,
            Vec<forge_checks::request::CheckHelper>,
        )>,
    ) -> Result<usize> {
        ensure!(
            self.active()?.is_none(),
            "check setup cannot change an active run"
        );
        let validate_directory = || -> Result<()> {
            ensure!(
                super::config::checks_directory(&self.workspace)? == directory,
                "check configuration directory changed or is not local to this editor"
            );
            Ok(())
        };
        validate_directory()?;
        let _config_lock = crate::workspace_lock::lock_check_config(directory)?;
        validate_directory()?;
        let destination = directory.join("checks.toml");
        let original = super::config::read_document_at(directory)?;
        ensure!(
            original.source_revision == expected_revision,
            "{CHECK_CONFIG_PATH} configuration changed since it was loaded"
        );
        let (definitions, captured_helpers) = change(&original.checks)?;
        let mut helpers = Vec::new();
        let mut helper_path = std::collections::BTreeSet::new();
        for helper in captured_helpers {
            let destination = super::config::helper_destination(directory, &helper.path)?;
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
            &read_toml_source(directory)?,
            &original.checks,
            &definitions,
        )?
        .into_bytes();
        ensure!(
            super::config::read_document_at(directory)? == original,
            "{CHECK_CONFIG_PATH} configuration changed during validation"
        );
        for (path, previous, _) in &helpers {
            super::config::reject_links(directory, path)?;
            ensure!(
                std::fs::read(path).ok().as_ref() == previous.as_ref(),
                "helper changed during validation"
            );
        }
        ensure!(
            editing.is_none_or(|permission| permission.load(Ordering::Acquire)),
            "Check editing was disabled before configuration publication"
        );
        let write_configuration = |written_helpers: &mut usize| {
            validate_directory()?;
            ensure!(
                editing.is_none_or(|permission| permission.load(Ordering::Acquire)),
                "Check editing was disabled before configuration publication"
            );
            ensure!(
                super::config::read_document_at(directory)? == original,
                "{CHECK_CONFIG_PATH} configuration changed before setup publication"
            );
            for (path, previous, _) in &helpers {
                super::config::reject_links(directory, path)?;
                ensure!(
                    std::fs::read(path).ok().as_ref() == previous.as_ref(),
                    "helper changed before setup publication"
                );
            }
            std::fs::create_dir_all(directory)?;
            let mut temporary = tempfile::NamedTempFile::new_in(directory)?;
            temporary.write_all(&replacement)?;
            for (path, _, source) in &helpers {
                validate_directory()?;
                super::config::reject_links(directory, path)?;
                std::fs::create_dir_all(path.parent().unwrap())?;
                std::fs::write(path, source)?;
                *written_helpers += 1;
            }
            validate_directory()?;
            ensure!(
                super::config::read_document_at(directory)? == original,
                "{CHECK_CONFIG_PATH} configuration changed before setup publication"
            );
            temporary
                .persist(&destination)
                .map_err(|error| error.error)?;
            Ok::<_, crate::error::HarnessError>(())
        };
        let save_configuration = || {
            let mut written_helpers = 0;
            let result = write_configuration(&mut written_helpers);
            if result.is_err() {
                for (path, previous, source) in &helpers[..written_helpers] {
                    super::config::reject_links(directory, path)?;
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
        match task {
            Some(task) => task.while_current(save_configuration)?,
            None => save_configuration()?,
        }
        Ok(definitions.len())
    }

    /// Add the saved configuration to the exchange that changed it.
    async fn record_configuration(
        self: &Arc<Self>,
        placement: crate::session::timeline::TimelinePlacement,
        definition_count: usize,
        task: Option<&crate::session::tasks::TaskCallbackPermit>,
    ) -> Result<()> {
        let snapshot = super::load_effective(&self.workspace, &self.data_root)?;
        let mut run = self.new_run(&self.workspace, placement, snapshot, None)?;
        run.state = super::CheckState::Skipped;
        run.completed_at_ms = Some(forge_exchange::checks::now_ms());
        run.record(
            super::CheckEventKind::ConfigurationSaved,
            None,
            format!("Check configuration saved · {definition_count} definitions"),
        );
        self.save_configuration_run(run, task).await
    }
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
