use super::{CHECK_CONFIG_PATH, CheckSupervisor, ConfigSnapshot, RunRequest};
use crate::provider::ScopeOwner;
use crate::storage::preferences::WorkspaceExclusion;
use crate::{
    provider::{HarnessEventSink, PromptMode},
    session::{ApprovalMode, CheckShell},
};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    io::Write,
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
};

#[derive(Clone, Debug, Default, Deserialize, Eq, schemars::JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Retains user-selected check states independently of the project configuration.
pub(crate) struct CheckOverrides {
    #[serde(default)]
    pub enabled: BTreeMap<String, bool>,
    #[serde(default)]
    /// Task-local automatic selection preferences.
    pub auto: BTreeMap<String, bool>,
    #[serde(default)]
    pub scopes: BTreeMap<String, super::CheckScope>,
}

#[derive(Clone, Debug, Deserialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
/// Captures one helper change with its previously inspected content identity.
pub(crate) struct CheckHelper {
    pub path: String,
    pub source: String,
    pub expected_digest: Option<String>,
}

#[derive(Clone, Debug, Deserialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
/// Publishes only check settings and explicitly captured managed helper files.
pub(crate) struct ConfigureChecks {
    pub expected_revision: String,
    pub config: Vec<super::explicit::Definition>,
    #[serde(default)]
    pub helpers: Vec<CheckHelper>,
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
    agent: Arc<crate::agent::AgentCoordinator>,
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
    pub agent: Arc<crate::agent::AgentCoordinator>,
    pub cancelled: tokio::sync::watch::Receiver<bool>,
    pub sink: Option<crate::broker::publication::SessionUpdateSink>,
}

/// Decide whether a foreground model may start `check_run` itself.
///
/// Verify permits read-only checks, Resolve permits explicit fixes, and ordinary chat permits
/// both. Check setup and active delegated agents exclude model-owned check operations.
pub(crate) fn model_check_operations(
    check_setup_active: bool,
    active_agent_count: usize,
) -> CheckToolOperations {
    if check_setup_active || active_agent_count != 0 {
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
        let mut delivery = self
            .0
            .delivery
            .lock()
            .map_err(|_| anyhow::anyhow!("check delivery lock poisoned"))?;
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
            agent: Arc::clone(&self.agent),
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
                    .map_err(|_| anyhow::anyhow!("check delivery lock poisoned"))?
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
            agent,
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
            agent,
            cancelled,
            authorization: authorization_sink,
            delivery: Arc::new(Mutex::new(Some(CheckDelivery { lifecycle: sink }))),
            task_authority,
        });
        (Arc::clone(&scope), CheckToolLease(scope))
    }

    pub(crate) async fn invoke(
        &self,
        name: &str,
        arguments: impl std::borrow::Borrow<Value>,
    ) -> Result<String> {
        self.invoke_inner(name, arguments.borrow(), None).await
    }

    /// Preserve authenticated host tool identity when requesting owner-controlled check work.
    pub(crate) async fn invoke_with_identity(
        &self,
        name: &str,
        arguments: impl std::borrow::Borrow<Value>,
        identity: forge_provider_api::control::ToolCallId,
    ) -> Result<String> {
        self.invoke_inner(name, arguments.borrow(), Some(identity))
            .await
    }

    async fn invoke_inner(
        &self,
        name: &str,
        arguments: &Value,
        identity: Option<forge_provider_api::control::ToolCallId>,
    ) -> Result<String> {
        if let Some(authority) = &self.task_authority {
            authority.validate_scope()?;
            if !crate::tools::is_read_only(name) {
                authority.admit_mutation()?;
            }
        }
        let delivery = self
            .delivery
            .lock()
            .map_err(|_| anyhow::anyhow!("check delivery lock poisoned"))?
            .clone()
            .context("check tools belong to an inactive interaction")?;
        ensure!(
            !*self.cancelled.borrow(),
            "check tools belong to an inactive interaction"
        );
        let document = super::config::read_document(&self.runner.workspace)?;
        let definitions = super::explicit::definitions(&document)?;
        let ignored = self.runner.ignored_checks()?;
        let available = || {
            definitions
                .iter()
                .filter(|definition| !ignored.contains(definition.name()))
        };
        let result = match name {
            "check_definition_list" => {
                json!({
                    "revision":crate::plan::digest(&serde_json::to_vec(&document)?),
                    "definitions":available().map(|definition| {
                        let mut entry = json!({
                            "name":definition.name(), "type":definition.category(),
                            "operations":definition.capabilities()
                        });
                        if let Some(group) = definition.serial_group() {
                            entry["serial_group"] = json!(group);
                        }
                        entry
                    }).collect::<Vec<_>>(),
                    "builtins":super::explicit::Builtin::ALL, "check_editing":self.editing_enabled()
                })
            }
            "check_definition_details" => {
                let id = arguments["check"].as_str().context("check is required")?;
                let definition = available()
                    .find(|definition| definition.name() == id)
                    .with_context(|| format!("unknown check definition: {id}"))?;
                json!({
                    "revision":crate::plan::digest(&serde_json::to_vec(&document)?),
                    "definition":definition, "operations":definition.capabilities()
                })
            }
            crate::tools::CHECK_DEFINITION_EDIT => {
                ensure!(
                    self.editing_enabled(),
                    "{}",
                    crate::tools::unavailable_tool_reason(crate::tools::CHECK_DEFINITION_EDIT)
                );
                ensure!(
                    self.agent.active_count() == 0,
                    "check setup cannot race active agents"
                );
                let request = ConfigureChecks::deserialize(arguments)?;
                let workspace = &self.runner.workspace;
                let directory = super::config::checks_directory(workspace)?;
                let review = request.review(workspace, &directory, &ignored)?;
                let original = super::config::read_document_at(workspace, &directory)?;
                let proposed = serde_json::to_value(&request.config)?;
                let visible = visible_checks(&original["checks"], &ignored);
                let before = definitions_by_name(&visible);
                let after = definitions_by_name(&proposed);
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
                    .collect::<Result<Vec<_>>>()?;
                let target_list = std::iter::once(directory.join("checks.json"))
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
                            .map_err(|_| anyhow::anyhow!("check delivery lock poisoned"))?
                            .is_some(),
                    "check configuration was interrupted during review"
                );
                ensure!(
                    self.agent.active_count() == 0,
                    "an agent started during check configuration authorization"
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
                json!({
                    "revision":published["revision"],"changed_checks":changed_checks,
                    "changed_helpers":changed_helpers,"checks_executed":false
                })
            }
            "check_run" => {
                let invocation = super::explicit::Invocation::deserialize(arguments)?;
                let definition = available()
                    .find(|definition| definition.name() == invocation.check)
                    .with_context(|| format!("unknown check: {}", invocation.check))?;
                definition.validate_invocation(&invocation)?;
                let request = RunRequest::from(invocation);
                ensure!(
                    self.operations.allows(request.purpose)
                        && self.agent.active_count() == 0
                        && !matches!(
                            self.mode,
                            PromptMode::Plan
                                | PromptMode::PlanDiscussion
                        ),
                    "this check operation is unavailable: plan Verify permits read-only checks, Resolve permits fixes, and check setup or active delegated agents exclude both"
                );
                let call_id = identity
                    .clone()
                    .context("check_run requires authenticated tool-call identity")?;
                let launch_hold = self.agent.hold_launches()?;
                let retained_request = request.clone();
                let run = self.runner.prepare_request(
                    self.runner
                        .exchange_owner(self.scope.exchange_id.as_str())?,
                    request,
                    self.task_id.clone(),
                    self.shell,
                    "Agent requested".into(),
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
                ensure!(
                    self.agent.active_count() == 0,
                    "an agent started during check resolution"
                );
                json!({"run_id":self.runner.owner_sender()?.start(
                    self.scope.clone(), self.task_authority.clone(), call_id, retained_request, run, delivery.lifecycle, self.cancelled.clone(), launch_hold,
                ).await?})
            }
            "check_status" => {
                let id = arguments["run_id"].as_str().context("run_id is required")?;
                let wait_ms = arguments["wait_ms"].as_u64().unwrap_or(0);
                self.runner.status_summary(id, wait_ms).await?
            }
            "check_list" => self.runner.active_summaries()?,
            "check_detail" => {
                let request = super::DetailRequest::deserialize(arguments)?;
                // A run another session in this workspace saved, such as one a handoff cites, is readable too.
                let run = self.runner.detail_run(&request.run_id).await?;
                tokio::task::spawn_blocking(move || super::response::detail(&run, &request))
                    .await
                    .context("read completed check details")??
            }
            "check_cancel" => {
                let id = arguments["run_id"].as_str().context("run_id is required")?;
                self.runner
                    .owner_sender()?
                    .cancel(self.scope.clone(), id.to_owned())
                    .await?;
                json!({"run_id":id,"cancellation_requested":true})
            }
            _ => anyhow::bail!("unknown checks tool"),
        };
        if let Some(authority) = &self.task_authority {
            authority.validate_scope()?;
        }
        let mut result = result;
        if matches!(name, "check_run" | "check_status" | "check_list")
            && let Some(reply) = result.as_object_mut()
        {
            let retired = self.runner.retired_runs()?;
            if !retired.is_empty() {
                reply.insert(
                    "stopped_runs".into(),
                    json!({
                        "run_ids": retired,
                        "note": "A user interrupt stopped these runs. No check_result will be delivered for them, so do not wait for one. Run a check again when its result is still needed.",
                    }),
                );
            }
        }
        Ok(serde_json::to_string(&result)?)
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
                .map_err(|_| anyhow::anyhow!("check delivery lock poisoned"))?
                .is_some()
                && !*self.cancelled.borrow(),
            "check operation was interrupted during authorization"
        );
        Ok(())
    }
}

impl ConfigureChecks {
    fn review(
        &self,
        workspace: &Path,
        directory: &Path,
        ignored: &std::collections::BTreeSet<String>,
    ) -> Result<String> {
        let document = super::config::read_document_at(workspace, directory)?;
        ensure!(
            crate::plan::digest(&serde_json::to_vec(&document)?) == self.expected_revision,
            "{CHECK_CONFIG_PATH} configuration changed since setup began"
        );
        self.replacement(&document["checks"], ignored)?;
        let before = serde_json::to_string_pretty(&visible_checks(&document["checks"], ignored))?;
        let after = serde_json::to_string_pretty(&self.config)?;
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
            detail.push_str(&format!(
                "\n### Helper: {}\n",
                serde_json::to_string(&helper.path)?
            ));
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
        original: &Value,
        ignored: &std::collections::BTreeSet<String>,
    ) -> Result<Value> {
        ensure!(
            self.config
                .iter()
                .all(|definition| !ignored.contains(definition.name())),
            "check name is reserved by an ignored definition"
        );
        let Value::Array(mut replacement) = serde_json::to_value(&self.config)? else {
            unreachable!("check definitions serialize as a list");
        };
        if let Some(entries) = original.as_array() {
            for (index, entry) in entries.iter().enumerate() {
                if entry["name"]
                    .as_str()
                    .is_some_and(|name| ignored.contains(name))
                {
                    replacement.insert(index.min(replacement.len()), without_legacy_ignore(entry));
                }
            }
        }
        let checks = Value::Array(replacement);
        super::explicit::definitions(&json!({"checks":checks}))?;
        Ok(checks)
    }
}

fn visible_checks(checks: &Value, ignored: &std::collections::BTreeSet<String>) -> Value {
    match checks {
        Value::Array(entries) => Value::Array(
            entries
                .iter()
                .filter(|entry| {
                    !entry["name"]
                        .as_str()
                        .is_some_and(|name| ignored.contains(name))
                })
                .map(without_legacy_ignore)
                .collect(),
        ),
        _ => checks.clone(),
    }
}

fn without_legacy_ignore(entry: &Value) -> Value {
    let mut entry = entry.clone();
    if let Some(fields) = entry.as_object_mut() {
        fields.remove("ignore");
    }
    entry
}

fn definitions_by_name(checks: &Value) -> BTreeMap<&str, &Value> {
    checks
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|entry| Some((entry.get("name")?.as_str()?, entry)))
        .collect()
}

impl CheckSupervisor {
    /// Get check names hidden by this worktree's personal preferences.
    fn ignored_checks(&self) -> Result<std::collections::BTreeSet<String>> {
        WorkspaceExclusion::Check.load(&self.data_root, &self.workspace)
    }

    /// Projects saved configuration, task controls, and history without inventing defaults.
    pub(crate) fn catalog(&self, task_id: Option<&str>) -> Result<Value> {
        let document = super::config::read_document(&self.workspace)?;
        let revision = crate::plan::digest(&serde_json::to_vec(&document)?);
        let overrides = self.overrides(task_id)?;
        let ignored = self.ignored_checks()?;
        let snapshot = super::explicit::definitions(&document).and_then(|definitions| {
            let mut snapshot = ConfigSnapshot::from_definitions(&self.workspace, &definitions)?;
            snapshot.exclude_checks(&ignored);
            let definitions = definitions
                .iter()
                .map(|definition| {
                    let mut row = serde_json::to_value(definition)?;
                    row["ignore"] = json!(ignored.contains(definition.name()));
                    Ok(row)
                })
                .collect::<Result<Vec<_>>>()?;
            Ok((snapshot, definitions))
        });
        let configured = document.get("checks").is_some();
        Ok(match snapshot {
            Ok((snapshot, definitions)) => json!({
                "configured":configured, "revision":revision, "snapshot":snapshot,
                "definitions":definitions, "error":null,
                "history":self.history()?, "active_run":self.active()?, "task_id":task_id,
                "overrides":CheckOverrides::default()
            }),
            Err(error) => json!({
                "configured":configured, "revision":revision, "snapshot":null,
                "error":format!("{error:#}"), "overrides":overrides, "history":self.history()?,
                "active_run":self.active()?, "task_id":task_id, "changed_files":null,
                "applicability":[]
            }),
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
    ) -> Result<Value> {
        ensure!(
            self.active()?.is_none(),
            "check settings cannot change while a run is active"
        );
        let snapshot = ConfigSnapshot::load_effective(&self.workspace, &self.data_root)?;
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
        let mut snapshot = ConfigSnapshot::load_effective(&self.workspace, &self.data_root)?;
        if snapshot.explicit.is_some() {
            return self.prepare_plan(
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
    ) -> Result<Value> {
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
    ) -> Result<Value> {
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
    pub(crate) fn set_definition_ignore(&self, params: Value) -> Result<Value> {
        let check_id = params["check_id"]
            .as_str()
            .context("check_id must be a string")?;
        let expected = params["expected_revision"]
            .as_str()
            .context("expected_revision must be a string")?;
        let ignore = params["ignore"]
            .as_bool()
            .context("ignore must be a boolean")?;
        let document = super::config::read_document(&self.workspace)?;
        ensure!(
            crate::plan::digest(&serde_json::to_vec(&document)?) == expected,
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
    ) -> Result<Value> {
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
        let config_lock = crate::repository_access::lock_check_config(&directory)?;
        validate_directory()?;
        let destination = directory.join("checks.json");
        let original = super::config::read_document_at(&self.workspace, &directory)?;
        let expected_revision = match &edit {
            DefinitionEdit::Replace { request, .. } => &request.expected_revision,
            DefinitionEdit::EditOne {
                expected_revision, ..
            } => expected_revision,
        };
        ensure!(
            crate::plan::digest(&serde_json::to_vec(&original)?) == *expected_revision,
            "{CHECK_CONFIG_PATH} configuration changed since it was loaded"
        );
        let mut document = original.clone();
        let (definition_count, captured_helpers) = match edit {
            DefinitionEdit::Replace { request, .. } => {
                let checks = request.replacement(&document["checks"], &self.ignored_checks()?)?;
                let definition_count = checks.as_array().map_or(0, Vec::len);
                document["checks"] = checks;
                (definition_count, request.helpers)
            }
            DefinitionEdit::EditOne {
                check_id, change, ..
            } => {
                super::explicit::definitions(&document)?;
                let checks = document
                    .get_mut("checks")
                    .and_then(Value::as_array_mut)
                    .context("checks are not configured")?;
                let index = checks
                    .iter()
                    .position(|entry| entry["name"] == check_id)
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
        let replacement = serde_json::to_vec_pretty(&document)?;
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
            Ok::<_, anyhow::Error>(())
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
        let snapshot = ConfigSnapshot::load_effective(&self.workspace, &self.data_root)?;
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
mod review_tests {
    use super::*;

    #[test]
    fn definition_replacement_preserves_ignored_entries() -> Result<()> {
        let original = json!([
            {"name":"old","builtin":"rust-nextest"},
            {"name":"hidden","builtin":"rust-nextest","ignore":true}
        ]);
        let config = |name| -> Result<_> {
            Ok(ConfigureChecks {
                expected_revision: String::new(),
                config: serde_json::from_value(json!([{"name":name,"builtin":"rust-nextest"}]))?,
                helpers: Vec::new(),
            })
        };
        let ignored = std::collections::BTreeSet::from(["hidden".into()]);
        assert_eq!(visible_checks(&original, &ignored), json!([original[0]]));
        let replacement = config("new")?.replacement(&original, &ignored)?;
        assert_eq!(replacement[0]["name"], "new");
        assert_eq!(
            replacement[1],
            json!({"name":"hidden","builtin":"rust-nextest"})
        );
        assert!(config("hidden")?.replacement(&original, &ignored).is_err());
        Ok(())
    }

    #[test]
    fn check_approval_review_matches_editor_recording() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let original = json!({"checks":[{"name":"lua-test","command":{"type":"test","run":{"select":[
            {"type":"all","argv":["nu","tests.nu"]},
            {"type":"file","argv":["nu","tests.nu","{path}"]}
        ]}}}]});
        std::fs::write(
            workspace.path().join(".forge.json"),
            serde_json::to_vec(&original)?,
        )?;
        let mut proposed = original["checks"].clone();
        proposed[0]["command"]["run"]["select"][0]["argv"] =
            json!(["nu", "tests.nu", "--partition", "non-host"]);
        let request = ConfigureChecks {
            expected_revision: crate::plan::digest(&serde_json::to_vec(&original)?),
            config: serde_json::from_value(proposed)?,
            helpers: vec![CheckHelper {
                path: ".forge/checks/example.nu".into(),
                source: "print 'ready'\n".into(),
                expected_digest: None,
            }],
        };
        let directory = workspace.path().join(".forge");
        let detail = request.review(workspace.path(), &directory, &Default::default())?;
        assert!(detail.contains("Raw configuration diff"));
        assert!(detail.contains("--partition"));
        assert!(detail.contains(".forge/checks/example.nu"));
        assert_eq!(
            super::super::config::read_document(workspace.path())?,
            original
        );
        assert!(!workspace.path().join(".forge/checks/example.nu").exists());
        let mut stale = request;
        stale.expected_revision = "stale".into();
        assert!(
            stale
                .review(workspace.path(), &directory, &Default::default())
                .is_err()
        );
        Ok(())
    }
}
