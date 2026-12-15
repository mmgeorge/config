use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use crate::error::{Context, Result, ensure};
use crate::protocol::lsp::{Analysis, Declaration};
use serde::{Deserialize, Serialize};
use tokio::sync::{Semaphore, oneshot, watch};

use crate::permissions::{
    document::PermissionDecision,
    matcher::{CompiledPermissionDocument, PermissionRequest, PermissionTarget},
};
use forge_protocol::{contract::SessionEventName, message::SessionEvent, outbound::MessageSender};

use super::mutation_error::{self, MutationError};
use super::render::Reply;
use super::request::Arguments;
use super::transaction::Prepared;

#[derive(Clone, Copy, Default)]
struct SelectionState {
    enabled: bool,
    generation: u64,
}

struct Selection(watch::Sender<SelectionState>);

impl Default for Selection {
    fn default() -> Self {
        Self(watch::channel(SelectionState::default()).0)
    }
}

struct Pending {
    session: String,
    scope: Arc<LspScope>,
    result: PendingReply,
    lifetime: watch::Sender<()>,
    upload: Option<AnalysisUpload>,
    response_upload: String,
}

/// Each request owner receives only its own editor result. Distinguish transport failures from
/// malformed rename preparations so mutation diagnostics retain their original category.
enum PendingReply {
    Query(oneshot::Sender<Result<Reply>>),
    Mutation(oneshot::Sender<mutation_error::Result<Prepared>>),
}

struct AnalysisUpload {
    path: String,
    total: usize,
    source: String,
}

#[derive(Serialize)]
struct Cancel<'a> {
    id: &'a str,
}

#[derive(Serialize)]
struct Mutation<'a, T> {
    id: &'a str,
    workspace: &'a Path,
    mutation: T,
}

#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum MutationControl {
    Release { committed: bool },
}

#[derive(Serialize)]
struct EditorQuery<'a, T> {
    id: &'a str,
    workspace: &'a Path,
    arguments: T,
}

#[derive(Deserialize, Default)]
struct Transfer<'a> {
    #[serde(default, deserialize_with = "chunk")]
    mutation_chunk: Option<&'a str>,
    offset: Option<u64>,
    #[serde(default)]
    mutation_complete: bool,
}

fn chunk<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<&'de str>, D::Error> {
    <&str>::deserialize(input).map(Some)
}

/// Read only upload controls before consuming a pending response. Other result
/// shapes belong to the pending query or mutation decoder, including invalid ones.
#[derive(Deserialize, Default)]
struct UploadHeader<'a> {
    #[serde(borrow, default, deserialize_with = "upload_controls")]
    result: Transfer<'a>,
}

fn upload_controls<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Transfer<'de>, D::Error> {
    struct Controls;

    impl<'de> serde::de::Visitor<'de> for Controls {
        type Value = Transfer<'de>;

        fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            formatter.write_str("editor result or mutation upload")
        }

        fn visit_map<M: serde::de::MapAccess<'de>>(self, map: M) -> Result<Self::Value, M::Error> {
            Transfer::deserialize(serde::de::value::MapAccessDeserializer::new(map))
        }

        fn visit_seq<S: serde::de::SeqAccess<'de>>(
            self,
            mut items: S,
        ) -> Result<Self::Value, S::Error> {
            while items.next_element::<serde::de::IgnoredAny>()?.is_some() {}
            Ok(Transfer::default())
        }

        fn visit_unit<E>(self) -> Result<Self::Value, E> {
            Ok(Transfer::default())
        }
        fn visit_str<E>(self, _: &str) -> Result<Self::Value, E> {
            Ok(Transfer::default())
        }
        fn visit_bool<E>(self, _: bool) -> Result<Self::Value, E> {
            Ok(Transfer::default())
        }
        fn visit_u64<E>(self, _: u64) -> Result<Self::Value, E> {
            Ok(Transfer::default())
        }
        fn visit_i64<E>(self, _: i64) -> Result<Self::Value, E> {
            Ok(Transfer::default())
        }
        fn visit_f64<E>(self, _: f64) -> Result<Self::Value, E> {
            Ok(Transfer::default())
        }
    }
    input.deserialize_any(Controls)
}

/// The pending request selects the concrete result after upload admission.
#[derive(Deserialize)]
struct EditorResult<T> {
    result: T,
}

struct Flight {
    service: Arc<LspService>,
    session: String,
    id: String,
    sender: MessageSender,
}

impl Drop for Flight {
    fn drop(&mut self) {
        if self
            .service
            .pending
            .lock()
            .unwrap()
            .remove(&self.id)
            .is_some()
        {
            let _ = self
                .sender
                .send_control(forge_protocol::message::Message::Event(
                    SessionEvent::new(
                        self.session.clone(),
                        SessionEventName::LspCancel,
                        Cancel { id: &self.id },
                    )
                    .expect("LSP cancellation contains only an ID"),
                ));
        }
    }
}

/// Owns bounded editor requests independently of provider and broker locks.
pub(crate) struct LspService {
    sender: Mutex<Option<MessageSender>>,
    pending: Mutex<HashMap<String, Pending>>,
    selection: Mutex<HashMap<String, Arc<Selection>>>,
    slots: Semaphore,
    pub(super) mutations: Arc<tokio::sync::Mutex<()>>,
}

impl Default for LspService {
    fn default() -> Self {
        Self {
            sender: Mutex::new(None),
            pending: Mutex::new(HashMap::new()),
            selection: Mutex::new(HashMap::new()),
            slots: Semaphore::new(4),
            mutations: Arc::new(tokio::sync::Mutex::new(())),
        }
    }
}

impl LspService {
    /// Bind the current host connection without acquiring session execution ownership.
    pub(crate) fn attach(&self, sender: MessageSender) {
        *self.sender.lock().unwrap() = Some(sender);
    }

    /// Revoke old scopes whenever the effective preference changes.
    pub(crate) fn set_enabled(&self, session: &str, enabled: bool) {
        let selection = self
            .selection
            .lock()
            .unwrap()
            .entry(session.into())
            .or_default()
            .clone();
        selection.0.send_if_modified(|state| {
            if state.enabled == enabled {
                return false;
            }
            state.enabled = enabled;
            state.generation = state
                .generation
                .checked_add(1)
                .expect("LSP selection generation does not exhaust u64");
            true
        });
    }

    /// Return the current preference for snapshots and transport initialization.
    pub(crate) fn enabled(&self, session: &str) -> bool {
        self.selection
            .lock()
            .unwrap()
            .get(session)
            .is_some_and(|selection| selection.0.borrow().enabled)
    }

    /// Cancel editor work before the host connection drains.
    pub(crate) fn close(&self) {
        self.sender.lock().unwrap().take();
        self.pending.lock().unwrap().clear();
    }

    /// Create one request authority from the live interaction and its read policy.
    pub(crate) fn scope(
        self: &Arc<Self>,
        session: String,
        interaction: String,
        root: PathBuf,
        workspace: PathBuf,
        policy: Arc<CompiledPermissionDocument>,
        cancelled: watch::Receiver<bool>,
    ) -> (Arc<LspScope>, LspLease) {
        let selection = self
            .selection
            .lock()
            .unwrap()
            .entry(session.clone())
            .or_default()
            .clone();
        let generation = selection.0.borrow().generation;
        let scope = Arc::new(LspScope {
            service: self.clone(),
            session,
            interaction,
            root,
            workspace,
            policy,
            mutation_policy: std::sync::RwLock::new(None),
            protected_path: std::sync::RwLock::new(None),
            cancelled,
            active: watch::channel(true).0,
            authority: std::sync::RwLock::new(None),
            selection,
            generation,
        });
        (scope.clone(), LspLease(scope))
    }

    /// Authorize target paths before the editor reads their contents.
    pub(crate) async fn authorize(
        &self,
        session: &str,
        id: &str,
        paths: Vec<String>,
    ) -> Result<std::collections::BTreeMap<String, bool>> {
        let (scope, mutation) = {
            let pending = self.pending.lock().unwrap();
            let request = pending.get(id).context("LSP request is no longer active")?;
            ensure!(
                request.session == session,
                "LSP response belongs to another session"
            );
            (
                request.scope.clone(),
                matches!(request.result, PendingReply::Mutation(_)),
            )
        };
        let mut allowed = std::collections::BTreeMap::new();
        for path in paths {
            let permitted = if mutation {
                let policy = scope
                    .mutation_policy
                    .read()
                    .map_err(|_| {
                        crate::error::HarnessError::Poisoned("LSP permission lock poisoned")
                    })?
                    .clone();
                policy.is_some_and(|policy| {
                    super::transaction::authorize(&scope, &policy, &path, false).is_ok()
                })
            } else {
                scope.authorize(&path).await.is_ok()
            };
            allowed.insert(path, permitted);
        }
        scope.check()?;
        Ok(allowed)
    }

    /// Receives ordered source chunks within the active request lifetime.
    pub(crate) async fn analyze_part(
        &self,
        session: &str,
        id: &str,
        path: &str,
        source: String,
        position: Option<(usize, usize)>,
        syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Result<Analysis> {
        let Some((offset, total)) = position else {
            return self.analyze(session, id, path, source, syntax).await;
        };
        let scope = {
            let pending = self.pending.lock().unwrap();
            let request = pending
                .get(id)
                .context("cancelled: LSP request is no longer active.")?;
            ensure!(
                request.session == session,
                "invalid_request: LSP session mismatch."
            );
            request.scope.clone()
        };
        scope.authorize(path).await?;
        let assembled = {
            let mut pending = self.pending.lock().unwrap();
            let request = pending
                .get_mut(id)
                .context("cancelled: LSP request is no longer active.")?;
            scope.check()?;
            if offset == 0 {
                ensure!(
                    request.upload.is_none(),
                    "invalid_request: Source transfer already active."
                );
                request.upload = Some(AnalysisUpload {
                    path: path.into(),
                    total,
                    source: String::new(),
                });
            }
            let upload = request
                .upload
                .as_mut()
                .context("invalid_request: Source transfer is missing.")?;
            ensure!(
                upload.path == path && upload.total == total && upload.source.len() == offset,
                "invalid_request: Source transfer identity or offset mismatch."
            );
            ensure!(
                source.len() <= total.saturating_sub(offset) && (!source.is_empty() || total == 0),
                "invalid_request: Source chunk exceeds declared size or is empty."
            );
            upload.source.push_str(&source);
            if upload.source.len() == total {
                request.upload.take().map(|upload| upload.source)
            } else {
                None
            }
        };
        match assembled {
            Some(source) => self.analyze(session, id, path, source, syntax).await,
            None => Ok(Analysis::Pending { pending: true }),
        }
    }

    /// Analyze an authorized live snapshot on the host's shared syntax workers.
    pub(crate) async fn analyze(
        &self,
        session: &str,
        id: &str,
        path: &str,
        source: String,
        syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Result<Analysis> {
        let (scope, mut lifetime) = {
            let pending = self.pending.lock().unwrap();
            let request = pending.get(id).context("LSP request is no longer active")?;
            ensure!(
                request.session == session,
                "LSP request belongs to another session"
            );
            (request.scope.clone(), request.lifetime.subscribe())
        };
        scope.authorize(path).await?;
        let language = forge_syntax::syntax::SyntaxLanguage::for_path(path)
            .context("unsupported source language")?;
        ensure!(
            language.supports(forge_syntax::syntax::LanguageCapability::Declarations),
            "unsupported structural language"
        );
        let request = forge_syntax::syntax::ParseRequest {
            source: forge_syntax::source::SourceVersion::new(
                source.into_bytes(),
                forge_syntax::source::Representation::Raw,
            )?,
            language,
            priority: forge_syntax::workers::WorkPriority::Foreground,
            deadline: Some(std::time::Instant::now() + Duration::from_secs(10)),
        };
        let analysis = syntax.declarations(request);
        tokio::pin!(analysis);
        let handle = tokio::select! {
            result = &mut analysis => result.map_err(crate::error::HarnessError::from)?,
            failure = scope.invalidated() => return Err(failure),
            _ = lifetime.changed() => crate::error::bail!("LSP request is no longer active"),
        };
        scope.check()?;
        let declarations = handle
            .declarations()
            .iter()
            .map(|declaration| Declaration {
                name: declaration.name.clone(),
                kind: declaration.kind.clone(),
                signature: declaration.signature.clone(),
                visibility: declaration.visibility.clone(),
                line: declaration.line,
                column: declaration.column,
                start_line: declaration.start_line,
                end_line: declaration.end_line,
                parent: declaration.parent,
                depth: declaration.depth,
                range_start_line: declaration.range_start_line,
                range_start_column: declaration.range_start_column,
                range_end_line: declaration.range_end_line,
                range_end_column: declaration.range_end_column,
            })
            .collect();
        Ok(Analysis::Complete {
            declarations,
            complete: true,
        })
    }

    /// Settle exactly one matching editor response while preserving its scope validation.
    pub(crate) fn respond(
        &self,
        session: &str,
        frame: &forge_protocol::message::Request,
    ) -> Result<()> {
        let crate::protocol::lsp::Respond { id, failure, .. } =
            frame
                .decode_params::<crate::protocol::lsp::Respond<Option<serde::de::IgnoredAny>>>()?;
        let mut pending = self.pending.lock().unwrap();
        let std::collections::hash_map::Entry::Occupied(entry) = pending.entry(id) else {
            crate::error::bail!("LSP request is no longer active");
        };
        let request = entry.get();
        ensure!(
            request.session == session,
            "LSP response belongs to another session"
        );
        request.scope.check()?;
        let transfer = if failure.is_none() {
            frame.decode_params::<UploadHeader<'_>>()?.result
        } else {
            Transfer::default()
        };
        if let Some(chunk) = transfer.mutation_chunk {
            let offset = transfer.offset.context("missing mutation chunk offset")?;
            let request = entry.into_mut();
            ensure!(
                usize::try_from(offset)? == request.response_upload.len(),
                "invalid mutation chunk order"
            );
            request.response_upload.push_str(chunk);
            return Ok(());
        }
        let uploaded = transfer.mutation_complete;
        if uploaded {
            // Reject incomplete JSON without consuming the pending request. A well-formed
            // response with a wrong shape belongs to the waiting tool's error path.
            crate::codec::from_str::<serde::de::IgnoredAny>(&request.response_upload)
                .context("invalid mutation response")?;
        }
        let request = entry.remove();
        drop(pending);
        match request.result {
            PendingReply::Query(sender) => {
                let reply = match failure {
                    Some(failure) => {
                        Err(crate::error::HarnessError::Rejected((failure).to_string()))
                    }
                    None => {
                        let decoded = if uploaded {
                            crate::codec::from_str(&request.response_upload)
                        } else {
                            frame
                                .decode_params::<EditorResult<Reply>>()
                                .map(|response| response.result)
                        };
                        decoded.context("invalid editor LSP response")
                    }
                };
                let _ = sender.send(reply);
            }
            PendingReply::Mutation(sender) => {
                let preparation = match failure {
                    Some(failure) => Err(MutationError::Service(
                        crate::error::HarnessError::Rejected((failure).to_string()),
                    )),
                    None => {
                        let decoded = if uploaded {
                            crate::codec::from_str(&request.response_upload)
                        } else {
                            frame
                                .decode_params::<EditorResult<Prepared>>()
                                .map(|response| response.result)
                        };
                        decoded.map_err(MutationError::Json)
                    }
                };
                let _ = sender.send(preparation);
            }
        }
        Ok(())
    }
}

/// Limits LSP access to one authenticated live interaction and preference generation.
pub(crate) struct LspScope {
    pub(super) service: Arc<LspService>,
    pub(super) session: String,
    pub(super) interaction: String,
    pub(super) root: PathBuf,
    pub(super) workspace: PathBuf,
    pub(super) policy: Arc<CompiledPermissionDocument>,
    pub(super) protected_path: std::sync::RwLock<Option<PathBuf>>,
    pub(super) mutation_policy:
        std::sync::RwLock<Option<Arc<crate::permissions::directory::DirectoryPolicy>>>,
    cancelled: watch::Receiver<bool>,
    active: watch::Sender<bool>,
    authority: std::sync::RwLock<Option<crate::tools::TaskAuthority>>,
    selection: Arc<Selection>,
    generation: u64,
}

impl LspScope {
    /// Reports whether this scope can advertise and invoke editor intelligence.
    pub(crate) fn available(&self) -> bool {
        self.check().is_ok() && self.service.sender.lock().unwrap().is_some()
    }

    pub(super) fn check(&self) -> Result<()> {
        ensure!(
            *self.active.borrow() && !*self.cancelled.borrow(),
            "cancelled: LSP request cancelled."
        );
        if let Some(authority) = self
            .authority
            .read()
            .map_err(|_| crate::error::HarnessError::Poisoned("LSP authority lock poisoned"))?
            .clone()
        {
            authority.validate_scope()?;
        }
        ensure!(
            self.selection.0.borrow().enabled
                && self.selection.0.borrow().generation == self.generation,
            "cancelled: LSP tools were disabled or their configuration changed."
        );
        Ok(())
    }

    /// Wait for cancellation, lease release, or a changed tool-selection generation.
    async fn invalidated(&self) -> crate::error::HarnessError {
        let mut cancelled = self.cancelled.clone();
        let mut active = self.active.subscribe();
        let mut selection = self.selection.0.subscribe();
        tokio::select! {
            _ = async {
                if cancelled.wait_for(|cancelled| *cancelled).await.is_err() {
                    std::future::pending::<()>().await;
                }
            } => {},
            _ = active.wait_for(|active| !*active) => {},
            _ = selection.wait_for(|selection| selection.generation != self.generation || !selection.enabled) => {},
        }
        self.check().err().unwrap_or_else(|| {
            crate::error::HarnessError::Rejected("cancelled: LSP request cancelled.".to_owned())
        })
    }

    async fn authorize(&self, path: &str) -> Result<PathBuf> {
        self.check()?;
        let path = Path::new(path);
        let absolute = if path.is_absolute() {
            path.to_path_buf()
        } else {
            self.workspace.join(path)
        };
        let absolute = match tokio::fs::canonicalize(&absolute).await {
            Ok(path) => path,
            Err(original) => tokio::fs::canonicalize(
                absolute
                    .parent()
                    .context("invalid_path: Path has no parent.")?,
            )
            .await
            .map_err(|error| {
                crate::error::HarnessError::from(error)
                    .with_secondary(crate::error::HarnessError::from(original))
                    .context(format!("path_not_found: {}", path.display()))
            })?
            .join(absolute.file_name().context("path has no file name")?),
        };
        let path = absolute
            .to_str()
            .context("path is not UTF-8")?
            .trim_start_matches("\\\\?\\")
            .replace('\\', "/");
        let decision = self.policy.evaluate(&PermissionRequest {
            id: self.interaction.clone(),
            provider: forge_provider_api::ProviderId::new("harness-lsp")
                .expect("static provider identity is valid"),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![PermissionTarget::Read { path }],
        })?;
        ensure!(
            decision.decision == PermissionDecision::Allow,
            "access_denied: {}",
            absolute.display()
        );
        self.check()?;
        Ok(absolute)
    }

    /// Bind effective directory access before the provider advertises mutating tools.
    pub(crate) fn bind_mutation_policy(
        &self,
        policy: Arc<crate::permissions::directory::DirectoryPolicy>,
        protected_path: PathBuf,
    ) -> Result<()> {
        *self
            .protected_path
            .write()
            .map_err(|_| crate::error::HarnessError::Poisoned("LSP permission lock poisoned"))? =
            Some(protected_path);
        *self
            .mutation_policy
            .write()
            .map_err(|_| crate::error::HarnessError::Poisoned("LSP permission lock poisoned"))? =
            Some(policy);
        Ok(())
    }

    /// Exchange one correlated mutation phase with the editor.
    pub(super) async fn mutation_request(
        self: &Arc<Self>,
        id: &str,
        mutation: forge_tools::lsp::rename::Request,
    ) -> mutation_error::Result<Prepared> {
        self.check().map_err(MutationError::Service)?;
        let _slot = self
            .service
            .slots
            .try_acquire()
            .context("busy: All LSP request slots are occupied.")
            .map_err(MutationError::Service)?;
        let sender = self
            .service
            .sender
            .lock()
            .unwrap()
            .clone()
            .context("disconnected: No editor connection.")
            .map_err(MutationError::Service)?;
        let (complete, result) = oneshot::channel();
        self.service.pending.lock().unwrap().insert(
            id.into(),
            Pending {
                session: self.session.clone(),
                scope: self.clone(),
                result: PendingReply::Mutation(complete),
                lifetime: watch::channel(()).0,
                upload: None,
                response_upload: String::new(),
            },
        );
        let flight = Flight {
            service: self.service.clone(),
            session: self.session.clone(),
            id: id.into(),
            sender: sender.clone(),
        };
        let event = SessionEvent::new(
            self.session.clone(),
            SessionEventName::LspMutation,
            Mutation {
                id,
                workspace: &self.workspace,
                mutation,
            },
        )?;
        let received = tokio::time::timeout(Duration::from_secs(335), async {
            sender.send_event(event).await.map_err(|error| MutationError::Service(error.into()))?;
            tokio::select! {
                result = result => result.context("disconnected: Editor closed during rename.").map_err(MutationError::Service)?,
                failure = self.invalidated() => Err(MutationError::Service(failure)),
            }
        })
        .await
        .context("timeout: Editor rename request expired.");
        drop(flight);
        received.map_err(MutationError::Service)?
    }

    /// Release editor preparation even when an awaiting caller has been cancelled.
    pub(super) fn release_mutation(&self, id: &str, committed: bool) {
        if let Some(sender) = self.service.sender.lock().unwrap().clone() {
            let _ = sender.send_control(forge_protocol::message::Message::Event(
                SessionEvent::new(
                    self.session.clone(),
                    SessionEventName::LspMutation,
                    Mutation {
                        id,
                        workspace: &self.workspace,
                        mutation: MutationControl::Release { committed },
                    },
                )
                .expect("LSP workspace came from an editor string"),
            ));
        }
    }

    /// Run a decoded query under the live editor scope and read policy.
    pub(super) async fn query(self: &Arc<Self>, arguments: Arguments) -> Result<String> {
        self.query_with_diagnostics(arguments, Vec::new()).await
    }

    /// Refresh authorized changed documents before collecting workspace diagnostics.
    pub(super) async fn query_with_diagnostics(
        self: &Arc<Self>,
        mut arguments: Arguments,
        diagnostic_paths: Vec<PathBuf>,
    ) -> Result<String> {
        self.check()?;
        if let Some(selection) = &mut arguments.input.workspace {
            let path = self.authorize(selection.path()).await?;
            ensure!(
                path.is_dir(),
                "workspace path must be an existing directory"
            );
            selection.path_replace(
                path.to_string_lossy()
                    .trim_start_matches("\\\\?\\")
                    .replace('\\', "/"),
            )?;
        }
        if let Some(path) = &arguments.input.path {
            arguments.input.path = Some(
                self.authorize(path)
                    .await?
                    .to_string_lossy()
                    .trim_start_matches("\\\\?\\")
                    .replace('\\', "/"),
            );
        }
        for target in [&mut arguments.input.from, &mut arguments.input.to]
            .into_iter()
            .flatten()
        {
            if let Some(path) = target.path_mut() {
                *path = self
                    .authorize(path)
                    .await?
                    .to_string_lossy()
                    .trim_start_matches("\\\\?\\")
                    .replace('\\', "/");
            }
        }
        let _slot = self
            .service
            .slots
            .try_acquire()
            .context("busy: All LSP request slots are occupied.")?;
        let sender = self
            .service
            .sender
            .lock()
            .unwrap()
            .clone()
            .context("disconnected: No editor connection.")?;
        let id = uuid::Uuid::new_v4().to_string();
        let (complete, result) = oneshot::channel();
        self.service.pending.lock().unwrap().insert(
            id.clone(),
            Pending {
                session: self.session.clone(),
                scope: self.clone(),
                result: PendingReply::Query(complete),
                lifetime: watch::channel(()).0,
                upload: None,
                response_upload: String::new(),
            },
        );
        let flight = Flight {
            service: self.service.clone(),
            session: self.session.clone(),
            id: id.clone(),
            sender: sender.clone(),
        };
        let mut paths = Vec::new();
        if arguments.operation == crate::tools::lsp::request::Operation::Diagnostics {
            for path in diagnostic_paths {
                paths.push(
                    self.authorize(path.to_str().context("diagnostic path is not UTF-8")?)
                        .await?,
                );
            }
        }
        let editor_arguments = diagnostic_arguments(&arguments, paths);
        let event = SessionEvent::new(
            self.session.clone(),
            SessionEventName::LspRequest,
            EditorQuery {
                id: &id,
                workspace: &self.workspace,
                arguments: editor_arguments,
            },
        )?;
        let timeout = if arguments.operation == crate::tools::lsp::request::Operation::Paths {
            345
        } else {
            335
        };
        let received = tokio::time::timeout(Duration::from_secs(timeout), async {
            sender.send_event(event).await?;
            tokio::select! {
                result = result => result.context("disconnected: Editor connection closed during LSP request.")?,
                failure = self.invalidated() => Err(failure),
            }
        }).await.context("timeout: Editor did not complete LSP startup and query within its deadline.").and_then(|result| result);
        drop(flight);
        self.check()?;
        let reply = received?;
        for row in reply.rows.iter().chain(&reply.omitted_visibility) {
            self.authorize(&row.path).await?;
            if let Some(path) = &row.excerpt_path {
                self.authorize(path).await?;
            }
        }
        self.check()?;
        super::render::render(reply, &arguments, &self.workspace)
    }
}

/// Revokes a scope when its owner stops awaiting the provider turn.
pub(crate) struct LspLease(Arc<LspScope>);
impl LspLease {
    pub(crate) fn bind_authority(
        &self,
        authority: Option<crate::tools::TaskAuthority>,
    ) -> Result<()> {
        *self
            .0
            .authority
            .write()
            .map_err(|_| crate::error::HarnessError::Poisoned("LSP authority lock poisoned"))? =
            authority;
        Ok(())
    }
}
impl Drop for LspLease {
    fn drop(&mut self) {
        self.0.active.send_replace(false);
    }
}

/// Include host-authorized refresh paths only in diagnostic editor requests.
#[derive(Serialize)]
struct DiagnosticQuery<'a> {
    #[serde(flatten)]
    arguments: &'a Arguments,
    #[serde(skip_serializing_if = "Option::is_none")]
    diagnostic_paths: Option<Vec<PathBuf>>,
}

fn diagnostic_arguments(arguments: &Arguments, paths: Vec<PathBuf>) -> DiagnosticQuery<'_> {
    let diagnostic_paths =
        (arguments.operation == super::request::Operation::Diagnostics).then_some(paths);
    DiagnosticQuery {
        arguments,
        diagnostic_paths,
    }
}

pub(super) fn display_path(path: &str, workspace: &Path) -> String {
    let path = path.trim_start_matches("\\\\?\\").replace('\\', "/");
    let root = workspace
        .to_string_lossy()
        .trim_start_matches("\\\\?\\")
        .replace('\\', "/");
    let root = root.trim_end_matches('/');
    let prefix_matches = path.get(..root.len()).is_some_and(|prefix| {
        if cfg!(windows) {
            prefix.eq_ignore_ascii_case(root)
        } else {
            prefix == root
        }
    });
    if prefix_matches && path.len() == root.len() {
        ".".into()
    } else if prefix_matches && path.as_bytes().get(root.len()) == Some(&b'/') {
        path[root.len() + 1..].into()
    } else {
        path
    }
}
pub(super) fn single_line(text: &str, maximum: usize) -> String {
    text.split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
        .chars()
        .take(maximum)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::diagnostic_arguments;
    use serde::Serialize;
    use std::path::PathBuf;

    /// Keep diagnostic refresh paths aligned with the editor's protocol replay.
    #[test]
    fn diagnostic_refresh_matches_editor_recording() {
        #[derive(Serialize)]
        struct Diagnostics {
            workspace: Workspace,
        }
        #[derive(Serialize)]
        struct Workspace {
            path: &'static str,
            language: &'static str,
        }
        let selector = Diagnostics {
            workspace: Workspace {
                path: "<workspace>",
                language: "rust",
            },
        };
        use forge_provider_api::control::{ToolCall, ToolCallId};
        let call = ToolCall::new(
            ToolCallId::new("diagnostic-refresh").unwrap(),
            forge_tools::lsp::DIAGNOSTICS,
            selector,
        )
        .unwrap();
        let arguments = forge_tools::ToolRequest::from(call)
            .decode_lsp()
            .expect("valid diagnostic selector");
        let value = diagnostic_arguments(&arguments, vec![PathBuf::from("<workspace>/lib.rs")]);
        forge_test_support::protocol::assert_matches_recording(
            "lsp-diagnostic-refresh.json",
            &value,
        );
    }
}
