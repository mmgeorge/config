use super::SessionState;
use crate::session::provider::{PromptMode, ProviderForkRequest, ProviderInput, ProviderRequest};
use crate::session::{ForkCreation, HarnessSession, SessionPurpose};

use crate::error::{Context, Result};
use crate::protocol::session::ForkSession;
use forge_history::fork::{NativeBoundary, ResidentCheckpoint};
use forge_history::fork_lineage::ForkNotice;

use uuid::Uuid;

/// Identify the conversation or inline discussion that owns the fork.
#[expect(
    clippy::large_enum_variant,
    reason = "The fork hands one reservation directly to ForkCreation without a separate allocation."
)]
pub(crate) enum ForkTarget {
    Conversation,
    /// Start a read-only fork with a reserved source anchor and opening input.
    InlineDiscussion {
        id: Uuid,
        reservation: crate::history::thread::Reservation,
    },
}

/// Hold the validated target metadata while its native history is copied.
pub(crate) struct PendingFork {
    /// Session settings available to the child owner while copying.
    pub child: HarnessSession,
    /// Pinned source and child row for the eventual history commit.
    pub record: crate::history::ForkRecord,
    /// Child kind and any discussion reservation to commit with it.
    pub creation: ForkCreation,
    /// Parent label for an ordinary conversation fork.
    pub notice: Option<ForkNotice>,
    /// Native copy to run before committing the child, if one is required.
    pub provider_request: Option<ProviderForkRequest>,
}

/// Build a native copy against the immediate source conversation.
fn provider_fork_request(
    source_session_id: &str,
    child: &HarnessSession,
    point: &NativeBoundary,
) -> Result<ProviderForkRequest> {
    let mut context = crate::session::tools::ControlTurnContext::inactive(PromptMode::Chat);
    context.check_shell = child.shell;
    Ok(ProviderForkRequest {
        source: ProviderRequest {
            dispatch: forge_provider_api::submission::DispatchTracker::default(),
            execution_owner: None,
            harness_session_id: source_session_id.to_owned(),
            workspace: child.workspace.clone(),
            input: ProviderInput::from_user_text(""),
            mode: PromptMode::Chat,
            model: child.model.clone(),
            effort: child.effort.clone(),
            context_window: child.context_window.clone(),
            service_tier: child.service_tier,
            access: child.access.clone(),
            approval_mode: child.approval_mode,
            provider_session_id: Some(point.provider_session_id.clone().try_into()?),
            submission: None,
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            control_context: Some(context),
        },
        target: crate::session::provider::ThreadOwner::root(&child.id),
        checkpoint_id: point.checkpoint_id.clone(),
        attempt_id: Uuid::new_v4().to_string(),
    })
}

impl SessionState {
    /// Parse the optional exact historical boundary shared by preflight and admission.
    pub(crate) fn selected_fork_turn(params: &ForkSession) -> Result<Option<(&str, &str)>> {
        match (params.exchange_id.as_deref(), params.turn_id.as_deref()) {
            (None, None) => Ok(None),
            (Some(exchange), Some(turn)) => {
                crate::error::ensure!(
                    !exchange.is_empty(),
                    "exchange_id must be a nonempty string"
                );
                crate::error::ensure!(!turn.is_empty(), "turn_id must be a nonempty string");
                Ok(Some((exchange, turn)))
            }
            _ => crate::error::bail!("historical fork requires both exchange_id and turn_id"),
        }
    }

    /// Select the source and configure the child without creating its session row.
    pub(crate) fn select_fork(
        store: &crate::history::SqliteStore,
        settings_cache: &crate::settings::SettingsCache,
        provider: &forge_provider_api::ProviderDescriptor,
        default_source: &str,
        params: &ForkSession,
        target: ForkTarget,
        resident: Option<(HarnessSession, Option<ResidentCheckpoint>)>,
    ) -> Result<PendingFork> {
        let configured_provider = provider.kind.as_str();
        let capability = &provider.capability;
        let source_id = params.session_id.as_deref().unwrap_or(default_source);
        let (source, checkpoint) = match resident {
            Some((source, checkpoint)) if source.id == source_id => (source, checkpoint),
            _ => (
                store
                    .load_session(source_id)?
                    .context("source session not found")?,
                None,
            ),
        };
        let selected_turn = Self::selected_fork_turn(params)?;
        let live_fork = capability.live_fork
            && selected_turn.is_none()
            && matches!(&target, ForkTarget::Conversation);
        let native_fork =
            source.native_fork || (source.id == default_source && capability.native_fork);
        crate::error::ensure!(
            native_fork || live_fork || matches!(&target, ForkTarget::InlineDiscussion { .. }),
            "native fork is unavailable for this provider session"
        );
        crate::error::ensure!(
            source.provider == configured_provider,
            "source session uses a different configured provider"
        );
        let (purpose, target_id, creation) = match target {
            ForkTarget::Conversation => (
                SessionPurpose::Conversation,
                Uuid::new_v4(),
                if params.aside {
                    ForkCreation::Aside {
                        stops_at_compaction: capability.conversation_rewind_stops_at_compaction,
                    }
                } else {
                    ForkCreation::Fork {
                        stops_at_compaction: capability.conversation_rewind_stops_at_compaction,
                    }
                },
            ),
            ForkTarget::InlineDiscussion { id, reservation } => (
                SessionPurpose::InlineDiscussion,
                id,
                ForkCreation::InlineDiscussion {
                    reservation,
                    native_fork,
                    stops_at_compaction: capability.conversation_rewind_stops_at_compaction,
                },
            ),
        };
        let mut child = source.clone();
        child.id = target_id.to_string();
        child.primary_agent_id = forge_thread_identity::primary_agent_id(&child.id);
        child.purpose = purpose;
        let workspace = settings_cache.workspace(&child.workspace, configured_provider)?;
        let defaults = &workspace.catalog.settings.desired;
        let permissions = defaults.initial_permissions();
        child.access = capability.resolve_access(permissions.access);
        child.approval_mode = permissions.approval_mode;
        if params.aside && child.aside.is_none() {
            child.aside = Some(crate::session::AsideOrigin {
                session_id: source.id.clone(),
                session_name: source.name.clone(),
            });
        }
        if let Some(name) = params
            .name
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            child.name = name.to_owned();
        }
        if purpose == SessionPurpose::InlineDiscussion {
            child.aside = None;
            child.access.write_access = crate::session::WriteScope::Off;
            child.access.writable_directory.clear();
            capability
                .validate_access(&child.access)
                .context("provider cannot enforce read-only discussion access")?;
        }
        child.active_task = None;
        child.context_usage = None;
        child.provider_session_id = None;
        child.provider_checkpoint_id = None;
        child.created_at_ms = crate::session::provider::retry::now_ms();
        child.updated_at_ms = child.created_at_ms;
        child.lease_owner = None;

        let record = store.select_session_fork(
            &source.id,
            &child,
            &creation,
            if live_fork {
                Some(forge_history::fork::Boundary::Live)
            } else {
                selected_turn.map(|(exchange_id, turn_id)| {
                    forge_history::fork::Boundary::FinishedExchange {
                        exchange_id,
                        turn_id,
                        stops_at_compaction: capability.conversation_rewind_stops_at_compaction,
                    }
                })
            },
            checkpoint.as_ref().filter(|checkpoint| {
                !live_fork
                    && !capability.conversation_rewind_stops_at_compaction
                    && purpose == SessionPurpose::Conversation
                    && selected_turn.is_none_or(|(exchange, turn)| {
                        exchange == checkpoint.exchange_id.to_string()
                            && turn == checkpoint.turn_id.to_string()
                    })
            }),
        )?;
        let provider_request = record
            .native
            .as_ref()
            .map(|point| provider_fork_request(&source.id, &child, point))
            .transpose()?;
        let notice = matches!(&creation, ForkCreation::Fork { .. }).then(|| ForkNotice {
            parent_id: source.id,
            parent_name: source.name,
            created_at_ms: child.created_at_ms,
        });
        Ok(PendingFork {
            child,
            record,
            creation,
            notice,
            provider_request,
        })
    }

    /// Reuse the resident owner's session choices while its current admission is coherent.
    pub(crate) fn resident_fork_source(
        &self,
    ) -> Option<(HarnessSession, Option<ResidentCheckpoint>)> {
        (!self.is_provisional() && self.session.provider_session_id.is_some()).then(|| {
            let checkpoint = self
                .resident_fork_checkpoint
                .as_ref()
                .filter(|checkpoint| {
                    self.session.provider_session_id.as_deref()
                        == Some(checkpoint.native.provider_session_id.as_str())
                        && self.session.provider_checkpoint_id.as_deref()
                            == checkpoint.native.checkpoint_id.as_deref()
                })
                .cloned();
            let mut source = self.session.clone();
            if let Some(name) = self.observer.session_metadata.published_name() {
                source.name = name;
            }
            (source, checkpoint)
        })
    }
}
