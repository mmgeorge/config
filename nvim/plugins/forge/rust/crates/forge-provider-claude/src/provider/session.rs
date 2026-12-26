//! Hold the state of one Claude thread and drive it through the shared binding lifecycle.

use super::ClaudeBinding;
use super::prompt::run_prompt;
use crate::stopped_input::StoppedInputRepair;
use crate::thread_events::{PromptState, ThreadEvents, TurnEnd};
use crate::transport::thread::ClaudeThread;
use async_trait::async_trait;
use forge_provider_api::capability::CapabilityManifest;
use forge_provider_api::session::{PromptRequest, ResourceOverrides};
use forge_provider_api::{NativeTurnStart, ProviderError, TurnResult};
use forge_provider_runtime::dedicated::{CallbackGate, DedicatedThread};
use forge_provider_runtime::error::LockUnpoisoned;
use forge_provider_runtime::prompt::PromptAcceptance;
use std::sync::Arc;
use std::time::Duration;
use tokio::sync::Mutex;
use tokio_util::sync::CancellationToken;

/// Claude state of one binding.
pub(super) struct ClaudeSession {
    /// Whether the user drives this thread, which permits native agents.
    pub(super) interactive: bool,
    /// Native thread and its replaceable CLI process.
    pub(super) thread: ClaudeThread,
    /// Record of a stopped input that native history may still hold.
    pub(super) repair: Option<StoppedInputRepair>,
    /// Consumer of the CLI's output.
    pub(super) events: Arc<ThreadEvents>,
    /// Resources the running process was launched with.
    pub(super) selection: Mutex<ResourceOverrides>,
    /// Finished root turns in native history order.
    pub(super) ledger: Mutex<Vec<LedgerTurn>>,
    /// Known newest entry of the history this binding keeps.
    pub(super) fork_point: std::sync::Mutex<Option<HistoryTip>>,
}

impl ClaudeSession {
    /// Derive current support from the registry descriptor and the live process.
    pub(super) async fn capabilities(&self) -> CapabilityManifest {
        if let Some(manifest) = self.events.effective_capabilities().await {
            return manifest;
        }
        let descriptor = crate::REGISTRATION.registration().descriptor();
        let mut manifest = CapabilityManifest::from_descriptor(descriptor);
        manifest.provider_version = self.thread.version().await;
        manifest
    }
}

#[async_trait]
impl DedicatedThread for ClaudeSession {
    type Callbacks = PromptState;
    type Prompt = CancellationToken;

    // The CLI gets `INTERRUPT_GRACE` to end the turn and each written input the same to be
    // acknowledged, so a healthy settlement fits well inside twice that. The bound stays under the
    // 30-second response deadline Harness gives a stop, so a wedged turn surfaces as a failed stop,
    // which restarts the provider, rather than as a stop that never ends.
    const SETTLEMENT_GRACE: Option<Duration> = Some(Duration::from_secs(20));

    fn gate(&self) -> &CallbackGate<PromptState> {
        &self.events.gate
    }

    async fn is_busy(&self) -> bool {
        self.events.has_active_work().await
    }

    fn stop(prompt: &CancellationToken) {
        prompt.cancel();
    }

    async fn run_prompt(
        binding: Arc<ClaudeBinding>,
        prompt: CancellationToken,
        request: PromptRequest,
        acceptance: &mut PromptAcceptance,
        start: NativeTurnStart,
    ) -> Result<TurnResult, ProviderError> {
        run_prompt(&binding, &prompt, request, acceptance, start).await
    }

    async fn invalidate(&self, cause: ProviderError) {
        self.events.invalidate_binding(cause).await;
    }
}

/// One completed root turn in the binding's native history.
#[derive(Clone, Debug)]
pub(super) struct LedgerTurn {
    /// The client-stamped uuid of the turn's first input.
    pub(super) prompt: String,
    /// The client-stamped uuid of the last input the turn consumed.
    pub(super) last_input: String,
    /// The turn's last transcript chain entry.
    pub(super) checkpoint: Option<String>,
    /// The rewind note the adapter appended after the checkpoint, the newest chain entry while
    /// this turn is the last one kept.
    ///
    /// A later turn's prompt follows this note rather than the checkpoint, so a rewind that keeps
    /// this turn resumes at the note, and a rewind that drops this turn discards the note too.
    pub(super) rewind_note: Option<String>,
    /// Whether the CLI absorbed steering into this turn. The CLI records each absorbed steer as
    /// queued content, which `--resume-drops-turn` refuses to discard, so dropping this turn
    /// resumes unguarded.
    pub(super) absorbed_steering: bool,
    /// The chain entry the turn's prompt was written after, when this process knew it.
    pub(super) follows: Option<String>,
    /// Whether an interrupt ended the turn while a request the CLI recorded had no answer: the
    /// prompt itself, or a steer that started a follow-up CLI turn after the turn's answer.
    ///
    /// The CLI then keeps the request as an unanswered user entry, after `checkpoint` when the
    /// turn answered earlier input, until `withdraw_unanswered_request` removes or withdraws it.
    pub(super) unanswered: bool,
}

impl LedgerTurn {
    /// Name the chain entry a rewind that keeps this turn resumes at.
    ///
    /// Harness names the kept turn by its checkpoint, but the entries between the checkpoint and
    /// the next turn's prompt belong to neither turn. Resuming at the note keeps it, so the
    /// discarded range starts with the dropped turn's prompt as `--resume-drops-turn` requires.
    pub(super) fn resume_point(&self) -> Option<&str> {
        self.rewind_note.as_deref().or(self.checkpoint.as_deref())
    }
}

/// Whether the CLI can choose the source leaf for a fork.
pub(super) enum HistoryTip {
    Latest,
    /// A rewind to this checkpoint can leave discarded entries in the native transcript.
    Rewound(String),
}

/// Record a finished turn's place in the binding's native history.
///
/// `unanswered` marks a turn that left a request the CLI recorded without an answer, which
/// `withdraw_unanswered_request` removes before the thread continues.
pub(super) async fn record_ledger_turn(
    bound: &ClaudeBinding,
    end: &TurnEnd,
    follows: Option<String>,
    unanswered: bool,
) {
    let Some((prompt, last_input)) = end.commands.first().zip(end.commands.last()) else {
        return;
    };
    bound.native.ledger.lock().await.push(LedgerTurn {
        prompt: prompt.clone(),
        last_input: last_input.clone(),
        checkpoint: end.checkpoint.clone(),
        rewind_note: None,
        absorbed_steering: end.commands.len() > 1,
        follows,
        unanswered,
    });
    *bound.native.fork_point.lock_unpoisoned() =
        end.checkpoint.as_ref().map(|_| HistoryTip::Latest);
}
