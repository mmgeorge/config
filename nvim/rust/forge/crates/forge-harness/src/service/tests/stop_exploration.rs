//! Enumerate interleavings of editor requests, provider progress, and clock advances around
//! Stop, and check the Stop guarantees after every action.
//!
//! Each explored sequence starts a fresh session owner on a scripted provider under the paused
//! clock, applies its actions one at a time, and lets the owner settle after each. The checks
//! in `invariants` then compare the durable queue, the transcript, the owner's activity, and the
//! provider's delivery log with what the editor submitted. A closing probe releases the
//! provider, advances the clock past every cleanup deadline, and submits one more prompt, which
//! must reach the provider.
//!
//! Each sequence checks every prefix and finishes with a fresh prompt after cleanup.

mod invariants;
mod provider;
mod run;

use anyhow::Result;
use run::Run;

/// One step an explored sequence takes.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum Action {
    /// Send the composer with `Ctrl-S`: a prompt when idle, steering while a turn runs.
    Send,
    /// Queue an explicit follow-up with `Ctrl-Q`.
    Queue,
    /// Interrupt with `Ctrl-C`, as the editor sends `session.active.turn.cancel`.
    Stop,
    /// Resume the paused queue with the retry key.
    Resume,
    /// Retry the oldest failed queue entry.
    Retry,
    /// Remove the oldest queue entry that no delivery owns.
    Remove,
    /// Let the provider take the held prompt off the host without acknowledging it.
    Dispatch,
    /// Let the provider accept the held prompt and start its turn without output.
    Accept,
    /// Let the provider's running turn emit a reply and keep running.
    Output,
    /// Let the provider's turn complete.
    Finish,
    /// Advance the clock past every cleanup, restart, and delivery deadline.
    Advance,
    /// Stop the host as an editor exit does and reopen the session from storage.
    Restart,
}

impl Action {
    /// List every action in the order the exploration tries them.
    const ALL: [Self; 12] = [
        Self::Send,
        Self::Queue,
        Self::Stop,
        Self::Resume,
        Self::Retry,
        Self::Remove,
        Self::Dispatch,
        Self::Accept,
        Self::Output,
        Self::Finish,
        Self::Advance,
        Self::Restart,
    ];

    /// Report whether this action only moves the scripted provider's held turn.
    fn moves_provider(self) -> bool {
        matches!(
            self,
            Self::Dispatch | Self::Accept | Self::Output | Self::Finish
        )
    }
}

/// One broken guarantee, named so equal defects found by different sequences group together.
#[derive(Clone, Debug)]
pub(super) struct Violation {
    /// The guarantee of the Stop design this rule encodes, such as `G3`.
    pub(super) guarantee: &'static str,
    /// The rule that failed, stable across sequences.
    pub(super) rule: &'static str,
    /// The observed and expected state.
    pub(super) detail: String,
}

/// Keep one independent owner per scenario. Every action checks the queue, history,
/// and delivery log, so a longer sequence also covers its intermediate transitions.
macro_rules! scenarios {
    ($($name:ident: [$($action:ident),*];)*) => {
        $(
            #[tokio::test(start_paused = true)]
            async fn $name() -> Result<()> {
                Run::execute(&[$(Action::$action),*]).await
            }
        )*
    };
}

scenarios! {
    stopped_prompt_before_dispatch_leaves_the_owner_ready: [Send, Stop, Advance, Send];
    stop_while_idle: [Stop];
    stop_after_output: [Send, Output, Stop];
    stop_after_the_turn_finished: [Send, Finish, Stop];
    stop_with_accepted_steering: [Send, Accept, Send, Stop];
    stop_with_an_unsent_follow_up: [Send, Queue, Stop];
    prompt_after_a_stop_before_dispatch: [Send, Stop, Send];
    retry_of_a_returned_prompt: [Send, Stop, Retry];
    explicit_send_after_a_stop_while_sending: [Send, Dispatch, Stop, Send];
    resume_of_a_follow_up_after_a_stop: [Send, Accept, Queue, Stop, Resume];
    second_stop_after_a_stop: [Send, Accept, Stop, Stop];
    stop_of_a_prompt_sent_after_a_stop: [Send, Accept, Stop, Send, Accept, Stop];
}
