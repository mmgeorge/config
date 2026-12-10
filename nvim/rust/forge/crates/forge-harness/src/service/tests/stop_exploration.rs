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
//! `explore` walks every sequence below a prefix breadth first, so the first sequence reported
//! for a violated rule is a shortest one. `partition!` gives each prefix its own test, and
//! `partition_covers_every_enabled_prefix` fails when the table misses a subtree.

mod invariants;
mod provider;
mod run;

use anyhow::Result;
use run::{Outcome, Run};
use std::collections::BTreeMap;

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

/// Bound how far one exploration walks.
#[derive(Clone, Copy)]
struct Bounds {
    /// Longest sequence explored, counting the prefix.
    depth: usize,
}

/// The shortest sequence that broke one rule, and how many explored sequences broke it.
struct Finding {
    sequence: Vec<Action>,
    /// Index of the action after which the rule failed, or `None` for the closing probe.
    step: Option<usize>,
    violation: Violation,
    sequence_count: usize,
}

/// Run every enabled sequence that extends `prefix` up to the bound, shortest first.
///
/// A sequence whose last action changed nothing observable is checked but not extended, because
/// every extension of it repeats an extension of its parent. A sequence that broke a rule after
/// one of its actions is not extended either, so each reported sequence is minimal.
async fn explore(prefix: &[Action], bounds: Bounds) -> Result<Exploration> {
    let mut pending = std::collections::VecDeque::from([prefix.to_vec()]);
    let mut exploration = Exploration::default();
    while let Some(sequence) = pending.pop_front() {
        let outcome = Run::execute(&sequence).await?;
        exploration.record(&sequence, &outcome);
        if sequence.len() >= bounds.depth || outcome.blocks_extension() {
            continue;
        }
        for action in &outcome.enabled {
            let mut next = sequence.clone();
            next.push(*action);
            pending.push_back(next);
        }
    }
    Ok(exploration)
}

/// Accumulate what one exploration ran and found.
#[derive(Default)]
struct Exploration {
    sequence_count: usize,
    findings: BTreeMap<(&'static str, &'static str), Finding>,
    /// Sequences whose prefix was not enabled, which means the partition table is stale.
    disabled: Vec<Vec<Action>>,
    /// Enabled extensions of each explored sequence, for the partition coverage test.
    enabled: BTreeMap<Vec<Action>, Vec<Action>>,
}

impl Exploration {
    fn record(&mut self, sequence: &[Action], outcome: &Outcome) {
        self.sequence_count += 1;
        if let Some(step) = outcome.disabled_step {
            self.disabled.push(sequence[..=step].to_vec());
            return;
        }
        if !outcome.blocks_extension() {
            self.enabled
                .insert(sequence.to_vec(), outcome.enabled.clone());
        }
        for (step, violation) in &outcome.violations {
            let finding = self
                .findings
                .entry((violation.guarantee, violation.rule))
                .or_insert_with(|| Finding {
                    sequence: sequence.to_vec(),
                    step: *step,
                    violation: violation.clone(),
                    sequence_count: 0,
                });
            finding.sequence_count += 1;
        }
    }

    /// Fail with every broken rule and the shortest sequence that broke it.
    fn require_clean(&self, prefix: &[Action]) -> Result<()> {
        anyhow::ensure!(
            self.disabled.is_empty(),
            "the partition prefix {prefix:?} is not enabled at {:?}; update the partition table",
            self.disabled
        );
        if self.findings.is_empty() {
            return Ok(());
        }
        let mut report = format!(
            "{} of the {} sequences below {prefix:?} broke a Stop guarantee\n",
            self.findings
                .values()
                .map(|finding| finding.sequence_count)
                .max()
                .unwrap_or_default(),
            self.sequence_count
        );
        for finding in self.findings.values() {
            let at = match finding.step {
                Some(step) => format!("after action {} ({:?})", step + 1, finding.sequence[step]),
                None => "in the closing probe".to_owned(),
            };
            report.push_str(&format!(
                "\n[{} {}] {at}, in {} sequences\n  minimal sequence: {:?}\n  {}\n",
                finding.violation.guarantee,
                finding.violation.rule,
                finding.sequence_count,
                finding.sequence,
                finding.violation.detail.replace('\n', "\n  "),
            ));
        }
        anyhow::bail!(report)
    }
}

/// Run one end-to-end sequence with every invariant: submit, hold, Stop, advance, submit.
#[tokio::test(start_paused = true)]
async fn stopped_prompt_before_dispatch_leaves_the_owner_ready() -> Result<()> {
    let sequence = [Action::Send, Action::Stop, Action::Advance, Action::Send];
    let started = std::time::Instant::now();
    let outcome = Run::execute(&sequence).await?;
    eprintln!(
        "one sequence took {:?} (setup, actions, probe, teardown: {:?})",
        started.elapsed(),
        outcome.timing
    );
    let mut exploration = Exploration::default();
    exploration.record(&sequence, &outcome);
    exploration.require_clean(&sequence)
}

/// Explore every sequence that extends one prefix by `$extra` actions, as its own test.
macro_rules! partition {
    ($($name:ident: [$($action:ident),*] + $extra:literal;)*) => {
        $(
            #[tokio::test(start_paused = true)]
            async fn $name() -> Result<()> {
                let prefix = [$(Action::$action),*];
                let started = std::time::Instant::now();
                let exploration = explore(
                    &prefix,
                    Bounds { depth: prefix.len() + $extra },
                )
                .await?;
                eprintln!(
                    "explored {} sequences below {prefix:?} in {:?}",
                    exploration.sequence_count,
                    started.elapsed()
                );
                exploration.require_clean(&prefix)
            }
        )*
    };
}

// One Stop at each provider boundary, and the requests that follow a Stop. One sequence costs
// 0.4 to 0.9 s, most of it session setup and teardown, so each test here runs one sequence.
// `+ 1` explores every enabled next action below a prefix, about ten sequences and 4 to 9 s.
partition! {
    stop_while_idle: [Stop] + 0;
    stop_before_dispatch: [Send, Stop] + 0;
    stop_while_sending: [Send, Dispatch, Stop] + 0;
    stop_after_acceptance: [Send, Accept, Stop] + 0;
    stop_after_output: [Send, Output, Stop] + 0;
    stop_after_the_turn_finished: [Send, Finish, Stop] + 0;
    stop_with_accepted_steering: [Send, Accept, Send, Stop] + 0;
    stop_with_a_queued_follow_up: [Send, Accept, Queue, Stop] + 0;
    stop_with_an_unsent_follow_up: [Send, Queue, Stop] + 0;
    prompt_after_a_stop_before_dispatch: [Send, Stop, Send] + 0;
    prompt_after_a_stop_after_acceptance: [Send, Accept, Stop, Send] + 0;
    retry_of_a_returned_prompt: [Send, Stop, Retry] + 0;
    explicit_send_after_a_stop_while_sending: [Send, Dispatch, Stop, Send] + 0;
    resume_of_a_follow_up_after_a_stop: [Send, Accept, Queue, Stop, Resume] + 0;
    second_stop_after_a_stop: [Send, Accept, Stop, Stop] + 0;
    stop_of_a_prompt_sent_after_a_stop: [Send, Accept, Stop, Send, Accept, Stop] + 0;
}
