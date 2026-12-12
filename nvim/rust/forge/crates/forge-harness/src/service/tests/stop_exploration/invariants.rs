//! Check the Stop guarantees against one observed state.
//!
//! Each rule names the guarantee it encodes, G2 to G8 of the immediate-stop design: epoch
//! isolation, single disposition, order, scope, bounded cleanup, and commands that never wedge.

use super::provider::Stage;
use super::run::{Answer, Editor, PROBE, World};
use super::{Action, Violation};
use crate::exchange::ActivityPhase;
use crate::input::{InputDelivery, InputIntent};

fn violation(guarantee: &'static str, rule: &'static str, detail: String) -> Violation {
    Violation {
        guarantee,
        rule,
        detail,
    }
}

/// Check the state one action left once the owner settled, without advancing the clock.
pub(super) fn after_action(
    editor: &Editor,
    action: Action,
    before: &World,
    after: &World,
) -> Vec<Violation> {
    let mut found = accounting(editor, after);
    found.extend(order(editor, after));
    found.extend(availability(after));
    if after.unsettled {
        found.push(violation(
            "G7",
            "owner-never-settles",
            format!(
                "the owner still changed state without the clock advancing: {}",
                after.summary()
            ),
        ));
    }
    // G8: Retry waits for a send. Stop returns drafts after the interrupted turn's final echoes.
    // The at-rest check requires those two replies after the provider settles.
    for request in &after.requests {
        if request.answer.is_none() && !matches!(request.action, Action::Retry | Action::Stop) {
            found.push(violation(
                "G8",
                "request-not-answered-at-once",
                format!(
                    "{:?} (request {}) had no answer once the owner settled: {}",
                    request.action,
                    request.id,
                    after.summary()
                ),
            ));
        }
    }
    if action == Action::Stop && idle(before) && before.durable() != after.durable() {
        found.push(violation(
            "G5",
            "idle-stop-changed-state",
            format!(
                "an interrupt with nothing running changed durable state\n  before: {}\n  after: {}",
                before.summary(),
                after.summary()
            ),
        ));
    }
    if action == Action::Restart {
        found.extend(restart(before, after));
    }
    found
}

/// Check the state after the provider was released and every deadline passed.
pub(super) fn at_rest(editor: &Editor, world: &World) -> Vec<Violation> {
    let mut found = accounting(editor, world);
    found.extend(availability(world));
    if world.phase == ActivityPhase::Working {
        found.push(violation(
            "G7",
            "owner-busy-at-rest",
            format!(
                "the owner still reports work after the provider finished and every deadline passed: {}",
                world.summary()
            ),
        ));
    }
    for request in &world.requests {
        if request.answer.is_none() {
            found.push(violation(
                "G8",
                "request-never-answered",
                format!(
                    "{:?} (request {}) was never answered: {}",
                    request.action,
                    request.id,
                    world.summary()
                ),
            ));
        }
    }
    found
}

/// Check the state after the closing prompt ran: the owner is ready and nothing was lost.
pub(super) fn after_probe(editor: &Editor, world: &World) -> Vec<Violation> {
    let mut found = accounting(editor, world);
    found.extend(availability(world));
    if world.log.accepted_count(PROBE) != 1 {
        found.push(violation(
            "G7",
            "prompt-after-sequence-never-ran",
            format!(
                "a prompt submitted after the sequence reached the provider {} times, expected once: {}",
                world.log.accepted_count(PROBE),
                world.summary()
            ),
        ));
    }
    if world.phase == ActivityPhase::Working
        || world.exchanges.iter().any(|exchange| !exchange.finished())
    {
        found.push(violation(
            "G7",
            "owner-busy-after-probe",
            format!(
                "work remains after the closing prompt and every deadline: {}",
                world.summary()
            ),
        ));
    }
    // A queued entry may rest only behind a failed or uncertain entry, which holds the queue.
    let mut held = false;
    for entry in &world.queue {
        match entry.delivery {
            InputDelivery::Failed => held = true,
            InputDelivery::Queued | InputDelivery::Delivering | InputDelivery::Accepted
                if !held =>
            {
                found.push(violation(
                    "G7",
                    "queue-not-drained",
                    format!(
                        "`{}` rests {:?} in a queue the closing prompt resumed: {}",
                        entry.text,
                        entry.delivery,
                        world.summary()
                    ),
                ));
                break;
            }
            InputDelivery::Queued | InputDelivery::Delivering | InputDelivery::Accepted => {}
        }
    }
    // G4: explicit follow-ups reach the provider in the order they were queued.
    let delivered: Vec<usize> = world
        .log
        .deliveries
        .iter()
        .filter(|delivery| delivery.reached >= Stage::Accepted)
        .filter_map(|delivery| {
            editor
                .inputs
                .iter()
                .position(|input| input.text == delivery.text && input.intent == InputIntent::Queue)
        })
        .collect();
    if !delivered.is_sorted() {
        found.push(violation(
            "G4",
            "follow-ups-delivered-out-of-order",
            format!(
                "queued follow-ups reached the provider out of order: {}",
                world.summary()
            ),
        ));
    }
    found
}

/// Report whether nothing ran, waited to run, or awaited an answer.
fn idle(world: &World) -> bool {
    world.phase == ActivityPhase::Idle
        && world.log.live_turn().is_none()
        && world.exchanges.iter().all(|exchange| exchange.finished())
        && world
            .requests
            .iter()
            .all(|request| request.answer.is_some())
        && !world
            .queue
            .iter()
            .any(|entry| entry.waits() && !entry.returned_by_stop)
        && (world.suspended
            || !world
                .queue
                .iter()
                .any(|entry| entry.delivery == InputDelivery::Delivering))
}

/// G3: every submitted input rests in exactly one place, and the provider received it once.
fn accounting(editor: &Editor, world: &World) -> Vec<Violation> {
    let mut found = Vec::new();
    for input in &editor.inputs {
        let text = input.text.as_str();
        let queued: Vec<_> = world
            .queue
            .iter()
            .filter(|entry| entry.text == text)
            .collect();
        let shown = world
            .exchanges
            .iter()
            .filter(|exchange| exchange.holds(text))
            .count();
        let answer = world
            .requests
            .iter()
            .find(|request| request.id == input.request)
            .and_then(|request| request.answer.as_ref());
        let sends = world.log.sends(text);
        let accepted = world.log.accepted_count(text);
        if accepted > 1 {
            found.push(violation(
                "G3",
                "input-delivered-twice",
                format!(
                    "the provider accepted `{text}` {accepted} times: {}",
                    world.summary()
                ),
            ));
        }
        if sends.len() > 2 || (sends.len() == 2 && sends[0] >= Stage::Accepted) {
            found.push(violation(
                "G3",
                "input-resent-after-acceptance",
                format!(
                    "`{text}` left the host {} times ({sends:?}); one resend is allowed, and only \
                     when the first send was never acknowledged: {}",
                    sends.len(),
                    world.summary()
                ),
            ));
        }
        if input.removed {
            if !queued.is_empty() || shown != 0 || accepted != 0 {
                found.push(violation(
                    "G3",
                    "discarded-input-retained",
                    format!("discarded input `{text}` survived removal: {}", world.summary()),
                ));
            }
            continue;
        }
        // A refused submission stays with the editor, and an unanswered one is still in flight.
        let with_editor = !matches!(answer, Some(Answer::Succeeded));
        if queued.is_empty() && shown == 0 && !with_editor {
            found.push(violation(
                "G3",
                "input-lost",
                format!(
                    "`{text}` is neither in the transcript nor in the queue: {}",
                    world.summary()
                ),
            ));
        }
        if queued.len() > 1 {
            found.push(violation(
                "G3",
                "input-queued-twice",
                format!(
                    "`{text}` has {} queue entries: {}",
                    queued.len(),
                    world.summary()
                ),
            ));
        }
        // The resend of a send the provider never acknowledged opens a second exchange beside
        // the cancelled one, from the moment the resend is claimed.
        let resend_shown =
            shown == 2 && sends.first().is_some_and(|first| *first < Stage::Accepted);
        if shown > 1 && !resend_shown {
            found.push(violation(
                "G3",
                "input-in-two-exchanges",
                format!("`{text}` appears in {shown} exchanges: {}", world.summary()),
            ));
        }
        // An unconfirmed steer can retain history while Stop returns its text to the editor.
        let unconfirmed_steer = world.exchanges.iter().any(|exchange| {
            exchange
                .unconfirmed_steers
                .iter()
                .any(|steer| steer == text)
        });
        if shown > 0
            && let Some(entry) = queued.iter().find(|entry| entry.waits())
            && !(entry.is_resend() && accepted == 0)
            && !(entry.returned_by_stop && unconfirmed_steer)
        {
            found.push(violation(
                "G3",
                "input-kept-and-returned",
                format!(
                    "`{text}` stays in the transcript and also waits in the queue as {:?}, \
                     although {}: {}",
                    entry.delivery,
                    if accepted > 0 {
                        "the provider acknowledged it"
                    } else {
                        "the copy is not marked as a resend"
                    },
                    world.summary()
                ),
            ));
        }
    }
    found
}

/// G4: queue entries of one kind list in the order the user submitted them.
fn order(editor: &Editor, world: &World) -> Vec<Violation> {
    let mut found = Vec::new();
    for intent in [InputIntent::Auto, InputIntent::Queue] {
        let positions: Vec<usize> = world
            .queue
            .iter()
            // A prompt in flight runs ahead of the queue and holds no place among its entries.
            .filter(|entry| entry.waits())
            .filter_map(|entry| {
                editor
                    .inputs
                    .iter()
                    .position(|input| input.text == entry.text && input.intent == intent)
            })
            .collect();
        if !positions.is_sorted() {
            found.push(violation(
                "G4",
                if intent == InputIntent::Auto {
                    "returned-prompts-out-of-order"
                } else {
                    "follow-ups-out-of-order"
                },
                format!(
                    "queue entries submitted as {intent:?} are not in submission order: {}",
                    world.summary()
                ),
            ));
        }
    }
    found
}

/// G2: no sequence here fails the provider, so the owner never becomes unavailable or reports
/// an error.
fn availability(world: &World) -> Vec<Violation> {
    let mut found = Vec::new();
    if world.phase == ActivityPhase::Unavailable {
        found.push(violation(
            "G2",
            "owner-unavailable",
            format!(
                "the owner failed for its lifetime although every provider operation succeeded: {}",
                world.summary()
            ),
        ));
    }
    if !world.errors.is_empty() {
        found.push(violation(
            "G2",
            "error-published",
            format!(
                "the host published an error although every provider operation succeeded: {}",
                world.summary()
            ),
        ));
    }
    found
}

/// G3 across a host restart: what the editor had been shown survives it.
fn restart(before: &World, after: &World) -> Vec<Violation> {
    let mut found = Vec::new();
    let waiting = |world: &World| -> Vec<String> {
        world
            .queue
            .iter()
            .filter(|entry| entry.waits())
            .map(|entry| entry.text.clone())
            .collect()
    };
    let kept: Vec<String> = waiting(after)
        .into_iter()
        .filter(|text| waiting(before).contains(text))
        .collect();
    if kept != waiting(before) {
        found.push(violation(
            "G3",
            "restart-changed-queue",
            format!(
                "a host restart lost or reordered waiting queue entries\n  before: {}\n  after: {}",
                before.summary(),
                after.summary()
            ),
        ));
    }
    for exchange in before
        .exchanges
        .iter()
        .filter(|exchange| exchange.finished())
    {
        if !after.exchanges.contains(exchange) {
            found.push(violation(
                "G3",
                "restart-changed-history",
                format!(
                    "a host restart changed the finished exchange `{}`\n  before: {}\n  after: {}",
                    exchange.prompt,
                    before.summary(),
                    after.summary()
                ),
            ));
        }
    }
    if after.exchanges.iter().any(|exchange| !exchange.finished()) {
        found.push(violation(
            "G6",
            "restart-left-running-exchange",
            format!(
                "an exchange still runs after the host restarted: {}",
                after.summary()
            ),
        ));
    }
    if !after.queue.is_empty() && !after.suspended {
        found.push(violation(
            "G5",
            "restart-resumed-queue",
            format!("the reopened queue is not paused: {}", after.summary()),
        ));
    }
    found
}
