use super::cases::{Edit::*, Line::*, review};

/// Is only the empty thumbnail omitted on the wire?
#[tokio::test]
async fn omit_empty() {
    review(
        "go/omit_empty",
        &[Keep(4, 4), Change(5, 5, &[Highlight(34, ",omitempty")])],
    )
    .await;
}

/// Does reversing registration change whether flush precedes close?
#[tokio::test]
async fn defer_order() {
    review(
        "go/defer_order",
        &[Keep(10, 11), Keep(11, 10), Keep(12, 12)],
    )
    .await;
}

/// Does the loop's local error remain separate from the renamed argument?
#[tokio::test]
async fn shadow_trace() {
    review(
        "go/shadow_trace",
        &[
            Change(5, 5, &[Strike(12, "err"), Highlight(12, "cause")]),
            Keep(7, 7),
            Change(9, 9, &[Strike(23, "err"), Highlight(23, "cause")]),
        ],
    )
    .await;
}

/// Does cancellation gain a branch alongside a normal receive?
#[tokio::test]
async fn drained_queue() {
    review("go/drained_queue", &[Insert(7), Insert(8), Keep(7, 9)]).await;
}

/// Is the map presence bit preserved through the return?
#[tokio::test]
async fn cache_miss() {
    review(
        "go/cache_miss",
        &[
            Change(6, 6, &[Highlight(6, ", ok")]),
            Change(7, 7, &[Strike(15, "value != 0"), Highlight(15, "ok")]),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Is one pause removed before retry without moving the final wait?
#[tokio::test]
async fn repeat_pause() {
    review("go/repeat_pause", &[LoseDuplicate(6), Keep(8, 7)]).await;
}

/// Is the content limit independent of the header limit?
#[tokio::test]
async fn byte_budget() {
    review(
        "go/byte_budget",
        &[
            Keep(6, 6),
            Change(7, 7, &[Strike(32, "4096"), Highlight(32, "65536")]),
        ],
    )
    .await;
}

/// Does the original snapshot remain alongside its new independent copy?
#[tokio::test]
async fn checkpoint_copy() {
    review("go/checkpoint_copy", &[Insert(6), Keep(9, 10), Insert(11)]).await;
}

/// Does dropping the suffix step preserve the prefix step?
#[tokio::test]
async fn trimmed_suffix() {
    review("go/trimmed_suffix", &[Keep(6, 6), Delete(7)]).await;
}

/// Does a successful refresh now update the returned value instead of shadowing it?
#[tokio::test]
async fn branch_rebinding() {
    review(
        "go/branch_rebinding",
        &[Change(6, 6, &[Strike(8, ":")]), Keep(7, 7)],
    )
    .await;
}

/// Does the inner receiver keep the bin method while both uses of the outer receiver change?
#[tokio::test]
async fn receiver_conflict() {
    review(
        "go/receiver_conflict",
        &[
            Change(6, 6, &[Strike(15, "Free"), Highlight(15, "Available")]),
            Change(10, 10, &[Strike(10, "Free"), Highlight(10, "Available")]),
            Keep(14, 14),
            Change(16, 16, &[Strike(14, "Free"), Highlight(14, "Available")]),
        ],
    )
    .await;
}

/// Does a deferred close failure reach the named result without overwriting a read failure?
#[tokio::test]
async fn result_cleanup() {
    review(
        "go/result_cleanup",
        &[
            Change(8, 8, &[Strike(3, "_"), Highlight(3, "err")]),
            Keep(11, 11),
        ],
    )
    .await;
}
