use super::cases::{Edit::*, Line::*, review};

/// Does an explicit zero now survive the default?
#[tokio::test]
async fn zero_limit() {
    review("javascript/zero_limit", &[Change(3, 3, &[Strike(28, "||"), Highlight(28, "??")]), Keep(4, 4)]).await;
}

/// Does storage now complete before notifying observers?
#[tokio::test]
async fn queue_commit() {
    review("javascript/queue_commit", &[Keep(3, 3), Keep(5, 4), Keep(4, 5)]).await;
}

/// Can the local name change without changing the imported symbol?
#[tokio::test]
async fn shared_import() {
    review("javascript/shared_import", &[
        Change(1, 1, &[Strike(18, "decode"), Highlight(18, "read")]),
        Change(4, 4, &[Strike(17, "decode"), Highlight(17, "read")]),
        Keep(5, 5),
    ]).await;
}

/// Is the new guard on the recipient or the sender?
#[tokio::test]
async fn optional_contact() {
    review("javascript/optional_contact", &[Keep(3, 3), Change(4, 4, &[Highlight(24, "?")])]).await;
}

/// Does cleanup cancel both pending callbacks?
#[tokio::test]
async fn retry_timer() {
    review("javascript/retry_timer", &[Keep(6, 6), Insert(7)]).await;
}

/// Can either identical smoothing pass be removed?
#[tokio::test]
async fn twin_passes() {
    review("javascript/twin_passes", &[LoseDuplicate(3), Keep(5, 4)]).await;
}

/// Does only the case sensitivity of the suffix test change?
#[tokio::test]
async fn cached_pattern() {
    review("javascript/cached_pattern", &[Change(1, 1, &[Highlight(29, "i")]), Keep(3, 3)]).await;
}

/// Does the original public feed keep its own predicate?
#[tokio::test]
async fn preview_copy() {
    review("javascript/preview_copy", &[Keep(3, 3), Insert(4), Change(4, 5, &[Highlight(20, ", preview")])]).await;
}

/// Which listener loses its diagnostic side effect?
#[tokio::test]
async fn event_detail() {
    review("javascript/event_detail", &[Delete(3), Keep(7, 6)]).await;
}
