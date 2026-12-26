use super::cases::{Edit::*, Line::*, review};

/// Does the renamed parameter leave the comprehension target and format label alone?
#[tokio::test]
async fn prefix_binding() {
    review(
        "python/prefix_binding",
        &[
            Change(1, 1, &[Strike(17, "prefix"), Highlight(17, "namespace")]),
            Keep(2, 2),
            Change(4, 4, &[Strike(18, "prefix"), Highlight(18, "namespace")]),
        ],
    )
    .await;
}

/// Does the specific error get a chance before the broader handler?
#[tokio::test]
async fn exception_order() {
    review(
        "python/exception_order",
        &[Keep(3, 3), Keep(4, 6), Keep(5, 7), Keep(6, 4), Keep(7, 5)],
    )
    .await;
}

/// Does clearing the queue stay inside the lock when publishing leaves it?
#[tokio::test]
async fn lock_boundary() {
    review(
        "python/lock_boundary",
        &[Keep(4, 4), Change(5, 5, &[Strike(4, "    ")])],
    )
    .await;
}

/// Does pad become keyword-only while size remains positional?
#[tokio::test]
async fn keyword_barrier() {
    review(
        "python/keyword_barrier",
        &[Change(1, 1, &[Highlight(22, "*, ")]), Keep(5, 5)],
    )
    .await;
}

/// Does caching apply only to the expensive loader?
#[tokio::test]
async fn cache_decorator() {
    review("python/cache_decorator", &[Insert(5), Keep(9, 10)]).await;
}

/// Does the denominator still use all weights after removing a rounding wrapper?
#[tokio::test]
async fn weighted_average() {
    review(
        "python/weighted_average",
        &[
            Keep(5, 5),
            Change(6, 6, &[Strike(11, "round("), Strike(24, ", 2)")]),
        ],
    )
    .await;
}

/// Which encoder now preserves non-ASCII text and leaves separators untouched?
#[tokio::test]
async fn json_knobs() {
    review(
        "python/json_knobs",
        &[
            Change(6, 6, &[Strike(47, "True"), Highlight(47, "False")]),
            Keep(9, 9),
        ],
    )
    .await;
}

/// Does the disabled-station check survive the removal of an unrelated age filter?
#[tokio::test]
async fn stale_samples() {
    review("python/stale_samples", &[Delete(3), Delete(4), Keep(7, 5)]).await;
}

/// Can either copy of the same stop account for the shorter itinerary?
#[tokio::test]
async fn duplicate_route() {
    review("python/duplicate_route", &[LoseDuplicate(4), Keep(6, 5)]).await;
}

/// Does a reset now clear the same accumulator that the sibling closure increments?
#[tokio::test]
async fn retained_total() {
    review("python/retained_total", &[Keep(5, 5), Insert(10)]).await;
}

/// Can callers pass a metadata field with the same name as the positional key?
#[tokio::test]
async fn positional_key() {
    review(
        "python/positional_key",
        &[Change(1, 1, &[Highlight(16, "/, ")]), Keep(6, 6)],
    )
    .await;
}

/// Does the cache now sit inside the audit wrapper so that hits are logged too?
#[tokio::test]
async fn decorator_order() {
    review(
        "python/decorator_order",
        &[Keep(13, 12), Keep(12, 13), Keep(14, 14)],
    )
    .await;
}

/// Does the iterable follow the outer rename while the target and filter stay local?
#[tokio::test]
async fn iterable_shadow() {
    review(
        "python/iterable_shadow",
        &[
            Change(1, 1, &[Strike(10, "group"), Highlight(10, "groups")]),
            Change(4, 4, &[Strike(21, "group"), Highlight(21, "groups")]),
            Keep(5, 5),
        ],
    )
    .await;
}
