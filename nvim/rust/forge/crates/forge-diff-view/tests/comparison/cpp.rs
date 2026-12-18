use super::cases::{Edit::*, Line::*, review};

/// Does the callback now keep its own copy of the limit?
#[tokio::test]
async fn comparator_capture() {
    review("cpp/comparator_capture", &[Change(4, 4, &[Strike(12, "&")]), Keep(5, 5)]).await;
}

/// Do only the displayed units and their conversion change?
#[tokio::test]
async fn duration_cast() {
    review("cpp/duration_cast", &[
        Keep(5, 5),
        Change(6, 6, &[Strike(31, "milliseconds"), Highlight(31, "microseconds")]),
        Change(7, 7, &[Strike(37, "m"), Highlight(37, "µ")]),
    ]).await;
}

/// Is the more specific signature tested before the generic prefix?
#[tokio::test]
async fn decoder_order() {
    review("cpp/decoder_order", &[Keep(6, 7), Keep(7, 6), Keep(8, 8)]).await;
}

/// Does the signed specialization survive insertion of its unsigned peer?
#[tokio::test]
async fn added_specialization() {
    review("cpp/added_specialization", &[Insert(5), Insert(6), Insert(7), Insert(8), Keep(5, 9)]).await;
}

/// Does scope exit replace only the manual unlock?
#[tokio::test]
async fn lock_release() {
    review("cpp/lock_release", &[
        Change(9, 9, &[Strike(13, "unique_lock"), Highlight(13, "lock_guard")]),
        Keep(10, 10),
        Delete(11),
    ]).await;
}

/// Is the setter argument independent of the member and getter?
#[tokio::test]
async fn member_shadow() {
    review("cpp/member_shadow", &[
        Change(7, 7, &[Strike(28, "label"), Highlight(28, "title")]),
        Change(8, 8, &[Strike(32, "label"), Highlight(32, "title")]),
        Keep(10, 10),
    ]).await;
}

/// Is only the pointed-to object made read-only?
#[tokio::test]
async fn pointer_const() {
    review("cpp/pointer_const", &[Change(6, 6, &[Highlight(8, "const ")]), Keep(9, 9)]).await;
}

/// Does the byte overload keep its own clamp when the float clamp goes?
#[tokio::test]
async fn replicated_branch() {
    review("cpp/replicated_branch", &[Keep(4, 4), Delete(8)]).await;
}

/// Is the new guarantee limited to the const accessor?
#[tokio::test]
async fn noexcept_overload() {
    review("cpp/noexcept_overload", &[Keep(6, 6), Change(7, 7, &[Highlight(30, "noexcept ")])]).await;
}
