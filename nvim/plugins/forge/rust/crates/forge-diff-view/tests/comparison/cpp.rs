use super::cases::{Edit::*, Line::*, review};

/// Does the callback now keep its own copy of the limit?
#[tokio::test]
async fn comparator_capture() {
    review(
        "cpp/comparator_capture",
        &[Change(4, 4, &[Strike(12, "&")]), Keep(5, 5)],
    )
    .await;
}

/// Do only the displayed units and their conversion change?
#[tokio::test]
async fn duration_cast() {
    review(
        "cpp/duration_cast",
        &[
            Keep(5, 5),
            Change(
                6,
                6,
                &[Strike(31, "milliseconds"), Highlight(31, "microseconds")],
            ),
            Change(7, 7, &[Strike(37, "m"), Highlight(37, "µ")]),
        ],
    )
    .await;
}

/// Is the more specific signature tested before the generic prefix?
#[tokio::test]
async fn decoder_order() {
    review("cpp/decoder_order", &[Keep(6, 7), Keep(7, 6), Keep(8, 8)]).await;
}

/// Does the signed specialization survive insertion of its unsigned peer?
#[tokio::test]
async fn added_specialization() {
    review(
        "cpp/added_specialization",
        &[Insert(5), Insert(6), Insert(7), Insert(8), Keep(5, 9)],
    )
    .await;
}

/// Does scope exit replace only the manual unlock?
#[tokio::test]
async fn lock_release() {
    review(
        "cpp/lock_release",
        &[
            Change(
                9,
                9,
                &[Strike(13, "unique_lock"), Highlight(13, "lock_guard")],
            ),
            Keep(10, 10),
            Delete(11),
        ],
    )
    .await;
}

/// Is the setter argument independent of the member and getter?
#[tokio::test]
async fn member_shadow() {
    review(
        "cpp/member_shadow",
        &[
            Change(7, 7, &[Strike(28, "label"), Highlight(28, "title")]),
            Change(8, 8, &[Strike(32, "label"), Highlight(32, "title")]),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Is only the pointed-to object made read-only?
#[tokio::test]
async fn pointer_const() {
    review(
        "cpp/pointer_const",
        &[Change(6, 6, &[Highlight(8, "const ")]), Keep(9, 9)],
    )
    .await;
}

/// Does the byte overload keep its own clamp when the float clamp goes?
#[tokio::test]
async fn replicated_branch() {
    review("cpp/replicated_branch", &[Keep(4, 4), Delete(8)]).await;
}

/// Is the new guarantee limited to the const accessor?
#[tokio::test]
async fn noexcept_overload() {
    review(
        "cpp/noexcept_overload",
        &[Keep(6, 6), Change(7, 7, &[Highlight(30, "noexcept ")])],
    )
    .await;
}

/// Does only the writable subscript gain a bounds check?
#[tokio::test]
async fn subscript_overload() {
    review(
        "cpp/subscript_overload",
        &[
            Change(
                7,
                7,
                &[
                    Strike(21, "["),
                    Highlight(21, ".at("),
                    Strike(29, "]"),
                    Highlight(29, ")"),
                ],
            ),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Does unsigned audio gain its own silence level while the wider specialization stays intact?
#[tokio::test]
async fn signed_codec() {
    review(
        "cpp/signed_codec",
        &[
            Change(7, 7, &[Strike(30, "int8_t"), Highlight(30, "uint8_t")]),
            Keep(12, 12),
        ],
    )
    .await;
}

/// Does playback read progress from the media clock while leaving the elapsed time source alone?
#[tokio::test]
async fn qualified_clock() {
    review(
        "cpp/qualified_clock",
        &[
            Change(10, 10, &[Strike(11, "wall"), Highlight(11, "media")]),
            Keep(14, 14),
        ],
    )
    .await;
}

/// Does each iteration see the raised cutoff while keeping the original baseline?
#[tokio::test]
async fn live_capture() {
    review(
        "cpp/live_capture",
        &[Change(4, 4, &[Highlight(30, "&")]), Keep(5, 5)],
    )
    .await;
}
