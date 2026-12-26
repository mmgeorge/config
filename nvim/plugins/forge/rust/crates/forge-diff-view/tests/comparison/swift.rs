use super::cases::{Edit::*, Line::*, review};

/// Does fallback apply only when the handwritten note is missing?
#[tokio::test]
async fn optional_binding() {
    review(
        "swift/optional_binding",
        &[
            Keep(6, 6),
            Change(
                7,
                7,
                &[
                    Highlight(24, "("),
                    Strike(29, "!"),
                    Highlight(29, " ?? \"—\")"),
                ],
            ),
        ],
    )
    .await;
}

/// Does the zero-seat case precede the general reservation case?
#[tokio::test]
async fn switch_guard() {
    review("swift/switch_guard", &[Insert(7), Keep(7, 8)]).await;
}

/// Which stable sort now determines the primary display order?
#[tokio::test]
async fn sort_stability() {
    review(
        "swift/sort_stability",
        &[Keep(8, 9), Keep(9, 8), Keep(10, 10)],
    )
    .await;
}

/// Does a new tuple binding keep the exported tuple labels?
#[tokio::test]
async fn tuple_binding() {
    review(
        "swift/tuple_binding",
        &[
            Change(2, 2, &[Strike(9, "x"), Highlight(9, "column")]),
            Keep(3, 3),
            Change(4, 4, &[Strike(14, "x"), Highlight(14, "column")]),
        ],
    )
    .await;
}

/// Do only the static member and qualified expression change?
#[tokio::test]
async fn extension_static() {
    review(
        "swift/extension_static",
        &[
            Change(3, 3, &[Strike(15, "standard"), Highlight(15, "regular")]),
            Change(7, 7, &[Strike(29, "standard"), Highlight(29, "regular")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Is the second fallback locale removed without touching the preferred one?
#[tokio::test]
async fn fallback_locales() {
    review("swift/fallback_locales", &[Keep(3, 3), Delete(4)]).await;
}

/// Is a whole flag grapheme replaced while the destination survives?
#[tokio::test]
async fn route_badge() {
    review(
        "swift/route_badge",
        &[
            Change(3, 3, &[Strike(37, "🇸🇪"), Highlight(37, "🇳🇴")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does the rounding directive leave the conversion factor unchanged?
#[tokio::test]
async fn rounding_rule() {
    review(
        "swift/rounding_rule",
        &[
            Keep(2, 2),
            Change(
                3,
                3,
                &[Strike(30, "down"), Highlight(30, "toNearestOrEven")],
            ),
        ],
    )
    .await;
}

/// Is the owner capture weak while the supplied callback stays retained?
#[tokio::test]
async fn capture_list() {
    review(
        "swift/capture_list",
        &[
            Change(6, 6, &[Highlight(19, " [weak self] in")]),
            Insert(7),
            Keep(7, 8),
        ],
    )
    .await;
}

/// Is only the destination label changed on the call and the matching overload?
#[tokio::test]
async fn explicit_label() {
    review(
        "swift/explicit_label",
        &[
            Change(1, 1, &[Strike(29, "to"), Highlight(29, "until")]),
            Change(9, 9, &[Strike(28, "to"), Highlight(28, "until")]),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Does the preferred heading now come from the title while the subtitle remains the fallback?
#[tokio::test]
async fn optional_shadow() {
    review(
        "swift/optional_shadow",
        &[Change(2, 2, &[Strike(17, "= subtitle ")]), Keep(3, 3)],
    )
    .await;
}

/// Does the printed ticket keep its original number while the live label changes?
#[tokio::test]
async fn frozen_capture() {
    review(
        "swift/frozen_capture",
        &[Change(3, 3, &[Highlight(20, "[number] in ")]), Keep(4, 4)],
    )
    .await;
}
