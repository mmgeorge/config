use super::cases::{Edit::*, Line::*, review};

/// Does only print layout gain a wider gutter?
#[tokio::test]
async fn print_gutter() {
    review(
        "css/print_gutter",
        &[
            Keep(3, 3),
            Change(7, 7, &[Strike(9, "1"), Highlight(9, "2")]),
        ],
    )
    .await;
}

/// Which layer wins when both set the link color?
#[tokio::test]
async fn layer_priority() {
    review("css/layer_priority", &[Keep(2, 1), Keep(1, 2), Keep(4, 4)]).await;
}

/// Does a new focus style leave hover intact?
#[tokio::test]
async fn focus_outline() {
    review(
        "css/focus_outline",
        &[Keep(2, 2), Insert(4), Insert(5), Insert(6), Insert(7)],
    )
    .await;
}

/// Can either identical margin reset disappear?
#[tokio::test]
async fn redundant_reset() {
    review("css/redundant_reset", &[LoseDuplicate(3), Keep(5, 4)]).await;
}

/// Is a selector combinator space significant here?
#[tokio::test]
async fn badge_spacing() {
    review(
        "css/badge_spacing",
        &[Change(4, 4, &[Strike(5, " ")]), Keep(7, 7)],
    )
    .await;
}

/// Does the transform survive outside the reduced motion rule?
#[tokio::test]
async fn motion_override() {
    review("css/motion_override", &[Keep(3, 3), Delete(8)]).await;
}

/// Do the local declaration and its use change together?
#[tokio::test]
async fn accent_variable() {
    review(
        "css/accent_variable",
        &[
            Keep(2, 2),
            Change(5, 5, &[Strike(4, "accent"), Highlight(4, "stripe")]),
            Change(6, 6, &[Strike(39, "accent"), Highlight(39, "stripe")]),
        ],
    )
    .await;
}

/// Is the existing variable still the first choice?
#[tokio::test]
async fn fallback_chain() {
    review(
        "css/fallback_chain",
        &[Change(2, 2, &[Highlight(30, ", system-ui")]), Keep(3, 3)],
    )
    .await;
}

/// Does the direction mark change only in RTL?
#[tokio::test]
async fn double_arrow() {
    review(
        "css/double_arrow",
        &[
            Keep(2, 2),
            Change(6, 6, &[Strike(13, "›"), Highlight(13, "‹")]),
        ],
    )
    .await;
}

/// Does the outline target a focused child instead of the picker itself?
#[tokio::test]
async fn descendant_focus() {
    review(
        "css/descendant_focus",
        &[Keep(1, 1), Change(5, 5, &[Highlight(7, " ")])],
    )
    .await;
}

/// Do the published layer names swap precedence while both rules stay in place?
#[tokio::test]
async fn layer_precedence() {
    review(
        "css/layer_precedence",
        &[
            Change(
                1,
                1,
                &[
                    Strike(7, "theme"),
                    Highlight(7, "utilities"),
                    Strike(18, "utilities"),
                    Highlight(18, "theme"),
                ],
            ),
            Keep(3, 3),
            Keep(7, 7),
        ],
    )
    .await;
}
