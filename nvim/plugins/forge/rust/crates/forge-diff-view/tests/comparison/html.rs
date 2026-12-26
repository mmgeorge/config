use super::cases::{Edit::*, Line::*, review};

/// Does the anchor follow the renamed section without changing its title?
#[tokio::test]
async fn receipt_anchor() {
    review(
        "html/receipt_anchor",
        &[
            Change(2, 2, &[Strike(12, "costs"), Highlight(12, "charges")]),
            Keep(3, 3),
            Change(5, 5, &[Strike(13, "costs"), Highlight(13, "charges")]),
        ],
    )
    .await;
}

/// Does only the external search script wait for parsing?
#[tokio::test]
async fn defer_script() {
    review(
        "html/defer_script",
        &[Keep(3, 3), Change(4, 4, &[Highlight(10, "defer ")])],
    )
    .await;
}

/// Is the morning cutoff independent of delivery?
#[tokio::test]
async fn pickup_window() {
    review(
        "html/pickup_window",
        &[
            Change(4, 4, &[Strike(43, "08"), Highlight(43, "09")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Does the caption now precede the image within the same figure?
#[tokio::test]
async fn reading_order() {
    review("html/reading_order", &[Keep(2, 2), Keep(5, 4), Keep(4, 5)]).await;
}

/// Is the new captions track additional to the existing subtitles?
#[tokio::test]
async fn track_language() {
    review("html/track_language", &[Keep(3, 3), Insert(4)]).await;
}

/// Does the icon keep its decorative role?
#[tokio::test]
async fn accessible_label() {
    review(
        "html/accessible_label",
        &[
            Change(1, 1, &[Strike(34, "Open"), Highlight(34, "Close")]),
            Keep(2, 2),
        ],
    )
    .await;
}

/// Is the old seasonal option removed from just one group?
#[tokio::test]
async fn retired_route() {
    review("html/retired_route", &[Delete(4), Keep(7, 6)]).await;
}

/// Does one break remain even though its origin is unknowable?
#[tokio::test]
async fn soft_break() {
    review("html/soft_break", &[LoseDuplicate(3), Keep(5, 4)]).await;
}

/// Is only the surname accent corrected after the Japanese title?
#[tokio::test]
async fn speaker_name() {
    review(
        "html/speaker_name",
        &[
            Change(3, 3, &[Strike(27, "e"), Highlight(27, "é")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does only the English translation gain a separator between its words?
#[tokio::test]
async fn word_boundary() {
    review(
        "html/word_boundary",
        &[Change(3, 3, &[Highlight(26, " ")]), Keep(6, 6)],
    )
    .await;
}

/// Does only the label target change between the similar quantity controls?
#[tokio::test]
async fn label_owner() {
    review(
        "html/label_owner",
        &[
            Change(3, 3, &[Strike(14, "adults"), Highlight(14, "children")]),
            Keep(4, 4),
            Keep(5, 5),
            Keep(6, 6),
        ],
    )
    .await;
}
