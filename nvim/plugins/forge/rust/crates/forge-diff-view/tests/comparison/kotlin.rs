use super::cases::{Edit::*, Line::*, review};

/// Which prefix wins for a night bus?
#[tokio::test]
async fn when_order() {
    review("kotlin/when_order", &[Keep(2, 3), Keep(3, 2), Keep(5, 5)]).await;
}

/// Is only the guide lookup made safe?
#[tokio::test]
async fn optional_guide() {
    review(
        "kotlin/optional_guide",
        &[
            Keep(4, 4),
            Change(
                5,
                5,
                &[
                    Strike(26, "!!"),
                    Highlight(26, "?"),
                    Highlight(34, " ?: host"),
                ],
            ),
        ],
    )
    .await;
}

/// Does the original title remain the source for both previews?
#[tokio::test]
async fn copy_label() {
    review("kotlin/copy_label", &[Keep(5, 5), Insert(6)]).await;
}

/// Does the new expression retain the caller's cap?
#[tokio::test]
async fn inline_scale() {
    review(
        "kotlin/inline_scale",
        &[
            Keep(2, 2),
            Delete(3),
            Change(4, 3, &[Strike(17, "gross"), Highlight(17, "count * 12")]),
        ],
    )
    .await;
}

/// Is the legacy key kept while the local name changes?
#[tokio::test]
async fn literal_key() {
    review(
        "kotlin/literal_key",
        &[
            Change(2, 2, &[Strike(8, "length"), Highlight(8, "width")]),
            Keep(3, 3),
            Change(
                4,
                4,
                &[
                    Strike(30, "length"),
                    Highlight(30, "width"),
                    Strike(52, "length"),
                    Highlight(52, "width"),
                ],
            ),
        ],
    )
    .await;
}

/// Can either duplicate tone remain in the introduction?
#[tokio::test]
async fn duplicate_tick() {
    review("kotlin/duplicate_tick", &[LoseDuplicate(3), Keep(5, 4)]).await;
}

/// Does only the second destination lose its accent?
#[tokio::test]
async fn destination_suffix() {
    review(
        "kotlin/destination_suffix",
        &[
            Keep(2, 2),
            Change(3, 3, &[Strike(18, "é"), Highlight(18, "e")]),
        ],
    )
    .await;
}

/// Does dropping deduplication keep the first-seen order?
#[tokio::test]
async fn filter_chain() {
    review("kotlin/filter_chain", &[Keep(4, 4), Delete(5)]).await;
}

/// Is the new failure variant handled beside the success arm?
#[tokio::test]
async fn result_type() {
    review("kotlin/result_type", &[Insert(3), Keep(7, 8), Insert(9)]).await;
}

/// Does the heading show the enclosing playlist title instead of repeating the first track?
#[tokio::test]
async fn outer_receiver() {
    review(
        "kotlin/outer_receiver",
        &[Change(5, 5, &[Highlight(18, "this@heading.")]), Keep(6, 6)],
    )
    .await;
}

/// Does a blank line stop just this batch instead of skipping a single item?
#[tokio::test]
async fn labeled_skip() {
    review(
        "kotlin/labeled_skip",
        &[
            Change(4, 4, &[Strike(39, "line"), Highlight(39, "batch")]),
            Keep(5, 5),
        ],
    )
    .await;
}
