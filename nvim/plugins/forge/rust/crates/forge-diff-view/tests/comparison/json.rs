use super::cases::{Edit::*, Line::*, review};

/// Does the express stop move ahead of the museum without swapping route names?
#[tokio::test]
async fn stop_sequence() {
    review("json/stop_sequence", &[Keep(4, 4), Keep(6, 5), Keep(5, 6)]).await;
}

/// Which of the two identical adjacent echoes was removed is unknowable
#[tokio::test]
async fn echo_loss() {
    review("json/echo_loss", &[Keep(4, 4), LoseDuplicate(5)]).await;
}

/// Is only the escaped newline changed to a tab?
#[tokio::test]
async fn message_escapes() {
    review(
        "json/message_escapes",
        &[
            Change(3, 3, &[Strike(24, "n"), Highlight(24, "t")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Does the boolean change under the child without changing its parent?
#[tokio::test]
async fn nested_flag() {
    review(
        "json/nested_flag",
        &[
            Keep(4, 4),
            Change(6, 6, &[Strike(16, "false"), Highlight(16, "true")]),
        ],
    )
    .await;
}

/// Is the landscape inset added while the portrait inset remains intact?
#[tokio::test]
async fn inset_copy() {
    review(
        "json/inset_copy",
        &[Keep(4, 4), Insert(6), Insert(7), Insert(8)],
    )
    .await;
}

/// Does only the public label gain an accent?
#[tokio::test]
async fn unicode_slugs() {
    review(
        "json/unicode_slugs",
        &[
            Keep(5, 5),
            Change(6, 6, &[Strike(19, "e"), Highlight(19, "é")]),
        ],
    )
    .await;
}

/// Is an explicit null removed rather than changing either numeric limit?
#[tokio::test]
async fn omitted_limit() {
    review("json/omitted_limit", &[Delete(5), Keep(6, 5)]).await;
}

/// Is the key renamed without changing the embedded placeholder?
#[tokio::test]
async fn localized_key() {
    review(
        "json/localized_key",
        &[
            Change(4, 4, &[Strike(5, "footer"), Highlight(5, "signature")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Do both scale adjustments affect only the middle transform?
#[tokio::test]
async fn coordinate_pair() {
    review(
        "json/coordinate_pair",
        &[
            Change(
                4,
                4,
                &[
                    Strike(14, "2"),
                    Highlight(14, "3"),
                    Strike(17, "2"),
                    Highlight(17, "5"),
                ],
            ),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does the reference resolve the slash in a key instead of walking two levels?
#[tokio::test]
async fn pointer_escape() {
    review(
        "json/pointer_escape",
        &[
            Keep(3, 3),
            Keep(4, 4),
            Change(6, 6, &[Strike(39, "/"), Highlight(39, "~1")]),
        ],
    )
    .await;
}
