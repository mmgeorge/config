use super::cases::{Edit::*, Line::*, review};

/// Does clearing the alarm leave the ready bit enabled?
#[tokio::test]
async fn channel_mask() {
    review(
        "c/channel_mask",
        &[
            Keep(6, 6),
            Change(7, 7, &[Strike(14, "STALE"), Highlight(14, "ALARM")]),
        ],
    )
    .await;
}

/// Does the local cursor rename leave the record member alone?
#[tokio::test]
async fn trim_cursor() {
    review(
        "c/trim_cursor",
        &[
            Change(6, 6, &[Strike(16, "text"), Highlight(16, "cursor")]),
            Change(8, 8, &[Strike(35, "text"), Highlight(35, "cursor")]),
            Keep(9, 9),
        ],
    )
    .await;
}

/// Which calibration runs first when both inputs are enabled?
#[tokio::test]
async fn probe_priority() {
    review("c/probe_priority", &[Keep(7, 7), Keep(9, 10), Keep(10, 9)]).await;
}

/// Is only the French label for the active mode corrected?
#[tokio::test]
async fn dial_names() {
    review(
        "c/dial_names",
        &[
            Keep(4, 4),
            Change(5, 5, &[Strike(20, "e"), Highlight(20, "é")]),
        ],
    )
    .await;
}

/// Is the added default confined to the outdoor preset?
#[tokio::test]
async fn mask_initializer() {
    review("c/mask_initializer", &[Keep(8, 8), Insert(14)]).await;
}

/// Does the override branch retain its own buffer size?
#[tokio::test]
async fn fallback_macro() {
    review(
        "c/fallback_macro",
        &[
            Keep(4, 4),
            Change(6, 6, &[Strike(18, "256"), Highlight(18, "1024")]),
        ],
    )
    .await;
}

/// Which identical read was dropped cannot be established, does one survive?
#[tokio::test]
async fn candidate_retry() {
    review("c/candidate_retry", &[Keep(5, 5), LoseDuplicate(6)]).await;
}

/// Does the borrowed stream remain open after writing?
#[tokio::test]
async fn stream_cleanup() {
    review("c/stream_cleanup", &[Keep(6, 6), Delete(7)]).await;
}

/// Does inlining the scale preserve the offset and clamp?
#[tokio::test]
async fn radius_conversion() {
    review(
        "c/radius_conversion",
        &[
            Delete(2),
            Change(3, 2, &[Strike(20, "half"), Highlight(20, "span / 2.0")]),
            Keep(4, 3),
        ],
    )
    .await;
}

/// Does doubling protect a compound argument at both uses?
#[tokio::test]
async fn macro_expansion() {
    review(
        "c/macro_expansion",
        &[
            Change(
                1,
                1,
                &[
                    Highlight(23, "("),
                    Highlight(29, ")"),
                    Highlight(33, "("),
                    Highlight(39, ")"),
                ],
            ),
            Keep(8, 8),
        ],
    )
    .await;
}
