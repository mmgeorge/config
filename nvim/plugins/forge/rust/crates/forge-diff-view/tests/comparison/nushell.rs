use super::cases::{Edit::*, Line::*, review};

/// Does removing the stage restore inactive bins while preserving the region filter?
#[tokio::test]
async fn inactive_bins() {
    review("nushell/inactive_bins", &[Keep(3, 3), Delete(4)]).await;
}

/// Does the timestamp order change before trimming the report?
#[tokio::test]
async fn newest_first() {
    review(
        "nushell/newest_first",
        &[Change(4, 4, &[Highlight(12, "--reverse ")]), Keep(5, 5)],
    )
    .await;
}

/// Does the closure binding change without changing the record fields?
#[tokio::test]
async fn tag_scope() {
    review(
        "nushell/tag_scope",
        &[
            Keep(1, 1),
            Change(2, 2, &[Strike(15, "item"), Highlight(15, "card")]),
            Change(3, 3, &[Strike(35, "item"), Highlight(35, "card")]),
            Change(4, 4, &[Strike(12, "item"), Highlight(12, "card")]),
        ],
    )
    .await;
}

/// Which output key changes while the lookup path stays fixed?
#[tokio::test]
async fn forecast_alias() {
    review(
        "nushell/forecast_alias",
        &[
            Change(4, 4, &[Strike(6, "wind"), Highlight(6, "speed")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does deduplication now run after trimming names?
#[tokio::test]
async fn trim_order() {
    review("nushell/trim_order", &[Keep(4, 5), Keep(5, 4), Keep(6, 6)]).await;
}

/// Is the alternate location used only when the main one is absent?
#[tokio::test]
async fn column_fallback() {
    review("nushell/column_fallback", &[Insert(3), Keep(3, 4)]).await;
}

/// Are both humid endpoints revised while the dry threshold stays fixed?
#[tokio::test]
async fn warning_levels() {
    review(
        "nushell/warning_levels",
        &[
            Keep(2, 2),
            Change(
                4,
                4,
                &[
                    Strike(22, "65"),
                    Highlight(22, "70"),
                    Strike(38, "80"),
                    Highlight(38, "85"),
                ],
            ),
            Change(6, 6, &[Strike(22, "80"), Highlight(22, "85")]),
        ],
    )
    .await;
}

/// Is the new branch a distinct record despite the shared city?
#[tokio::test]
async fn repeated_catalog() {
    review("nushell/repeated_catalog", &[Keep(4, 4), Insert(5)]).await;
}

/// Does only the residual gain an absolute value stage?
#[tokio::test]
async fn signed_residual() {
    review(
        "nushell/signed_residual",
        &[Keep(4, 4), Change(5, 5, &[Highlight(40, " | math abs")])],
    )
    .await;
}

/// Can a missing extension now reach the fallback without relaxing the name column?
#[tokio::test]
async fn optional_cell() {
    review(
        "nushell/optional_cell",
        &[Keep(3, 3), Change(4, 4, &[Highlight(38, "?")]), Keep(5, 5)],
    )
    .await;
}
