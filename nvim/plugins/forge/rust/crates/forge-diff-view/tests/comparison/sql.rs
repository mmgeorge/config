use super::cases::{Edit::*, Line::*, review};

/// Does only the outer ledger alias change while the nested query keeps its own alias?
#[tokio::test]
async fn alias_scope() {
    review(
        "sql/alias_scope",
        &[
            Change(
                1,
                1,
                &[
                    Strike(7, "l"),
                    Highlight(7, "entry"),
                    Strike(25, "l"),
                    Highlight(25, "entry"),
                ],
            ),
            Change(2, 2, &[Strike(15, "l"), Highlight(15, "entry")]),
            Change(3, 3, &[Strike(6, "l"), Highlight(6, "entry")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Does the new secondary key leave the descending time order intact?
#[tokio::test]
async fn tie_break() {
    review(
        "sql/tie_break",
        &[
            Change(4, 4, &[Highlight(25, ", event_id DESC")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Do empty categories now contribute a zero count?
#[tokio::test]
async fn outer_join() {
    review(
        "sql/outer_join",
        &[
            Change(3, 3, &[Strike(0, "INNER"), Highlight(0, "LEFT")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Is the narrower discount threshold evaluated first?
#[tokio::test]
async fn overlapping_bands() {
    review(
        "sql/overlapping_bands",
        &[Keep(3, 4), Keep(4, 3), Keep(5, 5)],
    )
    .await;
}

/// Does the new translation preserve the same field under another locale?
#[tokio::test]
async fn seed_record() {
    review("sql/seed_record", &[Keep(3, 3), Insert(4)]).await;
}

/// Does midnight now belong exclusively to the next interval?
#[tokio::test]
async fn range_end() {
    review(
        "sql/range_end",
        &[Keep(3, 3), Change(4, 4, &[Strike(18, "=")])],
    )
    .await;
}

/// Can either repeated predicate be removed without touching the correlated key?
#[tokio::test]
async fn redundant_predicate() {
    review("sql/redundant_predicate", &[Keep(5, 5), LoseDuplicate(6)]).await;
}

/// Does the second count still include every visit?
#[tokio::test]
async fn distinct_clients() {
    review(
        "sql/distinct_clients",
        &[Change(2, 2, &[Highlight(13, "DISTINCT ")]), Keep(3, 3)],
    )
    .await;
}

/// Does the billing select list lose only the obsolete date alias?
#[tokio::test]
async fn obsolete_column() {
    review("sql/obsolete_column", &[Delete(3), Keep(4, 3)]).await;
}

/// Does the mean now use readings from the current sensor instead of a self-comparison?
#[tokio::test]
async fn correlated_threshold() {
    review(
        "sql/correlated_threshold",
        &[
            Change(
                6,
                6,
                &[Strike(30, "history"), Highlight(30, "current_reading")],
            ),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does renaming the outer summary leave the inner summary scoped to its own query?
#[tokio::test]
async fn nested_summary() {
    review(
        "sql/nested_summary",
        &[
            Change(1, 1, &[Strike(5, "totals"), Highlight(5, "regional")]),
            Change(5, 5, &[Strike(5, "totals"), Highlight(5, "regional")]),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Can vacant rooms survive when the occupancy condition moves onto the outer join?
#[tokio::test]
async fn left_predicate() {
    review(
        "sql/left_predicate",
        &[
            Keep(4, 4),
            Change(5, 5, &[Strike(0, "WHERE"), Highlight(0, "AND")]),
        ],
    )
    .await;
}
