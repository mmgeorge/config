use super::cases::{Edit::*, Line::*, review};

/// Does the anchor rename reach both aliases while preserving the plain label?
#[tokio::test]
async fn inherited_pool() {
    review(
        "yaml/inherited_pool",
        &[
            Change(2, 2, &[Strike(13, "shared"), Highlight(13, "standard")]),
            Change(6, 6, &[Strike(9, "shared"), Highlight(9, "standard")]),
            Keep(7, 7),
            Change(9, 9, &[Strike(9, "shared"), Highlight(9, "standard")]),
        ],
    )
    .await;
}

/// Is the final newline stripped only from the short notification?
#[tokio::test]
async fn block_chomp() {
    review(
        "yaml/block_chomp",
        &[Change(2, 2, &[Highlight(10, "-")]), Keep(5, 5)],
    )
    .await;
}

/// Does indexing run before publication without changing the target schema?
#[tokio::test]
async fn migration_order() {
    review(
        "yaml/migration_order",
        &[Keep(6, 4), Keep(7, 5), Keep(4, 6), Keep(5, 7), Keep(8, 8)],
    )
    .await;
}

/// Does quoting change only the identifier's type?
#[tokio::test]
async fn scalar_type() {
    review(
        "yaml/scalar_type",
        &[
            Change(2, 2, &[Highlight(6, "\""), Highlight(11, "\"")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Is only the branch override removed while defaults remain available?
#[tokio::test]
async fn merge_override() {
    review("yaml/merge_override", &[Delete(6), Keep(10, 9)]).await;
}

/// Which document receives the added retention policy?
#[tokio::test]
async fn stream_boundary() {
    review("yaml/stream_boundary", &[Keep(4, 4), Keep(5, 5), Insert(8)]).await;
}

/// Does the edit affect literal content rather than the matching mapping?
#[tokio::test]
async fn literal_content() {
    review(
        "yaml/literal_content",
        &[
            Change(3, 3, &[Strike(15, "north"), Highlight(15, "south")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Does the new list entry coexist with the identical endpoint nearby?
#[tokio::test]
async fn alias_copy() {
    review("yaml/alias_copy", &[Keep(6, 6), Insert(7), Insert(8)]).await;
}

/// Does only the warning line change despite repeated prose and Unicode?
#[tokio::test]
async fn folded_copy() {
    review(
        "yaml/folded_copy",
        &[
            Keep(3, 3),
            Change(6, 6, &[Strike(23, "Nord"), Highlight(23, "Sud")]),
        ],
    )
    .await;
}

/// Do the first two lines fold together while the paragraph break and long alert remain intact?
#[tokio::test]
async fn fold_boundary() {
    review(
        "yaml/fold_boundary",
        &[
            Change(2, 2, &[Strike(9, "|"), Highlight(9, ">")]),
            Keep(3, 3),
            Keep(4, 4),
            Keep(6, 6),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Which source wins the conflicting timeout in the merged policy?
#[tokio::test]
async fn merge_priority() {
    review(
        "yaml/merge_priority",
        &[
            Keep(1, 1),
            Keep(3, 3),
            Change(
                6,
                6,
                &[
                    Strike(8, "local"),
                    Highlight(8, "remote"),
                    Strike(17, "remote"),
                    Highlight(17, "local"),
                ],
            ),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Which extra indentation becomes part of the nested task in the generated checklist?
#[tokio::test]
async fn literal_margin() {
    review(
        "yaml/literal_margin",
        &[
            Keep(3, 3),
            Change(4, 4, &[Highlight(4, "  ")]),
            Keep(5, 5),
            Keep(7, 7),
        ],
    )
    .await;
}
