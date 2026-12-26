use super::cases::{Edit::*, Line::*, review};

/// Does the new weekend label share the existing branch?
#[tokio::test]
async fn grouped_labels() {
    review(
        "java/grouped_labels",
        &[Change(6, 6, &[Highlight(25, ", SUNDAY")]), Keep(7, 7)],
    )
    .await;
}

/// Does the secondary comparison retain its original method?
#[tokio::test]
async fn case_sensitive() {
    review(
        "java/case_sensitive",
        &[
            Change(
                3,
                3,
                &[
                    Strike(26, "compareTo"),
                    Highlight(26, "compareToIgnoreCase"),
                ],
            ),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Which string transformation now sees the untrimmed input?
#[tokio::test]
async fn normalization_order() {
    review(
        "java/normalization_order",
        &[Keep(3, 4), Keep(4, 3), Keep(5, 5)],
    )
    .await;
}

/// Are the field and getter untouched by the constructor parameter rename?
#[tokio::test]
async fn constructor_shadow() {
    review(
        "java/constructor_shadow",
        &[
            Change(4, 4, &[Strike(19, "contact"), Highlight(19, "email")]),
            Change(5, 5, &[Strike(23, "contact"), Highlight(23, "email")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Is the new convenience method separate from the existing factory?
#[tokio::test]
async fn record_copy() {
    review(
        "java/record_copy",
        &[Insert(6), Insert(7), Insert(8), Insert(9), Keep(6, 10)],
    )
    .await;
}

/// Does the earlier stream filter remain independent of the removed sort?
#[tokio::test]
async fn redundant_sort() {
    review("java/redundant_sort", &[Keep(6, 6), Delete(7)]).await;
}

/// Can either repeated border row be the one removed?
#[tokio::test]
async fn repeated_border() {
    review("java/repeated_border", &[Keep(7, 7), LoseDuplicate(8)]).await;
}

/// Is the placeholder count preserved inside the prepared statement?
#[tokio::test]
async fn query_parameter() {
    review(
        "java/query_parameter",
        &[Change(8, 8, &[Highlight(51, "=")]), Keep(9, 9)],
    )
    .await;
}

/// Does the second exception use its own unchanged message?
#[tokio::test]
async fn catch_scope() {
    review(
        "java/catch_scope",
        &[
            Change(
                10,
                10,
                &[Strike(20, "Unavailable"), Highlight(20, "Missing")],
            ),
            Keep(12, 12),
        ],
    )
    .await;
}

/// Does the integer call stay paired with the numeric overload when the string parser changes names?
#[tokio::test]
async fn overload_call() {
    review(
        "java/overload_call",
        &[
            Change(
                6,
                6,
                &[Strike(18, "percent"), Highlight(18, "parsePercent")],
            ),
            Keep(7, 7),
            Change(
                11,
                11,
                &[Strike(15, "percent"), Highlight(15, "parsePercent")],
            ),
        ],
    )
    .await;
}

/// Does the compact constructor normalize the component without trimming its display label?
#[tokio::test]
async fn compact_constructor() {
    review("java/compact_constructor", &[Insert(4), Keep(4, 5)]).await;
}

/// Does closing the card now clear the enclosing selection instead of the card's highlight?
#[tokio::test]
async fn enclosing_instance() {
    review(
        "java/enclosing_instance",
        &[Change(8, 8, &[Highlight(12, "Gallery.")]), Keep(12, 12)],
    )
    .await;
}
