use super::cases::{Edit::*, Line::*, review};

/// Is the free limit distinct from the lambda parameter in the normalizer?
#[tokio::test]
async fn captured_limit() {
    review(
        "common_lisp/captured_limit",
        &[
            Change(1, 1, &[Strike(29, "limit"), Highlight(29, "ceiling-value")]),
            Keep(3, 3),
            Change(5, 5, &[Strike(19, "limit"), Highlight(19, "ceiling-value")]),
        ],
    )
    .await;
}

/// Does the specialized condition now run before the general condition?
#[tokio::test]
async fn route_priority() {
    review(
        "common_lisp/route_priority",
        &[Keep(3, 4), Keep(4, 3), Keep(5, 5)],
    )
    .await;
}

/// Does renaming the value leave the quoted schema symbol intact?
#[tokio::test]
async fn quoted_fields() {
    review(
        "common_lisp/quoted_fields",
        &[
            Change(1, 1, &[Strike(20, "area"), Highlight(20, "hectares")]),
            Change(2, 2, &[Strike(20, "area"), Highlight(20, "hectares")]),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Which optional key gains a fallback in the function signature?
#[tokio::test]
async fn mandatory_units() {
    review(
        "common_lisp/mandatory_units",
        &[
            Change(1, 1, &[Highlight(53, "("), Highlight(58, " :meter)")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Is the second reader new while the first slot keeps its accessor?
#[tokio::test]
async fn second_reader() {
    review(
        "common_lisp/second_reader",
        &[Keep(3, 3), Insert(4), Insert(5)],
    )
    .await;
}

/// Does copying protect only the input sequence passed to sort?
#[tokio::test]
async fn destructive_sort() {
    review(
        "common_lisp/destructive_sort",
        &[
            Change(2, 2, &[Highlight(22, "(copy-list "), Highlight(38, ")")]),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Can either identical tap account for the shorter pickup?
#[tokio::test]
async fn repeated_beat() {
    review("common_lisp/repeated_beat", &[LoseDuplicate(3), Keep(5, 4)]).await;
}

/// Does the macro splice forms while keeping the tested expression singular?
#[tokio::test]
async fn conditional_splice() {
    review(
        "common_lisp/conditional_splice",
        &[Keep(3, 3), Change(4, 4, &[Highlight(8, "@")])],
    )
    .await;
}

/// Is the accent corrected only in the French label?
#[tokio::test]
async fn locale_labels() {
    review(
        "common_lisp/locale_labels",
        &[
            Change(2, 2, &[Strike(15, "e"), Highlight(15, "é")]),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Does the estimate use the discounted price or the original argument?
#[tokio::test]
async fn parallel_bindings() {
    review(
        "common_lisp/parallel_bindings",
        &[Change(2, 2, &[Highlight(6, "*")]), Keep(3, 3)],
    )
    .await;
}
