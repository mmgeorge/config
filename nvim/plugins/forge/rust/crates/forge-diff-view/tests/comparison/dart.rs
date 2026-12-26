use super::cases::{Edit::*, Line::*, review};

/// Which map wins when both supply a theme key?
#[tokio::test]
async fn map_spread() {
    review("dart/map_spread", &[Keep(6, 7), Keep(7, 6), Keep(8, 8)]).await;
}

/// Does the correction stay inside the nonempty fallback?
#[tokio::test]
async fn extension_title() {
    review(
        "dart/extension_title",
        &[
            Keep(4, 4),
            Change(5, 5, &[Strike(40, "e"), Highlight(40, "é")]),
        ],
    )
    .await;
}

/// Do the exported default and explicit override stay independent?
#[tokio::test]
async fn named_default() {
    review(
        "dart/named_default",
        &[
            Change(1, 1, &[Strike(47, "24"), Highlight(47, "36")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Is the guard inserted between the fetch and publication?
#[tokio::test]
async fn async_state() {
    review("dart/async_state", &[Insert(7), Keep(7, 8)]).await;
}

/// Does the parameter rename spare the object's field and map key?
#[tokio::test]
async fn interpolation_scope() {
    review(
        "dart/interpolation_scope",
        &[
            Change(5, 5, &[Strike(37, "code"), Highlight(37, "locale")]),
            Keep(6, 6),
            Change(7, 7, &[Strike(26, "code"), Highlight(26, "locale")]),
        ],
    )
    .await;
}

/// Which identical rest disappeared between the two notes?
#[tokio::test]
async fn duplicate_rest() {
    review("dart/duplicate_rest", &[LoseDuplicate(3), Keep(6, 5)]).await;
}

/// Does the spread remain after removal of the generated header?
#[tokio::test]
async fn optional_header() {
    review("dart/optional_header", &[Delete(3), Keep(4, 3)]).await;
}

/// Does editing the staged copy leave the original list untouched?
#[tokio::test]
async fn list_clone() {
    review(
        "dart/list_clone",
        &[Change(2, 2, &[Highlight(22, ".toList()")]), Keep(3, 3)],
    )
    .await;
}

/// Is the variable replaced only at its use in the guest total?
#[tokio::test]
async fn inline_tip() {
    review(
        "dart/inline_tip",
        &[
            Keep(2, 2),
            Delete(3),
            Change(4, 3, &[Strike(16, "service"), Highlight(16, "guests * 3")]),
        ],
    )
    .await;
}

/// Does a missing set of tags now act as an empty list while the footer remains mandatory?
#[tokio::test]
async fn null_spread() {
    review(
        "dart/null_spread",
        &[
            Change(4, 4, &[Highlight(7, "?"), Strike(12, "!")]),
            Keep(5, 5),
        ],
    )
    .await;
}
