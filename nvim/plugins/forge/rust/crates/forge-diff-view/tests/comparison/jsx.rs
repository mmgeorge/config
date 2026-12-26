use super::cases::{Edit::*, Line::*, review};

/// Does the explicit type now override caller props?
#[tokio::test]
async fn spread_precedence() {
    review(
        "jsx/spread_precedence",
        &[Keep(5, 4), Keep(4, 5), Keep(6, 6)],
    )
    .await;
}

/// Does the live value replace the initial value only on the editor?
#[tokio::test]
async fn controlled_input() {
    review(
        "jsx/controlled_input",
        &[
            Keep(4, 4),
            Change(5, 5, &[Strike(13, "defaultValue"), Highlight(13, "value")]),
        ],
    )
    .await;
}

/// Is zero suppressed without losing the list body?
#[tokio::test]
async fn optional_count() {
    review(
        "jsx/optional_count",
        &[Change(4, 4, &[Highlight(21, "> 0 ")]), Keep(5, 5)],
    )
    .await;
}

/// Does the second address keep its own recipient?
#[tokio::test]
async fn email_copy() {
    review("jsx/email_copy", &[Keep(5, 5), Insert(6), Insert(7)]).await;
}

/// Does the fragment remove the list wrapper while retaining both items?
#[tokio::test]
async fn fragment_boundary() {
    review(
        "jsx/fragment_boundary",
        &[
            Change(3, 3, &[Strike(5, "ul")]),
            Keep(4, 4),
            Change(6, 6, &[Strike(6, "ul")]),
        ],
    )
    .await;
}

/// Which button changes its destination while keeping its label?
#[tokio::test]
async fn callback_target() {
    review(
        "jsx/callback_target",
        &[
            Keep(4, 4),
            Change(5, 5, &[Strike(37, "-"), Highlight(37, "+")]),
        ],
    )
    .await;
}

/// Does the local alias leave the public title and DOM attribute intact?
#[tokio::test]
async fn prop_alias() {
    review(
        "jsx/prop_alias",
        &[
            Change(1, 1, &[Strike(31, "name"), Highlight(31, "heading")]),
            Change(3, 3, &[Strike(20, "name"), Highlight(20, "heading")]),
            Change(4, 4, &[Strike(11, "name"), Highlight(11, "heading")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Is only the redundant footer link removed?
#[tokio::test]
async fn teaser_link() {
    review(
        "jsx/teaser_link",
        &[Keep(4, 4), Delete(6), Delete(7), Delete(8)],
    )
    .await;
}

/// Does the filename stay unchanged while its accessible label changes?
#[tokio::test]
async fn download_hint() {
    review(
        "jsx/download_hint",
        &[
            Change(4, 4, &[Strike(39, "plan"), Highlight(39, "guide")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Is the separator removed only from the compact badge?
#[tokio::test]
async fn inline_space() {
    review(
        "jsx/inline_space",
        &[Change(3, 3, &[Strike(27, " ")]), Keep(4, 4)],
    )
    .await;
}
