use super::cases::{Edit::*, Line::*, review};

/// Does only the optional icon size default change?
#[tokio::test]
async fn default_size() {
    review(
        "tsx/default_size",
        &[
            Change(3, 3, &[Strike(30, "16"), Highlight(30, "24")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Is failure now handled separately from loading?
#[tokio::test]
async fn discriminant() {
    review("tsx/discriminant", &[Insert(4), Insert(7), Keep(6, 8)]).await;
}

/// Does the hook keep its runtime import?
#[tokio::test]
async fn type_only() {
    review(
        "tsx/type_only",
        &[Change(1, 1, &[Highlight(9, "type ")]), Keep(4, 4)],
    )
    .await;
}

/// Does selection use the stable id while the visible text stays a label?
#[tokio::test]
async fn callback_payload() {
    review(
        "tsx/callback_payload",
        &[
            Change(6, 6, &[Strike(39, "label"), Highlight(39, "id")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Which panel now appears first for keyboard users?
#[tokio::test]
async fn layout_priority() {
    review("tsx/layout_priority", &[Keep(7, 6), Keep(6, 7), Keep(8, 8)]).await;
}

/// Does the props alias rename leave the component's own parameter unchanged?
#[tokio::test]
async fn generic_item() {
    review(
        "tsx/generic_item",
        &[
            Change(1, 1, &[Strike(11, "T"), Highlight(11, "Row")]),
            Change(2, 2, &[Strike(18, "T"), Highlight(18, "Row")]),
            Change(3, 3, &[Strike(16, "T"), Highlight(16, "Row")]),
            Keep(6, 6),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Did only the input that edits the name lose its lock?
#[tokio::test]
async fn readonly_flags() {
    review(
        "tsx/readonly_flags",
        &[Keep(6, 6), Change(7, 7, &[Strike(39, "readOnly ")])],
    )
    .await;
}

/// Does only the empty result text change after the symbol?
#[tokio::test]
async fn fallback_message() {
    review(
        "tsx/fallback_message",
        &[
            Keep(4, 4),
            Change(5, 5, &[Strike(42, "résultat"), Highlight(42, "livre")]),
        ],
    )
    .await;
}

/// Is one copy of the separator retained?
#[tokio::test]
async fn redundant_rule() {
    review("tsx/redundant_rule", &[LoseDuplicate(7), Keep(9, 8)]).await;
}

/// Does the generic parameter rename leave the same-spelled JSX tag intact?
#[tokio::test]
async fn type_and_tag() {
    review(
        "tsx/type_and_tag",
        &[
            Keep(1, 1),
            Change(5, 5, &[Strike(24, "Item"), Highlight(24, "Entry")]),
            Change(6, 6, &[Strike(9, "Item"), Highlight(9, "Entry")]),
            Change(7, 7, &[Strike(16, "Item"), Highlight(16, "Entry")]),
            Keep(9, 9),
        ],
    )
    .await;
}

/// Does the inner handler keep the group captured by the outer mapping independently of its row key?
#[tokio::test]
async fn nested_click() {
    review(
        "tsx/nested_click",
        &[
            Keep(5, 5),
            Change(7, 7, &[Strike(27, "group"), Highlight(27, "section")]),
            Change(8, 8, &[Strike(14, "group"), Highlight(14, "section")]),
            Change(9, 9, &[Strike(7, "group"), Highlight(7, "section")]),
            Change(10, 10, &[Strike(46, "group"), Highlight(46, "section")]),
        ],
    )
    .await;
}
