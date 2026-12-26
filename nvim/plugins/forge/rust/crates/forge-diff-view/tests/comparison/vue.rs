use super::cases::{Edit::*, Line::*, review};

/// Which field waits for a change event before updating?
#[tokio::test]
async fn lazy_binding() {
    review(
        "vue/lazy_binding",
        &[Change(8, 8, &[Highlight(28, ".lazy")]), Keep(9, 9)],
    )
    .await;
}

/// Is row identity now independent of sort order?
#[tokio::test]
async fn list_identity() {
    review(
        "vue/list_identity",
        &[
            Change(7, 7, &[Strike(45, "index"), Highlight(45, "task.id")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Is only the expensive chart unmounted when hidden?
#[tokio::test]
async fn conditional_mount() {
    review(
        "vue/conditional_mount",
        &[
            Keep(7, 7),
            Change(8, 8, &[Strike(14, "show"), Highlight(14, "if")]),
        ],
    )
    .await;
}

/// Do the actions in the slot appear before the caption?
#[tokio::test]
async fn slot_order() {
    review("vue/slot_order", &[Keep(3, 3), Keep(6, 5), Keep(5, 6)]).await;
}

/// Is the conversion confined to the displayed quantity?
#[tokio::test]
async fn computed_unit() {
    review(
        "vue/computed_unit",
        &[
            Change(4, 4, &[Strike(43, "100"), Highlight(43, "1000")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Does the compact selector change without altering the global banner?
#[tokio::test]
async fn scoped_theme() {
    review(
        "vue/scoped_theme",
        &[
            Keep(6, 6),
            Change(10, 10, &[Strike(28, "1"), Highlight(28, "0.5")]),
        ],
    )
    .await;
}

/// Are both the emitted event and its declaration updated?
#[tokio::test]
async fn event_contract() {
    review(
        "vue/event_contract",
        &[
            Change(2, 2, &[Strike(27, "discard"), Highlight(27, "cancel")]),
            Change(7, 7, &[Strike(26, "discard"), Highlight(26, "cancel")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Does an error take precedence over the loading message?
#[tokio::test]
async fn offline_notice() {
    review(
        "vue/offline_notice",
        &[
            Insert(6),
            Change(6, 7, &[Highlight(7, "else-")]),
            Keep(7, 8),
        ],
    )
    .await;
}

/// Does the empty state keep its hint after the toolbar loses it?
#[tokio::test]
async fn redundant_hint() {
    review("vue/redundant_hint", &[Delete(8), Keep(11, 10)]).await;
}

/// Does the scoped slot alias change while the fallback and incoming property keep their names?
#[tokio::test]
async fn slot_alias() {
    review(
        "vue/slot_alias",
        &[
            Keep(2, 2),
            Change(7, 7, &[Strike(30, "label"), Highlight(30, "caption")]),
            Change(8, 8, &[Strike(12, "label"), Highlight(12, "caption")]),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Does only the outer state rename propagate past the template loop?
#[tokio::test]
async fn loop_shadow() {
    review(
        "vue/loop_shadow",
        &[
            Change(4, 4, &[Strike(6, "city"), Highlight(6, "destination")]),
            Change(9, 9, &[Strike(8, "city"), Highlight(8, "destination")]),
            Keep(11, 11),
        ],
    )
    .await;
}

/// Does only the compact measurement gain a separator between inline elements?
#[tokio::test]
async fn inline_unit() {
    review(
        "vue/inline_unit",
        &[Change(2, 2, &[Highlight(40, " ")]), Keep(3, 3)],
    )
    .await;
}
