use super::cases::{Edit::*, Line::*, review};

/// Is the decoder error now available to the caller?
#[tokio::test]
async fn multi_return() {
    review(
        "lua/multi_return",
        &[
            Change(4, 4, &[Strike(21, "("), Strike(34, ")")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Is leading trim preserved when trailing trim is dropped?
#[tokio::test]
async fn trim_chain() {
    review("lua/trim_chain", &[Delete(3), Keep(4, 3)]).await;
}

/// Which overlay is drawn on top?
#[tokio::test]
async fn draw_order() {
    review("lua/draw_order", &[Keep(2, 2), Keep(5, 4), Keep(4, 5)]).await;
}

/// Does the write call now receive its implicit receiver?
#[tokio::test]
async fn method_receiver() {
    review(
        "lua/method_receiver",
        &[
            Change(3, 3, &[Strike(8, "."), Highlight(8, ":")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Is the lookup now dynamic while the default stays literal?
#[tokio::test]
async fn named_index() {
    review(
        "lua/named_index",
        &[
            Change(
                2,
                2,
                &[Strike(22, "."), Highlight(22, "["), Highlight(28, "]")],
            ),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Which transport gets a larger timeout?
#[tokio::test]
async fn nested_timeout() {
    review(
        "lua/nested_timeout",
        &[
            Change(3, 3, &[Strike(14, "15"), Highlight(14, "45")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does a closed channel now count as success?
#[tokio::test]
async fn stop_reason() {
    review(
        "lua/stop_reason",
        &[Insert(4), Insert(5), Insert(6), Keep(4, 7)],
    )
    .await;
}

/// Which of the indistinguishable flush calls survives?
#[tokio::test]
async fn duplicate_flush() {
    review("lua/duplicate_flush", &[LoseDuplicate(3), Keep(5, 4)]).await;
}

/// Does the private function rename leave the exported key intact?
#[tokio::test]
async fn export_contract() {
    review(
        "lua/export_contract",
        &[
            Change(1, 1, &[Strike(15, "sample"), Highlight(15, "measure")]),
            Change(6, 6, &[Strike(12, "sample"), Highlight(12, "measure")]),
            Change(10, 10, &[Strike(11, "sample"), Highlight(11, "measure")]),
            Keep(11, 11),
        ],
    )
    .await;
}

/// Does renaming the local leave both the global fallback and the public table key intact?
#[tokio::test]
async fn local_override() {
    review(
        "lua/local_override",
        &[
            Change(2, 2, &[Strike(8, "timeout"), Highlight(8, "delay")]),
            Change(3, 3, &[Strike(5, "timeout"), Highlight(5, "delay")]),
            Keep(4, 4),
            Change(6, 6, &[Strike(21, "timeout"), Highlight(21, "delay")]),
        ],
    )
    .await;
}

/// Does the explicit receiver disappear only where the colon supplies it?
#[tokio::test]
async fn explicit_self() {
    review(
        "lua/explicit_self",
        &[
            Change(
                3,
                3,
                &[Strike(11, "."), Highlight(11, ":"), Strike(17, "channel, ")],
            ),
            Keep(5, 5),
        ],
    )
    .await;
}
