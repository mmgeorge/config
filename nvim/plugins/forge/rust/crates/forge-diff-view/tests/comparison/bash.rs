use super::cases::{Edit::*, Line::*, review};

/// Does only the optional prefix accept an explicitly empty value?
#[tokio::test]
async fn blank_prefix() {
    review(
        "bash/blank_prefix",
        &[Change(3, 3, &[Strike(19, ":")]), Keep(4, 4)],
    )
    .await;
}

/// Is the recipient in the literal template separate from shell expansion?
#[tokio::test]
async fn literal_notice() {
    review(
        "bash/literal_notice",
        &[
            Keep(5, 5),
            Change(6, 6, &[Strike(19, "account"), Highlight(19, "recipient")]),
        ],
    )
    .await;
}

/// Does the conversion honor an upstream failure even if sorting succeeds?
#[tokio::test]
async fn pipeline_status() {
    review("bash/pipeline_status", &[Insert(3), Keep(4, 5)]).await;
}

/// Does the specific compressed suffix win before the wildcard?
#[tokio::test]
async fn fallback_patterns() {
    review(
        "bash/fallback_patterns",
        &[Keep(4, 5), Keep(5, 4), Keep(6, 6)],
    )
    .await;
}

/// Are both quotes added around each expanded file name together?
#[tokio::test]
async fn escaped_paths() {
    review(
        "bash/escaped_paths",
        &[
            Keep(5, 5),
            Change(6, 6, &[Highlight(31, "\""), Highlight(38, "\"")]),
        ],
    )
    .await;
}

/// Does the inner variable change without renaming the outer label or log field?
#[tokio::test]
async fn label_shadow() {
    review(
        "bash/label_shadow",
        &[
            Change(4, 4, &[Strike(8, "label"), Highlight(8, "caption")]),
            Change(5, 5, &[Strike(24, "label"), Highlight(24, "caption")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Which diagnostic disappears while failed jobs still reach stderr?
#[tokio::test]
async fn retry_trace() {
    review("bash/retry_trace", &[Delete(3), Keep(5, 4)]).await;
}

/// Does the argument vector stay separate while the caption still joins words?
#[tokio::test]
async fn array_forwarding() {
    review(
        "bash/array_forwarding",
        &[
            Keep(4, 4),
            Change(5, 5, &[Strike(28, "*"), Highlight(28, "@")]),
        ],
    )
    .await;
}

/// Does the new archive limit leave live and purge limits intact?
#[tokio::test]
async fn counter_rotation() {
    review(
        "bash/counter_rotation",
        &[
            Keep(3, 3),
            Change(4, 4, &[Strike(12, "14"), Highlight(12, "90")]),
        ],
    )
    .await;
}

/// Does the log path become a single argument while its parent directory stays unchanged?
#[tokio::test]
async fn field_join() {
    review(
        "bash/field_join",
        &[Keep(4, 4), Change(5, 5, &[Strike(39, " ")])],
    )
    .await;
}

/// Does the notice indent its second line while the venue stays flush left?
#[tokio::test]
async fn notice_indent() {
    review(
        "bash/notice_indent",
        &[Keep(5, 5), Change(6, 6, &[Highlight(0, "  ")])],
    )
    .await;
}
