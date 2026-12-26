use super::cases::{Edit::*, Line::*, review};

/// Does the upper bound stay fixed as the preferred value changes?
#[tokio::test]
async fn retry_default() {
    review(
        "cue/retry_default",
        &[
            Change(5, 5, &[Strike(15, "3"), Highlight(15, "5")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Is the nested field still constrained when supplied?
#[tokio::test]
async fn metrics_optional() {
    review(
        "cue/metrics_optional",
        &[Change(5, 5, &[Highlight(11, "?")]), Keep(7, 7)],
    )
    .await;
}

/// Does the comprehension now select only live endpoints?
#[tokio::test]
async fn zone_filter() {
    review(
        "cue/zone_filter",
        &[Change(8, 8, &[Highlight(22, "if node.live ")]), Keep(9, 9)],
    )
    .await;
}

/// Is only the dotted literal key renamed?
#[tokio::test]
async fn quoted_key() {
    review(
        "cue/quoted_key",
        &[
            Change(4, 4, &[Strike(11, "tier"), Highlight(11, "level")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Do both options survive the change in preferred storage?
#[tokio::test]
async fn tier_preference() {
    review(
        "cue/tier_preference",
        &[
            Change(4, 4, &[Strike(11, "*"), Highlight(20, "*")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Does the added peer leave the original constraints attached to ingress?
#[tokio::test]
async fn repeated_schema() {
    review(
        "cue/repeated_schema",
        &[Keep(8, 8), Insert(11), Insert(12), Insert(13), Insert(14)],
    )
    .await;
}

/// Does the interpolation follow the alias without renaming the public field?
#[tokio::test]
async fn alias_binding() {
    review(
        "cue/alias_binding",
        &[
            Change(4, 4, &[Strike(4, "Code"), Highlight(4, "Tag")]),
            Change(5, 5, &[Strike(22, "Code"), Highlight(22, "Tag")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does dropping the production limit preserve the general bound?
#[tokio::test]
async fn extra_constraint() {
    review("cue/extra_constraint", &[Delete(8), Keep(9, 8)]).await;
}

/// Are the two named stages exchanged without editing their payloads?
#[tokio::test]
async fn pipeline_steps() {
    review("cue/pipeline_steps", &[Keep(4, 4), Keep(6, 5), Keep(5, 6)]).await;
}
