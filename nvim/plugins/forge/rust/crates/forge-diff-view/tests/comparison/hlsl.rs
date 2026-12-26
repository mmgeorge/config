use super::cases::{Edit::*, Line::*, review};

/// Which dispatch dimension changes while the indexing stride stays fixed?
#[tokio::test]
async fn particle_groups() {
    review(
        "hlsl/particle_groups",
        &[
            Change(6, 6, &[Strike(12, "8"), Highlight(12, "16")]),
            Keep(9, 9),
        ],
    )
    .await;
}

/// Does toggling the mask leave the neighboring shift intact?
#[tokio::test]
async fn stencil_flag() {
    review(
        "hlsl/stencil_flag",
        &[
            Keep(2, 2),
            Change(3, 3, &[Strike(35, "2"), Highlight(35, "4")]),
        ],
    )
    .await;
}

/// Does the curve change without moving the radial input?
#[tokio::test]
async fn lens_profile() {
    review(
        "hlsl/lens_profile",
        &[Keep(3, 3), Change(4, 4, &[Highlight(46, " * radius")])],
    )
    .await;
}

/// Does the detail layer keep its own texture coordinate?
#[tokio::test]
async fn terrain_semantic() {
    review(
        "hlsl/terrain_semantic",
        &[
            Change(4, 4, &[Strike(22, "TEXCOORD1"), Highlight(22, "TEXCOORD2")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does the mask switch samplers without changing the color tap?
#[tokio::test]
async fn point_sampler() {
    review(
        "hlsl/point_sampler",
        &[
            Keep(7, 7),
            Change(
                8,
                8,
                &[Strike(27, "linearFilter"), Highlight(27, "nearestFilter")],
            ),
        ],
    )
    .await;
}

/// Does the previous transform move with its comment?
#[tokio::test]
async fn temporal_history_coordinate_order() {
    review(
        "hlsl/temporal_history",
        &[Keep(5, 3), Keep(3, 4), Keep(4, 5), Keep(6, 6)],
    )
    .await;
}

/// Is the new branch a separate adjustment alongside the existing one?
#[tokio::test]
async fn exposure_copy() {
    review(
        "hlsl/exposure_copy",
        &[Keep(6, 6), Insert(9), Insert(10), Insert(11)],
    )
    .await;
}

/// Does the near plane survive removal of the far plane test?
#[tokio::test]
async fn clip_plane() {
    review("hlsl/clip_plane", &[Keep(2, 2), Delete(3)]).await;
}

/// Is alpha retained as both multiplier and output channel?
#[tokio::test]
async fn premultiply() {
    review(
        "hlsl/premultiply",
        &[Change(3, 3, &[Highlight(26, " * coverage")]), Keep(5, 5)],
    )
    .await;
}

/// Which matrix changes storage layout without changing multiplication order?
#[tokio::test]
async fn pack_axis() {
    review(
        "hlsl/pack_axis",
        &[
            Change(
                3,
                3,
                &[Strike(4, "row_major"), Highlight(4, "column_major")],
            ),
            Keep(4, 4),
            Keep(8, 8),
        ],
    )
    .await;
}
