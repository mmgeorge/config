use super::cases::{Edit::*, Line::*, review};

/// Does only the roughness lookup change channels?
#[tokio::test]
async fn surface_channels() {
    review(
        "glsl/surface_channels",
        &[
            Keep(7, 7),
            Change(8, 8, &[Strike(32, "b"), Highlight(32, "g")]),
        ],
    )
    .await;
}

/// Is only the discard boundary inclusive?
#[tokio::test]
async fn fade_guard() {
    review(
        "glsl/fade_guard",
        &[Change(5, 5, &[Highlight(16, "=")]), Keep(6, 6)],
    )
    .await;
}

/// Does the same power in the reflection helper survive?
#[tokio::test]
async fn rim_curve() {
    review(
        "glsl/rim_curve",
        &[
            Change(3, 3, &[Strike(34, "2.0"), Highlight(34, "4.0")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does the tone curve now run before the exposure adjustment?
#[tokio::test]
async fn color_pipeline() {
    review("glsl/color_pipeline", &[Keep(5, 4), Keep(4, 5), Keep(6, 6)]).await;
}

/// Does normalizing the tangent leave the bitangent computation unchanged?
#[tokio::test]
async fn normal_basis() {
    review(
        "glsl/normal_basis",
        &[
            Change(4, 4, &[Highlight(13, "normalize("), Highlight(30, ")")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does disabling diagnostics preserve the actual distance computation?
#[tokio::test]
async fn debug_path() {
    review(
        "glsl/debug_path",
        &[Delete(7), Delete(8), Delete(9), Delete(10), Keep(11, 7)],
    )
    .await;
}

/// Does the added positive offset leave the center and left taps alone?
#[tokio::test]
async fn border_samples() {
    review("glsl/border_samples", &[Keep(5, 5), Insert(6)]).await;
}

/// Does the renamed scalar leave the vector overload's parameter alone?
#[tokio::test]
async fn local_glow() {
    review(
        "glsl/local_glow",
        &[
            Change(2, 2, &[Strike(18, "value"), Highlight(18, "peak")]),
            Change(3, 3, &[Strike(15, "value"), Highlight(15, "peak")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does removing the opacity factor affect only the diffuse contribution?
#[tokio::test]
async fn diffuse_alpha() {
    review(
        "glsl/diffuse_alpha",
        &[Change(3, 3, &[Strike(28, "* opacity ")]), Keep(4, 4)],
    )
    .await;
}

/// Is only the normal interpolated without perspective correction?
#[tokio::test]
async fn varying_qualifier() {
    review(
        "glsl/varying_qualifier",
        &[
            Change(
                2,
                2,
                &[Strike(21, "smooth"), Highlight(21, "noperspective")],
            ),
            Keep(3, 3),
            Keep(7, 7),
        ],
    )
    .await;
}
