use super::cases::{Edit::*, Line::*, review};

/// Is the parameter rename local to one implementation?
#[tokio::test]
async fn density_model() {
    review(
        "slang/density_model",
        &[
            Change(
                7,
                7,
                &[Strike(24, "depth"), Highlight(24, "distanceAlongRay")],
            ),
            Change(
                8,
                8,
                &[Strike(24, "depth"), Highlight(24, "distanceAlongRay")],
            ),
            Keep(13, 13),
        ],
    )
    .await;
}

/// Does the wider accumulator preserve packed storage?
#[tokio::test]
async fn sample_precision() {
    review(
        "slang/sample_precision",
        &[
            Change(7, 7, &[Strike(4, "half"), Highlight(4, "float")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Is the extra conformance distinct from the original interface?
#[tokio::test]
async fn blend_contract() {
    review(
        "slang/blend_contract",
        &[
            Insert(4),
            Insert(5),
            Insert(6),
            Change(5, 8, &[Highlight(23, ", ICoverage")]),
            Keep(7, 10),
            Insert(11),
        ],
    )
    .await;
}

/// Is the new debug attribute separate from the existing interpolant?
#[tokio::test]
async fn debug_vertex() {
    review("slang/debug_vertex", &[Insert(4), Keep(4, 5)]).await;
}

/// Is only the fallback layer selected at a different index?
#[tokio::test]
async fn cascade_choice() {
    review(
        "slang/cascade_choice",
        &[
            Keep(5, 5),
            Change(6, 6, &[Strike(15, "2"), Highlight(15, "3")]),
        ],
    )
    .await;
}

/// Does the guard run before dividing while the success path remains intact?
#[tokio::test]
async fn invalid_normal() {
    review(
        "slang/invalid_normal",
        &[Insert(3), Insert(4), Insert(5), Keep(3, 6)],
    )
    .await;
}

/// Does the shift now precede scaling without changing the input?
#[tokio::test]
async fn transform_order() {
    review(
        "slang/transform_order",
        &[Keep(6, 5), Keep(5, 6), Keep(7, 7)],
    )
    .await;
}

/// Does only the constructor that lacks an explicit gloss change?
#[tokio::test]
async fn material_default() {
    review(
        "slang/material_default",
        &[
            Change(5, 5, &[Strike(16, "0.25"), Highlight(16, "0.75")]),
            Keep(9, 9),
        ],
    )
    .await;
}

/// Does the output parameter now receive the caller's previous total?
#[tokio::test]
async fn reference_mode() {
    review(
        "slang/reference_mode",
        &[
            Change(6, 6, &[Strike(16, "out"), Highlight(16, "inout")]),
            Delete(7),
            Delete(8),
            Keep(9, 7),
        ],
    )
    .await;
}

/// Does the gradient stop at exposure while the signal stays differentiable?
#[tokio::test]
async fn gradient_flow() {
    review(
        "slang/gradient_flow",
        &[
            Change(2, 2, &[Highlight(31, "no_diff ")]),
            Keep(4, 4),
            Keep(8, 8),
        ],
    )
    .await;
}
