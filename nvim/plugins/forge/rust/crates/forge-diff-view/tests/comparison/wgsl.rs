use super::cases::{Edit::*, Line::*, review};

/// Does the new branch avoid reading the cell before the first sample?
#[tokio::test]
async fn stencil_extent() {
    review("wgsl/stencil_extent", &[Keep(6, 6), Insert(7)]).await;
}

/// Does the sampler remain shared when only one texture changes groups?
#[tokio::test]
async fn chroma_plane() {
    review(
        "wgsl/chroma_plane",
        &[
            Change(2, 2, &[Strike(7, "0"), Highlight(7, "1")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Do both references change while the field name survives?
#[tokio::test]
async fn local_label() {
    review(
        "wgsl/local_label",
        &[
            Change(6, 6, &[Strike(8, "width"), Highlight(8, "radius")]),
            Change(7, 7, &[Strike(15, "width"), Highlight(15, "radius")]),
            Change(8, 8, &[Strike(28, "width"), Highlight(28, "radius")]),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Does removing the cutoff retain the final opacity?
#[tokio::test]
async fn discard_fragment() {
    review(
        "wgsl/discard_fragment",
        &[Delete(3), Delete(4), Delete(5), Keep(6, 3)],
    )
    .await;
}

/// Is only the final result clamped after mixing?
#[tokio::test]
async fn saturate_channel() {
    review(
        "wgsl/saturate_channel",
        &[
            Keep(2, 2),
            Change(4, 4, &[Highlight(11, "saturate("), Highlight(26, ")")]),
        ],
    )
    .await;
}

/// Does the extra enum branch avoid taking ownership of the default?
#[tokio::test]
async fn switch_fallback() {
    review("wgsl/switch_fallback", &[Insert(3), Insert(8), Keep(7, 9)]).await;
}

/// Is only one member's alignment raised?
#[tokio::test]
async fn vector_alignment() {
    review(
        "wgsl/vector_alignment",
        &[Change(4, 4, &[Highlight(4, "@align(16) ")]), Keep(8, 8)],
    )
    .await;
}

/// Does the height term now use a distinct override?
#[tokio::test]
async fn tile_stride() {
    review(
        "wgsl/tile_stride",
        &[
            Insert(2),
            Change(
                3,
                4,
                &[Strike(27, "tileWidth"), Highlight(27, "tileHeight")],
            ),
            Keep(4, 5),
        ],
    )
    .await;
}

/// Does masking apply to the shift distance rather than the result?
#[tokio::test]
async fn safe_shift() {
    review(
        "wgsl/safe_shift",
        &[
            Change(3, 3, &[Highlight(24, "("), Highlight(30, " & 31u)")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Does the output change to the next bin without changing the read address?
#[tokio::test]
async fn dynamic_index() {
    review(
        "wgsl/dynamic_index",
        &[Keep(7, 7), Change(8, 8, &[Highlight(16, " + 1u")])],
    )
    .await;
}

/// Which varying should use the fragment centroid on partially covered pixels?
#[tokio::test]
async fn sample_location() {
    review(
        "wgsl/sample_location",
        &[
            Change(2, 2, &[Strike(43, "center"), Highlight(43, "centroid")]),
            Keep(3, 3),
            Keep(7, 7),
        ],
    )
    .await;
}
