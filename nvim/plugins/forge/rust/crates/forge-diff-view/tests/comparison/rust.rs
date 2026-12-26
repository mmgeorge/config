use super::cases::{Edit::*, Line::*, review};
use super::{PAIR, verify_case};
use forge_diff::test_support::renames;

/// The comment changes owners while both function bodies stay in place.
#[tokio::test]
async fn doc_only() {
    review("rust/doc_only", &[Keep(1, 5), Keep(2, 1), Keep(6, 6)]).await;
}

#[tokio::test]
async fn function_rename() {
    let diff = verify_case("function_rename").await;
    let source = diff.document(PAIR).unwrap().source();
    let before = source.old().text();
    let after = source.new_side().text();
    assert!(renames(&diff).iter().any(|link| {
        &before[link.from.bytes.clone()] == "foo"
            && &after[link.to.bytes.clone()] == "baz"
            && link.uses.len() == 1
            && before[link.uses[0].0.bytes.start..].starts_with("foo(count)")
            && after[link.uses[0].1.bytes.start..].starts_with("baz(count)")
    }));
}

/// Does the borrowed label keep its lifetime tied to the source?
#[tokio::test]
async fn borrowed_title() {
    review(
        "rust/borrowed_title",
        &[
            Change(7, 7, &[Strike(23, "String"), Highlight(23, "&str")]),
            Change(8, 8, &[Highlight(8, "&"), Strike(18, ".clone()")]),
            Keep(12, 12),
        ],
    )
    .await;
}

/// Does equality count without changing the high search?
#[tokio::test]
async fn range_endpoint() {
    review(
        "rust/range_endpoint",
        &[Change(3, 3, &[Highlight(35, "=")]), Keep(8, 8)],
    )
    .await;
}

/// Does the new guarded arm leave the unguarded fallback available?
#[tokio::test]
async fn match_priority() {
    review("rust/match_priority", &[Insert(9), Keep(9, 10)]).await;
}

/// Which stage decides how many records are returned?
#[tokio::test]
async fn collect_order() {
    review("rust/collect_order", &[Keep(5, 6), Keep(6, 5), Keep(7, 7)]).await;
}

/// Does removing the default preserve the distinct parse error?
#[tokio::test]
async fn optional_limit() {
    review(
        "rust/optional_limit",
        &[Delete(5), Delete(6), Delete(7), Keep(8, 5)],
    )
    .await;
}

/// Is the public field retained when its value gets a local alias?
#[tokio::test]
async fn shorthand_binding() {
    review(
        "rust/shorthand_binding",
        &[
            Change(7, 7, &[Strike(9, "code"), Highlight(9, "number")]),
            Change(9, 9, &[Highlight(12, ": number")]),
            Keep(10, 10),
        ],
    )
    .await;
}

/// Is the deleted padding byte interchangeable with its adjacent twin?
#[tokio::test]
async fn duplicate_padding() {
    review("rust/duplicate_padding", &[LoseDuplicate(4), Keep(6, 5)]).await;
}

/// Does the accent edit leave the formatting argument untouched?
#[tokio::test]
async fn message_locale() {
    review(
        "rust/message_locale",
        &[
            Keep(4, 4),
            Change(6, 6, &[Strike(20, "e"), Highlight(20, "é")]),
        ],
    )
    .await;
}

/// Is the key borrowed before the existing insertion consumes it?
#[tokio::test]
async fn roster_check() {
    review(
        "rust/roster_check",
        &[Insert(6), Keep(6, 7), Insert(8), Insert(9), Insert(10)],
    )
    .await;
}

/// Keep each conversion with its type and caller through a name exchange.
#[tokio::test]
async fn swapped_names() {
    review(
        "rust/swapped_names",
        &[
            Change(1, 1, &[Strike(3, "encode"), Highlight(3, "decode")]),
            Change(5, 5, &[Strike(3, "decode"), Highlight(3, "encode")]),
            Change(10, 10, &[Strike(17, "encode"), Highlight(17, "decode")]),
            Change(11, 11, &[Strike(4, "decode"), Highlight(4, "encode")]),
        ],
    )
    .await;
}

/// Preserve the original peak meter and add its minimum counterpart once.
#[tokio::test]
async fn copy_meter() {
    review(
        "rust/copy_meter",
        &[Insert(5), Insert(6), Insert(7), Insert(8)],
    )
    .await;
}

/// Preserve both children while replacing the module and two path qualifiers.
#[tokio::test]
async fn bus_rename() {
    review(
        "rust/bus_rename",
        &[
            Change(1, 1, &[Strike(4, "bus"), Highlight(4, "mixer")]),
            Change(
                12,
                12,
                &[
                    Strike(4, "bus"),
                    Highlight(4, "mixer"),
                    Strike(30, "bus"),
                    Highlight(30, "mixer"),
                ],
            ),
        ],
    )
    .await;
}

/// Preserve the compressor through the rotation and keep output last.
#[tokio::test]
async fn effect_rotation() {
    review(
        "rust/effect_rotation",
        &[Keep(3, 2), Keep(4, 3), Keep(2, 4), Keep(5, 5)],
    )
    .await;
}

/// Show interleaved channel setup without substituting the method names.
#[tokio::test]
async fn interleave_buses() {
    review(
        "rust/interleave_buses",
        &[
            Keep(2, 2),
            Keep(5, 3),
            Keep(3, 4),
            Keep(6, 5),
            Keep(4, 6),
            Keep(7, 7),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Keep the flush with its new position despite a replacement beside the original.
#[tokio::test]
async fn neighbor_replace() {
    review(
        "rust/neighbor_replace",
        &[
            Change(3, 2, &[Strike(10, "clear"), Highlight(10, "rewind")]),
            Keep(4, 3),
            Keep(5, 4),
            Keep(2, 5),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Keep the helper and its second caller when only the left channel inlines it.
#[tokio::test]
async fn inline_one_use() {
    review(
        "rust/inline_one_use",
        &[Change(
            6,
            6,
            &[
                Strike(4, "center"),
                Highlight(4, "i32::from"),
                Highlight(20, " - 32768"),
            ],
        )],
    )
    .await;
}

/// Highlight both channel and ceiling without striking the intervening closure.
#[tokio::test]
async fn nested_gate() {
    review(
        "rust/nested_gate",
        &[Change(
            3,
            3,
            &[
                Strike(17, "1"),
                Highlight(17, "2"),
                Strike(38, "1.0"),
                Highlight(38, "0.8"),
            ],
        )],
    )
    .await;
}

/// Preserve the original arguments when fields replace positional construction.
#[tokio::test]
async fn named_stereo() {
    review(
        "rust/named_stereo",
        &[Change(
            13,
            13,
            &[
                Strike(10, "::new("),
                Highlight(10, " { left: "),
                Highlight(24, "right: "),
                Strike(34, ")"),
                Highlight(34, " }"),
            ],
        )],
    )
    .await;
}

/// Preserve the extra column inside the stereo label.
#[tokio::test]
async fn fixed_spacing() {
    review("rust/fixed_spacing", &[Change(3, 3, &[Highlight(10, " ")])]).await;
}

/// Expose an extra space in a multiline raw preset without changing the neighboring channel.
#[tokio::test]
async fn raw_layout() {
    review("rust/raw_layout", &[Change(3, 3, &[Highlight(12, " ")])]).await;
}

/// Follow the lifetime through the borrowed result without renaming the adjacent lifetime or sibling.
#[tokio::test]
async fn lifetime_owner() {
    review(
        "rust/lifetime_owner",
        &[Change(
            1,
            1,
            &[
                Strike(11, "a"),
                Highlight(11, "clip"),
                Strike(32, "a"),
                Highlight(32, "clip"),
                Strike(69, "a"),
                Highlight(69, "clip"),
            ],
        )],
    )
    .await;
}

/// Rename the rendering associated type and retain the archive associated type.
#[tokio::test]
async fn sample_type() {
    review(
        "rust/sample_type",
        &[
            Change(2, 2, &[Strike(9, "Frame"), Highlight(9, "Sample")]),
            Change(3, 3, &[Strike(28, "Frame"), Highlight(28, "Sample")]),
            Change(10, 10, &[Strike(39, "Frame"), Highlight(39, "Sample")]),
        ],
    )
    .await;
}

/// Preserve the inherent method and direct call beside a renamed trait method.
#[tokio::test]
async fn trait_dispatch() {
    review(
        "rust/trait_dispatch",
        &[
            Change(4, 4, &[Strike(7, "level"), Highlight(7, "peak")]),
            Change(8, 8, &[Strike(7, "level"), Highlight(7, "peak")]),
            Change(16, 16, &[Strike(12, "level"), Highlight(12, "peak")]),
        ],
    )
    .await;
}

/// Follow the guarded arm binding without renaming the next arm or the outer fallback.
#[tokio::test]
async fn pattern_scope() {
    review(
        "rust/pattern_scope",
        &[Change(
            3,
            3,
            &[
                Strike(13, "gain"),
                Highlight(13, "level"),
                Strike(23, "gain"),
                Highlight(23, "level"),
                Strike(36, "gain"),
                Highlight(36, "level"),
            ],
        )],
    )
    .await;
}

/// Rename the input variant without consuming the adjacent output variant.
#[tokio::test]
async fn qualified_state() {
    review(
        "rust/qualified_state",
        &[
            Change(1, 1, &[Strike(13, "Ready"), Highlight(13, "Armed")]),
            Change(6, 6, &[Strike(16, "Ready"), Highlight(16, "Armed")]),
        ],
    )
    .await;
}
