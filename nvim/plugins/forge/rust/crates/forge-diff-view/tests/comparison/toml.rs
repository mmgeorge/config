use super::cases::{Edit::*, Line::*, review};

/// Which release receives the new mirror URL?
#[tokio::test]
async fn release_channel() {
    review(
        "toml/release_channel",
        &[
            Keep(3, 3),
            Change(7, 7, &[Strike(18, "files"), Highlight(18, "edge")]),
        ],
    )
    .await;
}

/// Does the quoted dotted target stay separate from nested settings?
#[tokio::test]
async fn nested_table() {
    review(
        "toml/nested_table",
        &[
            Change(2, 2, &[Strike(9, "matte"), Highlight(9, "satin")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Does the project directory now precede the system directory?
#[tokio::test]
async fn import_search() {
    review("toml/import_search", &[Keep(5, 4), Keep(4, 5), Keep(6, 6)]).await;
}

/// Does the literal update preserve the escape syntax in the basic string?
#[tokio::test]
async fn literal_windows_path() {
    review(
        "toml/literal_windows_path",
        &[
            Change(3, 3, &[Strike(21, "outbox"), Highlight(21, "exports")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Is the changed line literal template content inside the multiline string?
#[tokio::test]
async fn report_header() {
    review(
        "toml/report_header",
        &[
            Change(4, 4, &[Strike(9, "scheduled"), Highlight(9, "confirmed")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does the end time change while the offset and opening time stay fixed?
#[tokio::test]
async fn maintenance_window() {
    review(
        "toml/maintenance_window",
        &[
            Keep(3, 3),
            Change(4, 4, &[Strike(17, "22"), Highlight(17, "23")]),
        ],
    )
    .await;
}

/// Does removing the workspace override keep the global preference?
#[tokio::test]
async fn override_drop() {
    review("toml/override_drop", &[Keep(3, 3), Delete(7)]).await;
}

/// Is the intermediate stop inserted without changing the red endpoint?
#[tokio::test]
async fn color_stop() {
    review("toml/color_stop", &[Insert(4), Keep(4, 5)]).await;
}

/// Can either of the duplicate tags be the survivor?
#[tokio::test]
async fn deduplicate_tag() {
    review("toml/deduplicate_tag", &[LoseDuplicate(5), Keep(7, 6)]).await;
}

/// Is only the secondary route now a literal name containing a dot?
#[tokio::test]
async fn dotted_label() {
    review(
        "toml/dotted_label",
        &[
            Keep(2, 2),
            Change(3, 3, &[Highlight(0, "\""), Highlight(14, "\"")]),
            Keep(6, 6),
        ],
    )
    .await;
}
