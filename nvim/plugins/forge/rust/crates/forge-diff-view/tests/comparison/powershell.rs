use super::cases::{Edit::*, Line::*, review};

/// Does the optional registry query preserve the required version lookup?
#[tokio::test]
async fn registry_property() {
    review(
        "powershell/registry_property",
        &[
            Keep(3, 3),
            Change(4, 4, &[Highlight(60, " -ErrorAction SilentlyContinue")]),
        ],
    )
    .await;
}

/// Does the watchdog now distinguish letter case for the display name only?
#[tokio::test]
async fn exact_service() {
    review(
        "powershell/exact_service",
        &[
            Change(4, 4, &[Strike(24, "eq"), Highlight(24, "ceq")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Is the input parameter renamed without changing the public output key?
#[tokio::test]
async fn hash_alias() {
    review(
        "powershell/hash_alias",
        &[
            Change(2, 2, &[Strike(19, "Drive"), Highlight(19, "Letter")]),
            Change(4, 4, &[Strike(17, "Drive"), Highlight(17, "Letter")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does the operational log join the table without displacing the system log?
#[tokio::test]
async fn event_channels() {
    review("powershell/event_channels", &[Keep(3, 3), Insert(4)]).await;
}

/// Does the template gain literal delimiters without changing its text?
#[tokio::test]
async fn literal_template() {
    review(
        "powershell/literal_template",
        &[
            Change(3, 3, &[Strike(5, "\""), Highlight(5, "'")]),
            Keep(5, 5),
            Change(6, 6, &[Strike(0, "\""), Highlight(0, "'")]),
        ],
    )
    .await;
}

/// Does sorting precede limiting while the file filter stays in place?
#[tokio::test]
async fn file_precedence() {
    review(
        "powershell/file_precedence",
        &[Keep(4, 5), Keep(5, 4), Keep(6, 6)],
    )
    .await;
}

/// Can either identical access entry explain the deletion?
#[tokio::test]
async fn duplicate_acl() {
    review("powershell/duplicate_acl", &[LoseDuplicate(4), Keep(6, 5)]).await;
}

/// Does only the background probe use the longer timeout?
#[tokio::test]
async fn nested_timeout() {
    review(
        "powershell/nested_timeout",
        &[
            Keep(3, 3),
            Change(7, 7, &[Strike(21, "5"), Highlight(21, "20")]),
        ],
    )
    .await;
}

/// Which join retains backslashes while the file extension is removed?
#[tokio::test]
async fn unc_path() {
    review(
        "powershell/unc_path",
        &[
            Keep(3, 3),
            Change(4, 4, &[Strike(45, "Name"), Highlight(45, "BaseName")]),
        ],
    )
    .await;
}

/// Does the nested pipeline use the outer group for the heading and its own item for the file?
#[tokio::test]
async fn pipeline_scope() {
    review(
        "powershell/pipeline_scope",
        &[
            Change(6, 6, &[Strike(26, "_"), Highlight(26, "group")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Does the counter survive the function call while the local retry count stays local?
#[tokio::test]
async fn script_counter() {
    review(
        "powershell/script_counter",
        &[Change(5, 5, &[Highlight(5, "script:")]), Keep(6, 6)],
    )
    .await;
}

/// Does the parameter alias preserve the old argument name at the call site?
#[tokio::test]
async fn parameter_alias() {
    review(
        "powershell/parameter_alias",
        &[
            Insert(3),
            Change(3, 4, &[Strike(14, "Width"), Highlight(14, "Columns")]),
            Change(6, 7, &[Strike(32, "Width"), Highlight(32, "Columns")]),
            Keep(9, 10),
        ],
    )
    .await;
}

/// Does only the continuation become indented inside the literal help text?
#[tokio::test]
async fn indented_help() {
    review(
        "powershell/indented_help",
        &[Change(4, 4, &[Highlight(0, "    ")]), Keep(5, 5)],
    )
    .await;
}
