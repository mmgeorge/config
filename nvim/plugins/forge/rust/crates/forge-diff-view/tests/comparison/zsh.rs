use super::cases::{Edit::*, Line::*, review};

/// Does the recursive search include hidden paths while retaining the null glob flag?
#[tokio::test]
async fn hidden_matches() {
    review(
        "zsh/hidden_matches",
        &[
            Change(4, 4, &[Strike(23, "N"), Highlight(23, "ND")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does only the displayed title lose its extension?
#[tokio::test]
async fn path_tail() {
    review(
        "zsh/path_tail",
        &[Change(5, 5, &[Highlight(26, ":r")]), Keep(6, 6)],
    )
    .await;
}

/// Does the input delimiter change while the human-readable separator stays fixed?
#[tokio::test]
async fn split_separator() {
    review(
        "zsh/split_separator",
        &[
            Change(4, 4, &[Strike(15, ","), Highlight(15, "|")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Does the new option avoid adjacent repeats without suppressing all history?
#[tokio::test]
async fn history_options() {
    review("zsh/history_options", &[Keep(4, 4), Insert(5)]).await;
}

/// Which local tool directory now takes priority over the system tools?
#[tokio::test]
async fn search_path() {
    review("zsh/search_path", &[Keep(3, 4), Keep(4, 3), Keep(5, 5)]).await;
}

/// Does the local prompt label change independently of the global backup label?
#[tokio::test]
async fn shared_prompt() {
    review(
        "zsh/shared_prompt",
        &[
            Change(4, 4, &[Strike(8, "label"), Highlight(8, "caption")]),
            Change(5, 5, &[Strike(25, "label"), Highlight(25, "caption")]),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Does the noninteractive preview drop coloring but keep its line numbers?
#[tokio::test]
async fn force_color() {
    review(
        "zsh/force_color",
        &[Keep(4, 4), Change(6, 6, &[Strike(17, "--color=always ")])],
    )
    .await;
}

/// Which obsolete key binding disappears while the matching widget stays reachable?
#[tokio::test]
async fn stale_binding() {
    review("zsh/stale_binding", &[Delete(3), Keep(4, 3)]).await;
}

/// Does the region description change independently of the accented directory name?
#[tokio::test]
async fn region_alias() {
    review(
        "zsh/region_alias",
        &[
            Change(2, 2, &[Strike(10, "o"), Highlight(10, "ô")]),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Does the archive glob now expand inside the selected directory alongside live logs?
#[tokio::test]
async fn archive_glob() {
    review(
        "zsh/archive_glob",
        &[Keep(4, 4), Change(5, 5, &[Strike(28, " ")])],
    )
    .await;
}
