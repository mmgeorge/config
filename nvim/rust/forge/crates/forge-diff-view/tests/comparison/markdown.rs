use super::cases::{Edit::*, Line::*, review};
use super::verify_case;

#[tokio::test]
async fn literal_tables() {
    verify_case("literal_tables").await;
}

/// Does the reference definition change without editing either label?
#[tokio::test]
async fn link_target() {
    review("markdown/link_target", &[
        Keep(3, 3),
        Change(6, 6, &[Strike(22, "spring"), Highlight(22, "summer")]),
    ]).await;
}

/// Is only the loading dock inspection complete?
#[tokio::test]
async fn checklist_state() {
    review("markdown/checklist_state", &[
        Keep(3, 3),
        Change(4, 4, &[Strike(3, " "), Highlight(3, "x")]),
        Keep(5, 5),
    ]).await;
}

/// Is the repeated sentence removed from prose or the quotation?
#[tokio::test]
async fn exact_quote() {
    review("markdown/exact_quote", &[Keep(4, 4), Delete(6)]).await;
}

/// Does preheating move before pouring while still following mixing?
#[tokio::test]
async fn ingredient_order() {
    review("markdown/ingredient_order", &[Keep(5, 4), Keep(4, 5), Keep(6, 6)]).await;
}

/// Which spelling changes after the flag?
#[tokio::test]
async fn locale_caption() {
    review("markdown/locale_caption", &[Change(5, 5, &[Strike(13, "o"), Highlight(13, "ó")]), Keep(6, 6)]).await;
}

/// Which checkpoint becomes a child of the inspection task?
#[tokio::test]
async fn nested_list() {
    review("markdown/nested_list", &[
        Keep(3, 3),
        Keep(4, 4),
        Change(5, 5, &[Highlight(0, "  ")]),
        Keep(6, 6),
    ]).await;
}

/// Can either identical contiguous warning be dropped?
#[tokio::test]
async fn duplicate_notice() {
    review("markdown/duplicate_notice", &[LoseDuplicate(4), Keep(6, 5)]).await;
}

/// Which transport gains a later final service?
#[tokio::test]
async fn table_column() {
    review("markdown/table_column", &[Keep(5, 5), Change(6, 6, &[Strike(16, "21"), Highlight(16, "22")])]).await;
}

/// Is the sample output distinct from the added example command?
#[tokio::test]
async fn code_sample() {
    review("markdown/code_sample", &[Keep(6, 6), Insert(7)]).await;
}
