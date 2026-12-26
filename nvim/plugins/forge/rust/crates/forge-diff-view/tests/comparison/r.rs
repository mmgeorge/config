use super::cases::{Edit::*, Line::*, review};

/// Does the missing-value option affect only the grouped median?
#[tokio::test]
async fn grouped_median() {
    review(
        "r/grouped_median",
        &[Keep(3, 3), Change(5, 5, &[Highlight(17, " na.rm = TRUE,")])],
    )
    .await;
}

/// Does single-column selection retain matrix dimensions while row names survive?
#[tokio::test]
async fn drop_dimension() {
    review(
        "r/drop_dimension",
        &[Keep(3, 3), Change(4, 4, &[Highlight(17, ", drop = FALSE")])],
    )
    .await;
}

/// Does renaming the scalar preserve the list key and the identically named column?
#[tokio::test]
async fn list_shadow() {
    review(
        "r/list_shadow",
        &[
            Change(1, 1, &[Strike(31, "fee"), Highlight(31, "surcharge")]),
            Keep(3, 3),
            Change(4, 4, &[Strike(38, "fee"), Highlight(38, "surcharge")]),
        ],
    )
    .await;
}

/// Which treatment becomes the first level without relabeling any treatment?
#[tokio::test]
async fn factor_baseline() {
    review("r/factor_baseline", &[Keep(3, 4), Keep(4, 3), Keep(5, 5)]).await;
}

/// Does only the simulation set a seed before resampling?
#[tokio::test]
async fn bootstrap_seed() {
    review("r/bootstrap_seed", &[Insert(2), Keep(3, 4)]).await;
}

/// Does the incoming date change format without rewriting the outgoing format?
#[tokio::test]
async fn date_columns() {
    review(
        "r/date_columns",
        &[
            Change(
                2,
                2,
                &[
                    Strike(55, "m"),
                    Highlight(55, "d"),
                    Strike(58, "d"),
                    Highlight(58, "m"),
                ],
            ),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Which prefilter disappears while the matching column check survives?
#[tokio::test]
async fn empty_groups() {
    review("r/empty_groups", &[Delete(3), Keep(4, 3)]).await;
}

/// Is the accent corrected only in the displayed northern series?
#[tokio::test]
async fn facet_titles() {
    review(
        "r/facet_titles",
        &[
            Change(2, 2, &[Strike(13, "e"), Highlight(13, "é")]),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Does the confidence interval gain an upper endpoint beside its lower endpoint?
#[tokio::test]
async fn confidence_band() {
    review("r/confidence_band", &[Keep(3, 3), Insert(4)]).await;
}

/// Does the row filter exclude missing flags while leaving the original logical column intact?
#[tokio::test]
async fn na_index() {
    review(
        "r/na_index",
        &[
            Keep(2, 2),
            Change(3, 3, &[Highlight(12, "which("), Highlight(22, ")")]),
        ],
    )
    .await;
}
