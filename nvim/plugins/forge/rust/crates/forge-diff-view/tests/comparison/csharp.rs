use super::cases::{Edit::*, Line::*, review};

/// Is the fallback restricted to the missing caption?
#[tokio::test]
async fn nullable_caption() {
    review(
        "csharp/nullable_caption",
        &[
            Keep(5, 5),
            Change(
                6,
                6,
                &[Highlight(31, "("), Highlight(39, " ?? \"Untitled\")")],
            ),
        ],
    )
    .await;
}

/// Does the serializer keep its wire name when the property changes?
#[tokio::test]
async fn alias_property() {
    review(
        "csharp/alias_property",
        &[
            Keep(5, 5),
            Change(6, 6, &[Strike(27, "Zone"), Highlight(27, "Region")]),
            Change(9, 9, &[Strike(29, "Zone"), Highlight(29, "Region")]),
        ],
    )
    .await;
}

/// Does the order change keep each explicit code attached?
#[tokio::test]
async fn enum_positions() {
    review(
        "csharp/enum_positions",
        &[Keep(3, 3), Keep(4, 5), Keep(5, 4)],
    )
    .await;
}

/// Is cancellation forwarded to the read without altering the append?
#[tokio::test]
async fn cancellation_token() {
    review(
        "csharp/cancellation_token",
        &[Change(9, 9, &[Highlight(51, ", token")]), Keep(10, 10)],
    )
    .await;
}

/// Is only the dictionary key constrained?
#[tokio::test]
async fn generic_constraint() {
    review("csharp/generic_constraint", &[Insert(4), Keep(5, 6)]).await;
}

/// Can either identical handler subscription survive the cleanup?
#[tokio::test]
async fn duplicate_subscriber() {
    review(
        "csharp/duplicate_subscriber",
        &[LoseDuplicate(9), Keep(10, 9)],
    )
    .await;
}

/// Does the millimetre display change precision independently of inches?
#[tokio::test]
async fn precision_format() {
    review(
        "csharp/precision_format",
        &[
            Change(5, 5, &[Strike(37, "F1"), Highlight(37, "F2")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Does removing the lower bound retain the descending sort?
#[tokio::test]
async fn stale_filter() {
    review("csharp/stale_filter", &[Delete(9), Keep(10, 9)]).await;
}

/// Is the new unavailable state kept distinct from sold out?
#[tokio::test]
async fn pattern_arm() {
    review("csharp/pattern_arm", &[Insert(5), Keep(5, 6)]).await;
}

/// Does the string arm keep its own binding despite the same name in the numeric arm?
#[tokio::test]
async fn pattern_binding() {
    review(
        "csharp/pattern_binding",
        &[
            Change(
                5,
                5,
                &[
                    Strike(15, "value"),
                    Highlight(15, "title"),
                    Strike(26, "value"),
                    Highlight(26, "title"),
                    Strike(46, "value"),
                    Highlight(46, "title"),
                ],
            ),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Does the extension change on the nullable receiver without changing the non-null overload?
#[tokio::test]
async fn extension_receiver() {
    review(
        "csharp/extension_receiver",
        &[
            Change(4, 4, &[Strike(25, "Short"), Highlight(25, "Optional")]),
            Keep(5, 5),
            Change(7, 7, &[Strike(61, "Short"), Highlight(61, "Optional")]),
        ],
    )
    .await;
}

/// Does the renamed property stay distinct from the local Count argument?
#[tokio::test]
async fn record_property() {
    review(
        "csharp/record_property",
        &[
            Change(1, 1, &[Strike(39, "Count"), Highlight(39, "Seats")]),
            Keep(3, 3),
            Change(
                5,
                5,
                &[
                    Strike(27, "Count"),
                    Highlight(27, "Seats"),
                    Strike(40, "Count"),
                    Highlight(40, "Seats"),
                ],
            ),
        ],
    )
    .await;
}
