use super::verify_case;

#[tokio::test]
async fn literal_tables() {
    verify_case("literal_tables").await;
}
