#[derive(serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Manifest<'a> {
    service_id: u32,
    #[serde(borrow, rename = "to", alias = "terminus")]
    destination: &'a str,
}
