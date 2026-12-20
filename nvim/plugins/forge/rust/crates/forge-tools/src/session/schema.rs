use crate::schema::Schema;
use crate::schema::string_schema;
pub(super) fn session() -> (&'static str, Schema) {
    ("session_id", string_schema())
}
pub(super) fn cursor() -> (&'static str, Schema) {
    ("cursor", string_schema())
}
pub(super) fn filters() -> Vec<(&'static str, Schema)> {
    vec![
        ("repository_id", string_schema()),
        ("workspace", string_schema()),
    ]
}
