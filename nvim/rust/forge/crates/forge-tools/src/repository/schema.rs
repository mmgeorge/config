use crate::schema::Schema;
use crate::schema::{choices, integer, pattern, strict_object_input_schema};

/// Build shared repository pagination and diff selection inputs.
pub(super) fn input_schema(diff: bool, file: bool) -> Schema {
    let mut properties = vec![("offset", integer(Some(0), None, None))];
    if diff {
        properties.push(("side", choices(&["staged", "unstaged"], None)));
    }
    if file {
        properties.push(("path_hex", pattern("^([0-9a-fA-F]{2})+$")));
    }
    strict_object_input_schema(properties, if file { &["path_hex"] } else { &[] })
}
