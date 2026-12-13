/// Declaration selection, independent of body presentation.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffVisibility {
    #[default]
    All,
    Public,
}
