use serde::{Deserialize, Serialize};

/// Carry the editor's open review through command normalization until the service
/// captures its immutable plan selection and saves any draft annotations.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ReviewMetadata {
    #[serde(
        default,
        deserialize_with = "specified",
        skip_serializing_if = "Option::is_none"
    )]
    review: Option<Box<forge_buffer::input::DocumentInput>>,
    #[serde(
        default,
        deserialize_with = "specified",
        skip_serializing_if = "Option::is_none"
    )]
    draft_annotation: Option<Vec<forge_plan_review::review_annotation::ReviewAnnotation>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    draft_source_digest: Option<String>,
}

/// Identify the reviewed plan and execution choices captured for acceptance.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ExecuteSelection {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub plan_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub digest: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub saved_source_digest: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub approval_mode: Option<forge_provider_api::approval::ApprovalMode>,
    #[serde(default, alias = "executor", skip_serializing_if = "Option::is_none")]
    pub plan_executor: Option<crate::session_info::PlanExecutor>,
    /// The retired plan-entry setting retained for historical receipt identity.
    #[doc(hidden)]
    #[serde(default, alias = "compact", skip_serializing_if = "Option::is_none")]
    pub plan_compact: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub comment: Option<String>,
    /// Ordered source selections for the overall decision comment.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<crate::attachment::AttachmentSelection>,
    /// Retain inline review feedback for revision before execution admission.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<forge_plan::PlanAnnotationInput>,
    /// Capture the editor selection before the command owner validates execution.
    #[serde(flatten)]
    pub metadata: ReviewMetadata,
}

/// Reject explicit null so only omission selects the default.
pub(crate) fn specified<'de, T: Deserialize<'de>, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}
