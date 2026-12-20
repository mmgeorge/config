use serde::{Deserialize, Serialize};

/// Reject an absent command or target identity before admitting a request.
#[derive(Debug, thiserror::Error)]
#[error("command and target identities must be nonempty")]
pub struct EmptyIdentity;

macro_rules! identity {
    ($name:ident, $description:literal) => {
        #[doc = $description]
        #[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
        #[serde(try_from = "String", into = "String")]
        pub struct $name(String);

        impl $name {
            /// Create an identity after rejecting empty input at the boundary.
            pub fn new(value: impl Into<String>) -> Result<Self, EmptyIdentity> {
                let value = value.into();
                if value.trim().is_empty() {
                    return Err(EmptyIdentity);
                }
                Ok(Self(value))
            }

            /// Get the original opaque identity for transport or persistence.
            pub fn as_str(&self) -> &str {
                &self.0
            }
        }

        impl TryFrom<String> for $name {
            type Error = EmptyIdentity;
            /// Validate identifiers loaded from a journal or transport.
            fn try_from(value: String) -> Result<Self, Self::Error> {
                Self::new(value)
            }
        }

        impl From<$name> for String {
            /// Encode an already validated identity without changing its spelling.
            fn from(value: $name) -> Self {
                value.0
            }
        }
    };
}

identity!(
    CommandId,
    "Identify one immutable caller intent within a live session owner."
);
identity!(
    PlanId,
    "Identify one saved plan independently of task, session, or native provider identities."
);
identity!(
    InputId,
    "Identify one session input independently of its command or provider submission."
);
identity!(
    InputEditId,
    "Identify the edit reservation required to commit or abandon input changes."
);

identity!(
    ApprovalQuestionSetId,
    "Identify the exact committed approval question set independently of its plan source."
);

identity!(
    ContextCompactionId,
    "Identify a host compaction attempt independently of its native observations."
);

/// Select editor input intent without granting caller-controlled input purpose or delivery.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "owner", rename_all = "snake_case", deny_unknown_fields)]
pub enum InputSubmissionTarget {
    /// Ordinary conversation input; the owner selects its current delivery context.
    #[default]
    Conversation,
    /// Submit a Status diff request without granting authority to its captured context.
    StatusDiff {
        action: forge_provider_api::forge::StatusDiffAction,
        context: Box<forge_provider_api::forge::StatusDiffContext>,
    },
    /// Clarify one independent question at its observed content revision.
    Question {
        question_id: super::QuestionId,
        revision: std::num::NonZeroU64,
    },
    /// Clarify one exchange-owned legacy question set.
    Interaction {
        id: forge_provider_api::execution::ExchangeId,
        set_id: ApprovalQuestionSetId,
        revision: std::num::NonZeroU32,
        question_id: super::QuestionId,
    },
    /// Clarify one planning question without approving its plan.
    Plan {
        id: PlanId,
        set_id: ApprovalQuestionSetId,
        revision: std::num::NonZeroU32,
        question_id: super::QuestionId,
    },
    /// Clarify one review decision without implicitly executing its plan.
    #[serde(alias = "plan_acceptance")]
    PlanReview {
        id: PlanId,
        set_id: ApprovalQuestionSetId,
        revision: std::num::NonZeroU32,
        question_id: super::QuestionId,
    },
}
