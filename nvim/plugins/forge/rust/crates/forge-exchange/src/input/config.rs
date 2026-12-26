//! Preserve absent and cleared prompt settings until command admission.

use forge_provider_api::ServiceTier;
use serde::{Deserialize, Serialize};

/// Distinguish a missing prompt field from an explicit null or selected value.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(untagged)]
pub enum InputChoice<T> {
    /// Keep the current setting when no choice was sent.
    #[default]
    #[serde(skip)]
    Omitted,
    /// Apply the supplied choice.
    Set(T),
    /// Preserve an explicit null, which resets the context window.
    Clear,
}

impl<T> InputChoice<T> {
    /// Check whether the sender left this field out of the request.
    pub(crate) fn is_omitted(&self) -> bool {
        matches!(self, Self::Omitted)
    }

    /// Read a selected value for settings where null also means no change.
    pub fn into_selection(self) -> Option<T> {
        match self {
            Self::Omitted | Self::Clear => None,
            Self::Set(value) => Some(value),
        }
    }
}

impl<T> From<Option<T>> for InputChoice<T> {
    /// Omit settings that the normalized command leaves unchanged.
    fn from(value: Option<T>) -> Self {
        match value {
            Some(value) => Self::Set(value),
            None => Self::Omitted,
        }
    }
}

/// Carry model settings on an editor request or a retained queue message.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct InputConfig {
    /// Select a provider model.
    #[serde(default, skip_serializing_if = "InputChoice::is_omitted")]
    pub model: InputChoice<String>,
    /// Select a reasoning effort offered by the model.
    #[serde(default, skip_serializing_if = "InputChoice::is_omitted")]
    pub effort: InputChoice<String>,
    /// Select the request service tier.
    #[serde(default, skip_serializing_if = "InputChoice::is_omitted")]
    pub service_tier: InputChoice<ServiceTier>,
    /// Keep, replace or explicitly reset the context window.
    #[serde(default, skip_serializing_if = "InputChoice::is_omitted")]
    pub context_window: InputChoice<String>,
}
