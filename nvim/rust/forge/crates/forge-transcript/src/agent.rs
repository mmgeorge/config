//! Labels shared by live and saved child rows.
use forge_exchange::{ExchangeState, agent::AgentSelection};
use forge_provider_api::ServiceTier;

use crate::heading::{HeadingDisplay, HeadingFiles, HeadingMeasurements, compose_heading};

pub fn observed_heading_text(
    description: &forge_provider_api::agent::AgentDescription,
    state: &str,
) -> String {
    let label = [&description.nickname, &description.definition]
        .into_iter()
        .filter_map(|label| label.as_deref())
        .find(|label| !label.trim().is_empty())
        .unwrap_or("child");
    format!("Native agent {label} · {state}")
}

/// Format a child's resolved model and speed as `model +`.
pub fn agent_model_label(selection: &AgentSelection) -> String {
    let speed = match selection.service_tier {
        ServiceTier::Standard => "",
        ServiceTier::Fast => " +",
        ServiceTier::Ultrafast => " ++",
    };
    format!("{}{speed}", selection.model)
}

/// Include the resolved provider and model once the child has a selection.
pub fn spawned_label(name: &str, selection: Option<&AgentSelection>) -> String {
    let mut label = format!("◇ Spawned {name}");
    if let Some(selection) = selection {
        label.push_str(&format!(
            " · {} · {}",
            selection.provider.as_str(),
            agent_model_label(selection)
        ));
    }
    label
}

pub enum AgentModel<'a> {
    Live(&'a AgentSelection),
    Saved { model: &'a str, tier: ServiceTier },
}

/// Facts recorded for a child result, independent of the parent's display preferences.
pub struct AgentResult<'a> {
    pub state: ExchangeState,
    pub name: &'a str,
    pub model: Option<AgentModel<'a>>,
    pub changed_files: Option<u64>,
    pub error: Option<&'a str>,
}

impl AgentResult<'_> {
    pub fn label(self, measurements: &HeadingMeasurements, display: HeadingDisplay) -> String {
        let mut prefix = agent_result_prefix(self.state, measurements.elapsed_ms);
        prefix.push_str(&format!(" · {}", self.name));
        match self.model {
            Some(AgentModel::Live(selection)) => {
                prefix.push_str(&format!(" · {}", agent_model_label(selection)))
            }
            Some(AgentModel::Saved { model, tier }) => {
                prefix.push_str(&format!(" · {model}"));
                match tier {
                    ServiceTier::Standard => {}
                    ServiceTier::Fast => prefix.push_str(" · Fast"),
                    ServiceTier::Ultrafast => prefix.push_str(" · Ultrafast"),
                }
            }
            None => {}
        }
        let files = self
            .changed_files
            .map_or(HeadingFiles::None, |changed| HeadingFiles::Agent {
                changed,
            });
        compose_heading(prefix, measurements, files, display, self.error).text
    }
}

/// Format the outcome and optional duration shared by live and saved child results.
fn agent_result_prefix(state: ExchangeState, elapsed_ms: Option<u64>) -> String {
    let (marker, outcome) = agent_result_marker(state);
    let mut heading = format!("{marker} {outcome}");
    if let Some(elapsed) = elapsed_ms {
        heading.push_str(&format!(" {}s", elapsed / 1000));
    }
    heading
}

fn agent_result_marker(state: ExchangeState) -> (&'static str, &'static str) {
    match state {
        ExchangeState::Queued => ("◇", "Queued"),
        ExchangeState::Running | ExchangeState::Finalizing => ("◇", "Running"),
        ExchangeState::Complete => ("✓", "Ran"),
        ExchangeState::Cancelled => ("✗", "Cancelled"),
        ExchangeState::Interrupted => ("✗", "Interrupted"),
        ExchangeState::Failed => ("✗", "Failed"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn saved_result_preserves_speed_and_file_labels_after_the_child_clock() {
        let measurements = HeadingMeasurements {
            elapsed_ms: Some(2_999),
            tools: Default::default(),
            tool_duration_ms: None,
            usage: Default::default(),
            output_tokens: None,
            estimated_model_active_ms: 0,
            context_before: None,
            context_after: None,
        };
        let child = AgentResult {
            state: ExchangeState::Complete,
            name: "explorer",
            model: Some(AgentModel::Saved {
                model: "model",
                tier: ServiceTier::Ultrafast,
            }),
            changed_files: Some(1),
            error: None,
        };
        assert_eq!(
            child.label(
                &measurements,
                HeadingDisplay::from_settings(Some(false), None)
            ),
            "✓ Ran 2s · explorer · model · Ultrafast │ 1 file changed"
        );
    }
}
