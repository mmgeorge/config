use super::Agent;
use std::collections::HashMap;

/// Read-only index of saved runs by Harness identity for one session.
#[derive(Clone, Debug, Default)]
pub struct AgentRegistry {
    run_by_id: HashMap<String, Agent>,
}

impl AgentRegistry {
    /// Build the registry from durable runs.
    pub fn from_run_list(run_list: Vec<Agent>) -> Self {
        Self {
            run_by_id: run_list
                .into_iter()
                .map(|run| (run.id.clone(), run))
                .collect(),
        }
    }

    /// Resolve a run by its Harness identifier.
    pub fn get(&self, run_id: &str) -> Option<&Agent> {
        self.run_by_id.get(run_id)
    }

    /// Return runs in stable creation order for snapshot presentation.
    pub fn list(&self) -> Vec<Agent> {
        let mut run_list = self
            .run_by_id
            .values()
            .filter(|agent| !agent.is_primary())
            .cloned()
            .collect::<Vec<_>>();
        run_list.sort_by_key(|run| (run.created_at_ms, run.id.clone()));
        run_list
    }
}
