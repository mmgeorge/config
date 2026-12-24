mod activity;
mod cancellation;
mod command_result;
pub use forge_check_adapters as adapter;
pub(crate) use forge_check_adapters::LiveCheckOutput;
pub use forge_checks::explicit::{Builtin, Definition};
pub(crate) use forge_checks::CheckOverrides;
pub use forge_checks::{
    CheckCategory, CheckConfig, CheckDefinition, CheckInput, CheckInputMap,
    CheckInputSource, CheckInputType, CheckInputValues, CheckOperation, CheckPreview, CheckPurpose,
    CheckRunner, CheckScope, CheckSelection, CheckState, CheckTrigger,
    ConfigSnapshot, RunRequest, SelectedChecks,
};
use forge_checks::{config, invocation};
mod effective;
pub(crate) use effective::{in_memory, load_effective};
use forge_exchange::checks::model;
pub(crate) mod explicit;
mod output;
mod preview;
mod progress_publication;
mod reservation;
mod response;
mod review;
mod run_history;
mod serial_group;
mod supervisor;
#[cfg(all(test, unix))]
mod tests;
pub(crate) mod tool_runs;
pub(crate) mod tools;

pub use activity::{CheckActivity, CheckCommandActivity, CheckStatus};
pub(crate) use config::CHECK_CONFIG_PATH;
#[cfg(test)]
pub(crate) use effective::configure_fixture;
pub use explicit::execute::{CheckCommandExecutor, LocalCheckCommands};
pub(crate) use forge_checks::request::{ConfigureChecks, DetailRequest};
pub use model::{CheckEvent, CheckEventKind, CheckRun, CheckSetupState, CommandCheck};
pub(crate) use model::{LiveCheckRun, LiveCheckRuns};
pub use forge_exchange::checks::planned::PlannedTestExecution;
pub(crate) use preview::plan as preview_plan;
pub(crate) use reservation::CheckReservation;
pub(crate) use reservation::MutationReservation;
#[cfg(test)]
pub(crate) use supervisor::test_support::hold_tool_check;
pub use supervisor::{CheckSupervisor, CheckSupervisorContext};
pub(crate) use tools::CheckToolContext;
pub(crate) use tools::UserDefinitionChange;
pub(crate) use tools::{CheckToolLease, CheckToolScope};

/// Decode the saved preference for the retired automatic check schedule.
#[derive(Clone, Copy, Debug, Default, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CheckTiming {
    /// After all queued work.
    #[default]
    AfterQueue,
    /// Between queued work items.
    BetweenWork,
}
