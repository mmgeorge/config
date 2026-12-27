mod plan_flow_image;

use clap::Subcommand;
use forge_host::Result;
pub use forge_host::{HostError, WIRE_VERSION, WriteAction, WriteRequest, rpc};
pub use plan_flow_image::RenderPlanFlow;

#[derive(Subcommand)]
/// Selects the process-owned standard-input service.
pub enum Command {
    /// Serve an editor over standard input and output.
    #[command(alias = "nvim")]
    Editor,
    /// Read one Mermaid plan flow from stdin and write its PNG to stdout.
    #[command(hide = true)]
    RenderPlanFlow(RenderPlanFlow),
    /// Delete unlocked Harness state versions while retaining settings and reporting locked versions.
    HistoryClear {
        /// Harness data directory, separate from repository files and permissions.
        #[arg(long)]
        data_root: std::path::PathBuf,
    },
    /// Reclaim unreachable Harness history from the idle current state version.
    Prune {
        /// Harness data directory, separate from repository files and permissions.
        #[arg(long)]
        data_root: std::path::PathBuf,
    },
}

#[inline(never)]
/// Runs the selected service and shuts down its executor before returning.
///
/// The diagnostic flag skips repository line statistics in editor mode.
/// Returns service, initialization, or shutdown errors to the process entry point.
pub fn run(command: Command, diagnostic_skip_line_stats: bool) -> Result<()> {
    match command {
        Command::RenderPlanFlow(options) => plan_flow_image::render(options),
        Command::Editor => run_service(forge_host::serve(diagnostic_skip_line_stats)),
        Command::HistoryClear { data_root } => run_service(clear_history(data_root)),
        Command::Prune { data_root } => run_service(prune_history(data_root)),
    }
}

fn run_service(entry: impl Future<Output = Result<()>>) -> Result<()> {
    forge_trace::install()?;
    forge_host::run_executor(entry)
}

async fn clear_history(data_root: std::path::PathBuf) -> Result<()> {
    let report = forge_harness::history::state::clear(&data_root)?;
    println!("{}", serde_json::to_string(&report)?);
    if !report.retained.is_empty() {
        return Err(HostError::Rejected(
            "Some Forge state versions could not be cleared".into(),
        ));
    }
    Ok(())
}

async fn prune_history(data_root: std::path::PathBuf) -> Result<()> {
    let Some(removed) = forge_harness::history::prune_history(&data_root)? else {
        return Err(HostError::Rejected(
            "Forge state is in use. Close editors using Harness and run prune again."
                .into(),
        ));
    };
    println!("{}", serde_json::json!({ "removed_objects": removed }));
    Ok(())
}
