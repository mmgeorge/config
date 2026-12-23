mod plan_flow_image;

use clap::Subcommand;
use forge_host::Result;
pub use forge_host::{HostError, WIRE_VERSION, WriteAction, WriteRequest, WriteResponse, rpc};
use std::num::NonZeroU32;

#[derive(Subcommand)]
/// Selects the process-owned standard-input service.
pub enum Command {
    /// Serve an editor over standard input and output.
    #[command(alias = "nvim")]
    Editor,
    /// Run the plan and goal control-tool MCP server.
    Mcp,
    /// Read one Mermaid plan flow from stdin and write its PNG to stdout.
    #[command(hide = true)]
    RenderPlanFlow {
        /// Terminal cell width in pixels for an inline render.
        #[arg(long, requires_all = ["cell_height", "max_columns"])]
        cell_width: Option<NonZeroU32>,
        /// Terminal cell height in pixels for an inline render.
        #[arg(long, requires = "cell_width")]
        cell_height: Option<NonZeroU32>,
        /// Available text columns for an inline render.
        #[arg(long, requires = "cell_width")]
        max_columns: Option<NonZeroU32>,
    },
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
    if let Command::RenderPlanFlow {
        cell_width,
        cell_height,
        max_columns,
    } = command
    {
        let grid = match (cell_width, cell_height, max_columns) {
            (Some(width), Some(height), Some(columns)) => {
                Some(plan_flow_image::InlineGrid::new(width, height, columns)?)
            }
            (None, None, None) => None,
            _ => {
                return Err(HostError::Rejected(
                    "An inline diagram requires cell width, cell height, and columns".into(),
                ));
            }
        };
        return plan_flow_image::write(std::io::stdin().lock(), std::io::stdout().lock(), grid);
    }
    forge_trace::install()?;
    forge_host::run_executor(async {
        match command {
            Command::RenderPlanFlow { .. } => unreachable!("rendering does not start a Forge host"),
            Command::HistoryClear { data_root } => {
                let report = forge_harness::history::state::clear(&data_root)?;
                println!("{}", serde_json::to_string(&report)?);
                if !report.retained.is_empty() {
                    return Err(HostError::Rejected(
                        "Some Forge state versions could not be cleared".into(),
                    ));
                }
                Ok(())
            }
            Command::Prune { data_root } => {
                let Some(removed) = forge_harness::history::prune_history(&data_root)? else {
                    return Err(HostError::Rejected(
                        "Forge state is in use. Close editors using Harness and run prune again."
                            .into(),
                    ));
                };
                println!("{}", serde_json::json!({ "removed_objects": removed }));
                Ok(())
            }
            Command::Mcp => Ok(forge_harness::session::tools::run_stdio().await?),
            Command::Editor => forge_host::serve(diagnostic_skip_line_stats).await,
        }
    })
}
