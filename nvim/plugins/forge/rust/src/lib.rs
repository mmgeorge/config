// Match Harness's trait recursion budget when proving its session futures are Send.
#![recursion_limit = "256"]

mod error;
pub use error::HostError;
mod host;
mod plan_flow_image;
mod protocol_version;
mod router;
pub mod rpc;
pub use runtime::repository_write::{WriteAction, WriteRequest, WriteResponse};
mod runtime;
mod shutdown;

pub use protocol_version::WIRE_VERSION;

use crate::error::Result;
use clap::Subcommand;
use std::num::NonZeroU32;
use std::sync::Arc;

#[derive(Subcommand)]
/// Selects the process-owned standard-input service.
pub enum Command {
    /// Run the Neovim host over standard input and output.
    Nvim,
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
/// The diagnostic flag skips repository line statistics in Neovim mode.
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
            _ => crate::error::bail!(
                "An inline diagram requires cell width, cell height, and columns"
            ),
        };
        return plan_flow_image::write(std::io::stdin().lock(), std::io::stdout().lock(), grid);
    }
    forge_trace::install()?;
    shutdown::run(async {
        match command {
            Command::RenderPlanFlow { .. } => unreachable!("rendering does not start a Forge host"),
            Command::HistoryClear { data_root } => {
                let report = forge_harness::storage::state::clear(&data_root)?;
                println!("{}", serde_json::to_string(&report)?);
                if !report.retained.is_empty() {
                    crate::error::bail!("Some Forge state versions could not be cleared");
                }
                Ok(())
            }
            Command::Prune { data_root } => {
                let Some(removed) = forge_harness::storage::prune_history(&data_root)? else {
                    crate::error::bail!(
                        "Forge state is in use. Close editors using Harness and run prune again."
                    );
                };
                println!("{}", serde_json::json!({ "removed_objects": removed }));
                Ok(())
            }
            Command::Mcp => Ok(forge_harness::tools::run_stdio().await?),
            Command::Nvim => {
                let host = Arc::new(runtime::ForgeRuntime::new()?);
                host.repositories.diagnostic_skip_line_stats.store(
                    diagnostic_skip_line_stats,
                    std::sync::atomic::Ordering::Relaxed,
                );
                let outcome = host::run_nvim(Arc::clone(&host)).await;
                let result = outcome.result;
                let shutdown = if outcome.shutdown_owned {
                    Ok(())
                } else {
                    tokio::time::timeout(runtime::SHUTDOWN_DEADLINE, host.shutdown())
                        .await
                        .map_err(|error| {
                            crate::HostError::from(error)
                                .context("Forge runtime shutdown deadline expired")
                        })
                        .and_then(|result| result)
                };
                match (result, shutdown) {
                    (Err(error), Err(shutdown)) => Err(crate::HostError::combine(error, shutdown)),
                    (Err(error), _) | (_, Err(error)) => Err(error),
                    _ => Ok(()),
                }
            }
        }
    })
}
