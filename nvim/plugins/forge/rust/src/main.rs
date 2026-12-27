#![recursion_limit = "256"]

use forge_host::{Context, Server};

fn main() -> forge_host::Result<()> {
  forge_trace::install()?;
  // Turn cleanup polls large provider futures.
  // The Windows default stack can overflow.
  let executor = tokio::runtime::Builder::new_multi_thread()
    .thread_stack_size(8 * 1024 * 1024)
    .enable_all()
    .build()
    .context("create Forge executor")?;

  let result = executor.block_on(Server::serve());
  executor.shutdown_timeout(forge_host::SHUTDOWN_DEADLINE);
  result
}
