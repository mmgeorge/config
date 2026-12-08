# Forge `/usage`: billing and date ranges

**Status:** Current-session breakdowns are implemented. Date ranges and finer billing attribution are parked.

## What ships today

`/usage` covers the active Forge session and its managed subagents. **Overview** keeps live account limits below the session totals. **By model**, **By profile**, and **By token type** load on first visit. The profile view combines children by their saved spawn-time profile and keeps the root session separate as `main`.

The picker stays at 30% of the host height. Token counts display in thousands without a suffix. The token-type tab starts with the cache-hit bar and a blank line before the table. The picker hides `(partial)` labels and empty or zero-display **Unattributed** rows. Missing measurements still affect coverage internally and are not treated as zero. Credits and approximate dollar equivalents display to two decimal places, and credit shares display to one.

## Where the numbers come from

Forge reads token counts from its [SQLite usage ledger](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/usage.rs). It reconciles reports before aggregating and attributes work to the session that executed it, not a fork that inherited its history. The cache-hit rate divides cache reads by input tokens on calls that reported both.

Copilot credits come from the [provider adapter](../nvim/rust/forge/crates/forge-providers/src/copilot/usage.rs). `session.usage.getMetrics` takes a native session ID and returns lifetime totals and per-model subtotals, not a date-filtered aggregate. Forge-managed children have separate native sessions, so the parent response does not cover them. Forge uses its own session records to identify children and their profiles.

**By token type** reads itemized Copilot billing events separately from the lifetime total. Forge uses category charges only when they reconcile to the reported receipts and fit within the reported total. The current split folds recognized cache charges into **Input** and reasoning charges into **Output**. It does not show separate cache-read or cache-write credits. A live Copilot Enterprise session showed a credit total and cache hit rate but no category split. The UI did not distinguish a failed event read, missing itemization, or failed reconciliation. Token counts alone cannot identify how credits were charged.

## Parked: time filters

The proposed header places **This session · Today · Last 7 days · Last 30 days · All time** inline with **Usage**, right-aligned. **This session** remains the default. **Today** starts at local midnight. The 7- and 30-day choices are rolling windows. The wider choices cover retained Forge history, including managed subagents, not all activity on the provider account. Live account limits do not change with the selected range.

For tokens, query the retained ledger across eligible sessions and aggregate usage observations in the selected interval. Prefer model-call observation timestamps over turn start times because one turn can span several calls or cross a date boundary. Deduplicate reports and resolve cumulative counter increments before applying the time filter so the first observation in the window does not charge earlier usage again. Keep the existing model, profile, and token-type groupings.

For credits, do not prorate lifetime totals by token volume or elapsed time. A dated credit rollup needs timestamped Copilot billing events or billing observations retained by Forge. Before adding credit totals to date-filtered views, verify whether the pinned Copilot runtime exposes enough historical billing events for active and closed sessions, including managed children. Where coverage is insufficient, leave dated credits unavailable and keep token results visible. Separate cache-read and cache-write credits would also require retaining those categories and showing them only when itemized charges support them.
