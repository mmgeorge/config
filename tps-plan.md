# Estimate model-active time for TPS

Forge currently displays TPS using output tokens and provider timing from the exchange usage ledger. The proposed denominator estimates the elapsed time a user spends waiting for the model, including silent reasoning, with estimated tool waits removed. Measure it per turn and derive the live and saved exchange figures from the same measurement. [Current TPS calculation](nvim/rust/forge/crates/forge-harness/src/buffer/projection.rs#L5908)

## Measure each turn in memory

A turn owns its estimate. Use monotonic timestamps from turn start through turn end. Time before the first model output and gaps between output deltas count toward the estimate unless a tool wait covers them.

1. When an unclassified tool begins executing, open a guessed wait keyed by its tool call ID. A tool already identified as background skips this step.
2. When a tool with an open guess finishes, retain the interval from execution start to completion as an inferred wait.
3. When the same turn emits a model-output delta, such as reasoning, commentary, answer text, or streamed tool arguments, discard the entire guess for each tool still running. Earlier time covered only by those guesses counts again. Discard an open guess when an adapter identifies its tool as background, too. A later completion from either case leaves the estimate unchanged. Tool logs and output from child turns leave the parent turn's guesses alone.
4. Where an adapter can observe both boundaries of an actual wait, use that interval. For example, a later blocking read of a background command can supply its own wait. Keep confirmed intervals when discarding guessed ones.
5. At turn end, drop unresolved guesses, merge overlapping retained waits, and subtract their combined duration from the elapsed turn time. Each overlapping millisecond counts once. With no retained waits, the estimate is the elapsed turn time.

The live estimate can provisionally subtract open guesses through the current time. It can jump up when a model delta invalidates those guesses. Forge's shared tool events describe execution and background status. Provider-specific wait evidence can improve the estimate where available. A tool that finishes before the next model delta may have overlapped silent thinking, so its inferred wait remains approximate. [Shared tool events](nvim/rust/forge/crates/forge-provider-api/src/tool.rs#L155)

### Example with four concurrent tools

All four tools start at `5s`. A and B finish before the turn emits reasoning at `8s`. C and D are still running at that point, so their guessed waits are discarded.

```text
Time           0s  5s  6s  7s  8s  10s 12s 14s
               |   |   |   |   |   |   |   |
Turn           [===========================]
Tool A             [===]
Tool B             [=======]
Tool C             [===============]
Tool D             [===================]
Reasoning                      ^
Model time     [===]       [===============]
```

A and B contribute `[5s, 6s)` and `[5s, 7s)`. Their union is `[5s, 7s)`, so the 14-second turn has **12 seconds of estimated model-active time**. Tool execution time is **7 seconds** because at least one tool ran from `5s` to `12s`.

## Reuse interval accounting

Extract `ClockIntervals` from the tool-duration module as `IntervalCoverage` so tool execution and TPS share the same overlap calculation. `ToolDurationIndex` owns tool lifecycle and clock selection. The turn owns tool-wait inference. Tool execution supplies actual run intervals. The turn merges its retained waits and takes the gaps within its elapsed span as model-active intervals. The exchange merges those active intervals across its own turns. A turn waiting on a tool can overlap another turn's model-active interval, so subtract waits at the turn boundary before merging at the exchange boundary. [Existing interval index](nvim/rust/forge/crates/forge-harness/src/exchange/tool_duration.rs)

## Publish the exchange estimate and render TPS

Each `exchange_summary` row covers the turns belonging to one exchange in its owning session. For TPS, the active exchange aggregates model-active intervals and output tokens from those turns in memory. Each child exchange computes its own TPS. Count time when at least one of the exchange's turns is model-active, merging overlaps before computing the duration. Keep each turn's contribution addressable so a correction can replace it. Tool execution time is a separate measurement. [Existing tool duration calculation](nvim/rust/forge/crates/forge-harness/src/exchange/tool_duration.rs)

Live and saved exchange views compute `TPS = output_tokens × 1,000 / estimated_model_active_ms` using the in-memory aggregate or the saved exchange summary, respectively. Use the output tokens from the same turns covered by the duration. Include provider-reported reasoning tokens once when the provider accounts for them. A live duration can update before a matching token count arrives. Show TPS only when both operands are available and the duration is positive. A `NULL` estimate omits the TPS label in either view. Remove the provider-timing calculation from the TPS display path.

## Show median turn TPS in /health

Add a TPS row to each provider, model, reasoning effort, and service tier group in the Health picker. Extend `session.performance.get` to compute a TPS sample from each eligible completed turn's saved token count and positive `estimated_model_active_ms`. Take the median of those rates independently for Session, Day, Wk, and Month. Month covers the last 30 days. Exclude turns with missing inputs and use the picker's empty cell marker when a period has no samples. Format the rate in Lua after the host computes the median.

Use the Health picker's existing comparison scopes. Its Session column includes the selected session and its descendant subagent sessions. The health query groups each child turn by its recorded model configuration. The exchange heading uses its own exchange aggregate, and the picker reads per-turn measurements directly. [Health query](nvim/rust/forge/crates/forge-harness/src/storage/event_store/performance.rs) · [Health picker](nvim/lua/forge/views/harness/health_picker.lua)

## Remove the parent summary's child rollup

Remove the parent exchange summary's aggregation of settled direct child exchanges. Child exchanges retain their own summaries and remain visible under Agents. Remove the combined counts, timing, tool, and token figures from the Agents heading. Delete the rollup population and refresh paths and the corresponding summary reads. [Child rollup query](nvim/rust/forge/crates/forge-harness/src/storage/event_store/exchange_summary.rs#L397) · [Saved Agents heading](nvim/rust/forge/crates/forge-harness/src/storage/event_store/projection/display.rs#L1512)

## Proposed schema

The event-store database has **28 application tables today** and would still have **28** after the change. The proposal changes `turn` and `exchange_summary`. [Event-store schema](nvim/rust/forge/crates/forge-harness/src/storage/event_store/schema_v111.sql)

- Add nullable `turn.estimated_model_active_ms` to store the settled per-turn estimate.
- Add nullable `exchange_summary.estimated_model_active_ms` to store the exchange's in-memory aggregate so saved history can render TPS directly.
- Remove the ten child rollup columns from `exchange_summary`: `agent_count`, `agent_completed_count`, `agent_elapsed_ms`, `agent_tool_count`, `agent_tool_success_count`, `agent_tool_denial_count`, `agent_tool_duration_ms`, `agent_token_input_count`, `agent_token_cached_input_count`, and `agent_token_output_count`.

Existing records have a `NULL` estimate. Removing the rollup discards its derived parent totals. Each exchange retains its own timing and token data. A schema change requires approval. Before implementation, settle how recovery handles an unfinished exchange whose in-memory intervals were lost. Per-turn duration totals alone cannot reconstruct overlaps.
