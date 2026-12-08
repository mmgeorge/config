# Preserve the Thought heading at exchange settlement

**Status:** Diagnosed. Implementation pending.

## Problem

The live `Thinking` heading shows elapsed time, tool counts and duration, token usage, throughput, and a fold chevron when available. When the exchange finishes, [`adopt_indexed_exchange`](../nvim/rust/forge/crates/forge-harness/src/buffer/session.rs#L536) replaces the live entry with its indexed summary in the same open transcript. This reproduces on the first exchange after `/new` as well as in reopened sessions.

[`ExchangeSummary`](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/projection/summary.rs#L30) retains elapsed time, tool counts, and activity boundaries. It does not retain the tool duration, input and cached-input counts, output count, or model response duration and timing coverage needed for throughput. [`retained_exchange_heading`](../nvim/rust/forge/crates/forge-harness/src/buffer/projection.rs#L5676) therefore renders a shorter heading even when **Token usage** is enabled.

The missing chevron is a separate rendering defect. The summary already identifies the foldable body, and [`retained_fold`](../nvim/rust/forge/crates/forge-harness/src/buffer/projection.rs#L518) constructs the fold. The retained heading keeps `●` because that path does not assign the fold marker.

## Proposed fix

Share one heading renderer across live activity, settlement, reopened history, and the session preview. Live activity supplies its current measurements. Settled views supply the final measurements from `exchange_summary`. Preview uses the same formatter, fold rules, and effective **Token usage** setting as the transcript. It must not hardcode tokens on or off. Toggling the setting re-renders settled headings rather than reusing their old text.

Record the final, width-independent heading facts when the exchange settles. Preserve missing measurements as unknown. Use the same output and timing scope as the live renderer for throughput. Late usage observations update the new measurements on the affected exchange's own summary.

Render older summaries directly from their saved fields. Older exchanges stay visible with their elapsed time, tool counts, and foldable details. Their headings omit tool duration, tokens, and throughput. Keep the current state version and preserve this behavior when an older summary is refreshed.

Apply the shared fold-marker logic when the retained renderer attaches a fold: `▸` when closed, `▾` when open, and `●` when there is no fold. No new persisted marker field is needed. The summary should render the complete settled heading without hydrating the full exchange. Expanding the fold still loads the addressed detail records on demand.

## Regression coverage

Drive a fresh session with `MockProvider`. Supply tool timing and token measurements, then verify that the live `Thinking` heading becomes `Thought` in the same window without losing those metrics. Verify the chevron in both fold states, then compare the heading after reopening and in the session preview. With **Token usage** disabled, those same surfaces should hide tokens and throughput while preserving elapsed time, tool metrics, and folding. Verify that an older summary still displays its exchange and fold while omitting the newly added measurements, even when its accounting and timing records are present. Verify that a late usage report updates a heading settled with the new measurements.
