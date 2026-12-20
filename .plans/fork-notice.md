# Fork notice in the Forge timeline

Show one standalone diamond notice in the child session where inherited history ends and the child's own work begins. Show it immediately after `/fork`, even before the first prompt, and in saved history and previews. Leave the source timeline unchanged.

```text
You
  Can we simplify the retry logic?

Codex
  We can move the retry policy into the transport layer.

◇ Forked from Refactor API client · 1 minute ago

You
  What if we removed retries entirely?

Codex
  Transient failures would reach the caller immediately.
```

Use the existing diamond styling and relative time formatter. Measure elapsed time from the child's creation, even when the user forks from an older turn. Enter anywhere on the line opens the immediate source session by ID through the existing session navigation action. Show the source's current name when loading the timeline. If the source is unavailable, report the navigation failure and keep the child open.

## Storage and load cost

Render the notice from the existing fork relationship. A stored notice would duplicate the fork timestamp and require a new persisted notice kind that older readers cannot decode. Deriving the row also covers existing forks without a backfill. Keep it independent of any exchange or turn.

Preserve the existing SQL statement count and transaction boundaries.

- **Saved resume and preview.** When loading a timeline page, `collapsed_document_window_with_lineage` resolves inherited history inside `read_snapshot`. The existing `fork_lineage::direct_parent` SELECT already joins the parent session and reads the child type, parent ID, source turn and creation time. Select `parent.name` from that join and retain the immediate fork's display fields during the same traversal. Avoid another lookup or a second walk through ancestors.
- **Existing notices.** In that same read transaction, `current_timeline_window` selects bounded standalone notices and notices for visible exchanges. The unpaged path uses `current_for_timeline`. Leave both queries unchanged. The snapshot reuses an enclosing transaction when present.
- **Warm fork.** Use the source ID and name and the child's creation time already available during fork preparation. Pass them alongside the captured history or provisional lineage. Keep the existing fork commit transaction unchanged. Publish the marker with the child timeline and preserve the in-memory path's zero history reads.
- **Enter.** Resolve and open the target only on activation. Avoid checking target availability during page load. Relative time updates require no database access.

## Placement and navigation

Use one row builder for the in-memory and saved paths. Give the row a stable identity based on the child session ID and bind the whole line to the parent ID. Keep the name and relative time out of the action identity.

Place the row at the inherited/local boundary before slicing the merged page. Count it in pagination and include it exactly once when the boundary falls between pages. Keep the existing page size and avoid fetching older exchanges just to locate the marker. Use the fork boundary for placement even when timestamps tie. With no inherited exchanges, place it first.

For a fork of a fork, show only the immediate source marker. Limit this change to conversation forks. Keep aside and inline discussion behavior unchanged.

## Verification

Compare the same fixture before and after the change using Forge's history read instrumentation.

- Assert identical SQL statement counts for saved resume and preview, no writes on either path, and zero history reads for a reusable warm fork. Compare first-frame timings on long forked and ordinary sessions. Report measured differences separately from query counts.
- Verify immediate display, first prompt, reopen, an older selected turn, a nested fork and a page break on either side of the marker. Check that ordinary sessions have no marker.
- Verify relative time with a controlled clock. Rename the source and reopen the child. Check that Enter on the diamond, name and time opens the same source ID, including when another session shares its name.
- Update the Forge architecture and user documentation with the display rule and Enter behavior.
