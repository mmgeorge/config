---
name: refactoring
description: >-
  Review architecture, plan or implement behavior-preserving refactors, and
  simplify existing code. Use for ownership, naming, module boundaries, tangled
  control flow, redundant state, duplication, and dependency cycles. Also use
  when a fix or feature requires substantial restructuring. Skip for routine
  local fixes, purely additive changes, and disposable prototypes.
---

# Refactoring

Choose a design that lets a reader find a rule, understand it locally, and change it once. Start with what the software must do. Treat the current architecture as one possible solution.

For a small change, apply the relevant reasoning locally. For a substantial change, work through the design, investigation, and verification below. Respect the requested scope. Reviews and plans are read-only. For a fix or feature, separate the intended behavior change from the behavior the refactor must preserve.

## Start with the simplest design that could work

Describe one real operation without using the project's internal type names. Name the caller, the result, what must happen in order, and what the caller sees if the operation fails. Pick one realistic future change to use as a test of the design.

Sketch the direct implementation before drawing the existing module tree. A few lines of pseudocode are enough. Then trace the real path through callers, storage, background work, and tests. For each extra step, ask what would break if it disappeared. Look for evidence in contracts, consumers, and reachable failure paths.

For example, a build waits for all required reviews. Optional reviews can arrive later. An operator can cancel the build.

```text
Existing   BuildManager → ReviewCoordinator → ReadinessState → ResumeAction
Direct     build.can_start() → executor.start(build)
```

```rust
impl Build {
    fn can_start(&self) -> bool {
        !self.cancelled && self.reviews.iter().all(|r| !r.required || r.approved)
    }
}
```

A new review rule now has one home. Remove a separate `waiting_for_reviews` flag if it repeats the same decision. Keep cancellation because approval records cannot tell you whether someone cancelled. If two workers can claim a build, the check and claim must still be atomic. A readable predicate alone does not protect that race.

Use this comparison throughout the review. **Which objects would you never have created if you were implementing this behavior today?** Which ones would a real failure force you to add back?

## Find the owner by following the data

For each important fact, find who creates it, who can change it, who reads it, and when it becomes invalid. Follow one successful operation and the failure, cancellation, retry, or replacement path most likely to expose the wrong owner.

### Read the call site before the implementation

```text
Before
  workspace.collect_download_events(transfer)
  workspace.record_download_failure(transfer, error)
  workspace.release_download_socket(transfer)

After
  attempt.drain_events()
  download.fail(error)
  attempt.close()
```

Inspect the bodies. If a method never reads its receiver, or reaches through another object to change that object's private fields, move it to the data it uses. Use a private function for a calculation with no natural receiver. Leave orchestration at the smallest scope that already knows both participants.

In this example a retry replaces the connection while preserving the download's destination and verified byte ranges. Put the socket and cancellation handle on the attempt. Keep verified progress on the download. A late failure from the old attempt must never close the new socket. Keep an attempt ID if delayed messages can cross that boundary.

Repeatedly passing the same arguments can reveal a missing owner. Group them when they describe one thing with a clear lifetime. If a helper needs only the destination, pass the destination. Giving it a workspace context would make unrelated services available and hide its dependency.

### Remove parallel representations

Trace one value from its origin to its last consumer. Mark where its meaning changes.

```text
Before   Request → ImportCommand → ImportAction → JSON → Request → ImportJob
After    Request → validated Import → importer.run(import)
```

Delete internal encode/decode round trips and copies that carry the same fields. Keep decoding at the external boundary. If a job must survive a process restart, serialize once at the durable queue and load the same validated representation when work resumes. Keep retry identity and compatibility with existing records.

Check duplicate state by imagining a missed update. If a count can disagree with its list, derive it from the list. If recomputing is expensive, measure the hot path, keep the cache beside the data, and make the mutation that invalidates it explicit. A snapshot deliberately frozen for review is an independent historical fact.

### Make invalid combinations hard to express

If every caller checks `connected`, `connecting`, and `socket`, try `Disconnected`, `Connecting(attempt)`, and `Connected(socket)`. First check whether the old socket can serve traffic while its replacement connects. If so, model those two lifetimes separately.

Use a state-specific type when the caller knows the state and the available operations differ. For state selected by incoming events or a saved record, a private enum and methods on the owner often keep transitions easier to follow. Avoid copying the same lifecycle into a second enum for the UI.

## Make the normal path visible

Write the sequence as direct calls. Add indirection only where the real execution path branches, waits, crosses a boundary, or must outlive its caller.

```text
Before   Save → SaveJob → SavedEvent → RefreshAction → RefreshJob → Toolbar
After    apply_preferences
           ├── saved = store.save(changes)?
           └── toolbar.refresh(saved)
```

The store has no dependency on the toolbar. A failed save cannot refresh it. If the save is asynchronous, awaiting it can preserve that order in the same function. If several independently opened windows need changes, a subscription may be the smallest solution. Let each window own its subscription and release it on close.

### Challenge queues, events, and retries

Trace the producer, consumer, capacity, and acknowledgement point. Does success mean queued, written, received, or applied? Check who owns a pending item after failure and whether an existing writer already provides ordering and backpressure.

Consider a text editor that receives document revisions and permission prompts.

- The editor can fetch all edits since its current revision. Several pending redraw requests can collapse into the newest revision. Keep the incremental read so a keystroke never reloads the entire document.
- Each permission prompt needs a distinct answer. Keep its identity until the answer arrives. Replacing two pending prompts with the latest one would strand a caller.
- If a writer accepts a batch for retry, the producer must release its retry copy. If the writer rejects it before accepting ownership, the producer still owns it. A timeout after a possible write needs evidence of receipt or an idempotent operation before resending.

For a proposed queue deletion, trace a slow consumer, a disconnect during a write, and shutdown where those cases are supported. Keep the smallest mechanism that protects the proven guarantee. Do not hold a shared lock across a wait that prevents cancellation or progress.

## Choose module boundaries by what changes together

Try the future change you chose at the start. Which files need edits? Which other modules must the reader open to predict the result?

- **Merge** when two modules routinely inspect each other's internals, repeat a decision, or must change together for the same reason. A file split that adds imports without hiding a decision makes navigation harder.
- **Split** when a caller can rely on a small contract while ignoring a substantial implementation. Keep the entry point above its private helpers in call order. Give a helper its own module when it can change independently.
- **Isolate variation** at the first place it matters. If three file formats use different timestamp units, each reader should produce the same timestamp type. Downstream code should never switch on the format again. Keep distinct meanings such as a missing field that clears a value versus one that leaves it unchanged.

### Break cycles by moving the decision

```text
Before   Request → LiveSession → InputQueue → Request
After    LiveSession → InputQueue → Request
         LiveSession → Request
```

Suppose `StopRequest.matches(session)` reads the current job ID and checks whether the session is idle. Now a request definition imports the live session, including everything it needs to execute work. Move the comparison to `session.matches_stop(request)`. Keep the request as data and run the check where the job selection is still protected against replacement.

Look beyond direct calls. A shared error enum importing every adapter, a field holding a high-level service, or a callback signature naming a concrete screen can close a cycle. Trace the shortest path back. Move a misplaced rule, narrow a parameter, or translate a local error at the boundary that understands it. Preserve typed causes and caller-visible error distinctions. A generic interface that leaves the same two-way reasoning in place achieves little.

## Treat a vague name as a design question

Ask what the thing does in one sentence using domain terms. Try deleting it, moving its work, or separating its jobs before choosing a new name. Read the directory tree and a representative call site again. Can a reader predict where the behavior lives and what the call changes?

| Clue | Investigate | Possible outcome |
|---|---|---|
| `ReportManager` → `ReportService` | Does it do anything beyond building and saving? | Let `export_report` call the renderer and store directly. |
| `OrderContext`, `OrderRuntime` | Which fields always travel with the order? Which expire sooner? | Put order rules on `Order` and retries on the payment attempt. |
| `ActiveUpload`, `UploadOwner` | Can the containing object refer to any other upload? | Use `session.upload` for its only upload. Keep `active` when distinguishing it from queued uploads. |
| `Continuation`, `Effect`, `Disposition` | Is this data needed later or an instruction immediately decoded by the caller? | Recheck outstanding work before finishing. Keep a pending request if it carries unsent input. |
| `Observer`, `Publication`, `Delivery` | Who subscribes? What crosses a boundary? What must be acknowledged? | Return a value directly, send a specific event, or retain a real subscription. |
| `Transaction`, `Receipt`, `Journal` | What must commit atomically, survive a crash, or prevent duplicate work? | Keep the database transaction. Call an ordinary pending write `pending_write`. |
| `Generation`, `Revision` | Which stale result does the identifier reject? | Keep `document_revision` if an old render can arrive after a new edit. |

Sometimes the design is sound and only the name needs to change. A module that orders writes per session is easier to find at `connection/session_queue.rs` than `host/preparation.rs`. Within `SessionQueue`, a position can simply be a `Ticket`. A file handling rollback belongs under `rollback`, and code that loads another page belongs under `paging`.

These words are clues, never a blacklist. Use established terms when a reader can infer the contract from them.

## Investigate substantial changes across boundaries

Map the area yourself before delegating. Identify entry points, real callers, data owners, background work, external contracts, and relevant tests. Record a baseline before editing, including existing working-tree changes and any performance-sensitive path.

For broad architecture reviews and substantial refactors, use the `multi-agent` skill and parallel read-only `research` agents where available. Divide the investigation by decision. Give each researcher one primary area and the adjacent producers and consumers they must trace. Assign each cross-module interaction once. Keep small changes local.

A useful brief includes verified paths and symbols, the operation, constraints, exclusions, and the decision at stake. For example:

> Trace export cancellation from the toolbar through the worker to temporary-file cleanup. Include a retry while the first worker is exiting. Which objects would you omit if writing this today? Show the calls and state that could disappear, the resulting owner, one case that would invalidate your design, and the test that would catch it. Leave output encoding to the format researcher. Stay read-only.

Have researchers finish their assigned paths and report justified boundaries as well as removals. Distinguish reviewed areas from gaps. Verify consequential claims yourself. Trace the combined proposal to catch two components both claiming the same retry or each expecting the other to clean up. Follow up on gaps that could change the design. Work through the same questions locally if delegation is unavailable.

## Deliver and verify

For a **review**, rank concrete findings by impact. Show the current path, the proposed owner, what disappears, and what could break. For a **plan**, resolve design choices and specify migration order, preserved contracts, and acceptance tests. Keep both read-only.

For **implementation**:

1. Protect behavior at the smallest observable boundary. Cover relevant ordering, failure, cancellation, resource lifetime, and compatibility guarantees. Use outcome tests that survive the proposed deletion.
2. Migrate complete operations. Establish shared contracts before dividing edits. Update callers, field names, tests, registrations, documentation, and exports. Delete superseded code and dependencies unless an existing compatibility requirement needs them.
3. Run focused checks and trace the original operation again. Repeat the maintenance exercise. Look for one more decision or dependency that can disappear. Stop when further removal would obscure a rule or sacrifice a required guarantee.
4. For substantial changes, compare the same logical area before and after, including new and moved files. Separate production lines from tests, distinct directed module dependencies from call sites, and cycles from edge counts. Report the size and reach of the largest cycle. Prefer resolved references and label text-based estimates. Distinguish simulated cuts from measured results.
5. Explain what changed for the next reader. Report material costs, checks and remaining uncertainty. If a hot path changed, measure it under comparable conditions. Neither fewer lines nor a smaller dependency graph proves it became faster.
