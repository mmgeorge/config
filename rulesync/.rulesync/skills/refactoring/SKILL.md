---
name: refactoring
description: >-
  Plan, review, and carry out behavior-preserving refactors. Use when asked to
  simplify existing code, review architecture, reorganize modules, reduce
  coupling, or consolidate duplicated logic across implementations. Also use
  when a fix or feature requires substantial restructuring. Routine local fixes,
  additive features, and disposable experiments alone do not require this skill.
---

# Refactoring

Make the next change easier to understand, implement, and verify. A useful result lets a reader find the owner of a decision, follow the operation, and change one part without learning the whole system.

## Establish scope first

Identify what the user wants examined, what can change, and what must stay stable. For reviews and plans, leave the implementation unchanged. A request to implement a refactor authorizes changes within the agreed scope.

- **Whole codebase.** Map the major subsystems, shared contracts, entry points, and dependencies between them. Cover less visible paths such as background work, alternate implementations, and cleanup. A heavily used subsystem or a large recent diff can draw attention away from the rest of the request.
- **One subsystem or operation.** Start at the named boundary. Follow callers and dependencies far enough to understand the contracts. A request to simplify search ranking can require reading the index and the results view without redesigning either.
- **Part of a fix or feature.** Identify the structural problem that prevents a complete, straightforward change. Consolidate a duplicated rule or isolate a real variation. Keep the intended behavior change explicit and leave unrelated cleanup out.

Use the request and repository structure to resolve scope. If two plausible interpretations would authorize materially different work, ask a focused question. When an issue crosses an explicit boundary, explain the dependency and ask before expanding the work.

## Investigate before delegating

The main agent does the initial research. Establish enough of the architecture to give researchers distinct questions and concrete starting points. Leave the detailed investigation of each area to its assigned researcher.

1. **Map the code.** Read the relevant directory tree, entry points, public interfaces, and representative tests. Identify the actual owners of state, policy, side effects, and cleanup. Check callers outside the immediate directory.
2. **Trace a real operation.** Follow the call path from input to observable result. Include queues, callbacks, subscriptions, and background tasks. Follow a failure or cancellation path when it affects ordering, resource ownership, or recovery.
3. **Establish a baseline.** Record behavior that must survive and a representative change that is difficult today. Before a substantial refactor, record code size, distinct module dependencies, and cycles. Use the same module boundaries and counting method for comparison where possible. Account for existing working-tree changes.
4. **Divide the investigation.** List the areas to cover, the shared boundaries between them, and the questions that remain. Give each area and each important cross-module interaction an owner.

For a small, self-contained refactor, use this map to work locally. A single subsystem can still warrant several researchers when it spans independent implementations, state lifecycles, or complex caller relationships.

## Use research agents extensively for broad work

After the initial investigation, use the `multi-agent` skill and launch parallel, read-only `research` agents for the independent parts of a codebase-wide or substantial refactor. Size the assignments to the depth of investigation required. Use additional waves when coverage exceeds the available slots or new findings expose unexplored areas.

Split by the decisions researchers need to investigate. A directory split works when the boundaries already make sense. If the problem crosses directories, assign the operation or dependency itself. A document import refactor might have these independent assignments.

| Assignment | Decision to investigate |
|---|---|
| Readers and adapters | Which differences belong to file formats, and which parsing or validation rules are duplicated? |
| Import control flow | Who owns cancellation, ordering, retries, and cleanup? Which queues or callbacks can disappear? |
| Storage and callers | Which intermediate objects protect a persistence contract, and which copy the same fields? |
| Cross-module dependencies | Where do lower-level components call back into the importer or UI? Which owner could coordinate the sequence directly? |

Give each researcher the overall scope, their assignment and exclusions, verified paths and symbols, relevant tests, and the decision their findings will inform. Researchers may need to read the same shared contracts. Assign the analysis of each issue once. Keep the final design, integration, and automated checks with the main agent. If delegation is unavailable, cover the same questions locally.

### Ask for specific changes

A useful brief names the behavior, the evidence to inspect, and the expected depth. Replace the illustrative names below with verified locations from the initial investigation.

> Trace CSV and JSON imports from `import_rows` through both readers to `save_rows`. Compare how each handles missing values and reports row numbers. Inspect the callers and tests for intentional differences. Identify repeated decisions, unnecessary types, and calls that could disappear. Propose the resulting call path and names. Explain what could break and which tests would detect it. Leave transaction handling to the storage researcher. Stay read-only.

Require actionable findings. For each significant opportunity, ask for the following evidence.

- **Location and cost.** Cite paths, symbols, and the call sequence. Show what a maintainer has to understand or change today.
- **Specific change.** Name the functions, types, files, and dependencies to delete, merge, split, move, or rename. Show who calls whom afterward and where the decision will live.
- **Behavior at risk.** Identify real constraints, intentional differences, and a counterexample that would make the proposed simplification wrong. Name the relevant tests or observable checks.

For example, “centralize validation” leaves the important work unresolved. A concrete finding might read, “Both readers reject duplicate column names after decoding. Move that check into `validate_columns` before the first write. Keep JSON key decoding in `read_json`. Verify both readers still report the original column and leave storage unchanged on failure.”

Have researchers finish their assigned area after the first useful finding. Accept evidence that a boundary should stay. Distinguish reviewed areas with no recommended changes from unexamined areas.

## Decide what to change

The main agent reconciles the findings against the original scope. Follow up on any gaps that could change the design. Verify consequential claims in the source, merge overlapping proposals, and resolve conflicts by tracing the combined design. A simplification in one module can move a repeated decision into every caller.

Sketch the proposed call path before assigning edits. Choose the version that preserves required behavior with the fewest responsibilities a reader must follow. Use the following tests to challenge the design.

### Remove layers that only pass work along

Trace the values, errors, and effects at each step. If the middle components only forward the same arguments and result, call the owner directly.

```text
Before  Editor.save → DocumentService.save → DocumentManager.save → DocumentStore.save
After   Editor.save → DocumentStore.save
```

If saving must publish a revision only after a successful commit, keep one owner for that sequence. A short function can enforce an important ordering guarantee.

Apply the same test to data. Collapse identical copies passed through `ProductRecord → ProductData → ProductModel → ProductViewData`. Keep a conversion that validates stored currency or excludes private supplier costs from a public response.

### Put each decision in one place

If parsing, validation, and writing all switch on the input format, select the reader once. Let each reader translate its format into the shared meaning of a row.

```text
import
  ├── read_csv  ──┐
  └── read_json ──┴── validate_rows → save_rows
```

Check the meaning of apparently identical code before sharing it. If a missing field means “leave unchanged” in one format and “clear the value” in another, preserve that distinction. Avoid a shared type full of flags that forces later stages to rediscover the format.

### Break cycles at the common owner

A settings panel saves preferences. The store calls the toolbar, which asks the panel what changed. The storage code now depends on a particular screen being open.

```text
Before  SettingsPanel → PreferenceStore → Toolbar → SettingsPanel

After   apply_preferences
          ├── PreferenceStore.save
          ├── Theme.apply
          └── Toolbar.refresh
```

Have the store return the committed preferences. Pass them to the theme and toolbar only after a successful save. If independently created windows must observe changes, publish the committed change and let each window own its subscription. Check that the publisher no longer depends on subscriber identity or order.

### Simplify control flow without losing guarantees

Trace all producers and consumers before deleting a queue. A caller that enqueues a calculation and immediately waits may be able to call `evaluate` directly. Check whether the queue also serializes writers, bounds work, or lets a job outlive its caller. Preserve any required guarantee.

Check whether state can express impossible combinations. If every send inspects two flags and an optional socket, consider `Disconnected`, `Connecting(attempt)`, and `Connected(socket)`. If a live connection can serve traffic while a replacement connects, model the two lifetimes separately.

### Merge or split around independent changes

A search function can make the entire sequence visible while leaving the details private.

```text
search
  ├── parse_query(text) → query
  ├── index.lookup(query) → candidates
  ├── rank(query, candidates) → results
  └── highlight(query, results) → display rows
```

A ranking change should be understandable and testable with a query and candidates. If parsing and normalization share a cursor, token rules, and error positions, keep them together. Separating them would expose parser internals and require more coordination.

Rewrite a tangled path when doing so removes the need to understand its old machinery. Keep nearby helpers private until a separate module offers useful isolation.

### Name the responsibility readers will look for

Read a directory tree without opening the files. Check whether a maintainer can predict where a behavior lives from each name and its parent.

| Before | After | What a reader can find |
|---|---|---|
| `host/preparation.rs` | `connection/session_queue.rs` | Where a connection keeps mutations in arrival order for each session |
| `service/owner_commands.rs` | `harness/sessions/rollback.rs` | Where the harness handles requests to roll back a session |
| `view/projection.rs` | `view/paging.rs` | Where the view divides a comparison into pages |

`preparation` says when something happens. It gives no clue that two writes to the same session must keep their order. Follow the responsibility into the types too. `SessionQueue` replaces `PreparationOrder`, and the queue issues a `Ticket` for each position. Inside that module, `Ticket` needs no further qualification.

Apply the same test to `delivery`. Can a reader tell what moves and whether this code queues it, sends it or records an acknowledgment? If those operations belong to different components, name each for its part. If no concise name fits, check whether the component combines unrelated responsibilities.

At a call site, name the full effect. Use `validate_import` when validation is the whole job. If the operation also reserves a path and launches a worker, use `start_import` and make those steps visible inside it.

## Implement and verify

For a review or plan, stop at the verified findings and proposed changes. For implementation, order the work so each changed path can be checked against the behavior it replaces.

1. **Protect behavior.** Identify the smallest observable boundary that covers the change. Retain tests for outcomes, errors, event order, and resource lifetimes. Add focused coverage for gaps that could conceal a regression. For a combined fix or feature, distinguish the expected behavior change from behavior the refactor must preserve.
2. **Migrate complete paths.** Settle shared interfaces before dividing edits. Move callers to the new owner, update names and construction, and remove superseded paths in the same change unless compatibility requires them. Check re-exports, registration, configuration, docs, and tests for references to removed code.
3. **Check the result.** Run focused checks and trace the original operation again. Verify the failure path where relevant. Walk through the representative maintenance task again. Which files would change now? Which decisions can be understood in isolation?
4. **Compare like with like.** For substantial work, repeat the baseline measurements over the same logical area. Include new and moved files and separate production code from tests. Count distinct directed dependencies between modules separately from individual call sites. Compare cycles independently.
5. **Report the evidence.** Explain the most consequential simplifications, preserved constraints, checks, and unresolved gaps. Distinguish observed results from estimates. If a dependency count fell because several modules became one file, show whether the control flow actually became easier to follow.

Use resolved references when available. Label counts from textual searches as estimates and account for indirect calls they can miss. Fewer lines or dependencies alone cannot establish a runtime improvement.
