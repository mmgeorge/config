---
name: maintainability
description: >-
  Design and review software for maintainability, clear ownership and fewer
  dependencies. Use when designing a feature, introducing an abstraction,
  reorganizing modules, simplifying a call graph, performing a substantial
  refactor or reviewing architecture. Routine local edits follow the core
  maintainability rules without loading this guide.
---

# Maintainability

Start with a change a future maintainer might actually make. Can they find the decision, understand its inputs and effects, and modify it without tracing unrelated components? Use that question to choose between designs.

## Trace the behavior first

Pick a representative operation and follow it from the public entry point to the observable result. For a new feature, trace the closest existing operation. For a review, use the same example to explain the problem and the proposed improvement.

1. Identify who selects the operation, owns mutable state, performs the work and reports the outcome. Follow callbacks, subscriptions and background work as well as direct calls.
2. Mark each place that repeats a decision, copies data, hands off control or reaches back into its caller. Ask what would break if that step disappeared.
3. Check the contracts behind each boundary. Look for callers, tests and documented requirements covering validation, permissions, ordering, cancellation, resource ownership and compatibility. Follow a failure path when it changes who owns cleanup or retry.
4. Sketch the shortest complete path. Try deletion, direct calls and existing operations before introducing new types or modules. Compare alternatives using the same behavior and constraints.

Keep the investigation proportional to the task. A request for a review calls for findings. A request to change one feature gives you a boundary for cleanup. Report unrelated opportunities separately.

## Choose the simplest complete design

Use the examples that fit the problem. The names and diagrams illustrate decisions you can apply across languages.

### Remove forwarding layers

A document save passes through five components. The middle two accept the same arguments, call the next component and pass the result back unchanged.

```text
Before
Editor.save → DocumentService.save → DocumentManager.save
            → DocumentStore.save → Database.write

After
Editor.save → DocumentStore.save → Database.write
```

Move callers to the store and remove the forwarding methods, their construction and any tests that only check delegation. Keep tests for the saved contents and how failures reach the editor.

If a save must also update a search index and publish a revision after commit, give that sequence one owner. Keep the store focused on persistence. A boundary that controls when changes become visible has a concrete job even if its implementation is short.

### Make a decision once

A file importer passes a format string through parsing, validation and conversion. Each stage switches on the same string. Adding a format requires editing three switches and keeping their supported cases aligned.

```text
Before
import → parse(format) → validate(format) → convert(format)

After
import
  ├── read_csv  ──┐
  └── read_json ──┴── validate_rows → save_rows
```

Select the reader at the entry point. Let each reader handle its own syntax and produce rows with a common meaning. Shared row validation can now run without knowing where the data came from.

If only one format supports nested records, resolve nesting in that reader. If the formats have genuinely different validation rules, keep those rules with each format. Avoid a common row type filled with optional fields that every downstream caller must interpret.

### Keep dependencies pointing downward

A settings panel saves a preference. The store calls the toolbar to refresh it. The toolbar calls back into the panel to discover which preference changed. Opening settings from another screen now requires the original panel to exist.

```text
Before
SettingsPanel → PreferenceStore → Toolbar → SettingsPanel

After
apply_preferences
  ├── PreferenceStore.save
  ├── Theme.apply
  └── Toolbar.refresh
```

Let the smallest component that knows about all three operations own the sequence. Have the store return the committed preferences. Pass those values to the theme and toolbar. If saving fails, the caller can leave both views unchanged and report the error.

When several independently created windows need updates, a subscription may be simpler. Publish one fact about the committed change. Let each window manage its own subscription and disposal. Check whether the publisher still needs to know the identity, order or internal state of its subscribers. If it does, the coordination problem remains.

### Keep one representation for one meaning

A product page copies the same name, price and availability through several objects. A currency change requires updating four constructors and their conversions.

```text
Before
ProductRecord → ProductData → ProductModel → ProductViewData → render

After
ProductRecord → Product → render
```

Keep the conversion that validates the stored currency and constructs a usable price. Let the renderer format that price for the current locale. Remove identical intermediate copies and their conversion helpers.

Keep a separate public response when it prevents internal costs or supplier details from leaving the application. Two shapes that look alike today can enforce different disclosure rules. Check who controls each shape and whether changing one should force the other to change.

### Make invalid states hard to express

A connection tracks two flags and an optional socket. Every send must decide what to do when the flags disagree or a connected instance has no socket.

```text
Before
Connection(connecting, connected, optional_socket)

After
Disconnected
Connecting(attempt)
Connected(socket)
```

Keep the resource with the state that owns it. A successful connection transfers the socket to the connected state. Cancellation releases the pending attempt. Callers can now handle each valid case directly.

Check whether the states really exclude one another. A connection that keeps serving traffic while establishing a replacement can own both a live socket and a pending attempt. Model those lifetimes separately.

### Prefer a direct call when the caller already owns the work

A calculator constructs a request, posts it to its own queue, receives it on the same loop and completes a promise. Every caller waits for the result before continuing.

```text
Before
calculate → enqueue → receive → evaluate → reply → await result

After
calculate → evaluate → return result
```

Trace the producers and consumers before removing the queue. If it only redirects a call within the same operation, delete the request and reply types, queue setup and forwarding code together.

A queue can serialize independent writers, bound work or let a job finish after a caller disconnects. Preserve those guarantees where they matter. An external request may still need a queue while work already running inside its consumer can call the same operation directly.

### Split by responsibility and merge tightly coupled parts

A search implementation has a large entry point. Moving each step into a separate file creates a manager, coordinator, processor and shared context. Each reads and writes the same fields. Understanding ranking still requires reading every file.

```text
search
  ├── parse_query(text) → query
  ├── index.lookup(query) → candidates
  ├── rank(query, candidates) → results
  └── highlight(query, results) → display rows
```

Give each operation the inputs it needs and let the caller own the sequence. A ranking change should be testable with a query and candidates. Keep private helpers beside their caller until a separate module provides useful isolation.

If parsing and normalization share a cursor, error locations and token rules, keep them together. Splitting them would expose parser internals and add coordination. Two callers can also share one independent parser without duplicating it to force a strict tree.

### Choose patterns for existing variation

A report exporter currently writes PDF. A factory, registry and strategy interface would require a reader to follow several definitions to find the only writer.

Start with `write_pdf(report, destination)`. If CSV becomes a requirement, a small format switch at the export boundary may suffice. If independent extensions must register writers at runtime, a registry now has a clear purpose. Keep registration at the application boundary so individual writers remain independently usable.

Use the same test for an established pattern already present nearby. Identify the problem it solves there and verify that the current feature has that problem too.

### Make behavior easy to find

Read the directory tree without opening the files. If you needed to change a behavior, which file would you open first? Read each name in its parent module's context.

| Before | After | What a reader can find |
|---|---|---|
| `host/preparation.rs` | `connection/session_queue.rs` | Where a connection keeps mutations in arrival order for each session |
| `service/owner_commands.rs` | `harness/sessions/rollback.rs` | Where the harness handles requests to roll back a session |
| `view/projection.rs` | `view/paging.rs` | Where the view divides a comparison into pages |

`preparation` says when something happens. It gives no clue that two writes to the same session must keep their order. Follow the responsibility into the types too. `SessionQueue` replaces `PreparationOrder`, and the queue issues a `Ticket` for each position. Inside that module, `Ticket` needs no further qualification.

Apply the same test to `delivery`. Can a reader tell what moves and whether this code queues it, sends it or records an acknowledgment? If those operations belong to different components, name each for its part. If no concise name fits, check whether the component combines unrelated responsibilities.

At a call site, choose the narrowest name that covers the observable effect.

| Ambiguous name | More informative name | What the reader learns |
|---|---|---|
| `prepare` | `validate_import` | Checks the incoming data |
| `prepare` | `reserve_output_path` | Acquires a resource |
| `process` | `calculate_invoice_total` | Computes a specific result |
| `handle_update` | `refresh_search_results` | Changes the visible results |
| `DataManager` | `DocumentStore` | Owns document persistence |
| `helpers` | `path_matching` | Groups related path rules |

If a function validates an import, reserves a path and starts a worker, calling it `validate_import` hides two effects. Give the full operation a name such as `start_import` and make the sequence visible inside it.

## Verify the improvement

Walk the original example through the changed design. Check where a new case would go and how a failure reaches the caller. Verify the behavior at the smallest boundary that can expose a regression. Preserve contract tests when removing helpers that previously supported them.

For a substantial refactor, compare the same source area before and after. Include added files and moved code. Separate production code from test infrastructure. Count distinct dependencies between modules separately from individual call sites. A repeated call to one module and calls to five different modules create different maintenance costs.

Check cycles and total dependencies independently. Splitting a large file can remove a cycle while exposing dozens of new imports. Inspect those imports for shared decisions or data that now travel between files. Conversely, merging everything into one file can hide a cycle while leaving the same tangled control flow. Compare how many components a reader must understand to make the representative change.

Use resolved references when available. Label estimates from textual searches and account for callbacks or dynamic loading they miss. Avoid claiming runtime improvements from static counts.

Before handing off, search for consumers of old names, unused exports, compatibility wrappers, stale configuration, obsolete dependencies and tests that exercise only the removed path. Delete what the change superseded within scope. Report the meaningful reductions, any remaining tradeoffs and what verification established.
