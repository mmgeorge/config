# Reduce the public Forge service API

The [implementation results](service-callers.md#changes-in-service-ownership) list the 38 public functions and their current owners. The links below refer to source locations at planning time, including files removed during implementation.

Give the host one GitHub feature to start, register and stop. Let Harness own the live history writer, input delivery and session dispatch. Keep durable queries in History and document analysis in Plan Review. Preserve the editor protocol, stored data and service lifetimes.

The target is **38 public functions in the audited scope, down from 173**. The [earlier proposal](findings.md#public-functions-by-service) kept 139. This proposal changes which crates own the implementations. **Most of the reduction comes from making internal operations inaccessible to other crates.** The editor still has [35 GitHub commands](../../forge/protocol_contract.json#L254) and a session still needs a queue, an ordered writer and a transcript.

## Count the replacement API

The baseline covers unrestricted production methods on the [30 audited owners](service-callers.md). The proposed count includes replacement public functions even when they move to a different type. It excludes trait implementations, generated handlers, private and restricted methods, and fixture-only functions on both sides. It measures a specific service API, not every export in the workspace. Count fixture helpers, public fields, re-exports and trait operations separately during implementation.

| Current owner | Before | After | Complete proposed public surface |
| --- | ---: | ---: | --- |
| Services | 0 | 0 | Host composition stays private. |
| RepositoryStore | 9 | 8 | `reserve`, `reserve_with_preconditions`, `reconcile`, `cache_counts`, `open`, `read`, `invalidate_storage`, `shutdown` |
| TextCorrectionService | 2 | 2 | `new`, `shutdown` |
| SourceDocumentService | 4 | 4 | `new`, `open_saved_diff`, `open_text`, `close_all` |
| StatusService | 7 | 5 | `new`, `document`, `context`, `subscribe_updates`, `close_for_exit` |
| GithubService, GithubClient, ReviewService, IssueDocumentService | 26 + 7 + 25 + 14 | 3 | One Github owner with `validate_recovery_directory`, `new`, `shutdown` |
| HarnessHost | 12 | 5 | `new`, `plan_cache_counts`, `view`, `saved_diff`, `shutdown` |
| DiagramRenderer | 0 | 0 | Keep cancellation admission in the host. |
| HistoryWriter | 14 | 0 | Internal to Harness history. |
| PendingInputs | 21 | 1 | Internal to Harness. Count the new storage query `question::exchange_id` here. |
| PlanReviewStore | 13 | 10 | `open`, `action`, `load_body`, `definition`, `save_annotations`, `view`, `close`, `refresh`, `capture_submission`, `close_all` |
| CheckSupervisor, PermissionStore | 3 + 3 | 0 | Restrict both to Harness. |
| PlanFileStore, SessionTimeline | 6 + 7 | 0 | Restrict to Harness and migrate direct external fixtures. |
| Approvals, SubmissionStore, CommandRecords, SessionInputQueue, SessionQuestions | 0 | 0 | Restrict the internal operations further as described below. |
| SessionName, SessionProvider, SessionCache, SessionTasks, SharedTimeline, LspSelection, LspService | 0 | 0 | Keep typed access and limit visibility to actual consumers. |

The first proposal left 53 functions across the four GitHub types and 30 across HistoryWriter and PendingInputs. Replacing those groups with three and one takes 139 to 60. The remaining 22 cuts are one Git constructor, four Harness methods, three permission methods, six plan file methods, six timeline methods and two review methods. The validator already exists outside the original owner list. Charging it to the replacement API avoids understating the new boundary.

Track the deeper effects independently.

| Measure | Baseline | Proposed outcome |
| --- | --- | --- |
| GitHub instances stored by host | Four, plus three host handlers | One, with all handlers owned by GitHub |
| GitHub commands | 35 | Same names, payloads, events and error codes |
| Writer and pending methods used across their implementation boundaries | 14 + 21 public | 11 + 16 internal, plus private implementation helpers |
| Active session request classifications | Runtime method, active operation, live read | Match the runtime method once, retain messages that actually enter the queue |
| Normal internal Cargo graph from the executable | 45 packages, 175 directed edges | 44 packages, 170 edges after GitHub consolidation, 169 after the independent identity cut |
| Session access | 16 registered types | Keep the typed registry and each current lifetime. No service fields added to SessionContext. |

## GitHub as one feature

A review submission must preserve concurrent issue edits, record the remote attempt and let recovery distinguish an unconfirmed write from one that never started. Today the [host](../../rust/crates/forge-host/src/services.rs#L82) constructs the client and storage, passes both to two document services, installs four command owners and reconstructs the same pair for [three additional commands](../../rust/crates/forge-host/src/services.rs#L336). Only the host and these packages' own tests use the two GitHub crates in the workspace.

### Combine the crates and remove the generic draft layer

Keep `forge-github`. Move the contents of `forge-github-view/src` under a private `documents` module, preserving its issue and review subtrees. Qualify the two existing draft, service, header and error modules before consolidating their responsibilities. Update paths from both crate roots. Avoid a compatibility crate or a blanket public re-export.

The concrete deletion that justifies this move is [ReviewPartition](../../rust/crates/forge-github/src/draft.rs#L20). Its only production implementation is [ReviewFields](../../rust/crates/forge-github-view/src/review/draft.rs#L67).

1. Keep one concrete DraftFields with the same flattened ReviewFields. Put the field-wise merge on ReviewFields. Keep absent fields distinct from explicit null, including nested options. Preserve the serialized field names, legacy read behavior and revision bytes.
2. Remove the view alias, partition trait and generic review parameter from draft storage, [settlement](../../rust/crates/forge-github/src/review_mutation.rs#L371) and the seven service operations for settling drafts, reading and writing drafts, and creating and recovering review items. Keep results generic only where callers actually return different results.
3. Hold the same file lock through read, merge and replacement. Clear only the submitted revision. Keep newer edits, issue fields and creation state intact. Replace the two synthetic partition implementations in [mutation tests](../../rust/crates/forge-github/tests/review_mutation.rs#L33) and [draft tests](../../rust/crates/forge-github/src/draft.rs#L271) with real stored fields.
4. Keep the editor-independent draft schema below the document code. Move stored fields and their serialization helpers together. The storage layer must not import a live document, view registry or editor callback. Keep rendering, capture and authored-draft selection with the documents.

### Make the host own one instance

Introduce one public Github type. Its constructor consumes the configured executable, optional validated recovery directory, repository store, diff engine, syntax access and analysis resources already supplied by [host construction](../../rust/crates/forge-host/src/services.rs#L126). Reuse the existing pool. Keep the default issue edit budget inside GitHub. Hold private handles to the client, storage and each document owner. The aggregate has no per-operation forwarding methods.

- Keep [validation before handshake acknowledgement](../../rust/crates/forge-host/src/rpc.rs#L92). Move the existing validator to the public boundary. Replace late recovery configuration and its OnceLock with optional immutable storage. Keep the internal capability query for clients without a recovery directory.
- Implement [Commands](../../rust/crates/forge-protocol/src/typed.rs#L57) once on Github. Delegate registration to the four private owners. Move the three host handlers and [strict request types](../../rust/crates/forge-host/src/services/github.rs) to the existing concrete GitHub handler block. The distribution becomes 25 review, two issue, six storage and two client commands. Delete the host request module, four separate installs and three handler bodies. Do not generate a second trait implementation on the aggregate.
- Bind the production client once. Remove repeated remote arguments from the 13 operations identified in the [function list](findings.md#public-functions-by-service). Keep the specific remote capabilities at internal workflow boundaries so a review fake does not need notification or project operations. Keep live network reads cancellable. Share the existing admission and job state with sync and settlement instead of passing the entire service back into them.
- Move the 15 thin review adapters into their registered operations. Keep private implementations when other Rust code calls them. Preserve response timing, pagination, partial diagnostics and acknowledgement values. Merge issue save and field save into one private capture operation. Preserve field-specific validation and the distinction between releasing a view and collecting its work.
- Keep [typed failure conversion](../../rust/crates/forge-host/src/error.rs#L114) for project unchanged, conflict, not-started, progress I/O and encoding failures. Expose only the error types required by those conversions. Do not flatten the causes into strings.
- Start the four existing drains concurrently within Github shutdown. Return their four named results to the host for the existing [diagnostic order](../../rust/crates/forge-host/src/services.rs#L188). Keep unfinished jobs available for retry. Stop repository and analysis workers only after dependent owners finish. A single host field does not imply one cancellation policy.

### Migrate tests before restricting visibility

Move the seven storage and three document suites with their coverage. Preserve scenarios that exercise the real command boundary as external tests using registered handlers. Move cases needing private snapshots, injected remotes, richer file reads or uncertain intermediate state into the corresponding module's tests. Keep snapshots observational. A render can change state. Preserve test names where possible and map changed binary selectors, recordings and relative fixture paths.

Remove the view package from [workspace membership, dependencies and profile](../../rust/Cargo.toml#L21), host dependencies and the lockfile. Preserve level 2 development optimization for the merged package initially. This expands optimized compilation to storage. The merged package has eight direct internal dependencies, versus three and nine before. The host drops one edge. Independent compilation of storage and views is lost. Measure storage-only edits, view-only edits and a host rebuild separately. Do not claim a compile-time saving from five fewer edges.

## Put live history coordination in Harness

[HistoryBackend](../../rust/crates/forge-history/src/backend.rs#L17) abstracts one production store. [HarnessHistoryBackend](../../rust/crates/forge-harness/src/history/writer.rs#L15) supplies the concrete type, a static registry, two open functions and connection access. The second implementations exist for fixtures. Move the writer, reader pool and pending queue together into Harness history. Keep SQL, identity encoding, artifact storage and durable records in `forge-history`. The transcript crate can continue reading stored data without taking a dependency on Harness.

### Cut the two storage dependencies on live input

**Check completion.** The current [storage transaction](../../rust/crates/forge-history/src/check/runtime.rs#L77) constructs a pending message. Move the fallible construction into [Harness check history](../../rust/crates/forge-harness/src/history/check.rs#L30). Reuse the existing result and message ID builders.

1. In the existing [supervisor critical section](../../rust/crates/forge-harness/src/session/checks/supervisor.rs#L1009), keep the state lock and exclusive writer lease. Decide whether the exchange is live and the check still owes a result using the current cancellation rules.
2. For an owed result, prepare the message before changing storage. Preparation failure leaves no committed result. Pass the existing decision to storage. Store the result and refresh the closed summary only for the non-delivery branch.
3. Return success from storage after commit. Publish the prepared message before releasing the lease and state lock. Preserve the same ordering against Stop. Never publish on rollback.

**Restore.** Extract only the [question-to-exchange lookup](../../rust/crates/forge-history/src/pending_messages.rs#L142) into `forge_history::question::exchange_id`. Take the caller's connection, recipient and local question ID. Return the optional exchange identity using History's private codecs. Keep the lookup inside the [rollback transaction](../../rust/crates/forge-harness/src/history/rollback.rs#L57). A missing question remains distinct from a failed read. Keep invalidation of other input kinds with the in-memory queue.

### Replace the generic writer with one concrete implementation

Move [writer state and transactions](../../rust/crates/forge-history/src/writer.rs#L57) into Harness history. Specialize the pool and leases on HistoryStore. Delete HistoryBackend, HarnessHistoryBackend, the generic registry type, backend aliases, fixture backends and ConnectionLease. Keep one weak registry keyed by canonical root. A reader without a writer must still open read-only. Preserve FIFO borrowing, thread-local reentry rejection, off-worker waits, failed rollback fencing and failure notifications.

The 11 internal writer operations have specific consumers.

| Keep | Reason |
| --- | --- |
| `for_root`, `started` | Opening and observing an existing writer have different side effects. |
| `commit`, `commit_then` | Merge `commit_session` into `commit` with the existing optional session fence. Require every previously session-scoped call to pass its identity. Publish queue and cache updates after commit while the lease is still held. |
| `failure`, `failed` | Read the cause for a session and wake subscribers when failure state changes. |
| `exclusive`, `lease`, `lease_for` | Keep whole-operation execution distinct from borrowing a store. The root helper moves the wait off a runtime worker. |
| `attach_pending`, `pending` | Attach only after queue and question initialization. Fence stale claims against the exact replacement recipient. |

Remove `connection` after moving tests to ordinary leases. Replace [the all-session view scan](../../rust/crates/forge-harness/src/history/thread.rs#L8) with a lookup for the specific fork and a snapshot of that recipient's reserved IDs. [The query](../../rust/crates/forge-history/src/thread.rs#L270) already filters to one fork. Keep its queued-or-committed semantics without opening a writer to answer a read.

Move HistoryWriteError and its conversion into Harness. Remove the reverse reference from [StorageError](../../rust/crates/forge-history/src/error.rs#L84). Keep the original source chain and detect the writer failure alongside storage failures at [session failure classification](../../rust/crates/forge-harness/src/session/error.rs#L75) and [task commit classification](../../rust/crates/forge-harness/src/session/tasks/session_tasks.rs#L936). Keep the backend error variant where checkpoint storage still needs it. Remove unused normal Tokio and tracing dependencies from History after relocating their last uses.

### Keep the pending queue small

Retain 16 internal operations. Keep `changed`, `publish`, `retire`, `is_live`, `is_empty`, `snapshot`, `contains`, `get`, `has_check_result`, `check_results`, `finished_check_ids`, `steering_ids`, `hold_for_tool_confirmation`, `resolve_tool`, `awaits_tool_confirmation` and `remove`.

- Filter ordered snapshots before cloning to replace `question_replies`. Preserve indexed membership and check-result queries. Keep view publication private to the transaction path.
- Merge confirmation and release into one typed outcome. Both release the hold. Only confirmation consumes the corresponding inputs. Keep held-ID changes and queue updates under one lock.
- Replace the three removal methods with explicit input, reservation or both modes. A reservation-only removal is silent. Removing an actual input wakes waiters once. Preserve index maintenance and ordered snapshots.
- Keep editable drafts, committed pending inputs and root-scoped native submission evidence separate. A session can retire its queue while a replacement still needs earlier delivery evidence. Preserve early retirement during global shutdown and the later draft cleanup.

Move writer, reader pool and pending queue tests with their implementations. Feed explicit reservation IDs to storage's thread query tests. Keep retirement, replacement and publication ordering in Harness tests. No table, compatibility version, persisted ID or history root changes are needed.

## Shrink Harness without hiding dispatch

[Host registration](../../rust/crates/forge-host/src/services.rs#L230) and the [embedded client](../../rust/crates/forge-test/src/client.rs#L59) need the same command admission rules. Neither needs to own a copy of runtime decoding.

1. Implement Commands on HarnessHost once. Move the [three ordinary settings handlers](../../rust/crates/forge-harness/src/harness/sessions.rs#L214) to a private settings owner using the existing macro. It needs only the provider catalog for utility settings. Delegate its registration from HarnessHost. This avoids a conflicting generated trait implementation and a new public registration function.
2. Move initialization, generation and runtime registration into that implementation. Use the existing handler error conversions for decode, Harness and delivery errors. Reserve ordered turns and generation work synchronously before returning the future. Initialization sends its own reply. Preserve the no-second-reply rule on a failed send.
3. Have the production router install Harness once. Have the embedded client retain handlers registered with HarnessError and use them for initialization and dispatch. Preserve its request IDs, session context, buffered events and ability to reserve work before awaiting it. Migrate standalone dispatch callers as well. Keep the dependency direction from both clients to Harness.
4. Internalize `dispatch`, `initialize_session`, `admit_generation`, `generate_commit_message`, `provider_preference` and `generate_text`. Move the preference assertion to the preference request and persisted result. Keep [isolated generation tests](../../rust/crates/forge-test/tests/service/runtime/native.rs#L581) able to observe prompt setup, cancellation and collection through fixture-only access where the wire operation adds unrelated Git work.
5. Pass the optional shared Markdown converter and initial log level at construction. Remove `with_markdown_math` and replace the [public log-level cell](../../rust/crates/forge-harness/src/harness/sessions.rs#L200) with a private option. Make the provider catalog private and use the fixture catalog in the [routing test](../../rust/crates/forge-test/tests/service/routing.rs#L100). Keep plan cache counts for host diagnostics. Keep [view and saved diff](../../rust/crates/forge-host/src/services.rs#L291) distinct because the host must open the latter through the same source registry used by other features.
6. Delete the intermediate ActiveOperation and LiveRead enums, the saved SessionHistory wrapper and the unused fork shutdown watch. Follow the [dispatch constraints](findings.md#route-commands-once). Retain the typed queue for owned work, session identity checks, LSP reentry and cancellation of provisional input.

Keep [generic session lookup](../../rust/crates/forge-harness/src/session/service.rs#L20). Do not replace calls with 16 named context getters. Move decisions to the owner that already has the necessary state.

| Caller today | New owner and deletion |
| --- | --- |
| [Task recovery](../../rust/crates/forge-harness/src/session/task_input.rs#L83) | Queue checks indexed submission presence and applies the recovery hold in one queue decision. Delete the full-input clone and separate suspension snapshot. |
| [Question events](../../rust/crates/forge-harness/src/session/question_event.rs#L337) | Keep channel admission outside. Move authenticated creation, mutation, replay and tool identity into questions. Hide the six operations listed in [the input review](findings.md#input-questions-and-provider-sends). |
| [Task command writer](../../rust/crates/forge-harness/src/session/task_command/task_write.rs#L65) | SessionTasks owns six commit branches through one typed commit. Preserve the Stop permit, staged command records and publication after commit. |
| [Check progress](../../rust/crates/forge-harness/src/session/checks/supervisor.rs#L1294) | The timeline decides live versus stored presentation. SessionView queries pending work after releasing the timeline lock. Remove the reverse supervisor call from exchange status. |
| [Interrupt reporting](../../rust/crates/forge-harness/src/session/turn_interrupt.rs#L435) | Use the session output already available to the caller. Retain it in detached stop resources. Delete the provider's output field. |
| [Approval policy](../../rust/crates/forge-harness/src/session/provider/approval.rs#L521) | Keep the workspace policy shared. Read the path with the refreshed policy and perform protected-target queries behind the lock owner. Keep per-thread restrictions and feedback. |

Apply the [internal visibility reductions](findings.md#provider-checks-permissions-and-lsp) to CheckSupervisor, Approvals, SessionProvider, LspService and LspSelection. Keep the transport shared, selection per session and tool leases per turn. Restrict PermissionStore and its three methods to Harness. Keep the double-qualified question key as a separate correctness issue until the missing-row and collision behavior is established.

## Give plan review ten operations

Keep the review crate separate. Harness owns selection of a live plan or submitted revision. The review crate owns analysis, document admission and publication. Preserve the existing [flat request variants](../../rust/crates/forge-harness/src/session/timeline/document.rs#L130). Wrapping six commands in another enum would lower the function count without removing a decision.

| Current path | Replacement | Required behavior |
| --- | --- | --- |
| [Admission, source capture, analysis, creation and insertion](../../rust/crates/forge-harness/src/harness/sessions/view.rs#L82) | `open` | Take a lazy source future from Harness. Admit the document before polling it. Preserve plan and saved-source digest checks. Check admission after capture, between parser calls and under the final lock. Drop admission on error. |
| `action` and `walkthrough` | `action` | Select walkthrough navigation inside review. Preserve both response forms and selected block IDs. |
| [Prepare update, analyze and update](../../rust/crates/forge-harness/src/harness/sessions/task_state.rs#L381) | `refresh` | Capture the expected version and retained choices under lock. Release it to analyze. Invoke the existing selected-plan validation between parser calls and before publishing. Reject a changed document. |
| [Save supplied annotations and read submission](../../rust/crates/forge-harness/src/harness/sessions/task_state.rs#L436) | `capture_submission` | Require the saved digest when annotations are supplied. Preserve save-before-capture ordering, omitted versus empty annotations and binding to the displayed plan. Standalone saves still use `save_annotations`. |
| Body expansion, LSP completion, annotation save and view change | `load_body`, `definition`, `save_annotations`, `view` | Keep separate input contracts, stale-target checks and return types. |
| [Document close and session shutdown](../../rust/crates/forge-plan-review/src/review_document/store.rs#L464) | `close`, `close_all` | A single close waits for cancellation. Closing all cancels and clears synchronously. |

Keep Harness-specific errors in Harness. Let open propagate capture failures through a generic caller error convertible from review failures, using the existing Harness conversion. Keep source loading, analysis, working-copy checks and review construction private after migrating all callers. Return the existing opened snapshot for observations instead of exposing the document to tests.

### Remove production APIs maintained by fixtures

- **PlanFileStore.** Restrict the [type and its re-export](../../rust/crates/forge-harness/src/plan/mod.rs#L55). Move setup, immutable revision inspection and example-only operations to the existing [test-fixtures configuration](../../rust/crates/forge-harness/Cargo.toml#L57). The [navigation example](../../rust/crates/forge-harness/examples/plan_navigation_fixture.rs#L153) attempts to create a draft after reading an existing one. Make replacement explicit in fixture code. Preserve the [production create-only rule](../../rust/crates/forge-harness/src/plan/file_store.rs#L165).
- **SessionTimeline.** Move direct state assertions into timeline tests. Keep external tests of visible status clocks, retained patches, handoff and failed sync through the session API. Keep [the exchange profiler](../../rust/crates/forge-harness/examples/exchange_profile.rs#L79) measuring record replacement itself through fixture-only access. Avoid measuring a full reopen in its place. Retain the shared lock owner and consolidate the [two history-loading loops](../../rust/crates/forge-harness/src/session/timeline.rs#L89).
- **RepositoryStore.** Keep Default for ordinary construction. Move the [custom capacity test](../../rust/crates/forge-git/tests/store.rs#L16) beside the private constructor. Keep existing capacity values and the same invalidation race. Preserve explicit reservations with and without source preconditions.
- **All fixtures.** Keep fixtures out of ordinary dependencies. Record any new fixture-only method and the assertion it enables. Do not re-export an internal service wholesale under a test feature. Confirm any public consumers outside this workspace before removing supported Rust entry points.

## Keep other changes focused on real dependencies

- **Status.** Pass the validated ignored directory into construction and move close-all inside exit cleanup. Promote the existing typed [document](../../rust/crates/forge-status/src/rpc/document.rs#L18) and [context](../../rust/crates/forge-status/src/rpc/context.rs#L8) operations through the RPC module. Delete the two service forwarders and the redundant host helper layer. Count both free functions. Keep the host coordinating source opens and leased history objects. This avoids adding either sibling dependency to Status.
- **Git.** Move [command construction](../../rust/crates/forge-git/src/writer.rs#L1050) below the writer. Remove the comparison and stash back edges. Let the owned write intent carry validation state and use one awaited progress sink with operation-wide numbering. Preserve read admission, collection, error propagation and delivery deadlines as detailed in [the Git review](findings.md#git-status-and-source-documents).
- **Identity.** Put primary-agent derivation and fallible root construction beside the [provider codec](../../rust/crates/forge-provider-api/src/identity.rs#L120). Migrate all five History uses and the fixture before dropping History's thread-identity dependency. Keep distinct scope and address validation in [turn ownership](../../rust/crates/forge-history/src/turn.rs#L46). These codec functions are outside the service count. Keep Harness routing policy out of the provider API.
- **Source, spelling and diagrams.** Keep all four source operations, both text operations and private diagram preparation. The host has real production callers. Preserve saved-source revalidation after asynchronous work, spelling worker collection and cancellation registration before spawn.

## Cutover and evidence

Each increment migrates callers and deletes superseded implementations together. Source links refer to the pre-migration tree. Preserve the earlier [function-by-function comparison](findings.md#public-functions-by-service) as a baseline. This plan takes precedence where the proposals differ.

| Order | Complete change | Evidence required before moving on |
| --- | --- | --- |
| 1 | Map reachable exports and fixture consumers. Restrict permissions, checks and the Git constructor. | Separate normal and fixture builds. Record direct callers, tests, examples, exported fields, trait methods and baseline compile timings. |
| 2 | Move session dispatch and the remaining fixture-only APIs. | Both clients use the same registrations. Verify ordered commands, initialization reply count, cancellation, saved reads, LSP reentry and profiling scope. |
| 3 | Consolidate review lifecycle, task commits, timeline loading and input decisions. | Cover close during open, replacement during refresh, stale annotations, failed commits, replay, late sends and session replacement. |
| 4 | Cut the check and restore dependencies, then move the history runtime as a unit. | Cover Stop racing completion, failed rollback, FIFO and reentry, pooled reads, fork reservation isolation and no publication on failure. Confirm no reverse dependency on Harness. |
| 5 | Establish the GitHub command and persistence baseline. Merge the crates, replace the draft partition and migrate tests. | Compare the 35 names and response shapes, progress events, conflict codes, simultaneous edits, uncertain remote writes, recovery, cancellation and shutdown retry. Compare serialized drafts and digest inputs. |
| 6 | Finish Status, Git and identity changes. Remove obsolete exports, feature paths, package references and dependencies. | Verify watcher-free previews, accepted writes, diff source identity, progress ordering, process collection, root and child identity round trips. |
| 7 | Compare the final workspace against the same baseline. | Report the full public list, implementation-only operations, fixture-only exports, production and test lines including moves, module cycles, direct package edges and build timings. Update caller and architecture references to the implemented tree. |

During implementation, batch the affected Rust suites after coherent edits. Run the complete Rust suite once at the end, then format and lint, build the host once and reuse it for Lua host and affected editor integration coverage. Investigate failed batches before retrying. Preserve the test coverage moved between packages.

Reject a change that merely hides calls behind a new public trait, generic dispatcher, field or blanket re-export. A real cut removes a decision, an ownership dependency or an externally enforceable contract. The proposed counts come from workspace source inspection. Runtime parity, downstream compatibility and build costs remain to be established during implementation.
