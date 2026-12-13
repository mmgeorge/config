# Harness test review

The counts and decisions below describe the original review at completion.
Later migrations use the [service and transport fixtures](../building-and-testing.md#tests)
to exercise cases that originally required private access.

This review follows the tests in `forge-harness` and `forge-harness-service` from commit `b524bcf1398b7407d85c479cb6ad75023ea32078`. Each row in the tab-separated files identifies one original case by its path relative to `nvim/rust/forge/crates/` and its Rust function name. The files include platform-specific cases.

Library cases discovered on Windows fell from **995 to 215**. Integration cases rose from **78 to 264**. Within `forge-harness/src/service/tests/` itself, 195 attributes produced 206 Windows cases before the review. The directory now holds 26 attributes and 26 cases. The service module totals below also include sibling files and tests embedded in implementation modules.

## Service setup and pruning

The `forge-test` migration reduced the service suite from 194 to 192 cases. The
suite shares a real service client, host-specific provider routes and controlled
check execution. Tests of pre-session initialization, raw reopen replies and
services without a running provider can still construct a client explicitly.

| Previous service case | Decision |
| --- | --- |
| `routing::batch_is_prepared_before_owner_lookup` | Removed the assertion about the normalized intermediate request. The question workflows submit real batches through dispatch, verify the answer reaches the intended turn and check replay without a duplicate turn. |
| `projection::rollback_history_restores_the_full_multiline_plan_command` | Moved the full command comparison into `plan_review::abandoned_revision_preserves_the_discussion_and_saved_comments` before the first revision. Both read the command from `session.exchange.list`. |

The owner shutdown case now observes cancellation in durable history before
releasing a blocked send and checks that collection leaves the exchange cancelled.
The permission replay case checks that the first toggle changed access before
checking the replay.

## Follow-up migrations

The service suite now covers the following cases from the retained rows. Paths
in the right column start at `forge-harness-service/tests/service/`.

| Original case or group | Replacement |
| --- | --- |
| `editor_exit_that_outlives_the_host_reopens_cancelled` | `owners/stop.rs` drops the runtime during shutdown after observing durable cancellation. A new host reopens the session. |
| `separate_check_results_keep_one_exchange_open_across_three_turns` and `check_result_continues_while_the_parent_waits_for_a_child` | `checks.rs` controls command exits and provider turns independently. The supervisor delivers both results and the child report through the normal routing path. |
| `resume_over_a_turn_with_cancelled_checks_starts_the_task` and `write_scope_restart_does_not_wait_for_check_collection` | `checks.rs` separates cancellation from collection and observes when the replacement reaches the provider. |
| `managed_children_inherit_active_plan_access_roots` | `coordination/races.rs` checks the access roots received by the planner, writer and reader. |
| `managed_coordination_child_report_waits_for_owned_background_terminal` | `coordination/races.rs` checks both ordinary terminal exit and Stop before exit. |
| `child_approval_events_reach_the_wire_and_interrupt_preserves_sibling_approval` | `coordination/races.rs` answers the surviving sibling through the editor. The narrower broker test checks private turn writes and delayed cancellation replay. |

These changes leave 210 source test attributes in Harness, including two
Unix-only cases. The service integration suite has 194 cases. The tables
below preserve the earlier comparison.

## Reading the decisions

A retained case still exercises its original contract. For retained library tests the last column identifies the failure and the limit of testing it through an external interface. A migrated case exercises the behavior at a new boundary. A consolidated case shares a workflow with other assertions. A deleted case has no promised one-to-one replacement. The last column names replacement tests or explains the decision.

- [Existing integration cases](external.tsv) cover both crates' original external suites.
- [Runtime](runtime.tsv) covers providers, checks, input, permissions, tools, other small modules and the service crate's receipt test.
- [Coordination](broker.tsv) covers broker and agent behavior.
- [Persistence](storage.tsv) covers storage, settings and workspace locks.
- [Presentation and records](projection.tsv) covers buffers, timeline, plans, tasks and exchanges.
- [Service workflows](workflows.tsv) and [session owners](owners.tsv) cover the internal service suite, including macro-generated interleavings.

The following counts classify original cases. Many original cases can share a single replacement.

| Ledger | Retained | Migrated | Consolidated | Deleted | Total |
|---|---:|---:|---:|---:|---:|
| external | 76 | 0 | 2 | 0 | 78 |
| runtime | 53 | 18 | 84 | 47 | 202 |
| broker | 39 | 15 | 80 | 33 | 167 |
| storage | 41 | 42 | 60 | 18 | 161 |
| projection | 33 | 21 | 98 | 40 | 192 |
| workflows | 39 | 32 | 99 | 21 | 191 |
| owners | 11 | 33 | 37 | 3 | 84 |
| **Total** | **292** | **161** | **460** | **162** | **1,075** |

## Counting tests

The attribute count includes each literal `#[test]` or `#[tokio::test]` declaration, including parameterized attributes. Case counts come from `cargo nextest list` on Windows, using the dev profile, locked dependencies and workspace feature unification. Each row belongs to the crate where the test runs. A test moved to another crate leaves its former row even when its behavior survives.

At baseline, one Stop exploration macro produced twelve cases from one attribute. The linked check directory and permission traversal tests ran on Unix only. The 1,064 attributes therefore describe 1,073 Windows cases and two additional Unix cases. The decision files contain all 1,075.

| Crate and location | Attributes before | Cases before | Attributes after | Cases after |
|---|---:|---:|---:|---:|
| `forge-harness/src` | 985 | 994 | 217 | 215 |
| `forge-harness/tests` | 39 | 39 | 79 | 79 |
| `forge-harness-service/src` | 1 | 1 | 0 | 0 |
| `forge-harness-service/tests` | 39 | 39 | 185 | 185 |

### `forge-harness`

Paths group library tests by source module and integration tests by binary and module.

| Path | Attributes before | Cases before | Attributes after | Cases after |
|---|---:|---:|---:|---:|
| `src/agent` | 21 | 21 | 2 | 2 |
| `src/attachment` | 1 | 1 | 0 | 0 |
| `src/broker` | 146 | 146 | 37 | 37 |
| `src/buffer` | 77 | 77 | 11 | 11 |
| `src/checkpoint` | 1 | 1 | 0 | 0 |
| `src/checks` | 30 | 29 | 5 | 4 |
| `src/command` | 1 | 1 | 1 | 1 |
| `src/exchange` | 38 | 38 | 10 | 10 |
| `src/generation` | 2 | 2 | 0 | 0 |
| `src/input` | 26 | 26 | 2 | 2 |
| `src/markdown_math` | 1 | 1 | 1 | 1 |
| `src/permissions` | 14 | 13 | 3 | 2 |
| `src/plan` | 39 | 39 | 8 | 8 |
| `src/provider` | 74 | 74 | 25 | 25 |
| `src/question` | 11 | 11 | 3 | 3 |
| `src/service` | 264 | 275 | 50 | 50 |
| `src/session` | 2 | 2 | 0 | 0 |
| `src/settings` | 8 | 8 | 2 | 2 |
| `src/skill` | 1 | 1 | 1 | 1 |
| `src/storage` | 132 | 132 | 31 | 31 |
| `src/task` | 10 | 10 | 2 | 2 |
| `src/timeline` | 28 | 28 | 2 | 2 |
| `src/tools` | 37 | 37 | 12 | 12 |
| `src/workspace_lock` | 21 | 21 | 9 | 9 |
| `tests/behavior/agent` | 1 | 1 | 1 | 1 |
| `tests/behavior/approval` | 4 | 4 | 4 | 4 |
| `tests/behavior/broker` | 6 | 6 | 6 | 6 |
| `tests/behavior/coordination` | 0 | 0 | 3 | 3 |
| `tests/behavior/runtime` | 0 | 0 | 2 | 2 |
| `tests/behavior/settings` | 1 | 1 | 1 | 1 |
| `tests/behavior/trace` | 3 | 3 | 3 | 3 |
| `tests/permission_document` | 1 | 1 | 1 | 1 |
| `tests/state/history` | 4 | 4 | 4 | 4 |
| `tests/state/permission` | 1 | 1 | 1 | 1 |
| `tests/state/persistence` | 0 | 0 | 13 | 13 |
| `tests/state/plan` | 2 | 2 | 2 | 2 |
| `tests/state/presentation` | 5 | 5 | 5 | 5 |
| `tests/state/projection` | 0 | 0 | 22 | 22 |
| `tests/state/timeline` | 3 | 3 | 3 | 3 |
| `tests/state/transcript` | 8 | 8 | 8 | 8 |

### `forge-harness-service`

Paths group library tests by source module and integration tests by binary and module.

| Path | Attributes before | Cases before | Attributes after | Cases after |
|---|---:|---:|---:|---:|
| `src/tests` | 1 | 1 | 0 | 0 |
| `tests/service/cancellation` | 2 | 2 | 2 | 2 |
| `tests/service/checks` | 2 | 2 | 2 | 2 |
| `tests/service/composer` | 2 | 2 | 2 | 2 |
| `tests/service/coordination` | 0 | 0 | 24 | 24 |
| `tests/service/history` | 6 | 6 | 6 | 6 |
| `tests/service/input` | 3 | 3 | 3 | 3 |
| `tests/service/lifecycle` | 4 | 4 | 4 | 4 |
| `tests/service/owners` | 0 | 0 | 37 | 37 |
| `tests/service/persistence` | 0 | 0 | 6 | 6 |
| `tests/service/plan_review` | 4 | 4 | 4 | 4 |
| `tests/service/projection` | 0 | 0 | 5 | 5 |
| `tests/service/routing` | 7 | 7 | 5 | 5 |
| `tests/service/runtime` | 0 | 0 | 13 | 13 |
| `tests/service/settings` | 3 | 3 | 3 | 3 |
| `tests/service/startup` | 0 | 0 | 3 | 3 |
| `tests/service/tasks` | 6 | 6 | 6 | 6 |
| `tests/service/workflows` | 0 | 0 | 60 | 60 |

## Independent review

A different reviewer challenged each group's surviving library cases against the available public interfaces. The review notes describe the alternatives considered. The TSV files track original names, including changes made after review.

| Review | Library cases after review, including Unix | Examples of risks that still need direct observation |
|---|---:|---|
| [Runtime](runtime-review.md) | 53 | Lost wakeups, HTTP session replay, ambiguous access grants and operation cleanup |
| [Broker and agents](broker-review.md) | 39 | Late writes to the wrong turn and child settlement during restart |
| [Storage](storage-review.md) | 42 | Rejected transactions, lease lifetimes and history reads that silently hydrate an entire session |
| [Projection](projection-review.md) | 33 | Incremental rendering that diverges from a full projection and failures between capture and publication |
| [Service workflows](workflows-review.md) | 39 | A cursor invalidated during replay, a lost commit wakeup or premature task completion |
| [Owners](owners-review.md) | 11 | Late acknowledgements, cancelled steering and failed write barriers |

The 217 remaining attributes exceed the design target of fewer than 100. The ledger has 216 retained library cases, including six renamed during consolidation. The additional case, `recovery_retires_only_safe_journals_after_owner_exit`, combines three journal tests. Releasing a lease too early could delete a live operation's journal. The public workspace APIs do not let a test hold an independent journal reader across the exact collection and replay steps.

## Changes in coverage

The public suites use the service router, the provider fixture catalog and temporary stores. They reuse the existing service, behavior, state and history test binaries. The single-file permission document target stays separate. Some cases moved to the storage crate or share coverage with existing tests in `forge-exchange`, `forge-plan` and `forge-checkpoint`. The counts above cover only the two Harness crates.

The following situations have less direct coverage.

- Retry tests exercise eventual success and interruption. The six-attempt exhaustion scenario hung during collection. The exact exhausted budget and cancellation during backoff are no longer covered.
- Lease recovery, queue admission and cancellation tests exercise controlled boundaries. They no longer simulate competing processes, real lock contention, or saturation by sending large volumes of data.
- A cross-provider workflow checks that a live source stays usable and that a fork sends its handoff once. It omits the separate saved alternate-provider resume branch. The resource test checks rejected live edits and stable revisions, without racing an edit against a half-open adapter.
- Reopen coverage checks a new document epoch, the old document's rejection and the next delivered prompt. It omits a forced close failure during recovery. Startup failure uses an existing conversation with a committed checkpoint in place of a manually constructed failed exchange.
- Several cases now check a representative workflow. Combinations of exact wording, provider-specific formatting, delivery timestamps and artificially malformed intermediate states have fewer individual assertions. The individual rows document the cases removed.

Windows nextest discovery excludes two Unix-only symlink tests. They remain in source and in the review. No benchmark or compile-time comparison was part of this review.
