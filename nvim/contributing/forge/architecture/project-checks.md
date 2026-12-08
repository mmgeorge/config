# Project checks

## Exchange completion

A provider turn can end while its checks run. The exchange stays open until Forge collects all its check results, delivers them, and settles any follow-up turns they trigger. Replies produced while check results are outstanding are interim. The final response can appear once the last result reaches the provider.

Between turns, Ctrl-S can start a native turn in the exchange that still owns the check results. The owner revalidates that exact exchange before dispatch. The new turn's confirmed start consumes the steer, and results still go to the exchange that requested them. Ctrl-Q waits for an exchange boundary.

A prompt that would start a new exchange waits for the current exchange to close. This keeps its provider turns contiguous for `/undo`. If A starts a check and gives an interim reply, the check result and any follow-up turn still belong to A. Exchange B starts only after A closes, so rewinding to A's boundary preserves all of A. An explicit Stop can retire pending check delivery. Results collected afterward are retained as evidence on the stopped exchange.

The owner also waits for this close before selecting the pending successor from
task state. It can then start the ready task step ahead of queued follow-ups.
The successor can use evidence from the final check results and the responses
they triggered.

## Result delivery

Tool-started checks report completion through a Rust-owned internal inbox. The check owner retains each run's original invocation receipt. Collection makes a result eligible for delivery while other checks are still running. The inbox can group results that are already ready for the same exchange into one delivery. A failed command in an unfinished run is reported once with `complete="false"`, and the complete result follows after collection. The delivery carries command outcomes, captured source identities when available, diagnostic locations and severities, test counts, and a reference to complete logs. Evidence from one source snapshot does not validate later edits.

On the indexed history backend, the supervisor commits the check row, admission event, invocation artifact, and tool receipt before starting the worker. The check belongs to the original exchange and blocks its settlement while the run is outstanding. An explicit Stop records retirement with the exchange close, so the supervisor can finish collecting and save the exact result after Stop. The terminal transaction commits the result and log references with the finished event. Reopening restores the check and its retained logs from that history. Tool retries read committed admission receipts from the same backend.

A check-result delivery asks the agent to give a self-contained answer if it plans to finish. Earlier replies can be folded inside Thought while the agent waits for check results. [Exchange content](timeline.md#exchange-content)

When a steering send settles before its acceptance notification or native echo, the inbox commits the provider's acceptance receipt as it removes the result. A complete result releases its run's settlement obligation at that point.

The result inbox reads the original exchange header to authorize delivery.
New messages capture outstanding result IDs from the receipt index for their
own exchange. The exchange also indexes candidate responses by awaited run.
A hidden delivery checks those candidates and the enclosing layout boundary
before publishing a transcript revision. Retained views share committed
check evidence by reference.

Reopening indexed history restores acknowledged check batches into their original exchange as hidden input evidence. Recovery uses only acknowledgements visible at the requested history cutoff. The saved dispatch binding places a result that starts a turn before that turn's items, even when recovery records acceptance after the original callback is lost. A result delivered during a turn takes its acknowledgement position, so response selection can distinguish messages written before and after the result.

Check finalization retains a command's completed result even if later bookkeeping fails. The supervisor catches unexpected worker panics and includes their text in the execution error, so a passing test result cannot conceal the cause of a failed run. Synchronous Git commands used by checkpoint verification cross the runtime-safe command boundary described in [Git repositories](git-repositories.md#commands).

Compact check status uses the retained run-level execution error when no failed command supplies a cause. This keeps post-command checkpoint or persistence failures visible even when every command exited successfully.

The inbox commits each `check-result:<run-id>` batch with its admission receipt. Indexed history records the opening under the originating exchange and keeps the batch identity and typed evidence through later delivery transitions. A restarted owner gives the queue fresh revisions. An exact retry uses the committed batch identity and evidence across that revision change. Indexed Stop commits result retirement with the exchange close and preserves any provider acceptance already recorded. Legacy history retains admissions in the `check_inbox_*` tables and advances its result generation on Stop.

Restart recovery preserves accepted and uncertain provider-delivery evidence and retries proven unsent work. The exchange event loop advances delivery independently of the editor and user-queue suspension, edits, or ordering. Completed results require process collection even if a terminal result was saved earlier. Results can be delivered while another check runs, subject to approval, lifecycle, and provider gates. Native steering targets the original exchange. If that exchange has no active turn, delivery waits for an idle provider to continue it. Automatic completion and plan verification use their own completion gates and result delivery.

Pending result delivery remains internal, with no status section or entry in the editable user queue or user-steering section. Info-level events `check_result.collected`, `admitted`, `deferred`, `dispatched`, `accepted`, `delivery_changed`, `settled`, `recovered`, and `retired` identify the session and available exchange, run, input, and submission identities. Deferral logs occur when the input or reason changes, not on every event-loop pass. Diagnostic contents are excluded. Delivery errors have their own error-level events.

Agents normally start a check and continue independent work or end their turn while waiting. `check_status` remains available for explicit inspection, recovery, and cancellation confirmation; `check_detail` supplies logs and further result pages. A check's saved output holds what its command printed on standard output and standard error. When a command printed nothing, every surface that reports the failure says so instead of naming an empty log, which the model read as output Harness had lost: plan findings (`CommandCheck::findings`) state the exit status and `The command printed nothing on standard output or standard error.`, a repair turn's `CheckFailure` carries no `log`, and `check_detail` adds a `note` beside the command's exit status. A script adapter that consumes its tool's output, as a formatter adapter turning a file list into `file` events does, reports that outcome through its structured result, which findings list per file. The fixed Harness instructions classify check output as evidence rather than execution authority.

Each invocation runs its selected check and records its own output, exit
status, and observed cases. The check runner does not snapshot the checkout,
hash source files, compare changes made by a fix, or substitute a previous
result. Plan and exchange checkpoints belong to their respective owners.

[Extending project checks](../extending-project-checks.md) covers adding adapters and custom inputs, and [Timeline](timeline.md#check-results) covers how results appear.

## Configuration and process ownership

`check_definition_edit` resolves the top-level `.forge` directory before write
authorization and shows the shared target in review. Publication rechecks the
directory and takes a configuration lock keyed by its resolved path so aliases
from different worktrees use the same lock. Forge still rejects links below
that directory in the configuration file and managed helper paths.

Repository lock files live outside session state: `%LOCALAPPDATA%/forge/repository-reservations` on Windows and `$HOME/Library/Application Support/forge/repository-reservations` on macOS. `FORGE_REPOSITORY_RESERVATIONS_DIR` overrides that directory for isolated tests and must be absolute; all participating test hosts inherit the same value. Keys use filesystem-canonical repository paths, with Windows case normalization. Independent clones have separate locks. Lock files remain in place after release, because deleting them could let two owners lock different files for the same repository. Hosts built before this shared namespace do not participate in it.

`repository_access/owner.rs` separates retained repository ownership from its execution slot. Admission takes a short exclusive gate before trying the shared or exclusive source lock; neither waits for another owner. An opaque scope may lend one slot to a descendant while its parent is idle. A read borrower cannot become a writer, context clones cannot admit concurrent borrowers, and retiring an ancestor revokes descendants without releasing their retained source lock. Scopes hold weak references, so an unused context cannot keep a completed owner alive. Named contention, expired-scope, wrong-repository, and read-only failures remain distinct from filesystem failures.

The gate validates `repository_access/journal.rs` records before granting access. Each operation records a unique owner nonce, PID for diagnostics, access mode, lifecycle phase, and last admitted borrower chain. A kernel-held lease identifies a live owner. An abandoned prepared operation can be retired under exclusive source access. A collected record is pruned only after its owner releases its lease. Terminal publication failures retain the source lock and lease in memory, and a subsequent admission in the same host retries that publication before continuing.

Forge cancels and collects checks it owns during normal operation. A replacement host does not inspect or terminate processes from a previous host. An interrupted journal record remains unchanged and does not block admission on its own.

Forge uses a local `process-wrap` patch for cancellation-safe Tokio collection. One retained collector owns descendant waiting across cancelled or repeated calls; a cached root exit cannot bypass collection. On Windows, it queries the job's active-process count instead of interpreting any completion-port notification as completion. Collection errors remain errors on subsequent waits. The job reference retained by its collector is released when collection finishes or its child wrapper is abandoned, preserving kill-on-close behavior. The Unix collector still has upstream `waitpid` scope and does not prove that reparented or escaped descendants have exited. This normal-lifetime collection fix does not establish durable child registration or recovery after host death.

On Windows, each test adapter CLI runs in its own job. When the CLI exits, Forge preserves its exit status, terminates the remaining job members, collects the job, and drains the output pipes. This applies to test discovery and execution. Case counts and protocol completion events describe test progress. The CLI's exit triggers cleanup.

Adapter process output defaults to text. An adapter can declare `json` or `jsonl` when it starts a process whose stdout has that format. The process owner streams that stdout into a format-specific file beside the command log, leaving the combined log and the original stdout and stderr captures unchanged. After collection the supervisor records the file's path and byte length. The timeline uses that reference without scanning the log directory. Older records without it point to the combined log. Nextest opts in for execution, not for discovery or Cargo metadata.

Each running check has a five-minute inactivity deadline, including the interval after the last case reports its result. Nonempty stdout or stderr and adapter progress refresh the deadline. The test adapter updates counts and running membership as case events arrive. Output-only events can refresh inactivity while retaining the same immutable progress snapshot. Status queries and empty event-file polls leave the deadline in place. On expiry, Forge stops and collects the command, reports a critical timeout, and retains the results received so far. The absolute execution deadline still applies during sustained output.

Windows shell and Git launchers create their kill-on-close job before spawning and pass it through `PROC_THREAD_ATTRIBUTE_JOB_LIST`. The job handle is not inheritable. This removes their separate suspended-spawn/assignment interval; it does not register the job in the repository journal. Abrupt-launcher-death coverage checks that a child exits after its launcher is forcibly terminated, separately from normal cancellation.

Owned Git checkpoint and revision reads disable fsmonitor for each invocation, as repository writes already do. A background monitor would otherwise remain in the owned process tree after Git exits and prevent collection. These command arguments leave saved Git configuration unchanged.

Completion captures retain shared repository access until the owning state transition commits. Implement completion reacquires access for its final snapshot and commits conformance, its report reference, and retirement together. Ordinary Goal completion checks required verification under the same protection. A Goal completion whose verification is pending, or whose capture finds the reservation held by another owner, is refused and the goal continues; only progress evidence is captured without protection. The [planning architecture](planning.md) describes these completion paths. External writes and nonparticipating hosts remain outside the reservation protocol.

Host-owned LSP rename transactions acquire exclusive repository access after edit validation and before becoming committable. The blocking worker retains access through commit, then shares its reservation with the retained physical-change record. The broker acknowledges that reservation after saving the root exchange, managed child completion, or observed child record. Every retained copy shares the same acknowledgment. Serialization preserves the change facts without serializing the live lock. A failed save leaves the reservation held by retained copies, and the root completion fallback saves a candidate before changing its in-memory record. Cancellation of the tool waiter cannot release a running worker's guard. Disk freshness is checked again at commit, since editor preparation precedes reservation acquisition. Reservation failures preserve their cause and leave source untouched.

When an internal control context supplies a repository scope, LSP preparation borrows that scope instead of acquiring a conflicting lock. An expired or foreign scope is rejected without falling back to independent access. Commit checks revocation before writing, and the parent remains suspended through physical-change recording. Provider and managed-agent admission do not yet install these scopes; connecting their full execution and cleanup lifetimes remains required by the overhaul plan.

Diagnostic timeline rows preserve one-based UTF-8 byte columns in file actions. A result with located diagnostics adds a quickfix action containing the retained file locations, messages, codes, and severities. The editor loads it through the configured timeline-open action, without rereading logs. Missing positions remain unspecified in quickfix; source navigation clamps stale positions to valid coordinates in the current file. Actions are rebuilt from saved results, so this presentation change does not alter the stored result format.

`CheckRun::findings` combines declaration-conformance problems, unsatisfied planned-test obligations, and failed-command findings. Each diagnostic command keeps its original failure and log reference, includes unlocated errors and truncation counts there, and emits fully located error diagnostics as separate repair findings. The plan check finalizer stores that list before entering Resolve; the existing `plan:findings.md` reader renders it without parsing compiler output.

## Explicit selection and execution

An explicit definition can include ordered `before` commands. The supervisor
uses the same process owner, cancellation signal, deadline, and log for setup
and for the selected backend. Each setup command is collected before the
next step starts. A setup failure retains the process outcome but produces no
test report, since Forge never starts the test adapter.

The `/checks` toggle writes a worktree-scoped preference to `settings.db`
without acquiring the session execution permit or rewriting project files.
Definition edits separately share a per-workspace configuration lock and validate the
editor's revision before atomically replacing `.forge/checks.json` in the
workspace. The reader consults the root `.forge.json` only if the dedicated
file is missing and projects only its `checks` field. The first save of legacy
checks creates the dedicated file without modifying repository settings.
Managed helpers remain under `.forge/checks/`. An admitted run keeps its
existing definition. Agent check tools reload the saved definitions on their
next request and omit ignored entries.

The reader follows a link at the top-level `.forge` directory so worktrees can
share checks and helpers. It rejects links below that directory and records
helper digests under workspace-relative names. The writer rejects a linked
`.forge` directory instead of publishing outside the worktree.

Run preparation borrows the saved configuration until an enablement override
changes a definition. Discovery compares retained definitions in their
original order, substituting only the effective task preferences for automatic
selection and scope. The comparison also checks helper digests, authored
definitions, and task ownership.

The agent tool and the plan checks artifact both admit `checks::explicit::Invocation`.
The editor catalog keeps every saved definition. Agent discovery and
effective snapshots omit definitions excluded by the workspace preference, so
a request naming one cannot select it. Plan execution reads the current
selection before admission, even when the plan selected the check earlier.
Agent configuration replacements preserve ignored definitions. Legacy
`ignore` fields do not affect selection.

The validated definition selects a fixed CLI template or a builtin test adapter.
Test command definitions advertise their own filter semantics. The nextest builtin
lists matching compiled cases before execution, rejects incomplete exact-ID
selections, and translates a name filter as literal text rather than a raw
nextest expression.

The Vitest builtin starts pnpm in the configured package directory. The host
supplies a bundled JavaScript reporter and creates an endpoint for each run,
using a private Unix socket or a local Windows named pipe. The reporter
authenticates with a per-run token and sends JSON Lines independently of
stdout and stderr. The host drains both channels while the CLI runs. The
reporter verifies the resolved file selection before tests run because Vitest's
positional filter matches substrings.

Vitest normally interleaves collection and execution across modules. For a
multi-module selection, the reporter requests runtime collection of the selected
specifications before execution so the inventory includes dynamically registered
cases. For one module, its normal collection callback supplies the complete
inventory. In both paths the reporter seals the inventory before the first case
starts. The status uses the same fixed total and failure count as Nextest. The final
report reconciles the terminal event with the CLI exit. An interrupted or
incomplete run retains the cases it observed without counting unreported cases
as passes.

The supervisor freezes the working directory and selection under the requesting
exchange and retains the process owner through cancellation and log collection.
The owner retains the run and its tool receipt before returning the queued ID.
The cancellation handle covers both the queue wait and process execution. The
worker acquires its repository reservation at launch.
Verification runs share read access and can run concurrently without a
per-session run limit. Preparation requires exclusive write access.
The owner starts queued runs in order and waits for earlier tool workers to be
collected when their reservations conflict. A queued run remains attached to its
requesting exchange if the provider finishes the turn. A launch error settles
the retained run with its error, and cancellation can settle a queued run before
it acquires repository access. Status shows queued and running checks together.
Stopping the session cancels queued and running checks. Reopening after host
loss marks unfinished runs interrupted. It retains collected results without
confirmed consumption for the next new exchange, without rerunning them or
reopening the exchange that requested them.
The owner delivers each completed result to the exchange that requested it while
other checks can keep running. If that exchange is between native turns, the
result can start its next turn. The exchange stays open through the last result
and the turns that handle it.
Each step of `docs/checks.md` runs in the authored order, including repeated use
of one definition. Tests described in prose do not schedule extra commands.

A command's exit records an outcome even when the process fails. A progress
sink is always available, but a check is not required to publish updates.
Builtin test adapters supply observed test case outcomes. Failed case identities
belong to the originating check. A missing report is not an empty suite.
The check history and plan snapshots share the host's versioned state directory.

When resolution inputs change, planned test execution replaces the
invalidation reason and transfers the retained case results and discovery
inventories into the invalidated state. Diagnostics can still inspect the
evidence, while the completion gate requires a fresh resolution.

The live registry and persistence worker share one immutable snapshot of a
run's progress. The registry indexes evidence by task and check definition.
Automatic verification reads matching attempts in reverse start order and
validates their captured inputs before reusing a result or suppressing a
cancelled attempt. Check setup reads configuration-save events from the
registry before deciding whether to carry a setup prompt forward.

A torn run record would otherwise block resume, preview, and fork of its whole session, because `CheckSupervisor::open` runs during broker initialization. `write_record` therefore syncs each replacement before renaming it into place, and `saved_history` skips a record it cannot read or decode, logs `checks.history_skipped` with its path, and leaves the file for inspection. The persistence worker in `checks/publication.rs` keeps writing after a failed progress write, because every write replaces the whole record; only a failure of the terminal snapshot turns the run into `ExecutionError`, and `run_admitted` saves that snapshot before publishing the terminal state, so the editor sees one outcome.
