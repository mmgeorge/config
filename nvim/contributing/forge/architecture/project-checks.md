# Project checks

## Exchange completion

A provider turn can end while its checks run. The exchange stays open until Forge collects all its check results, delivers them, and settles any follow-up turns they trigger, or a terminal failure closes it. Replies produced while check results are outstanding are interim. If a completed or failed exchange has no eligible response, Forge displays the latest completed interim answer and saves that selection with the exchange summary. Ordinary progress commentary stays in Thought, and check outcomes and provider errors remain separate.

Between turns, Ctrl-S can start a native turn in the exchange that still owns the check results. The owner revalidates that exact exchange before dispatch. The new turn's confirmed start consumes the steer, and results still go to the exchange that requested them. Ctrl-Q waits for an exchange boundary.

A prompt that would start a new exchange waits for the current exchange to close. This keeps its provider turns contiguous for `/undo`. If A starts a check and gives an interim reply, the check result and any follow-up turn still belong to A. Exchange B starts only after A closes, so rewinding to A's boundary preserves all of A. An explicit Stop removes pending check delivery for that exchange and then requests cancellation of its unfinished runs. Stop and result publication use the same check owner lock. Results collected afterward are retained as evidence on the stopped exchange.

Automatic checks use the current exchange and its planning task in memory to authorize the result and any follow-up. An editor-requested check on saved history uses the addressed saved exchange.

`forge_exchange::checks::completion` projects collected evidence into the provider's result message. `forge_harness_storage::check` commits the result artifact and any pending message in one transaction. Harness supplies the summary refresh for an exchange that has already closed and publishes pending input after commit.

Check discovery and review retain the setup step on the owning exchange. A replacement owner can carry that step into a new ordinary exchange until this session records a matching configuration publication. Stop ends the stopped exchange's setup obligation.

The owner also waits for this close before selecting the pending successor from
task state. It can then start the ready task step ahead of queued follow-ups.
The successor can use evidence from the final check results and the responses
they triggered.

## Result delivery

The supervisor commits the check row, invocation artifact, and tool admission receipt before starting the worker. The run stays attached to that exchange while the worker collects results. The live owner uses the admitted check identity for lifecycle updates and the in-memory run to update the timeline. Tool retries read the original admission at its saved identity.

A worker can report newly collected failures while other commands in the run are still executing. The same transaction saves the finished command's structured finding and queues a typed result with `complete=false`. Final collection commits the terminal state, structured evidence, and the complete pending message together. Results include command outcomes, source identities when available, diagnostic locations and severities, and test counts. They certify the recorded source snapshot only.

The recipient uses its committed inbox to steer the active turn or start another turn in the live exchange that owns the check. Results can reach the provider while other checks run, subject to the provider's input, lifecycle, and approval gates. Forge removes a pending row after positive provider acceptance. Acceptance of a complete result releases the run's remaining obligation, so later agent replies can become the final answer. The inbox runs independently of the editable user queue. [Exchange content](timeline.md#exchange-content)

Stop removes the pending messages for the addressed exchange. A worker that collects afterward saves its result under the original check. Replacement owners retain committed findings and mark unfinished commands interrupted. They load eligible pending inputs once by recipient and can send them with a new exchange. A crash between provider acceptance and deletion can repeat that input.

Check finalization retains a command's result when later bookkeeping fails. The supervisor records unexpected worker panics as execution errors. Compact status uses the run-level error when no command failed, so post-command checkpoint and persistence failures stay visible. Synchronous Git commands for checkpoint verification use the runtime-safe command boundary. [Git repositories](git-repositories.md#commands)

Agents normally start a check and continue independent work or end their turn while waiting. `check_status` reports live progress and confirms cancellation. `check_detail` pages through structured evidence and the session owner's live capture of stdout, stderr, and per-test logs. The owner retains the capture after the run finishes, until it releases the run. History reopened by a replacement owner retains the structured evidence. A command that produced no output reports that fact next to its exit status. The fixed Harness instructions classify check output as evidence.

Each invocation records its selected command outcomes and observed cases.
Plan and exchange checkpoints belong to their respective owners.

[Extending project checks](../extending-project-checks.md) covers adding adapters and custom inputs, and [Timeline](timeline.md#check-results) covers how results appear.

## Configuration and process ownership

`forge-checks` validates definitions, commands and adapter options, computes
snapshot digests, and selects checks from the supplied changes. Harness reads
worktree exclusions, captures task preferences and translates plans into preview
inputs. Selection and preview never construct a runner.

The interactive session runtime supplies a `CheckCommandExecutor` for configured
commands and their setup steps. The host uses `LocalCheckCommands` to launch
them through the supervisor's `AdapterProcesses`. Service tests supply a
channel-backed executor that can observe cancellation and delay collection
independently. The supervisor still owns admission, result persistence and
delivery. Builtin adapters retain their own execution paths.

`forge-check-adapters` builds the selected runner and owns discovery, progress
decoding and inactivity tracking. It uses `forge-process` to launch and collect
processes under the owner supplied by Harness. It writes to the live byte
capture in `forge-checks`, which display readers can borrow without loading a runner. Case output uses
`forge-stream` to share immutable chunks with retained snapshots. Harness
matches resident runs, commands and cases before restoring transient captures.
Saved evidence alone cannot restore the live bytes.

The adapter validates each incoming event before building the test, diagnostic
or formatter result defined in `forge_checks::results`. These records keep
source coordinates, omitted counts, coverage and process outcomes together.
`forge_exchange::checks::CheckRun` retains them with the planned selections
and verifies their relationships when decoding a saved run. Harness compares
the captured inputs with live definitions and task preferences before it
accepts further evidence.

`forge_exchange::checks::facts::CheckRunFacts` captures the counts, timings
and diagnostics used in collapsed check groups. Storage writes those facts
with the run. `forge-transcript` composes the heading and case rows from the
same measurements for live and reopened details.

The check definition resolves its serial group for both scheduling and
`check_definition_list`. Rust builds, checks, Clippy and nextest share the
`cargo` queue by default. Formatting has no implicit group.
An explicit group takes precedence. Saved definitions retain the authored fields.

An explicit agent invocation can select another workspace without opening a
session there. Harness checks read access to that workspace and its catalog
paths. It checks write authorization and reviews the saved invocation in Ask
mode before admitting external work, since even a verification command can
write. External runs do not participate in Harness tasks or attest to the
session workspace's source.

The requesting exchange still owns the queue entry, cancellation, and result
delivery. The run retains the canonical target root for selection binding,
configuration revalidation, serial-group scheduling, repository reservation,
and command execution. A tool-call retry must match the target as well as the
check, operation, and selector. The timeline groups attempts by workspace
before resolving source links so relative paths use the run that produced them.

The session owner registers each accepted tool run against the serial groups
in its frozen definitions. A newly admitted tool call supersedes a matching
queued or running request in that session by workspace and normalized request.
The owner keeps the old run until collection and blocks matching replacements
even for ungrouped commands. Retries resolve their receipt before this step.
The host keeps FIFO tickets keyed by workspace and group name, using the Cargo
target directory for the `cargo` group. The key accounts for member manifests,
target directory environment overrides and local Cargo configuration.
A batch registers all its groups under one lock. Session queues
retain the requests and publish waiting status. A blocked verifier can yield
to unrelated verifiers, while a source preparation remains a barrier.

Only the head of every requested group can launch. The supervisor transfers
the ticket into the worker before running setup and releases it after process
collection and result publication. Dropping a queued ticket or failing to
launch also releases the place and wakes the next session. Group admission
precedes repository access so waiting checks hold no source reservation.

A standalone nextest invocation with the implicit group releases its ticket
after the archive process completes. It retains the source reservation and
executes each filter group from a private extraction. Runs on the same target
share a semaphore sized from the default nextest profile or CPU parallelism.
One run reserves at most half the workers rounded up, bounded by its case
count. Cancellation and the execution deadline still apply while waiting.
An explicit serial group or a batch keeps its ticket through collection.

`check_definition_edit` resolves the top-level `.forge` directory before write
authorization and shows the shared target in review. Publication rechecks the
directory and takes a configuration lock keyed by its resolved path so aliases
from different worktrees use the same lock. Forge still rejects links below
that directory in the configuration file and managed helper paths.

Repository lock files live outside session state: `%LOCALAPPDATA%/forge/repository-reservations` on Windows and `$HOME/Library/Application Support/forge/repository-reservations` on macOS. `FORGE_REPOSITORY_RESERVATIONS_DIR` overrides that directory for isolated tests and must be absolute; all participating test hosts inherit the same value. Keys use filesystem-canonical repository paths, with Windows case normalization. Independent clones have separate locks. Lock files remain in place after release, because deleting them could let two owners lock different files for the same repository. Hosts built before this shared namespace do not participate in it.

`workspace_lock/owner.rs` separates retained repository ownership from its execution slot. Admission takes a short exclusive gate before trying the shared or exclusive source lock; neither waits for another owner. An opaque scope may lend one slot to a descendant while its parent is idle. A read borrower cannot become a writer, context clones cannot admit concurrent borrowers, and retiring an ancestor revokes descendants without releasing their retained source lock. Scopes hold weak references, so an unused context cannot keep a completed owner alive. Named contention, expired-scope, wrong-repository, and read-only failures remain distinct from filesystem failures.

The gate validates `workspace_lock/journal.rs` records before granting access. Each operation records a unique owner nonce, PID for diagnostics, access mode, lifecycle phase, and last admitted borrower chain. A kernel-held lease identifies a live owner. An abandoned prepared operation can be retired under exclusive source access. A collected record is pruned only after its owner releases its lease. Terminal publication failures retain the source lock and lease in memory, and a subsequent admission in the same host retries that publication before continuing.

Forge cancels and collects checks it owns during normal operation. A replacement host does not inspect or terminate processes from a previous host. An interrupted journal record remains unchanged and does not block admission on its own.

Forge uses a local `process-wrap` patch for cancellation-safe Tokio collection. One retained collector owns descendant waiting across cancelled or repeated calls; a cached root exit cannot bypass collection. On Windows, it queries the job's active-process count instead of interpreting any completion-port notification as completion. Collection errors remain errors on subsequent waits. The job reference retained by its collector is released when collection finishes or its child wrapper is abandoned, preserving kill-on-close behavior. The Unix collector still has upstream `waitpid` scope and does not prove that reparented or escaped descendants have exited. This normal-lifetime collection fix does not establish durable child registration or recovery after host death.

On Windows, each check adapter CLI runs in its own job. When the CLI exits, Forge preserves its exit status, terminates the remaining job members, collects the job, and drains the output pipes. This applies to saved commands, setup, discovery and execution. A helper that inherits an output pipe cannot hold the check open after the CLI exits. Commands must wait for any child work they require before returning.

Adapter process output defaults to text. An adapter can declare `json` or `jsonl` for its stdout. The live capture keeps the stdout format alongside the raw streams so the timeline can format an expanded preview. Nextest declares JSONL for execution.

The `forge-test` setup installs a `CheckCommandExecutor` before opening a session. Declare commands with `Test::new().checks(["first", "second"])` and await `test.checks.started("first")` to select one by name. The fixture buffers other arrivals. The test controls command exit independently of cancellation while the supervisor owns admission, collection and delivery.

Each running check has a five-minute inactivity deadline, including the interval after the last case reports its result. Nonempty stdout or stderr and adapter progress refresh the deadline. The test adapter updates counts and running membership as case events arrive. Output-only events can refresh inactivity while retaining the same immutable progress snapshot. Status queries and empty event-file polls leave the deadline in place. On expiry, Forge stops and collects the command, reports a critical timeout, and retains the results received so far. The absolute execution deadline still applies during sustained output.

Windows shell and Git launchers create their kill-on-close job before spawning and pass it through `PROC_THREAD_ATTRIBUTE_JOB_LIST`. The job handle is not inheritable. This removes their separate suspended-spawn/assignment interval; it does not register the job in the repository journal. Abrupt-launcher-death coverage checks that a child exits after its launcher is forcibly terminated, separately from normal cancellation.

Owned Git checkpoint and revision reads disable fsmonitor for each invocation, as repository writes already do. A background monitor would otherwise remain in the owned process tree after Git exits and prevent collection. These command arguments leave saved Git configuration unchanged.

Completion captures retain shared repository access until the owning state transition commits. Implement completion reacquires access for its final snapshot and commits conformance, its report reference, and retirement together. Ordinary Goal completion checks required verification under the same protection. A Goal completion whose verification is pending, or whose capture finds the reservation held by another owner, is refused and the goal continues; only progress evidence is captured without protection. The [planning architecture](planning.md) describes these completion paths. External writes and nonparticipating hosts remain outside the reservation protocol.

Host-owned LSP rename transactions acquire exclusive repository access after edit validation and before becoming committable. The blocking worker retains access through commit, then shares its reservation with the retained physical-change record. The broker acknowledges that reservation after saving the root exchange, managed child completion, or observed child record. Every retained copy shares the same acknowledgment. Serialization preserves the change facts without serializing the live lock. A failed save leaves the reservation held by retained copies, and the root completion fallback saves a candidate before changing its in-memory record. Cancellation of the tool waiter cannot release a running worker's guard. Disk freshness is checked again at commit, since editor preparation precedes reservation acquisition. Reservation failures preserve their cause and leave source untouched.

When an internal control context supplies a repository scope, LSP preparation borrows that scope instead of acquiring a conflicting lock. An expired or foreign scope is rejected without falling back to independent access. Commit checks revocation before writing, and the parent remains suspended through physical-change recording. Provider and managed-agent admission do not yet install these scopes; connecting their full execution and cleanup lifetimes remains required by the overhaul plan.

Each check category lists runs in execution order. Run numbers restart for each definition. The run owns its diagnostic groups and output. Diagnostic file actions preserve one-based UTF-8 byte columns. The editor clamps stale positions to valid coordinates in the current file. The host rebuilds actions from saved results.

`CheckRun::findings` combines declaration-conformance problems, unsatisfied planned-test obligations, and failed-command findings. Each diagnostic command keeps its original failure, unlocated errors, and truncation counts, and emits fully located error diagnostics as separate repair findings. The plan check finalizer stores that list before entering Resolve; the existing `plan:findings.md` reader renders it without parsing compiler output.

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
A successful definition edit writes only supported check fields, dropping
obsolete `ignore` markers and unknown top-level properties. The revision
covers the original dedicated file, including fields the writer will drop,
so an intervening edit still invalidates a stale request.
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

Live definitions and saved snapshots derive scope from the same adapter rule.
Cargo build, check and Clippy use the configured targets by default. Test
adapters select tests, while Rust formatting and other script adapters use paths.

The agent tool and the plan checks artifact both admit `checks::explicit::Invocation`.
The editor catalog keeps every saved definition. Agent discovery and
effective snapshots omit definitions excluded by the workspace preference, so
a request naming one cannot select it. Plan execution reads the current
selection before admission, even when the plan selected the check earlier.
Agent configuration replacements preserve ignored definitions. Legacy
`ignore` fields do not affect selection.

The validated definition selects a fixed CLI template or a builtin adapter.
Build, check, Clippy and Nextest share the Cargo message decoder. The
`rust-lint` definition routes verification and source preparation to the
same Clippy adapter. Only explicit `fix` requests apply suggestions. An artifact
identifies the latest completed package. Fresh artifacts can supply a binary
path without suggesting new compilation. The process owner retains raw output
separately from the phase and package displayed in status.

The saved Cargo options supply the same package and target arguments to
previews and execution. Fixed package lists and workspace exclusions disable
the package selector so a request cannot override them. The explicit formatter
passes file selections to the existing format adapter and retains its file
statuses. A successful rustfmt process can still report unformatted files
and fail verification.

For package-scoped formatting, the adapter resolves member manifests and
editions through offline Cargo metadata. Cargo can follow module paths into
another crate, so the adapter first asks Cargo to list differences without
writing source. It verifies every path against its nearest manifest before
applying any changes. Single-file requests skip Cargo target discovery.
Both paths apply changes through rustfmt with child traversal disabled.

Category sinks share diagnostic validation, counting and retention. Each
finding owns its related locations, notes and grouped edits. These details
do not increase the finding count. Completion selects distinct findings for
the agent summary, showing errors before warnings and including warnings
on success. Structured detail pages preserve retained occurrences.
Nextest keeps compiler diagnostics alongside case results so discovery can
fail before any case runs.

File and filter selectors each accept one of two field shapes. The catalog
advertises plural fields separately for nextest and Vitest name filters and
for Vitest and rustfmt paths. Command mappings only bind singular fields.
The builtin test adapters match case-sensitive literal substrings against
full test names and check every term before running the union once.

Test command definitions advertise their own filter semantics. The nextest builtin
lists eligible cases by binary and matches exact IDs, module prefixes and
literal name substrings against that list. The same list supplies unselected
siblings when Forge compresses the execution filter. It rejects missing exact
IDs before running any case. Only fully selected modules or binaries can share
a predicate. Source lookup visits only binaries with matches.

Cargo metadata maps each binary ID to its owning package. In workspaces that
enable `workspace.metadata.forge.package-scoped-nextest`, a single package
selection uses `--package` for both list and run. Library-only IDs also use
`--lib`. These commands request workspace feature unification through Cargo’s
`--config` so normal host builds keep their own dependency features.
Mixed packages, unknown owners, affected paths, name filters and
explicit build or feature overrides retain workspace builds. Nextest still
controls eligibility through the configured profile.

The Vitest builtin starts pnpm in the configured package directory. The host
supplies a bundled JavaScript reporter and creates an endpoint for each run,
using a private Unix socket or a local Windows named pipe. The reporter
authenticates with a per-run token and sends JSON Lines independently of
stdout and stderr. The host drains both channels while the CLI runs. The
reporter matches confined absolute paths to configured test specifications
before execution. All projects for each exact file remain selected.

Exact Vitest requests use a bundled Node entry point in the same package
context. It collects test modules, validates every requested reporter ID or name filter,
and creates one specification per selected module with Vitest's `testIds`.
The reporter reuses that collection and publishes only selected cases.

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
The owner starts eligible verifiers in group order and waits for earlier tool
workers to be collected before preparation. A queued run remains attached to its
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

The live registry owns each run's progress and sends display updates from memory. The registry indexes evidence by task and check definition.
Automatic verification reads matching attempts in reverse start order and
validates their captured inputs before reusing a result or suppressing a
cancelled attempt. Check setup reads configuration-save events from the
registry before deciding whether to carry a setup prompt forward.

A torn run record would otherwise block resume, preview, and fork of its whole session, because `CheckSupervisor::open` runs during broker initialization. `write_record` therefore syncs each replacement before renaming it into place, and `saved_history` skips a record it cannot read or decode, logs `checks.history_skipped` with its path, and leaves the file for inspection. `run_admitted` saves the terminal record before publishing the terminal state. A failed terminal write surfaces as an execution error.
