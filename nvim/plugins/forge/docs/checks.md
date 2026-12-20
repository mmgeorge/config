# Project checks

An exchange stays open while its checks run and while the agent handles their
results. You may see an interim reply while checks are pending. If the exchange
completes or fails without a newer final answer, Forge shows the last complete
interim reply alongside the check results and any provider error. A queued prompt
can start the next exchange once the current one closes, so `/undo` has one
boundary between exchanges.

## Explicit checks

Configure `.forge/checks.json` at the workspace root with a `checks` list. Each definition names one
`command` or `builtin`. Command definitions list literal argv for each supported
operation and selector. Forge captures stdout, stderr, and exit status. A
repository command does not need to implement a Forge event protocol.

Expand `Log` to see up to 100 lines. Press `Enter` on the heading or preview
to open the full live log. Forge formats and highlights JSON and JSONL previews,
including Nextest's execution output. `check_detail` can read stdout, stderr,
the combined stream, and per-test output from the live capture.

The session owner keeps raw logs in memory for as long as it retains the run,
including after the check finishes. Reopened history shows the check verdict,
exit status, diagnostics, and test outcomes.

Use `check_definition_list` for supported operations and selectors and
`check_definition_details({check})` for the working directory and argv template.
Start one invocation with:

```json
{"check":"rust-format","operation":"check","select":{"type":"file","path":"nvim/plugins/forge/rust/src/lib.rs"}}
```

`all`, `file`, `package`, `case`, and `filter` are separate selectors.
When the catalog lists the same selector twice, each entry describes an
alternative. Supply either `path` or `paths` for files and either `filter`
or `filters` for names. Lists must contain at least one value. Custom
commands retain their single `{path}` and `{filter}` arguments. Before
using `filter`, look up the check with `check_definition_list` or
`check_definition_details` and read its `operations.run` filter description.
One check might match paths while another matches test names. Forge rejects an
unsupported combination without widening it. Only a declared `fix` operation can
apply format or lint fixes. There is no change-triggered scheduling, discovery
tool, or automatic retry. Saved automatic-check and timing preferences are
accepted but ignored.

### Checks in another workspace

Pass an absolute `workspace` root to `check_definition_list`,
`check_definition_details`, or `check_run`. Omit it to use the current session’s
workspace. The target supplies the check definitions, working directories,
and file selector paths.

```json
{"workspace":"/path/to/other-project","check":"rust-format","operation":"check","select":{"type":"file","path":"src/lib.rs"}}
```

Forge checks read access before inspecting the target catalog. Running a check
in another workspace is available in ordinary chat and requires write
authorization, even for `check` or `run`. Saved commands may run setup steps
or write build artifacts. Ask mode reviews the selected invocation before it
is queued, and Deny mode refuses cross-workspace execution.

The calling session keeps the run ID, results, and cancellation controls. Use
`check_status`, `check_detail`, or `check_cancel` with that ID as usual.
`check_detail` includes the execution workspace. Changes made in the target
workspace are outside the calling session’s workspace checkpoint.
`check_definition_edit` and `/checks` still operate on the session workspace.

### Queue and results

Forge admits `check_run` requests in the order the session receives them, without
adding prerequisites. Consecutive verification runs can overlap. A `fix` waits
for earlier tool checks to finish, and later checks wait for the fix. Each call
returns its run ID as soon as Forge accepts the request into the queue.
`check_list` includes queued and running checks. Use `check_status` to inspect
the run, `check_cancel` to cancel it while it is queued or running, and
`check_detail` to inspect the collected result. The five-minute inactivity timer
starts at execution, after the queue wait.
A returned test report describes observed cases.
If you submit the same workspace, check, operation and selector again in the
same session, Forge cancels the earlier queued or running request. The new
receipt identifies the superseded run. The earlier result names its replacement.
Forge waits for the earlier process tree to exit before starting the replacement.
Retries of a single tool call keep its original ID. Other sessions, different
selectors and completed results are independent.

Forge does not snapshot the checkout
or inspect changed files before or after a check. A runner such as Cargo or
Turbo can still use its own build cache.
When no case report is available, a command's exit code reports only the
command outcome. `docs/checks.md` uses one invocation JSON object per line, in
execution order. Submission validates configuration and selector shape without
starting commands.

If `.forge/checks.json` is missing, Forge reads `checks` from the root
`.forge.json`. A saved check edit writes the dedicated file and leaves
`.forge.json` untouched. To move the checks manually, copy the `checks` list
into `.forge/checks.json` and leave unrelated root settings in place. If both
files exist, the dedicated file takes precedence, even if its list is empty.
An invalid dedicated file produces an error rather than falling back.

Worktrees can link a shared `.forge` directory. `check_definition_edit` can
publish definitions and managed helpers to that directory when the resolved
destination is writable. In review mode, Forge shows the shared directory
before writing. The edit affects every worktree that uses the directory.
`checks.json` and managed helper paths inside `.forge` must not be links.

For WebGIS, place the shared `.forge` directory beside the bare Git directory,
in the same parent as `screenshots`. WezTerm links both directories when it
creates a worktree. It does not add links to existing worktrees.

An old `checks` object does not prevent the session from opening. Checks tools
report `checks_format_outdated` until you recreate the definitions as a list
in `.forge/checks.json`.

## Checks during Implement

Plan review lists automated checks by **Stage**, **Name**, and **Select**. A file selector lists each path as a bullet below **File**. Run the relevant checks with `check_run` and record which passed, failed, or were skipped. The plan can also include manual actions. `plan_complete` compares implemented declarations and configuration with the accepted revision. Check outcomes and manual observations remain available as separate evidence.

The live row shows the requested scope while the adapter builds or discovers tests. A full invocation shows `all`. A case invocation shows `case · N` and the individual case IDs remain in the run details.

## Define a command

The `checks` list preserves definition order. Each name is unique. Set
`directory` relative to the repository root or omit it to use the root.

Rust build, check, Clippy and nextest use the `cargo` queue for the Cargo
target directory by default. Formatting has no default group. Set
`"serial_group": "cargo"` on Cargo build and check commands to have them
wait in the same queue. An explicit group on a Rust builtin overrides its
default. Commands and Vitest have no default group.

An explicit group covers the entire run, including setup and test execution. Use a
nonempty name without surrounding whitespace. Names are case-sensitive.

With the default group, nextest releases the build queue after it archives
the selected binaries. Another build can start while the tests execute from
a private extraction. Runs sharing that target split the default nextest
profile's test threads. Each run takes up to half the budget, rounded up,
and uses fewer workers for smaller selections. Set `"serial_group": "cargo"`
explicitly to keep the queue through test execution for suites that read
build outputs directly.

Within one Forge host, sessions sharing a workspace run each group in request
order. A waiting check shows `queued`. Other groups and ungrouped checks can
proceed subject to the normal source access rules. Failed checks release their
place after collection. Cancelling a waiting check removes it without starting
its commands. Separate Forge hosts schedule independently.

Add `before` to a command check or builtin to run prerequisite commands
before its selected operation. Each step takes literal `argv` and an optional
repository-relative `directory`, which defaults to the repository root
independently of the check's directory. Forge runs the steps in order for
every executed selection. A step that fails stops the check before its main
runner starts. Setup output appears in the check log.

```json
{
  "name": "core-vitest",
  "directory": "packages/core-packages/core",
  "builtin": "vitest",
  "before": [
    {"argv": ["pnpm", "turbo", "run", "@arcgis/core#build-test-deps"]}
  ]
}
```

Press `Space` on a `/checks` row to hide or restore a check in the agent
catalog, plan selection, and execution. Forge saves the preference for this
worktree in `settings.db`. It does not edit `.forge/checks.json` or require
`/checks edit on`. The picker still lists ignored checks. Already-admitted
runs continue unchanged. Legacy `ignore` fields in check definitions have
no effect.

The status area shows all running checks in the session, followed by checks
waiting to start. Each row shows the check name and selector, including `all`
for a full run and `case · N` for N selected cases. Running checks have a spinner
and elapsed time. Waiting checks show `· queued`. Cargo progress shows
`Building` or `Checking` and the most recent newly compiled package.
Parallel compilation can already be working on another package.

File selectors show an indented path bullet below the check in live status. Both status and plan review show the full path when it fits. On narrower views, `…/` marks omitted leading directories so the filename and as many parent directories as possible stay visible. This does not change the path used for execution.

```json
{
  "checks": [
    {"name":"types","command":{"type":"typecheck","check":{"select":[
      {"type":"all","argv":["cargo","check","--workspace"]},
      {"type":"package","argv":["cargo","check","-p","{package}"]}
    ]}}},
    {"name":"tests","builtin":"rust-nextest"}
  ]
}
```

`typecheck` and `lint` use `check`. `format` uses `check` and can also declare
`fix`. `lint.fix` is optional too. `test`, `build`, and `custom` use `run`.
Each declared operation requires `all`. A command-based `format` or `test` also
requires `file` for each operation. `package` is optional. Only `test` can
declare `case` or `filter`. Both are optional.

The executable is fixed. Bind a whole argv element to `{path}`, `{package}`,
`{ids}`, `{filter}`, or the pair `{path}` and `{name}` for a case identified by file and
exact name. Forge resolves a file from the workspace before setting the check
directory. A filename containing spaces remains one argument. To inspect or fix
several files, send separate calls. Unknown selectors do not select the whole
project.

`case.ids` is a nonempty array. A command mapping uses `{ids}` where it wants
one argument per ID, preserving spaces inside each ID. Replace an old `{id}`
mapping only if the command accepts multiple exact IDs. A filter mapping needs
a `description` of what it matches and a `{filter}` argument. Forge passes the
nonblank filter string as one argument. The command must report its own
no-match failures. A CLI-only check's exit code does not establish case counts.

### Rust builtins

These definitions target a binary and two workspace checks in a nested project.

```json
{
  "checks": [
    {"name":"rust-build","directory":"nvim/plugins/forge/rust","builtin":"rust-build","cargo":{"cargo_profile":"dev","locked":true,"bin":"forge"}},
    {"name":"rust-check","directory":"nvim/plugins/forge/rust","builtin":"rust-check","cargo":{"cargo_profile":"dev","locked":true,"workspace":true,"all_targets":true}},
    {"name":"rust-lint","directory":"nvim/plugins/forge/rust","builtin":"rust-clippy","cargo":{"cargo_profile":"dev","locked":true,"workspace":true,"all_targets":true}}
  ]
}
```

Use `run` with `all` for the binary build. A build with `workspace: true`
and no fixed binary or package also accepts `package`. Use `check` with `all` or
`package` for the workspace checks. Selecting a package replaces the workspace
scope. The `rust-lint` check uses the `rust-clippy` adapter. Its `check`
operation reports suggestions and leaves warnings as warnings. Its
`fix` operation accepts the same scopes,
applies Clippy fixes even with dirty or staged files, and reports remaining
warnings without promoting them to errors.

Use `cargo.exclude` with workspace scope to omit members and `cargo.targets`
to select target groups. For example, these checks lint libraries and binaries
outside the parser package and format two named members.

```json
{
  "checks": [
    {
      "name": "notes-lint",
      "builtin": "rust-clippy",
      "cargo": {
        "workspace": true,
        "exclude": ["vendor-parser"],
        "targets": ["lib", "bins"]
      }
    },
    {
      "name": "notes-format",
      "builtin": "rust-format",
      "cargo": { "packages": ["notes-core", "notes-cli"] }
    }
  ]
}
```

Build, check and Clippy also accept a nonempty `packages` list in place of
`workspace` or `package`. Use exact names in `packages` and `exclude`. Either
list fixes the package scope, so the check accepts only `all`. Cargo may still
build excluded members as dependencies. Choose one or more of `lib`, `bins`,
`tests`, `examples` and `benches` for `targets`. Omit `bin` and `all_targets`
when setting `targets`.

The `rust-format` builtin accepts only `cargo.packages`. Omit it for the
whole Cargo workspace. Both `check` and `fix` support `all` and `file`.
`check` lists differences without writing source. To format one file, run
`notes-format` with `fix` and
`{"type":"file","path":"notes-core/src/lib.rs"}`. The path starts at the
repository root. For multiple files, use
`{"type":"file","paths":["notes-core/src/lib.rs","notes-cli/src/main.rs"]}`.
Forge requires each path to name a regular Rust source file under the check
directory. With a package list, the file's nearest Cargo manifest must belong
to a selected member. Single-file runs and package-scoped fixes require nightly
rustfmt for `--skip-children`.

The initial result includes individual warnings even on success. Errors
appear first. Repeated findings appear once and still count toward totals.
Open `check_detail` with
`results: true` for retained diagnostics, related locations, suggested edits
and artifacts. Omit `results` for the original output while the owner is live.

The `rust-nextest` builtin supports `all`, `package`, exact case IDs, and
case-sensitive literal substrings of fully qualified Rust test names. Its filter
does not match source paths or interpret the string as a regex. Missing exact
IDs or a filter matching no eligible cases fail before tests start.
Both nextest and Vitest accept `filters` to run tests matching any listed
substring. Every term must match. Overlapping matches run once.

By default, Cargo builds workspace tests for every selection. To build just
the owning package for a package or exact case selection, add the following
to the workspace root `Cargo.toml`. A selection containing only library
cases also skips integration targets. Name filters and IDs spanning multiple
packages still build the workspace. The builtin requests workspace features
for focused runs. This requires Cargo’s `unstable.feature-unification` setting
on nightly. On toolchains that ignore the resolver setting, enable package
selection only if the package and workspace have equivalent test features.

```toml
[workspace.metadata.forge]
package-scoped-nextest = true
```

```json
{"check":"rust-test","operation":"run","select":{"type":"case","ids":["forge-harness checks::owner::tests::queued_fix_preserves_start_order"]}}
```

```json
{"check":"rust-test","operation":"run","select":{"type":"filter","filter":"checks::owner::"}}
```

```json
{"check":"rust-test","operation":"run","select":{"type":"filter","filters":["checks::owner::","serial_group"]}}
```

The `vitest` builtin runs the package's installed Vitest 5 through `pnpm exec`.
Set `directory` to the pnpm package containing the Vitest configuration. For
example, add this definition to WebGIS's shared `.forge/checks.json`:

```json
{"name":"core-vitest","directory":"packages/core-packages/core","builtin":"vitest"}
```

The builtin supports `run` with `all`, `file`, `filter`, or `case`. Use
`{"type":"filter","filters":["login","logout"]}` for case-sensitive literal
matches against full test names. To select exact files, use a single `path`
or a list such as `{"type":"file","paths":["src/a.test.ts","src/b.test.ts"]}`.
Each path must match a configured test file. For specific cases, supply one or more
exact IDs from a previous case report in `{"type":"case","ids":["case:…","case:…"]}`.
Forge uses Vitest's Node API to collect the configured suite and resolve the
IDs before executing the selected cases. Unknown or ambiguous IDs fail the
request. File paths are relative to the
repository root. Forge rejects a file filter that would run other files and
reports a no-match run as failed. The status shows `Discovering tests` until
Vitest knows the case count, then `0/238 tests · 0 failed`, for example, before
the first case runs. The total stays fixed as cases finish. When the selection
includes multiple modules, Forge asks Vitest to collect them before execution.
A single module needs no extra collection pass. The run details retain
individual results, durations, and failure messages.

Browser tests run headless. Install the package and any required browser before
invoking the builtin. Use `before` to prepare generated dependencies as part of
the check, or prepare them separately. The dev server does not need to stay
running because Vitest starts its own test server.

## Edit and inspect

Enable check editing before using `check_definition_edit`. Submit the complete
new `config` list and the revision returned by `check_definition_list`. Preserve
unrelated visible definitions. Forge preserves ignored definitions automatically
and reserves their names. Editing does not execute a check. On a legacy map,
explicitly recreate the list before using any checks tool.
