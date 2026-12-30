# Session simplification measurements

## Size and API

The baseline reads the Git index from before implementation. The comparison reads the working tree, including untracked source. The scoped set covers `forge-harness/src/session.rs`, `src/session/`, `src/harness/sessions.rs`, `src/harness/sessions/`, and `src/history/{live_session,task,session,writer}.rs`. It includes the new `session/state.rs`, `harness/sessions/session.rs` and `harness/sessions/session/admission.rs` paths. The entire-crate count includes examples and fixtures and captures moves beyond the scoped paths.

Physical lines include blank lines and comments. Dedicated tests have a `test`, `tests` or `test_support` directory or a corresponding file name, including `*_test.rs`. Inline tests count with their containing file.

| Scope | Files before | Files after | Lines before | Lines after | Line change |
| --- | ---: | ---: | ---: | ---: | ---: |
| Scoped Rust outside dedicated tests | 340 | 339 | 111,708 | 111,181 | −527 |
| Scoped dedicated tests | 47 | 47 | 17,783 | 17,698 | −85 |
| Entire crate outside dedicated tests | 446 | 445 | 133,498 | 132,995 | −503 |
| Entire crate dedicated tests | 78 | 78 | 25,149 | 25,066 | −83 |

Session opening went from 14 registrations to zero. Direct lookup of the registered types went from 394 calls across 87 files to zero. Harness exposes five unrestricted inherent methods in both snapshots. Those methods are `new`, `with_history_root`, `shutdown`, `view` and `saved_diff`. This count excludes trait implementations, generated RPC registration and fixture-only functions.

## Remaining synchronization

The loop owns execution by value. Session deletion still runs outside the loop and must reject an opening with active control work. It tries the same command permit that exclusive commands hold, then checks the provider slot separately. A fork can occupy that slot without running a queued command. Closing either gate prevents new work when collection fails. [Deletion](../../rust/crates/forge-harness/src/harness/sessions/delete_session.rs) · [Command admission](../../rust/crates/forge-harness/src/session/turn_command.rs)

Per-ID opening locks serialize competing opens and stops. The collection lock protects publication and lookup across IDs. Timeline reads, input admission and committed task reads use their own short locks so callers can observe or steer a running turn without waiting for a provider response.

## Component references

The table counts one directed pair when a component names another component's type, imports its module, looks it up by type or reads its field. It groups submodules under their owner and ignores references within a component. The scan excludes dedicated test files and includes inline tests. The source patterns recognize named types, qualified module paths and accesses to known component fields. The resulting graph describes source references and can miss calls through inferred values, aliases and trait objects. Read the relevant call site before treating an added or removed edge as a change in runtime dependencies.

Harness covers `harness/sessions` except its session handle. Session covers that handle and the opening, context, view, record, snapshot and rename modules. Execution covers the session root and run loop, plus execution helpers without a narrower owner. Admission covers commands, queues and command records. History covers history modules and submission evidence, while Inputs covers the input queue and pending input records. Approvals is separate from provider bindings. Settings includes LSP selection and provider settings. Checks, Exchange, Output, Plans, Provider, Questions, Tasks and Timeline include their corresponding modules.

Both scans found the same 128 distinct directed references and 34 directly reciprocal pairs. The one multi-component strongly connected group contains Admission, Checks, Exchange, Execution, History, Inputs, Output, Plans, Provider, Questions, Session, Settings, Tasks and Timeline. Harness sits outside that group and has outgoing references. Approvals sits outside that group and has incoming references. These are module references inside one crate.

For example, question callbacks still need the authoritative source exchange to validate the caller. They read it through the session's timeline field, so that relationship still counts as Questions → Timeline. [Question callback validation](../../rust/crates/forge-harness/src/session/questions/callback.rs)

| Source component | Referenced components |
| --- | --- |
| Admission | History, Inputs, Output, Questions, Session, Settings, Tasks |
| Checks | Approvals, Execution, History, Inputs, Output, Settings, Tasks, Timeline |
| Exchange | Approvals, Checks, Execution, History, Inputs, Plans, Provider, Questions, Session, Settings, Tasks, Timeline |
| Execution | Admission, Approvals, Checks, Exchange, History, Inputs, Output, Plans, Provider, Questions, Session, Settings, Tasks, Timeline |
| Harness | Admission, Approvals, Checks, Execution, History, Inputs, Output, Plans, Provider, Questions, Session, Settings, Tasks, Timeline |
| History | Checks, Inputs, Plans, Session, Settings, Tasks, Timeline |
| Inputs | Admission, Execution, History, Provider, Questions, Session, Settings |
| Output | Inputs, Questions, Session, Timeline |
| Plans | Checks, Execution, History, Questions, Session, Settings, Tasks |
| Provider | Approvals, Checks, Exchange, Execution, History, Inputs, Questions, Session, Settings, Timeline |
| Questions | Admission, History, Inputs, Session, Tasks, Timeline |
| Session | Admission, Approvals, Checks, Execution, History, Inputs, Output, Plans, Provider, Questions, Settings, Tasks, Timeline |
| Settings | Approvals, Checks, Execution, History, Provider, Session, Tasks, Timeline |
| Tasks | Admission, History, Session |
| Timeline | Admission, Checks, History, Inputs, Plans, Questions, Session, Settings |

## Direct Cargo dependencies

In both snapshots the Harness manifest declares 43 unconditional production dependencies and one additional Windows dependency, `windows`. The crate also declares 10 development dependencies and a Windows development dependency on `windows`. The development dependency on `forge-harness` enables test fixtures.

`async-trait`, `dunce`, `forge-buffer`, `forge-check-adapters`, `forge-checkpoint`, `forge-checks`, `forge-diff`, `forge-diff-view`, `forge-exchange`, `forge-git`, `forge-history`, `forge-markdown`, `forge-permissions`, `forge-plan`, `forge-plan-review`, `forge-process`, `forge-protocol`, `forge-provider-api`, `forge-provider-bindings`, `forge-rpc-macros`, `forge-shell`, `forge-syntax`, `forge-thread-identity`, `forge-tools`, `forge-trace`, `forge-transcript`, `futures-util`, `hex`, `process-wrap`, `rusqlite`, `serde`, `serde_json`, `sha2`, `similar`, `strip-ansi-escapes`, `tempfile`, `thiserror`, `tokio`, `tokio-util`, `toml`, `toml_edit`, `tracing`, `uuid`.

The root `forge` package, `forge-host` and `forge-test` depend directly on `forge-harness`. The workspace-level `forge-harness` entry supplies their dependency location.

## Repeating the measurement

From the repository root, get the baseline paths and physical line counts with Git. Get the comparison paths with `git ls-files --cached --others --exclude-standard`, discard deleted paths and count physical lines in those files. Include any Rust file moved out of the scoped set in the scoped comparison. Compare the entire crate separately.

```text
git ls-files --stage -- nvim/plugins/forge/rust/crates/forge-harness
git grep --cached -c -e '^' -- ':(glob)nvim/plugins/forge/rust/crates/forge-harness/**/*.rs'
rg --count --include-zero --with-filename '^' nvim/plugins/forge/rust/crates/forge-harness -g '*.rs'
```

Read the staging versions of `src/session/open.rs`, `src/harness/sessions.rs` and `Cargo.toml` with `git show :<path>` for registration, API and manifest counts. Search for the fourteen component type names from the [plan](session-simplification-plan.md#replace-all-fourteen-registrations) in `.get::<…>` calls across Harness source. For reference counts, match references in `src/`, assign each source file to the same owner on both sides, and deduplicate by source and target owner. Follow moved components and renamed types to their existing owners so a file move does not create a new graph node by itself.

