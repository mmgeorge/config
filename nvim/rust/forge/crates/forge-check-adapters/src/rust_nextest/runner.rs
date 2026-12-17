use super::super::{
    AdapterContext, AdapterError, CheckAdapter, DiscoverMode, DiscoverRequest, Discovery,
    OutputFormat, ProcessSpec, RunExit, TestAdapter, TestSelection,
    events::{TestEvent, TestEventSink, TestPhase},
    process::ProcessOutput,
};
use super::{
    build, filter,
    filter::CargoScope,
    static_index,
    targets::BuildArguments,
    translate,
    version::{MESSAGE_FORMAT, MESSAGE_FORMAT_VERSION, NextestVersion},
    workspace::{self, Case, WorkspaceModel},
};
use forge_checks::adapter::RustNextestOptions;
use std::{
    collections::{BTreeMap, BTreeSet},
    num::NonZeroUsize,
    path::Path,
};

const OUTPUT_LIMIT: usize = 32 * 1024 * 1024;

/// Retain every planned case while separating ambiguous native binary names for execution.
struct ExactPlan {
    items: Vec<super::super::TestItem>,
    binaries: String,
    groups: Vec<ExecutionGroup>,
}

/// Own one run's filter and native event identities.
struct ExecutionGroup {
    expression: String,
    plan: translate::PlanIndex,
}

/// Implement the test contract with Cargo metadata and owned nextest subprocesses.
pub struct RustNextestAdapter {
    options: RustNextestOptions,
    build: BuildArguments,
}

impl RustNextestAdapter {
    /// Validate fixed build options before admitting any subprocess.
    pub fn new(options: RustNextestOptions) -> Result<Self, AdapterError> {
        let build = options.build_arguments()?;
        Ok(Self { options, build })
    }

    /// Append a Nextest operation to the validated launcher prefix.
    fn nextest_command(&self, operation: &str) -> Vec<String> {
        let mut command = self
            .options
            .nextest_command
            .clone()
            .unwrap_or_else(|| vec!["cargo".into(), "nextest".into()]);
        command.push(operation.into());
        command
    }

    /// Verify the executable once per exact operation without adding work to static discovery.
    async fn installed_version(
        &self,
        context: &AdapterContext<'_>,
    ) -> Result<NextestVersion, AdapterError> {
        let command = self.nextest_command("--version");
        let (stdout, output) = capture(context, &command).await?;
        if !output.exit.success {
            return Err(command_failure(
                format!(
                    "{}; install nextest with `cargo install cargo-nextest --locked`",
                    command.join(" ")
                ),
                &output,
            ));
        }
        NextestVersion::parse(&stdout)
    }

    /// Apply the same package, target and profile selection to every build.
    fn arguments(&self, operation: &str, filter: &str, scope: &CargoScope) -> Vec<String> {
        let mut args = self.nextest_command(operation);
        match scope {
            CargoScope::Package { name, library_only }
                if self.options.features.is_empty()
                    && !self.options.all_features
                    && self.build.arguments().is_empty() =>
            {
                args.extend(["--package".into(), name.clone()]);
                if *library_only {
                    args.push("--lib".into());
                }
                // Workspaces with Cargo's feature-unification gate enabled can reuse their
                // full-suite dependency features without changing the ordinary host build.
                args.extend([
                    "--config".into(),
                    r#"resolver.feature-unification="workspace""#.into(),
                ]);
            }
            _ => args.push("--workspace".into()),
        }
        args.extend([
            "--cargo-profile".into(),
            self.options.cargo_profile.clone(),
            "--profile".into(),
            self.options.nextest_profile.clone(),
            "-E".into(),
            filter.into(),
            "--cargo-message-format".into(),
            // json-render-diagnostics sends compiler messages to stderr instead.
            "json".into(),
        ]);
        if self.options.locked {
            args.push("--locked".into());
        }
        if self.options.all_features {
            args.push("--all-features".into());
        }
        if !self.options.features.is_empty() {
            args.extend(["--features".into(), self.options.features.join(",")]);
        }
        args.extend(self.build.arguments().iter().cloned());
        args
    }

    /// Load workspace roots without compiling code or retrying offline failures online.
    async fn workspace(
        &self,
        context: &AdapterContext<'_>,
    ) -> Result<WorkspaceModel, AdapterError> {
        let mut args = vec![
            "cargo".into(),
            "metadata".into(),
            "--format-version".into(),
            "1".into(),
            "--no-deps".into(),
            "--offline".into(),
        ];
        if self.options.locked {
            args.push("--locked".into());
        }
        let (output, result) = capture(context, &args).await?;
        if !result.exit.success {
            return Err(command_failure("offline cargo metadata".into(), &result));
        }
        WorkspaceModel::parse(&output, &self.build, &|path| std::fs::read_to_string(path))
    }

    /// Decode one bounded native list document after its process and output are collected.
    async fn list(
        &self,
        context: &AdapterContext<'_>,
        version: &NextestVersion,
        expression: &str,
        scope: &CargoScope,
        workspace: &WorkspaceModel,
        mut events: Option<&mut TestEventSink>,
    ) -> Result<nextest_metadata::TestListSummary, AdapterError> {
        let mut args = self.arguments("list", expression, scope);
        args.extend(["--message-format".into(), "json".into()]);
        let reader = build::BuildReader {
            workspace,
            repository: context.workspace,
            directory: context.directory,
            next_phase: TestPhase::Discover,
        };
        let (output, result) = capture_filtered(context, &args, |line| {
            reader.consume(line, events.as_deref_mut())
        })
        .await?;
        if !result.exit.success {
            return Err(command_failure(version.operation("list"), &result));
        }
        nextest_metadata::TestListSummary::parse_json(&output)
            .map_err(|error| AdapterError::protocol_source("invalid nextest test list", error))
    }

    /// Resolve case selections before compressing execution filters against their exact inventories.
    async fn exact(
        &self,
        context: &AdapterContext<'_>,
        version: &NextestVersion,
        workspace: &WorkspaceModel,
        filters: &filter::DiscoveryFilters,
        mut events: Option<&mut TestEventSink>,
    ) -> Result<ExactPlan, AdapterError> {
        // Resolve every requested case without exceeding a native command's filter bound.
        let mut selected = BTreeMap::<String, BTreeSet<String>>::new();
        let mut suites = BTreeMap::new();
        for (expression, cases) in filters.queries()? {
            for (binary, suite) in self
                .list(
                    context,
                    version,
                    &expression,
                    &filters.scope,
                    workspace,
                    events.as_deref_mut(),
                )
                .await?
                .rust_suites
            {
                let mut matches = BTreeSet::new();
                for (name, case) in &suite.test_cases {
                    if case.filter_match.is_match() && cases.matches(binary.as_str(), name.as_str())
                    {
                        matches.insert(name.as_str().to_owned());
                    }
                }
                if matches.is_empty() {
                    continue;
                }
                selected
                    .entry(binary.as_str().to_owned())
                    .or_default()
                    .extend(matches);
                suites.insert(binary, suite);
            }
        }
        filters.verify_matches(&selected)?;
        let locations = static_locations(workspace, |binary| selected.contains_key(binary))?;
        let binaries = selected
            .keys()
            .map(|binary| filter::binary_expression(binary))
            .collect::<Vec<_>>()
            .join(" | ");
        let mut cases = Vec::new();
        let mut groups = Vec::new();
        let mut wire_names = BTreeSet::new();
        let mut collides = false;
        for (binary, suite) in suites {
            let Some(selected_cases) = selected.remove(binary.as_str()) else {
                continue;
            };
            let available = suite
                .test_cases
                .iter()
                .filter(|(_, case)| case.filter_match.is_match())
                .map(|(name, _)| name.as_str().to_owned())
                .collect();
            let expression = filter::compress(binary.as_str(), &selected_cases, &available)?;
            let mut names = BTreeMap::new();
            let mut ignored = BTreeSet::new();
            for (name, case) in suite.test_cases {
                let wire = format!(
                    "{}::{}${}",
                    suite.package_name,
                    suite.binary.binary_name,
                    name.as_str()
                );
                collides |= !wire_names.insert(wire.clone());
                if !case.filter_match.is_match() || !selected_cases.contains(name.as_str()) {
                    if case.ignored {
                        ignored.insert(wire);
                    }
                    continue;
                }
                let id = workspace::item_id(format!("{} {}", binary.as_str(), name.as_str()))?;
                names.insert(wire, id);
                let location =
                    locations.get(&(binary.as_str().to_owned(), name.as_str().to_owned()));
                let path = location
                    .and_then(|location| workspace::relative(&location.path, context.workspace));
                let line = path.as_ref().and(location.map(|location| location.line));
                cases.push(Case {
                    package: suite.binary.package_id.clone(),
                    binary: binary.as_str().to_owned(),
                    label: suite.binary.binary_name.clone(),
                    name: name.as_str().to_owned(),
                    path,
                    line,
                });
            }
            groups.push(ExecutionGroup {
                expression,
                plan: translate::PlanIndex::new(names, ignored),
            });
        }
        if let Some(binary) = selected.keys().next() {
            return Err(AdapterError::Selection(format!(
                "nextest binary disappeared while resolving selection: {binary}"
            )));
        }
        // Bound the entire selection even when native-name collisions require separate runs.
        let expression = filter::combine(groups.iter().map(|group| group.expression.as_str()))?;
        // Native names omit target kind; split collisions before launching their processes.
        if !collides {
            let mut names = BTreeMap::new();
            let mut ignored = BTreeSet::new();
            for group in groups {
                names.extend(group.plan.names);
                ignored.extend(group.plan.ignored);
            }
            groups = vec![ExecutionGroup {
                expression,
                plan: translate::PlanIndex::new(names, ignored),
            }];
        } else {
            groups.retain(|group| !group.plan.names.is_empty());
        }
        Ok(ExactPlan {
            items: workspace.tree(cases)?,
            binaries,
            groups,
        })
    }
}

impl CheckAdapter for RustNextestAdapter {
    /// Get the catalog key owned by this adapter.
    fn kind(&self) -> &'static str {
        "rust_nextest"
    }
}

#[async_trait::async_trait]
impl TestAdapter for RustNextestAdapter {
    /// Discover static declarations or build an exact list without executing test cases.
    async fn discover(
        &self,
        context: &AdapterContext<'_>,
        request: &DiscoverRequest,
    ) -> Result<Discovery, AdapterError> {
        let workspace = self.workspace(context).await?;
        let items = match request.mode {
            DiscoverMode::Static => {
                let locations = static_locations(&workspace, |_| true)?;
                let mut cases = Vec::new();
                for package in &workspace.packages {
                    for target in &package.targets {
                        for ((binary, _), location) in locations
                            .iter()
                            .filter(|((binary, _), _)| binary == &target.binary)
                        {
                            let path = workspace::relative(&location.path, context.workspace);
                            let line = path.as_ref().map(|_| location.line);
                            cases.push(Case {
                                package: package.id.clone(),
                                binary: binary.clone(),
                                label: target.name.clone(),
                                name: location.name.clone(),
                                path,
                                line,
                            });
                        }
                    }
                }
                workspace.tree(cases)?
            }
            DiscoverMode::Exact => {
                let version = self.installed_version(context).await?;
                let selection = TestSelection {
                    ids: request.within.clone(),
                    affected: Vec::new(),
                };
                let filter = filter::compile(&selection, &workspace, context.workspace)?;
                self.exact(context, &version, &workspace, &filter, None)
                    .await?
                    .items
            }
        };
        Discovery::new(items, request.mode)?.scoped(request)
    }

    /// Announce exact cases before running them under the owner's cancellation and deadline.
    async fn run(
        &self,
        context: &AdapterContext<'_>,
        selection: &TestSelection,
        events: &mut TestEventSink,
    ) -> Result<RunExit, AdapterError> {
        self.run_selected(context, selection, None, events).await
    }
}

impl RustNextestAdapter {
    /// Validate explicit selectors against compiled inventory before executing any group.
    pub async fn run_selected(
        &self,
        context: &AdapterContext<'_>,
        selection: &TestSelection,
        selector: Option<&forge_checks::explicit::Selector>,
        events: &mut TestEventSink,
    ) -> Result<RunExit, AdapterError> {
        let run = self.prepare(context, selection, selector, events).await?;
        self.execute(context, run, None, events).await
    }

    /// Release the build slot through `ready` once the selected executables are archived.
    ///
    /// Supply the planned case count once and use the granted workers across all groups.
    /// Empty plans, failed discovery and failed archives leave the build slot with the caller.
    pub async fn run_scheduled<'pool, F>(
        &self,
        context: &AdapterContext<'_>,
        selection: &TestSelection,
        selector: Option<&forge_checks::explicit::Selector>,
        events: &mut TestEventSink,
        ready: impl FnOnce(usize) -> F + Send,
    ) -> Result<RunExit, AdapterError>
    where
        F: Future<Output = Result<tokio::sync::SemaphorePermit<'pool>, AdapterError>> + Send,
    {
        let run = self.prepare(context, selection, selector, events).await?;
        if run.case_count == 0 {
            events.accept(TestEvent::Complete)?;
            return Ok(RunExit {
                code: Some(0),
                success: true,
            });
        }
        let archive = self.archive(context, &run, events).await?;
        let reservation = ready(run.case_count).await?;
        let workers = NonZeroUsize::new(reservation.num_permits()).ok_or_else(|| {
            AdapterError::Protocol("nextest requires at least one worker".into())
        })?;
        events.accept(TestEvent::Phase {
            name: TestPhase::Run,
            message: None,
        })?;
        self.execute(context, run, Some((&archive, workers)), events)
            .await
    }

    /// Validate case eligibility before scheduling any executable.
    async fn prepare(
        &self,
        context: &AdapterContext<'_>,
        selection: &TestSelection,
        selector: Option<&forge_checks::explicit::Selector>,
        events: &mut TestEventSink,
    ) -> Result<PreparedRun, AdapterError> {
        use forge_checks::explicit::{CaseAddress, Selector};
        // Publish the exact case set before starting any test execution.
        events.accept(TestEvent::Phase {
            name: TestPhase::Build,
            message: None,
        })?;
        let workspace = self.workspace(context).await?;
        let version = self.installed_version(context).await?;
        let filter = match selector.and_then(Selector::filters) {
            Some(terms) => filter::name_substrings(terms),
            None => filter::compile(selection, &workspace, context.workspace)?,
        };
        let ExactPlan {
            items,
            binaries,
            groups,
        } = self
            .exact(context, &version, &workspace, &filter, Some(events))
            .await?;
        if let Some(Selector::Case(CaseAddress::Ids { ids })) = selector {
            let found: BTreeSet<_> = items
                .iter()
                .filter(|item| item.case)
                .map(|item| item.id.as_str())
                .collect();
            if let Some(missing) = ids.iter().find(|id| !found.contains(id.as_str())) {
                return Err(AdapterError::Selection(format!(
                    "unknown or ineligible nextest case: {missing}"
                )));
            }
        }
        let cases: Vec<_> = items
            .iter()
            .filter(|item| item.case)
            .map(|item| item.id.clone())
            .collect();
        let case_count = cases.len();
        events.accept(TestEvent::Plan {
            cases,
            items,
            widened: filter.widened,
        })?;
        Ok(PreparedRun {
            workspace,
            version,
            scope: filter.scope,
            binaries,
            groups,
            case_count,
        })
    }

    /// Collect nextest's archive process before letting another build replace Cargo outputs.
    async fn archive(
        &self,
        context: &AdapterContext<'_>,
        run: &PreparedRun,
        events: &mut TestEventSink,
    ) -> Result<TestArchive, AdapterError> {
        let archive = TestArchive::new()?;
        events.accept(TestEvent::Phase {
            name: TestPhase::Build,
            message: Some("Archiving test binaries".into()),
        })?;
        let mut args = self.arguments("archive", &run.binaries, &run.scope);
        args.extend([
            "--archive-file".into(),
            archive.file.clone(),
            "--zstd-level=1".into(),
        ]);
        let reader = build::BuildReader {
            workspace: &run.workspace,
            repository: context.workspace,
            directory: context.directory,
            next_phase: TestPhase::Build,
        };
        let (_, result) = capture_filtered(context, &args, |line| {
            reader.consume(line, Some(events))
        })
        .await?;
        if !result.exit.success {
            return Err(command_failure(run.version.operation("archive"), &result));
        }
        Ok(archive)
    }

    /// Collect every execution group using the same build and worker allocation.
    async fn execute(
        &self,
        context: &AdapterContext<'_>,
        run: PreparedRun,
        scheduled: Option<(&TestArchive, NonZeroUsize)>,
        events: &mut TestEventSink,
    ) -> Result<RunExit, AdapterError> {
        let PreparedRun {
            workspace,
            version,
            scope,
            groups,
            ..
        } = run;
        let mut result = RunExit {
            code: Some(0),
            success: true,
        };
        let mut execution_failure = None;
        // Retain every group outcome while preserving the first process failure.
        for ExecutionGroup {
            expression,
            mut plan,
        } in groups
        {
            if plan.names.is_empty() {
                continue;
            }
            let (mut args, _extraction) = match scheduled {
                Some((archive, workers)) => {
                    let (args, directory) = archive.arguments(self, &expression, workers)?;
                    (args, Some(directory))
                }
                None => (self.arguments("run", &expression, &scope), None),
            };
            args.extend([
                "--message-format".into(),
                MESSAGE_FORMAT.into(),
                "--message-format-version".into(),
                MESSAGE_FORMAT_VERSION.into(),
                "--no-fail-fast".into(),
                "--retries".into(),
                "0".into(),
            ]);
            let env = [("NEXTEST_EXPERIMENTAL_LIBTEST_JSON".into(), "1".into())];
            let mut process = context
                .processes
                .spawn_with_stdout_format(
                    ProcessSpec {
                        program: &args[0],
                        args: &args[1..],
                        directory: context.directory,
                        env: &env,
                        stdin: None,
                        log_stdout: true,
                    },
                    OutputFormat::Jsonl,
                )
                .await
                .map_err(|error| launch_error(&args[0], error))?;
            let translated = async {
                let reader = build::BuildReader {
                    workspace: &workspace,
                    repository: context.workspace,
                    directory: context.directory,
                    next_phase: TestPhase::Run,
                };
                while let Some(line) = process.next_line().await? {
                    if reader.consume(&line, Some(events))? {
                        continue;
                    }
                    for event in plan.translate(&line, &workspace.root, context.workspace)? {
                        events.accept(event)?;
                    }
                }
                Ok::<_, AdapterError>(())
            }
            .await;
            if let Err(error) = translated {
                process.cancel();
                let cleanup = process.wait().await.err();
                let error = match error {
                    AdapterError::Protocol(message) => {
                        AdapterError::Protocol(format!("{}: {message}", version.operation("run")))
                    }
                    AdapterError::ProtocolSource { message, source } => {
                        AdapterError::ProtocolSource {
                            message: format!("{}: {message}", version.operation("run")),
                            source,
                        }
                    }
                    error => error,
                };
                return Err(match cleanup {
                    Some(cleanup) => error.with_secondary(cleanup),
                    None => error,
                });
            }
            let output = process.collect().await?;
            if !plan.complete() {
                execution_failure.get_or_insert_with(|| {
                    if !output.exit.success {
                        command_failure(version.operation("run"), &output)
                    } else {
                        AdapterError::Protocol(format!(
                            "{} exited before every planned case finished; {}",
                            version.operation("run"),
                            output.stderr()
                        ))
                    }
                });
            }
            let exit = output.exit;
            if !exit.success && result.success {
                result = exit;
            }
        }
        // Certify completion only after every owned process and terminal case is collected.
        if let Some(error) = execution_failure {
            return Err(error);
        }
        events.accept(TestEvent::Complete)?;
        Ok(result)
    }
}

/// Bind the selected binaries and case groups to the discovery that produced them.
struct PreparedRun {
    workspace: WorkspaceModel,
    version: NextestVersion,
    scope: CargoScope,
    binaries: String,
    groups: Vec<ExecutionGroup>,
    case_count: usize,
}

/// Keep the archived binaries available across all execution groups.
struct TestArchive {
    directory: tempfile::TempDir,
    file: String,
}

impl TestArchive {
    /// Keep extracted executable paths short on Windows.
    fn new() -> Result<Self, AdapterError> {
        let directory = tempfile::tempdir().map_err(AdapterError::Storage)?;
        let file = path_argument(&directory.path().join("tests.tar.zst"))?;
        Ok(Self { directory, file })
    }

    /// Run solely from a private extraction without passing Cargo build options.
    fn arguments(
        &self,
        adapter: &RustNextestAdapter,
        expression: &str,
        workers: NonZeroUsize,
    ) -> Result<(Vec<String>, tempfile::TempDir), AdapterError> {
        // Nextest canonicalizes an existing directory and refuses a preexisting target inside it.
        let directory =
            tempfile::tempdir_in(self.directory.path()).map_err(AdapterError::Storage)?;
        let mut args = adapter.nextest_command("run");
        args.extend([
            "--archive-file".into(),
            self.file.clone(),
            "--extract-to".into(),
            path_argument(directory.path())?,
            "--profile".into(),
            adapter.options.nextest_profile.clone(),
            "--test-threads".into(),
            workers.to_string(),
            "-E".into(),
            expression.into(),
        ]);
        Ok((args, directory))
    }
}

/// Reject paths that cannot round-trip through the process argument contract.
fn path_argument(path: &Path) -> Result<String, AdapterError> {
    path.to_str()
        .map(str::to_owned)
        .ok_or_else(|| AdapterError::Protocol("nextest archive path is not UTF-8".into()))
}

/// Capture one bounded document while retaining all native output in the command log.
async fn capture(
    context: &AdapterContext<'_>,
    args: &[String],
) -> Result<(String, ProcessOutput), AdapterError> {
    capture_filtered(context, args, |_| Ok(false)).await
}

/// Stream build records separately from the bounded native metadata document.
async fn capture_filtered(
    context: &AdapterContext<'_>,
    args: &[String],
    mut consume: impl FnMut(&str) -> Result<bool, AdapterError>,
) -> Result<(String, ProcessOutput), AdapterError> {
    let mut process = context
        .processes
        .spawn(ProcessSpec {
            program: &args[0],
            args: &args[1..],
            directory: context.directory,
            env: &[],
            stdin: None,
            log_stdout: true,
        })
        .await
        .map_err(|error| launch_error(&args[0], error))?;
    let mut output = String::new();
    let read = async {
        while let Some(line) = process.next_line().await? {
            if consume(&line)? {
                continue;
            }
            if output.len().saturating_add(line.len()).saturating_add(1) > OUTPUT_LIMIT {
                return Err(AdapterError::Protocol(
                    "nextest metadata exceeds 32 MiB".into(),
                ));
            }
            output.push_str(&line);
            output.push('\n');
        }
        Ok::<_, AdapterError>(())
    }
    .await;
    if let Err(error) = read {
        process.cancel();
        let cleanup = process.wait().await.err();
        return Err(match cleanup {
            Some(cleanup) => error.with_secondary(cleanup),
            None => error,
        });
    }
    Ok((output, process.collect().await?))
}

/// Preserve a failed invocation's own diagnostics rather than referring only to a mixed log.
fn command_failure(command: String, output: &ProcessOutput) -> AdapterError {
    let stderr = output.stderr();
    AdapterError::Command {
        command,
        code: output.exit.code,
        stderr: if stderr.trim().is_empty() {
            "no stderr; inspect retained stdout in the command log".into()
        } else {
            stderr
        },
    }
}

/// Keep the launch cause while identifying Cargo and its installation command.
fn launch_error(program: &str, error: AdapterError) -> AdapterError {
    match error {
        AdapterError::Launch(source) if program == "cargo" => AdapterError::ToolLaunch {
            tool: "cargo",
            install: "rustup toolchain install stable",
            source,
        },
        error => error,
    }
}

/// Index each target once per operation without sharing stale source results.
fn static_locations(
    workspace: &WorkspaceModel,
    include: impl Fn(&str) -> bool,
) -> Result<BTreeMap<(String, String), static_index::StaticTest>, AdapterError> {
    let mut locations = BTreeMap::new();
    for package in &workspace.packages {
        for target in package
            .targets
            .iter()
            .filter(|target| include(&target.binary))
        {
            for test in
                static_index::index_target(&target.source, &|path| std::fs::read_to_string(path))?
            {
                locations
                    .entry((target.binary.clone(), test.name.clone()))
                    .or_insert(test);
            }
        }
    }
    Ok(locations)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A single Cargo target can satisfy many IDs without changing the workspace fallback.
    #[test]
    fn package_scope_uses_metadata_for_both_discovery_and_execution() {
        let adapter = RustNextestAdapter::new(RustNextestOptions::default()).unwrap();
        let library = |name: &str| workspace::Package {
            id: name.into(),
            name: name.into(),
            directory: format!("repo/{name}").into(),
            targets: vec![workspace::Target {
                binary: name.into(),
                name: name.into(),
                source: format!("repo/{name}/src/lib.rs").into(),
            }],
        };
        let mut core = library("core");
        core.targets[0].name = "custom".into();
        core.targets.push(workspace::Target {
            binary: "core::behavior".into(),
            name: "behavior".into(),
            source: "repo/core/tests/behavior.rs".into(),
        });
        let mut workspace = WorkspaceModel {
            root: "repo".into(),
            package_scoped_nextest: true,
            packages: vec![core, library("other")],
        };
        let selection = |ids: &[&str], workspace: &WorkspaceModel| {
            let selection = TestSelection {
                ids: ids
                    .iter()
                    .map(|id| workspace::item_id((*id).to_owned()).unwrap())
                    .collect(),
                affected: Vec::new(),
            };
            filter::compile(&selection, workspace, &workspace.root).unwrap()
        };
        let library = selection(&["core broker::one", "core queue::"], &workspace);
        let queries = library.queries().unwrap();
        assert_eq!(queries.len(), 1);
        let (expression, cases) = &queries[0];
        assert_eq!(expression, "binary_id(=core)");
        assert!(cases.matches("core", "broker::one"));
        assert!(cases.matches("core", "queue::nested::two"));
        assert!(!cases.matches("core", "broker::one_more"));
        assert!(!cases.matches("core", "queue_more::two"));
        assert!(!cases.matches("other", "broker::one"));
        for operation in ["list", "archive", "run"] {
            let args = adapter.arguments(operation, expression, &library.scope);
            assert_eq!(
                &args[3..8],
                [
                    "--package",
                    "core",
                    "--lib",
                    "--config",
                    r#"resolver.feature-unification="workspace""#
                ]
            );
        }
        let integration = workspace.packages[0].targets[1].binary.as_str();
        for ids in [vec!["package:core"], vec![integration, "core broker::one"]] {
            assert_eq!(
                selection(&ids, &workspace).scope,
                CargoScope::Package {
                    name: "core".into(),
                    library_only: false
                }
            );
        }
        for ids in [vec![], vec!["unknown test"], vec!["core one", "other two"]] {
            assert_eq!(selection(&ids, &workspace).scope, CargoScope::Workspace);
        }
        workspace.package_scoped_nextest = false;
        assert_eq!(
            selection(&["core one"], &workspace).scope,
            CargoScope::Workspace
        );
    }

    /// Keep colliding groups isolated after releasing Cargo. The public adapter launches real
    /// processes and its case reports cannot reveal a rebuild against the shared target.
    #[test]
    fn scheduled_groups_share_only_the_archive() -> Result<(), AdapterError> {
        let mut options = RustNextestOptions::default();
        options.cargo_args.push("--target-dir=shared".into());
        let adapter = RustNextestAdapter::new(options)?;
        let archive = TestArchive::new()?;
        let workers = NonZeroUsize::new(3).unwrap();
        let (first, directory) = archive.arguments(&adapter, "binary_id(=core)", workers)?;
        let (second, other) = archive.arguments(&adapter, "binary_id(=other)", workers)?;
        assert!(directory.path().is_dir() && other.path().is_dir());
        assert_ne!(directory.path(), other.path());
        for (args, destination) in [(first, directory), (second, other)] {
            assert_eq!(&args[..4], ["cargo", "nextest", "run", "--archive-file"]);
            assert_eq!(args[4], archive.file);
            assert_eq!(args[5], "--extract-to");
            assert_eq!(Path::new(&args[6]), destination.path());
            assert!(args.windows(2).any(|pair| pair == ["--test-threads", "3"]));
            assert!(
                !args
                    .iter()
                    .any(|arg| arg == "--target-dir" || arg == "--workspace")
            );
        }
        Ok(())
    }

    /// Route version, list, archive, and run through exactly the configured argument prefix.
    #[test]
    fn nextest_launcher_preserves_literal_arguments() {
        let options = |parts: &[&str]| RustNextestOptions {
            nextest_command: Some(parts.iter().map(|part| (*part).to_owned()).collect()),
            ..Default::default()
        };
        for invalid in [&[][..], &[" "], &["cargo", "bad\0option"]] {
            assert!(RustNextestAdapter::new(options(invalid)).is_err());
        }
        let prefix = ["path with spaces/cargo", "tasks", "test"];
        let adapter = RustNextestAdapter::new(options(&prefix)).unwrap();
        assert_eq!(
            adapter.nextest_command("--version"),
            [prefix.as_slice(), &["--version"]].concat()
        );
        for operation in ["list", "archive", "run"] {
            let command = adapter.arguments(operation, "all()", &CargoScope::Workspace);
            assert_eq!(&command[..3], prefix);
            assert_eq!(command[3], operation);
        }
    }

    /// Reject argument injection and configuration that would desynchronize list and run.
    #[test]
    fn options_reject_selection_and_protocol_overrides() {
        for argument in [
            "-E",
            "--filterset=all()",
            "--package=other",
            "--workspace",
            "--message-format=json",
            "--cargo-profile=release",
            "--no-tests=pass",
            "case_name",
            "--",
            "--run-ignored=all",
            "--retries=2",
        ] {
            let options = RustNextestOptions {
                cargo_args: vec![argument.into()],
                ..Default::default()
            };
            assert!(
                RustNextestAdapter::new(options).is_err(),
                "accepted {argument}"
            );
        }
        let adapter = RustNextestAdapter::new(RustNextestOptions {
            locked: true,
            features: vec!["feature".into()],
            cargo_args: vec!["--lib".into(), "--target=x86_64-pc-windows-msvc".into()],
            ..Default::default()
        })
        .unwrap();
        let list = adapter.arguments("list", "all()", &CargoScope::Workspace);
        let run = adapter.arguments("run", "all()", &CargoScope::Workspace);
        assert_eq!(&list[..3], ["cargo", "nextest", "list"]);
        assert_eq!(&run[..3], ["cargo", "nextest", "run"]);
        assert!(
            list.windows(2)
                .any(|pair| pair == ["--cargo-message-format", "json"])
        );
        assert_eq!(&list[3..], &run[3..]);
    }
}
