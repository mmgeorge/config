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
use std::collections::{BTreeMap, BTreeSet};

const OUTPUT_LIMIT: usize = 32 * 1024 * 1024;

/// Retain every planned case while separating ambiguous native binary names for execution.
struct ExactPlan {
    items: Vec<super::super::TestItem>,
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

    /// Apply the same package, target and profile selection to list and run.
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
            "json,json-render-diagnostics".into(),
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
        let (output, result) = capture_filtered(context, &args, |line| {
            build::consume(line, workspace, events.as_deref_mut())
        })
        .await?;
        if !result.exit.success {
            return Err(command_failure(version.operation("list"), &result));
        }
        nextest_metadata::TestListSummary::parse_json(&output).map_err(|error| {
            AdapterError::Protocol(format!("{}: {error}", version.operation("list")))
        })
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
        let locations = static_locations(workspace, |binary| selected.contains_key(binary))?;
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
            groups,
        })
    }
}

impl CheckAdapter for RustNextestAdapter {
    /// Get the catalog key owned by this adapter.
    fn kind(&self) -> &'static str {
        "rust_nextest"
    }
    /// Include all build and execution options in evidence identity.
    fn evidence_identity(&self) -> serde_json::Value {
        serde_json::json!({"kind":self.kind(),"options":self.options})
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
        use forge_checks::explicit::{CaseAddress, Selector};
        // Publish the exact case set before starting any test execution.
        events.accept(TestEvent::Phase {
            name: TestPhase::Build,
            message: None,
        })?;
        let workspace = self.workspace(context).await?;
        let version = self.installed_version(context).await?;
        let filter = match selector {
            Some(Selector::Filter { filter }) => filter::name_substring(filter),
            _ => filter::compile(selection, &workspace, context.workspace)?,
        };
        let ExactPlan { items, groups } = self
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
        if let Some(Selector::Filter { filter }) = selector
            && !items.iter().any(|item| item.case)
        {
            return Err(AdapterError::Selection(format!(
                "no nextest cases match filter {filter:?}"
            )));
        }
        events.accept(TestEvent::Plan {
            cases: items
                .iter()
                .filter(|item| item.case)
                .map(|item| item.id.clone())
                .collect(),
            items,
            widened: filter.widened,
        })?;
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
            let mut args = self.arguments("run", &expression, &filter.scope);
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
                let mut running = false;
                while let Some(line) = process.next_line().await? {
                    if build::consume(&line, &workspace, Some(events))? {
                        continue;
                    }
                    if !running {
                        events.accept(TestEvent::Phase {
                            name: TestPhase::Run,
                            message: None,
                        })?;
                        running = true;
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
                let _ = process.wait().await;
                return Err(match error {
                    AdapterError::Protocol(message) => {
                        AdapterError::Protocol(format!("{}: {message}", version.operation("run")))
                    }
                    error => error,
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
        let _ = process.wait().await;
        return Err(error);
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
        let metadata = serde_json::json!({
            "metadata": {"forge": {"package-scoped-nextest": true}},
            "workspace_root": "repo",
            "workspace_members": ["core", "other"],
            "packages": [
                {"id":"core","name":"core","manifest_path":"repo/core/Cargo.toml","targets":[
                    {"kind":["lib"],"name":"custom","src_path":"repo/core/src/lib.rs","test":true},
                    {"kind":["test"],"name":"behavior","src_path":"repo/core/tests/behavior.rs","test":true}
                ]},
                {"id":"other","name":"other","manifest_path":"repo/other/Cargo.toml","targets":[
                    {"kind":["lib"],"name":"other","src_path":"repo/other/src/lib.rs","test":true}
                ]}
            ]
        });
        let mut workspace =
            WorkspaceModel::parse(&metadata.to_string(), &adapter.build, &|_| unreachable!())
                .unwrap();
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
        for operation in ["list", "run"] {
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

    /// Retain the operating-system launch cause and actionable Cargo installation guidance.
    #[test]
    fn missing_cargo_preserves_launch_cause() {
        let error = launch_error(
            "cargo",
            AdapterError::Launch(std::io::Error::from(std::io::ErrorKind::NotFound)),
        );
        assert!(
            error
                .to_string()
                .contains("rustup toolchain install stable")
        );
        let AdapterError::ToolLaunch { tool, source, .. } = error else {
            panic!("launch error lost its typed cause");
        };
        assert_eq!(tool, "cargo");
        assert_eq!(source.kind(), std::io::ErrorKind::NotFound);
    }

    /// Route version, list, and run through exactly the configured argument prefix.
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
        for operation in ["list", "run"] {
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
        assert_eq!(&list[3..], &run[3..]);
    }
}
