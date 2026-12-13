use super::*;
use forge_transcript::checks::{
    CheckAction, CheckRows, rows,
    summary::{CheckLeaf, LeafResult},
};

impl CheckRows for TimelineRenderer<'_> {
    type Group = Section;

    /// Renders one execution with compact status and lazily expanded diagnostics.
    fn check_leaf(&mut self, leaf: &CheckLeaf<'_>, label: &str) -> Result<()> {
        let check = leaf.check;
        let call_id = match leaf.result {
            LeafResult::Case(case) => self.display.test_case(&check.id, &case.id),
            LeafResult::NotFound(id) => self.display.test_case(&check.id, id),
            LeafResult::Command => self.display.check(&check.id),
        };
        let expanded = self.expansion.get(&format!("{call_id}:tool")).copied() == Some(true);
        let limit = self
            .tool_limit
            .get(&format!("{call_id}:tool"))
            .copied()
            .unwrap_or(super::super::tool::INITIAL_INLINE_BYTES);
        let width = self.content_width();
        let renderer = TranscriptRenderer::new(width)?;
        let start = self.block.len();
        let (heading, output) =
            renderer.check_output(leaf, label, call_id, self.now_ms, expanded)?;
        self.push(heading)?;
        self.action.insert(
            TargetId(format!("{call_id}:tool")),
            TranscriptAction::Tool { call_id },
        );
        if expanded {
            for chunk in 0..output.inline_prefix_chunks(limit)? {
                let block = renderer.tool_body(&call_id, &output, true, chunk)?;
                for target in &block.metadata.target {
                    self.action
                        .insert(target.id.clone(), TranscriptAction::Tool { call_id });
                }
                self.push(block)?;
            }
            self.push(renderer.tool_hidden(&call_id, &output, true)?)?;
        } else {
            for suffix in ["preview", "hidden"] {
                self.push(BufferBlock {
                    id: BlockId(format!("{call_id}:{suffix}")),
                    text: Default::default(),
                    metadata: Default::default(),
                })?;
            }
        }
        rows::details(self, call_id, leaf)?;
        self.fold(start, &format!("{call_id}:tool"), true, NodeKind::Tool);
        if let Some(node) = &mut self.block[start].metadata.node {
            node.more = expanded && output.inline_prefix_chunks(limit)? < output.inline_chunks()?;
        }
        self.tool.insert(call_id, output);
        Ok(())
    }

    fn source_key(source: &[u8]) -> String {
        crate::plan::digest(source)
    }

    fn check_row(&mut self, id: &str, text: &str, action: Option<CheckAction>) -> Result<()> {
        self.literal(
            id,
            text,
            action.map(|action| match action {
                CheckAction::File { path, line, column } => {
                    TranscriptAction::File { path, line, column }
                }
                CheckAction::Quickfix { title, items } => {
                    TranscriptAction::Quickfix { title, items }
                }
            }),
        )
    }

    fn begin_group(&mut self, indent: usize) -> Self::Group {
        self.begin_section(indent)
    }

    fn finish_group(&mut self, group: Self::Group, id: &str, closed: bool) {
        self.finish_section(group, id, closed);
    }
}

impl TimelineRenderer<'_> {
    pub(super) fn checks(
        &mut self,
        run: &crate::checks::CheckRun,
        separate: bool,
        summary: Option<&str>,
    ) -> Result<()> {
        anyhow::ensure!(
            run.state != crate::checks::CheckState::Running,
            "active checks belong to session status"
        );
        if separate && self.leading_separator {
            self.literal(&format!("{}:separator", run.id), "", None)?;
        }
        let heading = summary.map_or_else(|| rows::heading(run), str::to_owned);
        self.literal(&format!("{}:checks", run.id), &heading, None)?;
        let checks = self.begin_section(2);
        if summary.is_none()
            && run
                .context
                .as_ref()
                .is_none_or(|context| context.trigger == "Plan execution")
        {
            self.literal(
                &format!("{}:declarations", run.id),
                &format!(
                    "Declarations · {}",
                    if run.progress.conforms() {
                        "match"
                    } else {
                        "differ"
                    }
                ),
                None,
            )?;
            let declarations = self.begin_section(2);
            for (index, finding) in run.progress.findings().iter().enumerate() {
                self.literal(&format!("{}:finding:{index}", run.id), finding, None)?;
            }
            for (index, change) in run.progress.declaration_changes.iter().enumerate() {
                self.diff(
                    &format!("{}:declaration:{index}", run.id),
                    &change.name,
                    &change.diff,
                    "",
                    Some((&change.path, &change.name)),
                    None,
                )?;
            }
            self.finish_section(declarations, &format!("{}:declarations", run.id), true);
        }
        let now_ms = self.now_ms;
        rows::categories(self, run, now_ms)?;
        self.finish_section(checks, &format!("{}:checks", run.id), true);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::ExchangeObservation as _;
    use forge_checks::{CheckState, results::CaseStatus};
    use forge_exchange::checks::CheckRun;
    use forge_transcript::checks::summary::check_summary;
    use serde_json::json;

    /// Summaries distinguish latest definition outcomes, unique cases, and all executions.
    #[test]
    fn summaries_count_definitions_cases_and_runs_independently() -> Result<()> {
        let mut commands = Vec::new();
        for (index, definition, category, state, cases) in [
            (0, "typecheck", "typecheck", "passed", vec![]),
            (
                1,
                "tests",
                "test",
                "failed",
                vec![("first", "passed"), ("second", "failed")],
            ),
            (2, "format", "format", "passed", vec![]),
            (3, "lint", "lint", "passed", vec![]),
            (4, "build", "build", "failed", vec![]),
            (
                5,
                "tests",
                "test",
                "passed",
                vec![("second", "passed"), ("third", "passed")],
            ),
            (6, "build", "build", "passed", vec![]),
        ] {
            let result = (category == "test").then(|| {
                json!({
                    "category":"tests", "selection":{"ids":[],"affected":[]}, "items":[],
                    "cases":cases.into_iter().map(|(id, status)| json!({
                        "id":id,"status":status,"failures":[],"output_truncated_bytes":0
                    })).collect::<Vec<_>>(),
                    "not_found":[],"error":null,"protocol_error":null,"exit":0,
                    "cancelled":false,"unsupported":false,"output_truncated_bytes":0
                })
            });
            commands.push(json!({
                "id":format!("command-{index}"),"command":"fixture","state":state,
                "started_at_ms":index * 100,"completed_at_ms":(index + 1) * 100,
                "exit_code":0,"error":null,"stdout":"unused","stderr":"unused",
                "output":"unused","output_bytes":0,"preview":"","result":result,
                "context":{"purpose":"verify","definition_id":definition,"name":definition,
                    "area":".","reason":"selected","matched_files":[],"category":category,
                    "directory":".","selection":{"kind":"files","files":[format!("scope-{index}")]},
                    "resolved":null,"depends_on":[]}
            }));
        }
        let mut run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":0,"completed_at_ms":700,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":commands
        }))?;
        assert_eq!(
            check_summary(&run),
            "7 runs · 5/5 checks passed · 3/3 cases passed"
        );
        let projected = project(
            &TimelineEntry::Checks {
                id: "run".into(),
                created_at_ms: 0,
                run: run.clone().into(),
            },
            &WidthProfile::default(),
            FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            text.contains("Checks · 700ms · 7 runs · 5/5 checks passed · 3/3 cases passed"),
            "{text}"
        );
        assert!(
            text.contains("Tests · 200ms · 2 runs · 1/1 checks passed · 3/3 cases passed"),
            "{text}"
        );
        assert!(
            text.contains("Builds · 200ms · 2 runs · 1/1 passed"),
            "{text}"
        );
        assert!(!text.contains("attempt"), "{text}");
        run.commands[5].state = CheckState::Failed;
        if let Some(crate::checks::adapter::AdapterResult::Tests(result)) =
            &mut run.commands[5].result
        {
            result.cases[0].status = Some(CaseStatus::Failed);
        }
        assert_eq!(
            check_summary(&run),
            "7 runs · 4/5 checks passed · 2/3 cases passed"
        );
        Ok(())
    }

    /// Record one Plan-execution run on an empty exchange and render the exchange's rows.
    fn exchange_rows(state: &str) -> Result<String> {
        let mut exchange: crate::exchange::Exchange = serde_json::from_value(json!({
            "id":"implement","session_id":"session","agent_id":"session:primary","ordinal":1,
            "prompt":"Implement","state":"complete","kind":"plan_execution",
            "created_at_ms":1,"completed_at_ms":2,"attributed_matches_checkpoint":true,
            "node_list":[]
        }))?;
        let command = |id: &str, selected: bool, error: &str| {
            json!({
                "id":id,"command":"fixture","state":"skipped","selected":selected,
                "started_at_ms":null,"completed_at_ms":null,"exit_code":null,"error":error,
                "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,
                "preview":"","result":null,
                "context":{"purpose":"verify","definition_id":id,"name":id,"area":".",
                    "reason":error,"matched_files":[],"category":id,"directory":".",
                    "selection":{"kind":"all"},"resolved":null,"depends_on":[]}
            })
        };
        let run: CheckRun = serde_json::from_value(json!({
            "id":"plan-run","owner":crate::timeline::TimelineOwner::exchange(&exchange),
            "revision":1,"shell":"system","executable":null,"workspace":".",
            "environment_digest":"test","started_at_ms":10,"completed_at_ms":20,"state":state,
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},
            "commands":[
                command("lint", true, "Not started: planned test resolution has not completed"),
                command("build", false, "Automatic execution disabled"),
            ]
        }))?;
        exchange.record_check(run)?;
        Ok(
            crate::buffer::projection::tests::project_rows(&TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: 1,
                exchange: exchange.into(),
                agent_by_id: HashMap::new(),
            })?
            .join("\n"),
        )
    }

    /// A completed execution shows one completion row, after the response of the turn whose
    /// checks completed it, although the passing run and the completion were both recorded
    /// after that response.
    #[test]
    fn plan_completion_is_one_row_after_the_response() -> Result<()> {
        use crate::turn::test_support;
        let mut exchange: crate::exchange::Exchange = serde_json::from_value(json!({
            "id":"implement","session_id":"session","agent_id":"session:primary","ordinal":1,
            "prompt":"Implement","state":"running","kind":"plan_execution","created_at_ms":0,
            "attributed_matches_checkpoint":false,"node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = test_support::address(&exchange, "implement");
        exchange.start_turn(address.clone(), 0)?;
        let response = "Implemented the allocation.";
        exchange.observe_event(
            &test_support::message(
                &address,
                "response",
                Some(forge_provider_api::AgentMessageRole::Response),
                response,
            ),
            1,
        )?;
        exchange.observe_event(
            &test_support::message_completed(&address, "response", response),
            1,
        )?;
        exchange.observe_event(
            &test_support::completed_event(
                &address,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                2,
            ),
            2,
        )?;
        let run: CheckRun = serde_json::from_value(json!({
            "id":"plan-run","owner":crate::timeline::TimelineOwner::exchange(&exchange),
            "revision":1,"shell":"system","executable":null,"workspace":".",
            "environment_digest":"test","started_at_ms":3,"completed_at_ms":4,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":[]
        }))?;
        exchange.record_check(run)?;
        exchange.node_list.push(serde_json::from_value(
            json!({"kind":"plan_event","event":{
                "id":"implement:complete","node_count":exchange.node_list.len(),
                "content":{"kind":"execution","event":{"kind":"completed","title":"Allocate money"}}
            }}),
        )?);
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 5)?;
        let rows = crate::buffer::projection::tests::project_rows(&TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            exchange: exchange.into(),
            agent_by_id: HashMap::new(),
        })?;
        let completion = rows
            .iter()
            .enumerate()
            .filter(|(_, row)| row.contains("Plan complete: Allocate money"))
            .map(|(index, _)| index)
            .collect::<Vec<_>>();
        let response = rows.iter().position(|row| row.contains(response));
        assert_eq!(completion.len(), 1, "{rows:#?}");
        assert!(
            response.is_some_and(|response| response < completion[0]),
            "{rows:#?}"
        );
        Ok(())
    }

    /// A failed run whose selected checks never started names its cause and lists those checks,
    /// leaving out checks that were never selected.
    #[test]
    fn exchange_results_report_a_failed_run_that_started_no_check() -> Result<()> {
        let text = exchange_rows("failed")?;
        assert!(!text.contains("No automatic checks ran"), "{text}");
        assert!(
            text.lines()
                .any(|row| row.contains("Checks · 0ms · failed · ")
                    && row.contains("planned test resolution has not completed")),
            "{text}"
        );
        assert!(text.contains("lint · Skipped"), "{text}");
        assert!(!text.contains("build"), "{text}");
        Ok(())
    }

    /// Render restored diagnostics with precise source links, severity groups, and artifacts.
    #[test]
    fn diagnostics_keep_source_actions_and_severity_after_restore() -> Result<()> {
        let mut fixture = json!({
            "id":"diagnostic-run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"compiler","command":"compiler","state":"failed","started_at_ms":1,"completed_at_ms":11,"exit_code":0,
                "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":"compiler","name":"Compiler","area":".","reason":"selected","matched_files":[],"category":"build","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
                "result":{"category":"diagnostics","selection":{"paths":[]},"widened":null,
                    "targets":[{"id":"unfinished","status":null,"duration_ms":null}],
                    "diagnostics":[
                        {"severity":"warning","message":"unused value","path":"src/main.rs"},
                        {"severity":"error","message":"wrong type","path":"src/main.rs","range":{"start":{"line":7,"column":3}},"code":"E0001"},
                        {"severity":"info","message":"additional context"}],
                    "truncated":{"error":2},"truncated_bytes":9,"artifacts":[["target/program","binary"]],
                    "error":null,"protocol_error":null,"exit":0,"cancelled":false,"unsupported":false}}]
        });
        let mut retry = fixture["commands"][0].clone();
        retry["id"] = json!("compiler-retry");
        retry["state"] = json!("passed");
        retry["started_at_ms"] = json!(11);
        retry["completed_at_ms"] = json!(21);
        retry["result"]["diagnostics"] = json!([{"severity":"warning","message":"retry warning"}]);
        retry["result"]["truncated"] = json!({});
        retry["result"]["targets"] = json!([]);
        retry["result"]["artifacts"] = json!([]);
        fixture["commands"].as_array_mut().unwrap().push(retry);
        let run: CheckRun = serde_json::from_value(fixture)?;
        let projected = project(
            &TimelineEntry::Checks {
                id: run.id.clone(),
                created_at_ms: 1,
                run: run.into(),
            },
            &WidthProfile::default(),
            FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        for expected in [
            "Builds · 20ms · 2 runs · 1/1 passed",
            "Run 1 · Failed · 10ms · 3 errors · 1 warning",
            "Run 2 · Passed · 10ms · 1 warning",
            "Errors · 3",
            "Warnings · 1",
            "7:3: wrong type [E0001]",
            "unfinished · Not run",
            "target/program · binary",
            "2 additional diagnostics omitted",
            "9 bytes of diagnostic text omitted",
        ] {
            assert!(text.contains(expected), "{text}");
        }
        let blocks = &projected.entry.block;
        let index = |needle: &str| {
            blocks
                .iter()
                .position(|block| {
                    block
                        .text
                        .wire_rows()
                        .iter()
                        .any(|row| row.contains(needle))
                })
                .unwrap_or_else(|| panic!("missing {needle} in {text}"))
        };
        let build = index("Builds ·");
        let first = index("Run 1 ·");
        let second = index("Run 2 ·");
        assert_eq!(first, build + 1, "{text}");
        for (start, detail) in [(first, "wrong type"), (second, "retry warning")] {
            assert!(blocks[start + 1].text.wire_rows()[0].contains("Log"));
            assert_eq!(
                blocks[start + 1].metadata.node.as_ref().unwrap().kind,
                NodeKind::Tool
            );
            let fold = &blocks[start].metadata.fold[0];
            assert!(fold.closed);
            let end = blocks
                .iter()
                .position(|block| block.id == fold.end.block)
                .unwrap();
            assert!((start + 2..=end).contains(&index(detail)), "{text}");
            if start == first {
                assert!(end < second, "{text}");
            }
        }
        assert!(text.find("wrong type") < text.find("unused value"));
        assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:7, column:Some(3) } if path == "src/main.rs")));
        let quickfix = projected
            .action
            .values()
            .find_map(|action| match action {
                TranscriptAction::Quickfix { items, .. } => Some(items),
                _ => None,
            })
            .expect("located diagnostics expose quickfix");
        assert_eq!(
            quickfix.len(),
            2,
            "unlocated diagnostics must not enter quickfix"
        );
        assert_eq!(quickfix[0].line, None);
        assert_eq!(quickfix[1].line, Some(7));
        assert_eq!(quickfix[1].column, Some(3));
        assert_eq!(quickfix[1].message, "wrong type [E0001]");
        assert_eq!(
            quickfix[1].severity,
            crate::checks::adapter::events::Severity::Error
        );
        assert!(text.contains("Load diagnostics into quickfix · 2 located diagnostics"));
        let info = projected
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("Information · 1"))
            })
            .unwrap();
        assert_eq!(
            info.metadata.node.as_ref().unwrap().default_display,
            NodeDisplay::Heading
        );
        Ok(())
    }

    /// Keep restored formatting failures, details, and file navigation visible.
    #[test]
    fn format_results_preserve_file_details_after_restore() -> Result<()> {
        let run: CheckRun = serde_json::from_value(json!({
            "id":"format-run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"formatter","command":"formatter","state":"failed","started_at_ms":1,"completed_at_ms":11,"exit_code":0,
                "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":"formatter","name":"Formatter","area":".","reason":"selected","matched_files":[],"category":"format","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
                "result":{"category":"format","operation":"check","selection":{"paths":[]},"widened":"checked workspace",
                    "files":[{"path":"src/main.rs","status":"unformatted","message":"needs formatting","diff":"-old\n+new"},
                             {"path":"src/missing.rs","status":null,"message":null,"diff":null}],
                    "truncated_bytes":9,"error":null,"protocol_error":null,"exit":0,"cancelled":false,"unsupported":false}}]
        }))?;
        let projected = project(
            &TimelineEntry::Checks {
                id: run.id.clone(),
                created_at_ms: 1,
                run: run.into(),
            },
            &WidthProfile::default(),
            FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        for expected in [
            "src/main.rs · Unformatted",
            "src/missing.rs · Not run",
            "needs formatting",
            "-old",
            "+new",
            "checked workspace",
            "9 bytes of format detail omitted",
        ] {
            assert!(text.contains(expected), "{text}");
        }
        assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:1, .. } if path == "src/main.rs")));
        Ok(())
    }

    /// Expand one capped log from the live capture.
    #[test]
    fn structured_stdout_renders_lazily_in_one_capped_log() -> Result<()> {
        use crate::checks::adapter::OutputFormat;

        let mut run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"command","command":"test","state":"passed","started_at_ms":1,"completed_at_ms":11,
                "exit_code":0,"error":null,"stdout":"unused","stderr":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":"tests","name":"Tests","area":".","reason":"selected","matched_files":[],"category":"test","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]}}]
        }))?;
        let capture = crate::checks::LiveCheckOutput::new();
        run.commands[0].live_output = capture.clone();
        capture.stderr(b"runner stderr\n");
        capture.stdout(b"{\"count\":2}\n", true);
        let entry = TimelineEntry::Checks {
            id: run.id.clone(),
            created_at_ms: 1,
            run: run.into(),
        };
        let mut registry = crate::buffer::identity::DisplayRegistry::default();
        let mut render = |entry: &TimelineEntry, expansion: &HashMap<String, bool>| {
            project(
                entry,
                &WidthProfile::default(),
                FIXTURE_NOW_MS,
                false,
                expansion,
                &HashMap::new(),
                &mut registry,
            )
        };
        let legacy = render(&entry, &HashMap::new())?;
        let legacy_id = legacy.tool.keys().next().context("missing legacy log")?;
        let legacy_expanded = render(
            &entry,
            &HashMap::from([(format!("{legacy_id}:tool"), true)]),
        )?;
        let legacy_body = legacy_expanded
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("{\"count\":2}"))
            })
            .context("missing plain legacy output")?;
        assert!(
            legacy_body
                .metadata
                .decoration
                .iter()
                .all(|span| !span.capture.ends_with(".json"))
        );
        assert!(capture.set_format(OutputFormat::Jsonl));
        capture.adapter_stdout(
            "{\"count\":2}\n".repeat(110).as_bytes(),
            false,
            OutputFormat::Jsonl,
        );
        let collapsed = render(&entry, &HashMap::new())?;
        assert_eq!(collapsed.tool.len(), 1);
        let mut expansion = HashMap::new();
        for id in collapsed.tool.keys() {
            expansion.insert(format!("{id}:tool"), true);
        }
        let expanded = render(&entry, &expansion)?;
        let text = expanded
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(text.contains("\"count\": 2"), "{text}");
        assert!(!text.contains("runner stderr"));
        assert!(!text.contains("Stdout · JSONL"));
        assert!(!text.contains("{\"count\":2}"));
        let body = expanded
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .metadata
                    .decoration
                    .iter()
                    .any(|span| span.capture == "@number.json")
            })
            .context("missing JSON syntax highlighting")?;
        assert_eq!(body.text.row_count(), 100);
        assert!(body.metadata.target.iter().any(|target| {
            matches!(
                expanded.action.get(&target.id),
                Some(TranscriptAction::Tool { .. })
            )
        }));
        assert!(
            expanded
                .entry
                .block
                .iter()
                .all(|block| { block.metadata.node.as_ref().is_none_or(|node| !node.more) })
        );
        assert!(
            collapsed
                .tool
                .values()
                .all(|tool| tool.preview(true).unwrap().row.is_empty())
        );
        Ok(())
    }

    /// Render contract outcomes, source navigation, and per-case output with stable identities.
    #[test]
    fn adapter_cases_preserve_status_locations_output_and_identity() -> Result<()> {
        let items = json!([
            {"id":"root#","label":"Suite"},
            {"id":"parent#","parent":"root#","label":"spec.lua"},
            {"id":"other-root#","label":"Suite"},
            {"id":"other-parent#","parent":"other-root#","label":"spec.lua"}
        ]);
        let cases = json!([
            {"id":"pass#","status":"passed","duration_ms":3,"failures":[],"item":{"id":"pass#","parent":"parent#","label":"works","case":true},"output":null,"output_truncated_bytes":0},
            {"id":"fail#","status":"failed","duration_ms":4,"failures":[{"message":"expected value","path":"spec.lua","line":17}],"item":{"id":"fail#","parent":"parent#","label":"breaks","case":true},"output_truncated_bytes":2},
            {"id":"other-fail#","status":"failed","duration_ms":4,"failures":[],"item":{"id":"other-fail#","parent":"other-parent#","label":"other failure","case":true},"output":null,"output_truncated_bytes":0},
            {"id":"pending#","status":null,"duration_ms":null,"failures":[],"item":{"id":"pending#","parent":"parent#","label":"unfinished","case":true},"output":null,"output_truncated_bytes":0}
        ]);
        let mut run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"command","command":"test","state":"failed","started_at_ms":1,"completed_at_ms":11,
                "exit_code":1,"error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":"tests","name":"Tests","area":".","reason":"selected","matched_files":[],"category":"test","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
                "result":{"category":"tests","selection":{"ids":[],"affected":[]},"items":items,"widened":null,"cases":cases,"not_found":["missing#"],"error":null,"protocol_error":null,"exit":1,"cancelled":false,"unsupported":false,"output_truncated_bytes":2}}]
        }))?;
        let Some(crate::checks::adapter::AdapterResult::Tests(result)) =
            run.commands[0].result.as_mut()
        else {
            unreachable!("fixture has test results")
        };
        result.cases[1].restore_output(Some("case output only\n".into()));
        let mut registry = crate::buffer::identity::DisplayRegistry::default();
        let render = |run: &CheckRun, registry: &mut crate::buffer::identity::DisplayRegistry| {
            project(
                &TimelineEntry::Checks {
                    id: "run".into(),
                    created_at_ms: 1,
                    run: run.clone().into(),
                },
                &WidthProfile::default(),
                FIXTURE_NOW_MS,
                false,
                &HashMap::new(),
                &HashMap::new(),
                registry,
            )
        };
        let mut projected = render(&run, &mut registry)?;
        let heading = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == "run:checks")
            .unwrap();
        assert!(heading.text.wire_rows()[0].contains("Checks · "));
        assert_eq!(
            heading.metadata.node.as_ref().unwrap().display,
            NodeDisplay::Heading
        );
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        let run_heading = projected
            .entry
            .block
            .iter()
            .find(|block| block.text.wire_rows()[0].starts_with("Run 1 · Tests"))
            .unwrap();
        assert_eq!(
            run_heading
                .text
                .wire_rows()
                .join(" ")
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" "),
            "Run 1 · Tests · Failed · 10ms · 1 passed · 2 failed · 1 not run · 1 not found"
        );
        for expected in [
            "Suite/spec.lua",
            "breaks · Failed",
            "unfinished · Not run",
            "missing# · Not found",
            "spec.lua:17: expected value",
            "2 bytes of case output omitted",
        ] {
            assert!(text.contains(expected), "{text}");
        }
        assert!(text.find("breaks · Failed") < text.find("Passed and skipped"));
        let successful = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0.ends_with(":passed"))
            .unwrap();
        assert_eq!(
            successful.metadata.node.as_ref().unwrap().default_display,
            NodeDisplay::Heading
        );
        assert!(projected.action.values().any(
            |action| matches!(action, TranscriptAction::File {path,line:17, ..} if path == "spec.lua")
        ));
        let failed = projected
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("breaks · Failed"))
            })
            .unwrap();
        let failed_id = failed.id.clone();
        let parent_id = failed
            .metadata
            .node
            .as_ref()
            .unwrap()
            .parent
            .as_ref()
            .unwrap()
            .clone();
        let parent = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == parent_id.0)
            .unwrap();
        assert!(
            parent
                .text
                .wire_rows()
                .iter()
                .any(|row| row.trim() == "Suite/spec.lua")
        );
        let root_id = parent
            .metadata
            .node
            .as_ref()
            .unwrap()
            .parent
            .as_ref()
            .unwrap();
        let root = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == root_id.0)
            .unwrap();
        assert!(
            root.text
                .wire_rows()
                .iter()
                .any(|row| row.trim() == "Failed and incomplete · 4 cases")
        );
        let other = projected
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("other failure · Failed"))
            })
            .unwrap();
        assert_ne!(
            other
                .metadata
                .node
                .as_ref()
                .unwrap()
                .parent
                .as_ref()
                .unwrap(),
            &parent_id
        );
        let TranscriptAction::Tool { call_id } = projected
            .action
            .get(&TargetId(failed_id.0.clone()))
            .unwrap()
        else {
            panic!("case output action missing")
        };
        let view = projected.tool.get_mut(call_id).unwrap();
        assert_eq!(view.preview(true)?.row, ["case output only"]);
        let Some(crate::checks::adapter::AdapterResult::Tests(tests)) = &mut run.commands[0].result
        else {
            panic!("test results missing")
        };
        tests.cases.reverse();
        tests.items.reverse();
        // Exercise the same retained tree after a history serialization round trip.
        run = serde_json::from_slice(&serde_json::to_vec(&run)?)?;
        let reordered = render(&run, &mut registry)?;
        let row = reordered
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("breaks · Failed"))
            })
            .unwrap();
        assert_eq!(row.id, failed_id);
        assert_eq!(
            row.metadata.node.as_ref().unwrap().parent.as_ref(),
            Some(&parent_id)
        );
        let missing_output = render(&run, &mut registry)?;
        assert!(
            missing_output
                .tool
                .values()
                .any(|view| view
                    .preview(true)
                    .is_ok_and(|preview| preview.row.iter().any(
                        |row| row.contains("Raw output is available only from the live run.")
                    )))
        );
        let mut retry = run.commands[0].clone();
        retry.id = "runner-only".into();
        retry.result = None;
        retry.error = Some("runner could not start".into());
        run.commands.push(retry);
        assert!(check_summary(&run).starts_with("2 runs · "));
        assert!(check_summary(&run).contains("1/3 cases passed"));
        let retried = render(&run, &mut registry)?;
        let blocks = &retried.entry.block;
        let position = |needle: &str| {
            blocks
                .iter()
                .position(|block| {
                    block
                        .text
                        .wire_rows()
                        .iter()
                        .any(|row| row.contains(needle))
                })
                .unwrap_or_else(|| panic!("missing {needle}"))
        };
        let first = position("Run 1 · Tests");
        let second = position("Run 2 · Tests · Failed · 10ms · no cases reported");
        let first_end = &blocks[first].metadata.fold[0].end.block;
        let first_end = blocks
            .iter()
            .position(|block| &block.id == first_end)
            .unwrap();
        assert!(first < position("breaks · Failed") && first_end < second);
        assert_eq!(
            position("Runner failure · runner could not start"),
            second + 1
        );
        assert!(blocks[second + 2].text.wire_rows()[0].contains("Log"));
        Ok(())
    }

    #[test]
    fn categories_preserve_file_groups_repeated_runs_and_original_outcomes() -> Result<()> {
        let mut commands = Vec::new();
        for (index, category, file, state) in [
            (0, "format", "src/main.rs", "passed"),
            (1, "format", "src/main.rs", "failed"),
            (2, "test", "tests/ui.lua", "passed"),
            (3, "lint", "src/main.rs", "passed"),
            (4, "build", "game", "passed"),
        ] {
            commands.push(json!({
                "id":format!("run:{index}"), "command":"echo checked", "state":state,
                "started_at_ms":1,"completed_at_ms":1 + (index + 1) * 100,"exit_code":if state == "failed" {1} else {0},
                "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":category,"name":format!("{category} check"),"area":".","reason":"selected",
                    "matched_files":[file],"category":category,"directory":".","selection":{"kind":"files","files":[file]},
                    "resolved":null,"depends_on":[]}
            }));
        }
        let run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":commands
        }))?;
        let projected = project(
            &TimelineEntry::Checks {
                id: "run".into(),

                created_at_ms: 1,
                run: (run.clone()).into(),
            },
            &WidthProfile::default(),
            crate::buffer::projection::FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let blocks = &projected.entry.block;
        let text = blocks
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(text.contains("5 runs · 3/4 checks passed"), "{text}");
        for category in ["Formatting", "Lint", "Tests", "Builds"] {
            assert!(text.contains(category));
        }
        assert!(text.contains("Run 1") && text.contains("Run 2"));
        assert!(
            text.contains("src/main.rs · 1 passed · 1 failed · 300ms"),
            "{text}"
        );
        assert!(text.contains("Run 1 · Passed · 100ms"), "{text}");
        assert!(text.contains("Run 2 · Failed · 200ms"), "{text}");
        assert!(
            text.contains("Formatting · 300ms · 2 runs · 0/1 passed"),
            "{text}"
        );
        assert!(
            text.contains("Tests · 300ms · 1 run · 1/1 checks passed"),
            "{text}"
        );
        assert!(!text.contains("format check"), "{text}");
        assert!(text.contains("Failed"));
        for category in ["format", "lint", "test", "build"] {
            let block = blocks
                .iter()
                .find(|block| block.id.0 == format!("run:category:{category}"))
                .unwrap();
            assert_eq!(
                block.metadata.node.as_ref().unwrap().default_display,
                NodeDisplay::Heading
            );
            assert_eq!(
                block.metadata.node.as_ref().unwrap().display,
                NodeDisplay::Heading
            );
            assert_eq!(
                block
                    .metadata
                    .node
                    .as_ref()
                    .unwrap()
                    .parent
                    .as_ref()
                    .unwrap()
                    .0,
                "run:checks"
            );
        }
        let mut retried = run.clone();
        for attempt in 2..5 {
            let mut command = run.commands[1].clone();
            command.id = format!("retry-{attempt}");
            command.state = if attempt == 4 {
                CheckState::Passed
            } else {
                CheckState::Failed
            };
            retried.commands.push(command);
        }
        let mut independent = run.commands[0].clone();
        independent.id = "independent".into();
        independent.context.as_mut().unwrap().definition_id = "other-format".into();
        retried.commands.push(independent);
        assert_eq!(check_summary(&retried), "9 runs · 5/5 checks passed");
        let mut regression = run.commands[1].clone();
        regression.id = "regression".into();
        retried.commands.push(regression.clone());
        assert_eq!(check_summary(&retried), "10 runs · 4/5 checks passed");
        regression.id = "excluded".into();
        regression.state = CheckState::Skipped;
        retried.commands.push(regression);
        assert_eq!(check_summary(&retried), "10 runs · 4/5 checks passed");

        let mut failed_run = run;
        failed_run.commands[0].state = CheckState::Failed;
        failed_run.commands[1].completed_at_ms = None;
        let failed_projection = project(
            &TimelineEntry::Checks {
                id: "run".into(),

                created_at_ms: 1,
                run: (failed_run).into(),
            },
            &WidthProfile::default(),
            crate::buffer::projection::FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let heading = failed_projection
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .find(|row| row.contains("src/main.rs · 0 passed · 2 failed"))
            .expect("failed file group omitted its outcome counts");
        assert_eq!(heading.trim(), "src/main.rs · 0 passed · 2 failed");
        Ok(())
    }

    /// Observe one provider turn that streams the given messages and then completes.
    fn observe_turn(
        exchange: &mut crate::exchange::Exchange,
        turn: &str,
        messages: &[(&str, forge_provider_api::AgentMessageRole, &str)],
        started_at_ms: i64,
        completed_at_ms: Option<i64>,
    ) -> Result<()> {
        use crate::turn::test_support;
        let address = test_support::address(exchange, turn);
        exchange.start_turn(address.clone(), started_at_ms)?;
        for (id, role, text) in messages {
            exchange.observe_event(
                &test_support::message(&address, *id, Some(*role), *text),
                started_at_ms,
            )?;
            exchange.observe_event(
                &test_support::message_completed(&address, id, text),
                started_at_ms,
            )?;
        }
        if let Some(completed_at_ms) = completed_at_ms {
            exchange.observe_event(
                &test_support::completed_event(
                    &address,
                    crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    completed_at_ms,
                ),
                completed_at_ms,
            )?;
        }
        Ok(())
    }

    /// Record a passing check run anchored at the exchange's current source position.
    fn record_passing_check(
        exchange: &mut crate::exchange::Exchange,
        started_at_ms: i64,
    ) -> Result<()> {
        let run: CheckRun = serde_json::from_value(json!({
            "id":format!("run-{started_at_ms}"),
            "owner":crate::timeline::TimelineOwner::exchange(exchange),
            "revision":1,"shell":"system","executable":null,"workspace":".",
            "environment_digest":"test","started_at_ms":started_at_ms,
            "completed_at_ms":started_at_ms + 1,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":[]
        }))?;
        exchange.record_check(run).map(drop)
    }

    fn rows_of(exchange: crate::exchange::Exchange) -> Result<Vec<String>> {
        crate::buffer::projection::tests::project_rows_expanded(&TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            exchange: exchange.into(),
            agent_by_id: HashMap::new(),
        })
    }

    fn check_headings(rows: &[String]) -> usize {
        rows.iter()
            .filter(|row| {
                row.trim_start_matches([' ', '▸', '▾'])
                    .starts_with("Checks · ")
            })
            .count()
    }

    /// A finished check run of a live turn is drawn once, at the exchange's level, even while
    /// the reader has the turn's Thought section open.
    ///
    /// The run was drawn inside the Thought by the commentary that owns it and again beneath the
    /// Thought as the exchange's results, so an expanded live turn showed two `Checks` rows.
    #[test]
    fn a_check_run_of_a_live_turn_is_drawn_once() -> Result<()> {
        use forge_provider_api::AgentMessageRole;
        let mut exchange: crate::exchange::Exchange = serde_json::from_value(json!({
            "id":"goal","session_id":"session","agent_id":"session:primary","ordinal":1,
            "prompt":"Continue","state":"running","created_at_ms":0,
            "attributed_matches_checkpoint":false,"node_list":[]
        }))?;
        exchange.resume(0)?;
        observe_turn(
            &mut exchange,
            "goal",
            &[(
                "commentary",
                AgentMessageRole::Commentary,
                "Checking the TypeScript types before running Vitest.",
            )],
            1,
            None,
        )?;
        record_passing_check(&mut exchange, 2)?;
        let rows = rows_of(exchange)?;
        assert_eq!(check_headings(&rows), 1, "{rows:#?}");
        Ok(())
    }
}
