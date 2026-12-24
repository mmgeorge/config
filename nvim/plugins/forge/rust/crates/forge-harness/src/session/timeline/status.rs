use crate::error::Result;
use crate::session::phase::{SessionPhase, WorkflowActivity};
use crate::session::timeline::StatusState;
use forge_buffer::block::BufferBlock;
use forge_buffer::width::WidthProfile;
use forge_exchange::{ExchangeClock, ExchangeOutcome};
use forge_transcript::heading::ToolTally;
use forge_transcript::status::{StatusChange, StatusChecks, StatusPhase, StatusView};

/// Render a complete replacement of the current phase and activity rows.
pub(super) fn render_change(
    state: &StatusState,
    width: &WidthProfile,
    now_ms: i64,
) -> Result<StatusChange> {
    Ok(StatusChange::Replace {
        source: state.id.clone(),
        rendered: render_status(state, width, now_ms, None)?.map(Box::new),
    })
}

/// Render session facts using the document or inline discussion layout.
pub(super) fn render_status(
    state: &StatusState,
    width: &WidthProfile,
    now_ms: i64,
    inline_tools: Option<ToolTally>,
) -> Result<Option<BufferBlock>> {
    let checks = state.checks.as_ref().map(|checks| StatusChecks {
        clock: checks
            .first_running()
            .map(|run| clock(run.started_at_ms, run.duration_ms)),
        counts: checks.counts(),
        commands: checks.commands(),
    });
    Ok(StatusView {
        id: &state.id,
        phase: phase(&state.status, state.status_thoughts),
        animated: state.status.animated(),
        agents: &state.agents,
        checks,
    }
    .render(width, now_ms, inline_tools)?)
}

fn phase(status: &SessionPhase, show_reasoning: bool) -> StatusPhase<'_> {
    match status {
        SessionPhase::Idle => StatusPhase::Idle,
        SessionPhase::Paused { waiting } => StatusPhase::Paused {
            review_waiting: waiting.is_some(),
        },
        SessionPhase::Blocked { reason } => StatusPhase::Blocked(reason),
        SessionPhase::Stopping {
            collection,
            cancelled,
        } => StatusPhase::Stopping {
            collection: *collection,
            cancelled: *cancelled,
        },
        SessionPhase::Compacting { started_at_ms, .. } => StatusPhase::Compacting(*started_at_ms),
        SessionPhase::Finalizing { outcome, error, .. } => StatusPhase::Finalizing {
            cancelled: *outcome == Some(ExchangeOutcome::Cancelled),
            error: error.as_deref(),
        },
        SessionPhase::Working {
            started_at_ms,
            duration_ms,
            activity,
            reasoning_summary,
            execution,
            ..
        } => StatusPhase::Working {
            label: activity.active_label(),
            handoff: *activity == WorkflowActivity::HandingOff,
            clock: clock(*started_at_ms, *duration_ms),
            attention_files: execution
                .as_deref()
                .filter(|execution| {
                    *activity == WorkflowActivity::Implementing && execution.has_comparison()
                })
                .map(|execution| execution.attention_file_count),
            reasoning_summary: reasoning_summary.as_deref().filter(|_| show_reasoning),
        },
        SessionPhase::AwaitingInput { .. } => StatusPhase::AwaitingInput,
        SessionPhase::AwaitingApproval { .. } => StatusPhase::AwaitingApproval,
        SessionPhase::AwaitingPlanReview { revision, .. } => {
            StatusPhase::AwaitingPlanReview(*revision)
        }
        SessionPhase::RetryingPlanGeneration {
            started_at_ms,
            duration_ms,
            activity,
            ..
        } => StatusPhase::RetryingPlan {
            label: activity.active_label(),
            clock: clock(*started_at_ms, *duration_ms),
        },
        SessionPhase::RetryingProvider { retry, activity } => StatusPhase::RetryingProvider {
            label: activity.active_label(),
            retry,
        },
        SessionPhase::PlanningFailed { reason, .. } => StatusPhase::PlanningFailed(reason),
        SessionPhase::WaitingForAgent { agent_count } => StatusPhase::WaitingForAgent(*agent_count),
    }
}

fn clock(started_at_ms: Option<i64>, elapsed_ms: u64) -> ExchangeClock {
    match started_at_ms {
        Some(started_at_ms) => ExchangeClock::Running {
            started_at_ms,
            elapsed_ms,
        },
        None => ExchangeClock::Paused { elapsed_ms },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::checks::adapter::{
        AdapterProgress, TestSelection,
        events::{TestEvent, TestEventSink, TestPhase},
    };
    use crate::session::checks::{CheckActivity, CheckStatus};
    use crate::session::timeline::StatusAgent;
    use forge_buffer::document::BufferDocument;
    use forge_buffer::identity::DocumentId;
    use std::path::Path;

    struct StatusFixture<'a> {
        id: &'a str,
        status: &'a SessionPhase,
        agents: &'a [StatusAgent],
        status_thoughts: bool,
        checks: Option<&'a CheckStatus>,
    }

    impl StatusFixture<'_> {
        fn render(&self, width: &WidthProfile, now_ms: i64) -> Result<Option<BufferBlock>> {
            self.render_rows(width, now_ms, None)
        }

        fn render_rows(
            &self,
            width: &WidthProfile,
            now_ms: i64,
            inline_tools: Option<ToolTally>,
        ) -> Result<Option<BufferBlock>> {
            render_status(
                &StatusState {
                    id: self.id.into(),
                    status: self.status.clone(),
                    status_thoughts: self.status_thoughts,
                    agents: self.agents.to_vec(),
                    checks: self.checks.cloned(),
                },
                width,
                now_ms,
                inline_tools,
            )
        }
    }

    #[test]
    fn discussion_progress_keeps_tools_and_thought_on_the_working_row() -> Result<()> {
        let status = SessionPhase::Working {
            started_at_ms: Some(0),
            duration_ms: 0,
            activity: WorkflowActivity::Working,
            reasoning_summary: Some("**Thinking through the problem*".into()),
            running_tool: None,
            execution: None,
        };
        let view = StatusFixture {
            id: "discussion:status",
            status: &status,
            agents: &[],
            status_thoughts: true,
            checks: None,
        };
        let tools = forge_transcript::heading::ToolTally {
            successful: 1,
            total: 2,
            denied: 0,
        };
        let width = WidthProfile {
            columns: 80,
            ..WidthProfile::default()
        };
        let block = view.render_rows(&width, 2_000, Some(tools))?.unwrap();
        assert_eq!(
            block.text.wire_rows(),
            ["Working · 2s · 1/2 tools · Thinking through the problem"]
        );
        assert_eq!(
            block.metadata.thought[0].start.column,
            "Working · 2s · 1/2 tools · ".len()
        );
        forge_test_support::protocol::assert_matches_recording("discussion-progress.json", &block);
        let narrow = WidthProfile {
            columns: 32,
            ..width
        };
        let clipped = view.render_rows(&narrow, 2_000, Some(tools))?.unwrap();
        assert_eq!(
            clipped.text.wire_rows(),
            ["Working · 2s · 1/2 tools · Thin…"]
        );
        Ok(())
    }

    // These recordings need exact render times and private child clocks. A live service
    // cannot reproduce the same elapsed labels and byte offsets across runs.
    /// Preserve each selected lifecycle and record the host payload consumed by the editor.
    #[test]
    fn selected_check_tree_matches_editor_recording() -> Result<()> {
        use crate::session::checks::{
            CheckCategory, CheckPurpose, CheckRun, CheckSelection, CheckState, CommandCheck,
        };
        use forge_protocol::checks::{CaseAddress, Invocation, Operation, Selector};
        let command =
            |id: &str, state, started_at_ms, completed_at_ms, exit_code, error: Option<&str>| {
                CommandCheck {
                    id: id.into(),
                    command: id.into(),
                    selected: state != CheckState::Skipped,
                    state,
                    started_at_ms,
                    completed_at_ms,
                    exit_code,
                    error: error.map(str::to_owned),
                    evidence: None,
                    reused_from: None,
                    context: None,
                    output_bytes: 0,
                    live_output: Default::default(),
                    preview: String::new(),
                    result: None,
                    adapter_progress: None,
                }
            };
        let mut run: CheckRun = CheckRun {
            id: "run".into(),
            placement: Box::new(crate::session::timeline::TimelinePlacement::session("session")),
            revision: 0,
            context: None,
            lifecycle: Vec::new(),
            shell: forge_checks::CheckShell::System,
            executable: None,
            workspace: ".".into(),
            environment_digest: "fixture".into(),
            started_at_ms: 0,
            completed_at_ms: None,
            cancelled_inputs: None,
            cancelled_run_id: None,
            state: CheckState::Running,
            progress: Default::default(),
            planned_tests: None,
            workspace_identity: None,
            workspace_digest: Default::default(),
            commands: vec![
                command(
                    "format",
                    CheckState::Passed,
                    Some(0),
                    Some(1000),
                    Some(0),
                    None,
                ),
                command(
                    "lint",
                    CheckState::Failed,
                    Some(1000),
                    Some(3000),
                    Some(1),
                    Some("unknown field"),
                ),
                command("tests", CheckState::Running, Some(3000), None, None, None),
                command("build", CheckState::Pending, None, None, None, None),
                command("excluded", CheckState::Skipped, None, None, None, None),
            ],
        };
        run.commands[0].preview = "formatted".into();
        run.commands[2].preview = "Running session tests".into();
        let mut events = TestEventSink::new(TestSelection::default(), Path::new("unused-output"))?;
        events.accept(TestEvent::Phase {
            name: TestPhase::Build,
            message: Some("test targets".into()),
        })?;
        run.commands[2].adapter_progress = Some(AdapterProgress::Tests(events.progress()));
        run.commands[3].context=Some(forge_exchange::checks::model::CheckCommand{
            outcome:None,purpose:CheckPurpose::Verify,edit_checkpoints:None,operation:None,invocation:None,definition_id:"lua-host-test".into(),name:"Lua host tests".into(),
            area:"tests".into(),reason:"explicit selection".into(),matched_files:Vec::new(),category:CheckCategory::Test,directory:".".into(),
            selection:CheckSelection::Explicit{invocation:Invocation{
                check:"lua-host-test".into(),operation:Operation::Run,
                select:Selector::Case(CaseAddress::Ids{ids:vec!["nvim/plugins/forge/tests/integration/views/harness/harness.test.lua::skill_marker_aligns_with_commentary".into()]})
            }},resolved:None,depends_on:Vec::new(),
        });
        let checks = CheckActivity::from_run(&run).unwrap();
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: Some(
                "Reviewing the remaining diagnostics and checking **界界界** for a complete result"
                    .into(),
            ),
            running_tool: None,
            execution: None,
        };
        let block = StatusFixture {
            id: "status",
            status: &status,
            agents: &[],
            status_thoughts: true,
            checks: Some(&checks.clone().into()),
        }
        .render(
            &WidthProfile {
                columns: 120,
                ..WidthProfile::default()
            },
            18_000,
        )?
        .unwrap();
        let document = BufferDocument::new(DocumentId("status-layout:status".into()), vec![block])?;
        forge_test_support::protocol::assert_matches_recording(
            "status-layout.json",
            &document.snapshot(),
        );

        run.commands[3].state = CheckState::Running;
        run.commands[3].started_at_ms = Some(15_000);
        let id = crate::session::checks::adapter::TestItemId::try_from(
            "nvim/plugins/forge/tests/integration/views/harness/harness.test.lua::skill_marker_aligns_with_commentary".to_owned(),
        )?;
        run.commands[3].preview = format!("Running {}", id.as_str());
        let mut cases = TestEventSink::new(TestSelection::default(), Path::new("unused-output"))?;
        cases.accept(TestEvent::Plan {
            cases: vec![id.clone()],
            widened: None,
            items: Vec::new(),
        })?;
        cases.accept(TestEvent::Phase {
            name: TestPhase::Run,
            message: Some(format!("Running {}", id.as_str())),
        })?;
        cases.accept(TestEvent::Finished {
            id,
            status: crate::session::checks::adapter::events::CaseStatus::Failed,
            duration_ms: None,
            failures: Vec::new(),
        })?;
        run.commands[3].adapter_progress = Some(AdapterProgress::Tests(cases.progress()));
        let checks = CheckActivity::from_run(&run).unwrap();
        let block = StatusFixture {
            id: "status",
            status: &SessionPhase::Idle,
            agents: &[],
            status_thoughts: false,
            checks: Some(&checks.clone().into()),
        }
        .render(&WidthProfile::default(), 18_000)?
        .unwrap();
        let rows = block.text.wire_rows();
        let text = rows.join("\n");
        assert_eq!(
            rows.last().copied(),
            Some("└ ⠋ Lua host tests · case · 1 · 1/1 tests · 1 failed"),
        );
        assert!(
            text.contains("├ ⠋ tests · Building · test targets"),
            "{rows:#?}"
        );
        assert!(
            block
                .metadata
                .clocks
                .iter()
                .any(|clock| clock.started_at_ms == Some(15_000) && clock.prefix == " · "),
            "{:#?}",
            block.metadata.clocks
        );
        let markers = block
            .metadata
            .decoration
            .iter()
            .filter(|decoration| decoration.capture == "ForgeTimelineStatusSpinner")
            .collect::<Vec<_>>();
        assert_eq!(markers.len(), 2);
        for marker in markers {
            assert_eq!(
                &rows[marker.range.start.row][marker.range.start.column..marker.range.end.column],
                "⠋"
            );
        }
        run.commands[3].state = CheckState::Failed;
        run.commands[3].completed_at_ms = Some(18_000);
        run.commands[3].error = Some("skill_marker_aligns_with_commentary failed".into());
        run.commands[2].preview = r#"{"reason":"compiler-artifact"}"#.into();
        run.commands[2].adapter_progress = Some(AdapterProgress::Diagnostics(
            forge_checks::results::DiagnosticProgress {
                phase: Some(TestPhase::Check),
                message: Some("forge-protocol".into()),
                targets_total: None,
                targets_finished: 3,
                errors: 1,
                warnings: 2,
            },
        ));
        let checks = CheckActivity::from_run(&run).unwrap();
        let block = StatusFixture {
            id: "status",
            status: &SessionPhase::Idle,
            agents: &[],
            status_thoughts: false,
            checks: Some(&checks.clone().into()),
        }
        .render(&WidthProfile::default(), 18_000)?
        .unwrap();
        let rows = block.text.wire_rows();
        assert!(rows.contains(&"├ ⠋ tests · Checking · forge-protocol ·  1 ·  2"));
        assert_eq!(
            rows.last().copied(),
            Some("└ ✗ Lua host tests · case · 1 · 3s · failed · 1/1 tests · 1 failed"),
        );
        let diagnostics = block
            .metadata
            .decoration
            .iter()
            .filter(|decoration| {
                matches!(
                    decoration.capture.as_str(),
                    "ForgeStatusError" | "ForgeStatusWarning"
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(diagnostics.len(), 2);
        for decoration in diagnostics {
            let text = &rows[decoration.range.start.row]
                [decoration.range.start.column..decoration.range.end.column];
            assert!(
                text.starts_with(if decoration.capture == "ForgeStatusError" {
                    " "
                } else {
                    " "
                })
            );
        }
        Ok(())
    }

    /// Clip a long explicit filter while keeping the running target and diagnostic counts visible.
    fn running_agent(
        label: &str,
        depth: usize,
        tools: (usize, usize),
        reasoning: Option<&str>,
    ) -> StatusAgent {
        let mut metrics = crate::session::ExchangeMetrics::default();
        metrics.timing_complete = true;
        metrics.tool_duration_ms = 2_400;
        StatusAgent {
            exchange_id: format!("{label}:exchange"),
            depth,
            label: label.into(),
            parent_id: (depth > 0).then(|| "parent".into()),
            profile: Some("scout".into()),
            profile_pending: false,
            model_label: Some("model-a · medium".into()),
            starting: false,
            clock: crate::session::ExchangeClock::Running {
                elapsed_ms: 0,
                started_at_ms: 1_000,
            },
            tool_timing: metrics.tool_timing(),
            tool_completed: tools.0,
            tool_total: tools.1,
            reasoning_summary: reasoning.map(str::to_owned),
        }
    }

    /// Render running children beside checks with their tool summary and reasoning only.
    #[test]
    fn running_agents_render_tool_summary_and_reasoning() -> Result<()> {
        let agents = vec![
            running_agent(
                "orchard-1",
                0,
                (6, 6),
                Some("**Tracing   reservation admission**\n**Checking the queue**"),
            ),
            running_agent("harvest", 1, (0, 0), None),
            running_agent("orchard-2", 0, (12, 13), None),
        ];
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: Some("Waiting on the explorers. The queue is still running.".into()),
            running_tool: None,
            execution: None,
        };
        let block = StatusFixture {
            id: "status",
            status: &status,
            agents: &agents,
            status_thoughts: true,
            checks: None,
        }
        .render(
            &WidthProfile {
                columns: 120,
                ..WidthProfile::default()
            },
            44_000,
        )?
        .unwrap();
        let rows = block.text.wire_rows();
        assert!(
            rows.iter().any(|row| row.contains("◐ orchard-1"))
                && rows.iter().any(|row| row.contains("◐ orchard-2")),
            "{rows:#?}"
        );
        assert!(
            rows.iter().any(|row| row.matches('◐').count() == 2)
                && rows[4].starts_with("    └ ◐ harvest · scout · model-a · medium"),
            "{rows:#?}"
        );
        assert!(
            rows.iter().all(|row| WidthProfile {
                columns: 120,
                ..WidthProfile::default()
            }
            .cells(row, 0)
            .is_ok_and(|cells| cells <= 120)),
            "{rows:#?}"
        );
        let document = BufferDocument::new(DocumentId("status-agents:status".into()), vec![block])?;
        forge_test_support::protocol::assert_matches_recording(
            "status-agents.json",
            &document.snapshot(),
        );
        Ok(())
    }

    #[test]
    fn sibling_groups_distinguish_profiles_and_efforts() -> Result<()> {
        let mut picker = running_agent("pears", 0, (1, 2), None);
        picker.profile = Some("picker".into());
        let mut survey = running_agent("soil", 0, (2, 3), None);
        survey.model_label = Some("model-a · high".into());
        let [north, south] = ["north", "south"].map(|name| {
            let mut agent = running_agent(name, 0, (1, 1), None);
            agent.profile = None;
            agent
        });
        let agents = [
            running_agent("east", 0, (1, 1), None),
            picker,
            survey,
            running_agent("west", 0, (1, 1), None),
            north,
            south,
        ];
        let block = StatusFixture {
            id: "status",
            status: &SessionPhase::WaitingForAgent { agent_count: 6 },
            agents: &agents,
            status_thoughts: false,
            checks: None,
        }
        .render(&WidthProfile::default(), 44_000)?
        .unwrap();
        let rows = block.text.wire_rows();
        assert_eq!(rows.len(), 7, "{rows:?}");
        assert_eq!(rows[1], "├ scout · model-a · medium");
        assert!(rows[2].contains("◐ east") && rows[2].contains("◐ west"));
        assert!(rows[3].starts_with("├ ◐ pears · picker · model-a · medium"));
        assert!(rows[4].starts_with("├ ◐ soil · scout · model-a · high"));
        assert_eq!(rows[5], "└ model-a · medium");
        assert!(rows[6].contains("◐ north") && rows[6].contains("◐ south"));
        Ok(())
    }

    /// Keep one live child on one compact line without an Agents heading.
    #[test]
    fn single_running_agent_uses_compact_identity_and_model_line() -> Result<()> {
        let agents = vec![running_agent(
            "code-writer-1",
            0,
            (14, 15),
            Some("Refactoring error enums"),
        )];
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        let block = StatusFixture {
            id: "status",
            status: &status,
            agents: &agents,
            status_thoughts: true,
            checks: None,
        }
        .render(&WidthProfile::default(), 44_000)?
        .unwrap();
        let rows = block.text.wire_rows();
        assert_eq!(rows.len(), 2, "{rows:#?}");
        assert!(
            rows[1].starts_with("└ ◐ code-writer-1 · scout · model-a · medium · 14/15 · "),
            "{rows:#?}"
        );
        assert!(
            block
                .metadata
                .clocks
                .iter()
                .any(|clock| clock.row == 1 && clock.started_at_ms == Some(1_000)),
            "{:#?}",
            block.metadata.clocks
        );
        assert!(!rows[1].contains("Agents ·"), "{rows:#?}");
        assert!(
            block
                .metadata
                .decoration
                .iter()
                .any(|decoration| decoration.capture == "ForgeHarnessAgentThought"),
            "{:#?}",
            block.metadata.decoration
        );
        Ok(())
    }

    #[test]
    fn sixteen_agents_fit_eleven_rows_and_keep_their_columns_on_resize() -> Result<()> {
        let agents = (1..=16)
            .map(|number| {
                running_agent(
                    &format!("writer-{number}"),
                    0,
                    (number, 20),
                    Some("Reviewing error handling"),
                )
            })
            .collect::<Vec<_>>();
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        for columns in [120, 68, 56] {
            let width = WidthProfile {
                columns,
                ..WidthProfile::default()
            };
            let block = StatusFixture {
                id: "status",
                status: &status,
                agents: &agents,
                status_thoughts: true,
                checks: None,
            }
            .render(&width, 44_000)?
            .unwrap();
            let rows = block.text.wire_rows();
            assert_eq!(rows.len(), 11, "{rows:?}");
            let mut right = None;
            for row in &rows[3..] {
                assert!(width.cells(row, 0)? <= columns, "{row}");
                let (left, _) = row.rsplit_once('◐').unwrap();
                assert!(left.ends_with("    "), "{row}");
                let offset = width.cells(left, 0)?;
                assert_eq!(*right.get_or_insert(offset), offset);
                assert_eq!(row.matches('…').count(), if columns == 68 { 2 } else { 0 });
                assert_eq!(row.contains("Reviewing"), columns == 120);
            }
        }
        Ok(())
    }

    /// Keep every child when the status window forces one-column agent rows.
    #[test]
    fn narrow_agent_status_keeps_all_rows_in_one_column() -> Result<()> {
        let agents = vec![
            running_agent("code-writer-1", 0, (6, 6), None),
            running_agent("code-writer-2", 0, (12, 13), None),
            running_agent("reviewer-1", 0, (4, 5), None),
        ];
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        let width = WidthProfile {
            columns: 32,
            ..WidthProfile::default()
        };
        let block = StatusFixture {
            id: "status",
            status: &status,
            agents: &agents,
            status_thoughts: false,
            checks: None,
        }
        .render(&width, 44_000)?
        .unwrap();
        let rows = block.text.wire_rows();
        assert_eq!(
            rows.iter().filter(|row| row.contains('◐')).count(),
            agents.len(),
            "{rows:#?}"
        );
        assert!(
            rows.iter().any(|row| row.contains("code-writer-1"))
                && rows.iter().any(|row| row.contains("code-writer-2")),
            "{rows:#?}"
        );
        assert!(
            rows.iter().filter(|row| row.contains('◐')).all(|row| width
                .cells(row, 0)
                .is_ok_and(|cells| cells <= width.columns)),
            "{rows:#?}"
        );
        Ok(())
    }

    /// Keep the rows of `Waiting for agents` when the parent stops, and mark the stop.
    ///
    /// Each frame in which the status changed height re-scrolled the transcript above it. The
    /// stopping row once introduced its children under a second `Agents · N running` heading,
    /// so the interrupt grew the status by one row before each cancelled child shrank it again.
    /// The stopping row now lists the children directly beneath it, as waiting does, and the
    /// `stopping` flag tells the editor to keep the status area's height until the stop settles.
    #[test]
    fn stopping_parent_keeps_the_waiting_rows_and_marks_the_stop() -> Result<()> {
        let agents = vec![
            running_agent("apples", 0, (0, 0), None),
            running_agent("pears", 0, (0, 0), None),
        ];
        let render = |status: &SessionPhase| -> Result<BufferBlock> {
            Ok(StatusFixture {
                id: "status",
                status,
                agents: &agents,
                status_thoughts: false,
                checks: None,
            }
            .render(&WidthProfile::default(), 3_000)?
            .unwrap())
        };
        let waiting = render(&SessionPhase::WaitingForAgent { agent_count: 2 })?;
        let stopping = render(&SessionPhase::Stopping {
            collection: crate::session::ExchangeCollection::Pending,
            cancelled: true,
        })?;
        let finalizing = render(&SessionPhase::Finalizing {
            exchange_id: "exchange".into(),
            outcome: Some(crate::session::ExchangeOutcome::Cancelled),
            error: None,
        })?;
        let saving = render(&SessionPhase::Finalizing {
            exchange_id: "exchange".into(),
            outcome: Some(crate::session::ExchangeOutcome::Complete),
            error: None,
        })?;
        // The recording pins exact labels. Compare the transitions separately to catch
        // a height change or lost child rows when collection starts or finishes.
        assert_eq!(
            waiting.text.wire_rows()[1..],
            stopping.text.wire_rows()[1..]
        );
        assert_eq!(finalizing.text.wire_rows(), stopping.text.wire_rows());
        let flag = |block: &BufferBlock| block.metadata.status.as_ref().unwrap().stopping;
        assert!(!flag(&waiting));
        assert!(flag(&stopping));
        assert!(flag(&finalizing));
        assert!(!flag(&saving));
        let document =
            BufferDocument::new(DocumentId("status-stopping:status".into()), vec![stopping])?;
        forge_test_support::protocol::assert_matches_recording(
            "status-stopping.json",
            &document.snapshot(),
        );
        Ok(())
    }
}
