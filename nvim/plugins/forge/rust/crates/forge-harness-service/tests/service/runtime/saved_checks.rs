use super::{super::settled, native::capture};
use forge_checks::{
    CheckCategory, ConfigSnapshot,
    adapter_result::AdapterResult,
    request::{DetailCursor, DetailRequest},
    results::{Diagnostic, DiagnosticResult, RelatedInformation, Severity},
};
use forge_exchange::checks::model::{CheckCommand, CheckRunContext};
use forge_harness::error::{Context, Result};
use forge_harness::{
    history::HistoryStore,
    session::SessionInfo,
    session::checks::{CheckRun, CheckState, CommandCheck},
    session::timeline::TimelinePlacement,
};
use forge_protocol::checks::{Invocation, Operation, Selector};
use forge_provider_api::session::PromptRequest;
use forge_test::provider::query_tool;
use serde::Deserialize;
use std::path::Path;

fn command(id: &str, state: CheckState) -> CommandCheck {
    CommandCheck {
        id: id.into(),
        command: id.into(),
        context: CheckCommand {
            outcome: None,
            invocation: None,
            definition_id: id.into(),
            name: id.into(),
            category: CheckCategory::Lint,
            directory: ".".into(),
            selection: Invocation {
                check: id.into(),
                operation: Operation::Run,
                select: Selector::All,
            },
        },
        state,
        started_at_ms: None,
        completed_at_ms: None,
        exit_code: None,
        error: None,
        output_bytes: 0,
        live_output: Default::default(),
        preview: String::new(),
        result: None,
        adapter_progress: None,
    }
}

fn running_checks(session: &str, ordinal: usize, snapshot: ConfigSnapshot) -> CheckRun {
    CheckRun {
        id: session.into(),
        placement: Box::new(TimelinePlacement::Exchange {
            session_id: session.into(),
            exchange_id: ordinal.to_string(),
            node_count: 0,
        }),
        revision: 0,
        context: CheckRunContext {
            task_id: None,
            snapshot,
        },
        lifecycle: Vec::new(),
        workspace: ".".into(),
        started_at_ms: 30,
        completed_at_ms: None,
        state: CheckState::Running,
        commands: vec![
            command("prepare", CheckState::Passed),
            command("lint", CheckState::Running),
        ],
    }
}

/// Exceed both the UTF-8 preview budget and the artifact page size.
fn lint_results() -> Result<AdapterResult> {
    Ok(AdapterResult::Diagnostics(DiagnosticResult {
        diagnostics: vec![Diagnostic {
            related: vec![RelatedInformation {
                message: "previous use".into(),
                path: Some("src/other.rs".into()),
                range: None,
            }],
            severity: Severity::Error,
            message: "界".repeat(22_000),
            path: Some("lib.rs".into()),
            range: None,
            code: None,
            source: None,
            rendered: None,
            fixes: vec![],
        }],
        artifacts: (0..101)
            .map(|index| (format!("target/app-{index}"), Some("binary".into())))
            .collect(),
        truncated: [(Severity::Error, 2)].into(),
        truncated_bytes: 0,
        error: None,
        protocol_error: None,
        exit: Some(1),
        cancelled: false,
    }))
}

/// Save check results through the history writer, without executing a check command.
fn save_results(data: &Path, source: SessionInfo, elsewhere: &Path) -> Result<()> {
    #[expect(
        clippy::disallowed_methods,
        reason = "seed independent session owners for saved check history"
    )]
    let mut store = HistoryStore::open(data)?;
    let mut runs = Vec::new();
    for (id, ordinal) in [
        ("same", 1),
        ("foreign", 2),
        ("deleted", 3),
        ("other-target", 4),
    ] {
        let mut owner = source.clone();
        owner.id = id.into();
        owner.primary_agent_id = forge_thread_identity::primary_agent_id(id);
        if id == "foreign" {
            owner.workspace = elsewhere.display().to_string();
        }
        store.save_session(&owner)?;
        let mut admitted = running_checks(id, ordinal, ConfigSnapshot::load(elsewhere)?);
        admitted.workspace = if id == "other-target" {
            elsewhere.display().to_string()
        } else {
            owner.workspace
        };
        let mut run = admitted.clone();
        run.commands[1].result = Some(lint_results()?);
        run.commands[1].state = CheckState::Failed;
        run.commands[1].completed_at_ms = Some(40);
        run.completed_at_ms = Some(40);
        run.state = CheckState::Failed;
        runs.push((admitted, run));
    }
    forge_test::storage::seed_check_runs(data, &runs)?;
    store.delete_session("deleted")?;
    Ok(())
}

#[derive(Deserialize)]
struct Counts {
    diagnostics: usize,
}

#[derive(Deserialize)]
struct DiagnosticPage {
    command_id: String,
    results: Vec<Diagnostic>,
    counts: Counts,
    preview_omitted_bytes: usize,
    next_cursor: DetailCursor,
}

#[derive(Deserialize)]
struct ArtifactPage {
    collection: String,
    artifacts: Vec<(String, Option<String>)>,
    next_cursor: Option<DetailCursor>,
}

fn results(run_id: &str) -> DetailRequest {
    DetailRequest {
        run_id: run_id.into(),
        results: true,
        cursor: DetailCursor::default(),
        stream: Default::default(),
        case: None,
    }
}

async fn detail<T: serde::de::DeserializeOwned>(
    turn: &PromptRequest,
    request: &DetailRequest,
) -> Result<T> {
    query_tool(turn, "check_detail", request).await
}

async fn verify_access(turn: &PromptRequest, cursor: &DetailCursor) -> Result<()> {
    #[derive(Deserialize)]
    struct SavedRun {
        run_id: String,
    }
    for invalid in [
        results("foreign"),
        results("deleted"),
        results("other-target"),
        DetailRequest {
            results: false,
            cursor: cursor.clone(),
            ..results("same")
        },
    ] {
        if let Ok(run) = detail::<SavedRun>(turn, &invalid).await {
            forge_harness::bail!("invalid request returned details for {}", run.run_id);
        }
    }
    Ok(())
}

async fn verify_pages(turn: &PromptRequest) -> Result<()> {
    let mut args = results("same");
    let first: DiagnosticPage = detail(turn, &args).await?;
    assert_eq!(first.command_id, "lint");
    assert_eq!(first.results[0].message.len(), 65_535);
    let related = &first.results[0].related[0];
    assert_eq!(related.path.as_deref(), Some("src/other.rs"));
    assert_eq!(related.message, "p");
    assert_eq!(first.preview_omitted_bytes, 465 + "previous use".len() - 1);
    assert_eq!(first.counts.diagnostics, 3);
    args.cursor = first.next_cursor;
    verify_access(turn, &args.cursor).await?;
    let mut paths = Vec::new();
    loop {
        let page: ArtifactPage = detail(turn, &args).await?;
        assert_eq!(page.collection, "artifacts");
        paths.extend(page.artifacts.into_iter().map(|(path, _)| path));
        let Some(cursor) = page.next_cursor else {
            break;
        };
        args.cursor = cursor;
    }
    let expected: Vec<_> = (0..101).map(|i| format!("target/app-{i}")).collect();
    assert_eq!(paths, expected);
    Ok(())
}

#[tokio::test]
async fn saved_check_detail_pages_only_runs_owned_by_this_workspace() -> Result<()> {
    let providers = crate::MockProvider::default();
    let other = tempfile::tempdir()?;
    let mut turns = capture(&providers)?;
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    save_results(
        &test.state.path().join("data"),
        test.store
            .load_session(&test.session)?
            .context("session missing")?,
        other.path(),
    )?;
    test.client
        .submit(&test.session, "details", "Read the saved verification")
        .await?;
    let (turn, _, release) = turns.recv().await.context("missing provider callback")?;
    drop(turns);
    verify_pages(&turn).await?;
    let _ = release.send(());
    drop(turn);
    settled(&test.store, &test.session, 1).await?;
    test.shutdown().await
}
