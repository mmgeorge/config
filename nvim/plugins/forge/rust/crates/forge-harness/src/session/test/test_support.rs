use super::super::{
    InitializeRequest, ProviderEvent, Session, SessionOpening, WorkspaceRuntime, open,
};
use super::FixedClock;
use crate::clock::{Clock, SystemClock};
use crate::error::Result;
use crate::session::provider::ProviderLaunch;
use std::{path::Path, sync::Arc};
/// Create normalized completed message observations for a supplied turn.
pub(super) fn completed_message(
    turn: &crate::session::provider::TurnAddress,
    id: impl Into<String>,
    role: crate::session::provider::TestMessageContent,
    text: impl Into<String>,
) -> Vec<ProviderEvent> {
    crate::session::provider::test_support::message(
        turn,
        format!("{}:{}", turn.turn_id.as_str(), id.into()),
        Some(role),
        text,
    )
}

/// Create a plain workspace directory holding the seed file. The session state opens a non-Git workspace
/// without checkpoints, so tests that do not exercise checkpoints, rollback, or workspace changes
/// avoid every Git process launch.
pub(in crate::session) fn repository() -> tempfile::TempDir {
    let temporary = tempfile::tempdir().unwrap();
    std::fs::write(
        temporary.path().join("seed.txt"),
        "seed
",
    )
    .unwrap();
    temporary
}

pub(crate) use forge_test_support::git_repository;

/// Open a session on its own workspace runtime with the system clock.
pub(crate) fn initialize(request: InitializeRequest) -> Result<Session> {
    initialize_with_clock(request, Box::new(SystemClock))
}

/// Open a session on its own workspace runtime with an injected clock.
pub(super) fn initialize_with_clock(
    request: InitializeRequest,
    clock: Box<dyn Clock>,
) -> Result<Session> {
    let workspace_kind = crate::workspace::resolve(Path::new(&request.workspace))?;
    let repositories = Arc::new(forge_git::store::RepositoryStore::default());
    let pool = Arc::new(forge_syntax::workers::AnalysisPool::new(
        forge_syntax::workers::PoolLimits {
            workers: 4,
            jobs: 4,
        },
    ));
    let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
    let diff =
        forge_diff::engine::DiffEngine::new(repositories.analysis.clone(), syntax.clone(), pool);
    let runtime = WorkspaceRuntime::initialize(
        forge_provider_fixtures::catalog(),
        &request,
        workspace_kind,
        repositories,
        diff,
        syntax,
        Arc::new(crate::session::checks::LocalCheckCommands),
    )?;
    open::open_with_clock(request, runtime, Arc::from(clock), SessionOpening::Resume)
}

/// Open a mock-backed owner with a fixed clock and no check commands.
pub(in crate::session) fn fixture_state(repository: &Path, data_root: &Path) -> Session {
    crate::session::checks::configure_fixture(repository);
    initialize_with_clock(
        InitializeRequest {
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            source_locations: Default::default(),
            data_root: data_root.to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.to_string_lossy().into_owned(),
            client_id: "planning-question-client".into(),
            provider: ProviderLaunch {
                kind: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
        },
        Box::new(FixedClock(100)),
    )
    .unwrap()
}
