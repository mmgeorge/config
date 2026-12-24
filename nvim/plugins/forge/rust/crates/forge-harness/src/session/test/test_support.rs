use crate::session::provider::ProviderLaunch;
use super::super::{InitializeRequest, ProviderEvent, Session};
use super::FixedClock;
use std::path::Path;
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

/// Open a mock-backed owner with a fixed clock and no check commands.
pub(in crate::session) fn fixture_state(
    repository: &Path,
    data_root: &Path,
) -> Session {
    crate::session::checks::configure_fixture(repository);
    Session::initialize_with_clock(
        forge_provider_fixtures::catalog(),
        InitializeRequest {
            background: false,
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
