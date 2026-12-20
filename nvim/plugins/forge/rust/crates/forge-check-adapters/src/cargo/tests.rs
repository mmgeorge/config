use super::*;
use crate::events::DiagnosticCategory;

/// Replay Cargo output rooted at a project below the repository root.
fn stream() -> CargoStream<'static> {
    CargoStream {
        binary: Some("app"),
        workspace: Path::new("repository"),
        directory: Path::new("repository/project"),
        phase: TestPhase::Build,
        finished: None,
    }
}

/// Keep cached binaries in the result without replacing the last compiled package.
#[test]
fn cached_output_does_not_announce_compilation() {
    let mut stream = stream();
    let mut events =
        DiagnosticSink::new(DiagnosticCategory::Build, PathSelection::default()).unwrap();
    let cached = r#"{"reason":"compiler-artifact","package_id":"app#1.0.0","target":{"name":"app"},"fresh":true,"executable":"target/debug/app"}"#;
    let compiled = r#"{"reason":"compiler-artifact","package_id":"path+file:///lib#my-lib@1.0.0","target":{"name":"my_lib"},"fresh":false,"filenames":["target/debug/build/my-lib/hash/out/libmy_lib.rlib"]}"#;
    stream.consume(compiled, &mut events).unwrap();
    stream.consume(cached, &mut events).unwrap();
    assert_eq!(events.progress().message.as_deref(), Some("my-lib"));
    stream
        .consume(r#"{"reason":"build-finished","success":true}"#, &mut events)
        .unwrap();
    let exit = RunExit {
        success: true,
        code: Some(0),
    };
    stream.finish(&mut events, &exit, String::new).unwrap();
    let result = events.finish(Some(exit), false);
    assert_eq!(
        result.artifacts,
        vec![("project/target/debug/app".into(), Some("executable".into()))]
    );
    assert_eq!(result.state(), forge_checks::CheckState::Passed);
}

/// Preserve early Cargo failures without inventing a protocol failure or dropping the exit.
#[test]
fn manifest_failure_retains_stderr_without_build_finished() {
    let mut events =
        DiagnosticSink::new(DiagnosticCategory::Build, PathSelection::default()).unwrap();
    let exit = RunExit {
        success: false,
        code: Some(101),
    };
    stream()
        .finish(&mut events, &exit, || "invalid manifest".into())
        .unwrap();
    let result = events.finish(Some(exit), false);
    assert_eq!(result.error.as_deref(), Some("invalid manifest"));
    assert_eq!(result.protocol_error, None);
    assert_eq!(result.exit, Some(101));
}
