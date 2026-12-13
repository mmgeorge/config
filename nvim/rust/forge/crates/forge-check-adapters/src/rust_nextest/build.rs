use super::super::{
    AdapterError,
    events::{TestEvent, TestEventSink, TestPhase},
};
use super::workspace::WorkspaceModel;
use crate::cargo::message::{self, CargoMessage};
use std::path::Path;

/// Separate Cargo's build stream from the nextest records that follow it.
pub(super) struct BuildReader<'a> {
    pub workspace: &'a WorkspaceModel,
    pub repository: &'a Path,
    pub directory: &'a Path,
    pub next_phase: TestPhase,
}

impl BuildReader<'_> {
    /// Forward diagnostics even before discovery has produced a case plan.
    pub fn consume(
        &self,
        line: &str,
        events: Option<&mut TestEventSink>,
    ) -> Result<bool, AdapterError> {
        let Some(record) = message::decode(line, self.repository, self.directory)? else {
            return Ok(false);
        };
        let Some(events) = events else {
            return Ok(true);
        };
        match record {
            CargoMessage::Diagnostic(diagnostic) => {
                events.accept(TestEvent::Diagnostic(diagnostic))?
            }
            CargoMessage::Artifact {
                package_id,
                target,
                fresh: false,
                ..
            } => {
                let package = self
                    .workspace
                    .packages
                    .iter()
                    .find(|package| package.id == package_id)
                    .map(|package| package.name.as_str())
                    .unwrap_or_else(|| crate::cargo::package_name(&package_id, &target));
                events.accept(TestEvent::Phase {
                    name: TestPhase::Build,
                    message: Some(package.into()),
                })?;
            }
            CargoMessage::Finished { success: true } => events.accept(TestEvent::Phase {
                name: self.next_phase,
                message: None,
            })?,
            CargoMessage::Artifact { fresh: true, .. }
            | CargoMessage::Finished { success: false }
            | CargoMessage::Other => {}
        }
        Ok(true)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{TestSelection, rust_nextest::targets::BuildArguments};

    /// Compilation can fail before nextest has listed any cases.
    #[test]
    fn failed_discovery_retains_the_compiler_error_without_test_cases() {
        let workspace = WorkspaceModel {
            root: "/repo".into(),
            package_scoped_nextest: false,
            packages: Vec::new(),
        };
        let reader = BuildReader {
            workspace: &workspace,
            repository: &workspace.root,
            directory: &workspace.root,
            next_phase: TestPhase::Discover,
        };
        let mut events =
            TestEventSink::new(TestSelection::default(), Path::new("unused-output")).unwrap();
        let record = serde_json::json!({
            "reason": "compiler-message",
            "package_id": "path+file:///repo#fixture@0.1.0",
            "manifest_path": "/repo/Cargo.toml",
            "target": { "name": "fixture" },
            "message": {
                "level": "error",
                "message": "expected one of `!` or `::`, found `is`",
                "code": null,
                "spans": [],
                "children": [],
                "rendered": null
            }
        });
        assert!(
            reader
                .consume(&record.to_string(), Some(&mut events))
                .unwrap()
        );
        assert!(
            reader
                .consume(
                    r#"{"reason":"build-finished","success":false}"#,
                    Some(&mut events),
                )
                .unwrap()
        );
        events.failure(&AdapterError::Command {
            command: "cargo nextest list".into(),
            code: Some(101),
            stderr: "could not compile fixture".into(),
        });
        let result = events.finish(None, false);
        assert!(result.protocol_error.is_none());
        assert!(result.cases.is_empty());
        assert_eq!(result.diagnostics.len(), 1);
        assert_eq!(
            result.diagnostics[0].message,
            "expected one of `!` or `::`, found `is`"
        );
    }

    /// Publish actual compilations without letting cached records replace their progress.
    #[test]
    fn cargo_artifacts_publish_completed_packages_and_clear_for_tests() {
        let workspace = WorkspaceModel::parse(
            r#"{"workspace_root":"/repo","workspace_members":["path+file:///repo#forge-diff@0.1.0"],"packages":[{"id":"path+file:///repo#forge-diff@0.1.0","name":"forge-diff","manifest_path":"/repo/Cargo.toml","targets":[]}]}"#,
            &BuildArguments::parse(&[]).unwrap(),
            &|_| unreachable!(),
        )
        .unwrap();
        let reader = BuildReader {
            workspace: &workspace,
            repository: &workspace.root,
            directory: &workspace.root,
            next_phase: TestPhase::Discover,
        };
        let mut events =
            TestEventSink::new(TestSelection::default(), Path::new("unused-output")).unwrap();
        let progress = events.progress_subscribe();
        assert!(reader.consume(
            r#"{"reason":"compiler-artifact","package_id":"path+file:///repo#forge-diff@0.1.0","target":{"name":"forge_diff"},"fresh":false}"#,
            Some(&mut events),
        )
        .unwrap());
        assert_eq!(progress.borrow().phase, Some(TestPhase::Build));
        assert_eq!(progress.borrow().message.as_deref(), Some("forge-diff"));
        for line in [
            r#"{"reason":"compiler-artifact","package_id":"registry+https://github.com/rust-lang/crates.io-index#serde@1.0.0","target":{"name":"serde"},"fresh":true}"#,
            r#"{"reason":"build-script-executed","package_id":"dependency"}"#,
        ] {
            assert!(reader.consume(line, Some(&mut events)).unwrap());
            assert_eq!(progress.borrow().message.as_deref(), Some("forge-diff"));
        }
        assert!(reader.consume(
            r#"{"reason":"compiler-artifact","package_id":"registry+https://github.com/rust-lang/crates.io-index#tree-sitter@0.27.0","target":{"name":"tree_sitter"},"fresh":false}"#,
            Some(&mut events),
        )
        .unwrap());
        assert_eq!(progress.borrow().message.as_deref(), Some("tree-sitter"));
        assert!(!reader.consume(r#"{"rust-suites":{}}"#, None).unwrap());
        assert!(
            !reader
                .consume(r#"{"type":"suite","event":"started"}"#, None)
                .unwrap()
        );
        assert!(
            !reader
                .consume(
                    r#"{"type":"test","event":"failed","reason":"time limit exceeded"}"#,
                    None
                )
                .unwrap()
        );
        assert!(
            reader
                .consume(r#"{"reason":"compiler-artifact"}"#, None)
                .is_err()
        );
        assert!(
            reader
                .consume(
                    r#"{"reason":"build-finished","success":true}"#,
                    Some(&mut events),
                )
                .unwrap()
        );
        assert_eq!(progress.borrow().phase, Some(TestPhase::Discover));
        assert_eq!(progress.borrow().message, None);
    }
}
