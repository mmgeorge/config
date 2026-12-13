//! Fixtures shared by Forge test targets.

/// Copy nextest's committed seed for workflows that verify real worktree changes.
pub fn git_repository() -> tempfile::TempDir {
    let template = std::env::var_os("FORGE_TEST_GIT_TEMPLATE")
        .expect("run Git workflows with the nextest fixture-root setup script");
    let temporary = tempfile::tempdir().unwrap();
    copy_directory_tree(std::path::Path::new(&template), temporary.path());
    temporary
}

fn copy_directory_tree(source: &std::path::Path, destination: &std::path::Path) {
    for entry in std::fs::read_dir(source).unwrap() {
        let entry = entry.unwrap();
        let target = destination.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            std::fs::create_dir(&target).unwrap();
            copy_directory_tree(&entry.path(), &target);
        } else {
            std::fs::copy(entry.path(), &target).unwrap();
        }
    }
}

/// Collect emitted tracing fields for redaction assertions.
pub mod diagnostics {
    use std::sync::{Arc, Mutex};

    /// Record every field of every diagnostic event the adapter emits.
    pub struct CapturedFields(pub Arc<Mutex<Vec<String>>>);

    impl tracing::field::Visit for CapturedFields {
        fn record_debug(&mut self, field: &tracing::field::Field, value: &dyn std::fmt::Debug) {
            self.0
                .lock()
                .unwrap()
                .push(format!("{}={value:?}", field.name()));
        }
    }

    impl tracing_subscriber::Layer<tracing_subscriber::Registry> for CapturedFields {
        fn on_event(
            &self,
            event: &tracing::Event<'_>,
            context: tracing_subscriber::layer::Context<'_, tracing_subscriber::Registry>,
        ) {
            if let Some(span) = context.event_span(event) {
                self.0.lock().unwrap().push(format!("span={}", span.name()));
            }
            event.record(&mut CapturedFields(self.0.clone()));
        }
    }
}
