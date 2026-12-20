use super::super::AdapterError;
use nextest_metadata::RustTestBinaryKind;
use serde::Deserialize;
use std::path::{Path, PathBuf};

pub(super) use forge_checks::targets::{BuildArguments, TargetKind};

pub(super) trait NativeTarget {
    /// Classify a Cargo target from its metadata.
    fn parse(kinds: &[String]) -> Result<Option<Self>, AdapterError>
    where
        Self: Sized;

    /// Get the corresponding nextest binary kind.
    fn binary_kind(self) -> RustTestBinaryKind;
}

impl NativeTarget for TargetKind {
    /// Normalize metadata's library crate types while excluding build scripts.
    fn parse(kinds: &[String]) -> Result<Option<Self>, AdapterError> {
        for kind in kinds {
            let kind = match kind.as_str() {
                "lib" | "rlib" | "dylib" | "cdylib" | "staticlib" => Self::Library,
                "proc-macro" => Self::ProcMacro,
                "bin" => Self::Binary,
                "test" => Self::Test,
                "example" => Self::Example,
                "bench" => Self::Bench,
                "custom-build" => return Ok(None),
                _ => continue,
            };
            return Ok(Some(kind));
        }
        Err(AdapterError::Protocol(format!(
            "unknown Cargo target kinds: {kinds:?}"
        )))
    }

    /// Get nextest's test-binary kind after normalizing Cargo library outputs.
    fn binary_kind(self) -> RustTestBinaryKind {
        match self {
            Self::Library => RustTestBinaryKind::LIB,
            Self::ProcMacro => RustTestBinaryKind::PROC_MACRO,
            Self::Binary => RustTestBinaryKind::BIN,
            Self::Test => RustTestBinaryKind::TEST,
            Self::Example => RustTestBinaryKind::EXAMPLE,
            Self::Bench => RustTestBinaryKind::BENCH,
        }
    }
}

/// Read only per-target bench overrides missing from Cargo metadata's target records.
#[derive(Default, Deserialize)]
pub(super) struct TargetManifest {
    lib: Option<ManifestTarget>,
    #[serde(default)]
    bin: Vec<ManifestTarget>,
    #[serde(default)]
    test: Vec<ManifestTarget>,
    #[serde(default)]
    example: Vec<ManifestTarget>,
    #[serde(default)]
    bench: Vec<ManifestTarget>,
}

impl TargetManifest {
    /// Parse the package manifest without resolving dependencies or running build scripts.
    pub(super) fn parse(source: &str, path: &Path) -> Result<Self, AdapterError> {
        toml::from_str(source).map_err(|error| {
            AdapterError::source(
                format!("read nextest target manifest {}", path.display()),
                error,
            )
        })
    }

    /// Apply an explicit bench flag by target name or source path, then Cargo's kind default.
    pub(super) fn bench_enabled(
        &self,
        kind: TargetKind,
        name: &str,
        source: &Path,
        directory: &Path,
    ) -> bool {
        let declarations: &[ManifestTarget] = match kind {
            TargetKind::Library | TargetKind::ProcMacro => self.lib.as_slice(),
            TargetKind::Binary => &self.bin,
            TargetKind::Test => &self.test,
            TargetKind::Example => &self.example,
            TargetKind::Bench => &self.bench,
        };
        declarations
            .iter()
            .find(|target| {
                matches!(kind, TargetKind::Library | TargetKind::ProcMacro)
                    || target.name.as_deref() == Some(name)
                    || target.name.is_none()
                        && target.path.as_ref().is_some_and(|path| {
                            dunce::simplified(&directory.join(path)) == dunce::simplified(source)
                        })
            })
            .and_then(|target| target.bench)
            .unwrap_or(!matches!(kind, TargetKind::Test | TargetKind::Example))
    }
}

#[derive(Deserialize)]
struct ManifestTarget {
    name: Option<String>,
    path: Option<PathBuf>,
    bench: Option<bool>,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Distinguish forced targets, manifest-controlled groups, and Cargo glob matching.
    #[test]
    fn explicit_targets_override_test_flags_without_widening_other_kinds() {
        let parse = |args: &[&str]| {
            BuildArguments::parse(&args.iter().map(|arg| arg.to_string()).collect::<Vec<_>>())
                .unwrap()
        };
        let named = parse(&["--bin", "tool-[ab]", "--example=demo"]);
        assert!(named.target_includes(TargetKind::Binary, "tool-a", false, false));
        assert!(!named.target_includes(TargetKind::Binary, "tool-c", true, true));
        assert!(named.target_includes(TargetKind::Example, "demo", false, false));
        assert!(!named.target_includes(TargetKind::Test, "demo", true, true));
        let tests = parse(&["--tests"]);
        assert!(tests.target_includes(TargetKind::Example, "demo", true, false));
        assert!(!tests.target_includes(TargetKind::Test, "skipped", false, true));
        let benches = parse(&["--benches"]);
        assert!(benches.target_includes(TargetKind::Binary, "tool", false, true));
        assert!(!benches.target_includes(TargetKind::Bench, "off", true, false));
        let all = parse(&["--all-targets", "--test", "off"]);
        assert!(all.target_includes(TargetKind::Library, "lib", false, false));
        assert!(all.target_includes(TargetKind::Example, "demo", false, false));
        assert!(!all.target_includes(TargetKind::Test, "off", false, false));
        assert_eq!(
            parse(&["--jobs=2", "-j", "3"]).arguments(),
            ["--build-jobs", "2", "--build-jobs", "3"]
        );
        assert!(BuildArguments::parse(&["--bin=[".into()]).is_err());
    }

    /// Use package bench overrides without treating integration tests as benches by default.
    #[test]
    fn bench_flags_follow_target_declarations_and_kind_defaults() {
        let manifest = TargetManifest::parse(
            r#"
[lib]
bench = false
[[bin]]
path = "src/main.rs"
bench = false
[[test]]
name = "integration"
bench = true
[[bench]]
name = "disabled"
bench = false
"#,
            Path::new("Cargo.toml"),
        )
        .unwrap();
        let enabled = |kind, name, source| {
            manifest.bench_enabled(kind, name, Path::new(source), Path::new("repo"))
        };
        assert!(!enabled(TargetKind::Library, "lib", "repo/src/lib.rs"));
        assert!(!enabled(TargetKind::Binary, "binary", "repo/src/main.rs"));
        assert!(enabled(
            TargetKind::Test,
            "integration",
            "repo/tests/integration.rs"
        ));
        assert!(!enabled(
            TargetKind::Bench,
            "disabled",
            "repo/benches/disabled.rs"
        ));
        assert!(enabled(TargetKind::Bench, "auto", "repo/benches/auto.rs"));
        assert!(!enabled(
            TargetKind::Example,
            "demo",
            "repo/examples/demo.rs"
        ));
    }
}
