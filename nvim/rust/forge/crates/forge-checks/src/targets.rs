use crate::adapter::AdapterError;
/// Classify Cargo targets independently of library output crate types.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TargetKind {
    Library,
    ProcMacro,
    Binary,
    Test,
    Example,
    Bench,
}

/// Retain validated native arguments and their static target-selection meaning.
pub struct BuildArguments {
    arguments: Vec<String>,
    targets: Vec<TargetRule>,
}

impl BuildArguments {
    /// Validate supported flags once and normalize Cargo job aliases for nextest.
    pub fn parse(arguments: &[String]) -> Result<Self, AdapterError> {
        let mut native = Vec::new();
        let mut targets = Vec::new();
        let mut args = arguments.iter();
        while let Some(argument) = args.next() {
            let (flag, inline) = argument
                .split_once('=')
                .map_or((argument.as_str(), None), |(flag, value)| {
                    (flag, Some(value))
                });
            let takes_value = match flag {
                "--lib"
                | "--bins"
                | "--tests"
                | "--examples"
                | "--benches"
                | "--all-targets"
                | "--no-default-features"
                | "--offline"
                | "--frozen" => false,
                "--bin" | "--test" | "--example" | "--bench" | "--target" | "--target-dir"
                | "--build-jobs" | "--jobs" | "-j" => true,
                _ => {
                    return Err(AdapterError::Protocol(format!(
                        "nextest cargo_args flag is not supported or is adapter-owned: {argument}"
                    )));
                }
            };
            let value = if takes_value {
                let value = inline
                    .or_else(|| args.next().map(String::as_str))
                    .ok_or_else(|| AdapterError::Protocol(format!("missing value for {flag}")))?;
                if value.is_empty() || value.starts_with('-') || value.contains('\0') {
                    return Err(AdapterError::Protocol(format!("invalid value for {flag}")));
                }
                Some(value)
            } else {
                if inline.is_some() {
                    return Err(AdapterError::Protocol(format!(
                        "{flag} does not take a value"
                    )));
                }
                None
            };
            if let Some(rule) = TargetRule::parse(flag, value)? {
                targets.push(rule);
            }
            native.push(match flag {
                "--jobs" | "-j" => "--build-jobs".into(),
                _ => flag.into(),
            });
            if let Some(value) = value {
                native.push(value.into());
            }
        }
        if targets
            .iter()
            .any(|rule| matches!(rule, TargetRule::AllTargets))
        {
            targets = vec![TargetRule::AllTargets];
        }
        Ok(Self {
            arguments: native,
            targets,
        })
    }

    /// Get validated arguments with nextest's native option spellings.
    pub fn arguments(&self) -> &[String] {
        &self.arguments
    }

    /// Indicate when target filtering needs a flag absent from Cargo metadata.
    pub fn requires_bench_manifest(&self) -> bool {
        self.targets
            .iter()
            .any(|rule| matches!(rule, TargetRule::Benched | TargetRule::AllTargets))
    }

    /// Apply Cargo's union of explicit target rules, or its default tested-target set.
    pub fn target_includes(
        &self,
        kind: TargetKind,
        name: &str,
        tested: bool,
        benched: bool,
    ) -> bool {
        if self.targets.is_empty() {
            return tested;
        }
        self.targets.iter().any(|rule| match rule {
            TargetRule::Library => matches!(kind, TargetKind::Library | TargetKind::ProcMacro),
            TargetRule::Kind(expected) => kind == *expected,
            TargetRule::Named {
                kind: expected,
                pattern,
            } => kind == *expected && pattern.matches(name),
            TargetRule::Tested => tested,
            TargetRule::Benched => benched,
            TargetRule::AllTargets => {
                tested
                    || benched
                    || matches!(
                        kind,
                        TargetKind::Library
                            | TargetKind::ProcMacro
                            | TargetKind::Binary
                            | TargetKind::Example
                    )
            }
        })
    }
}

enum TargetRule {
    Library,
    Kind(TargetKind),
    Named {
        kind: TargetKind,
        pattern: glob::Pattern,
    },
    Tested,
    Benched,
    AllTargets,
}

impl TargetRule {
    /// Parse only the target-selecting flags from the validated option vocabulary.
    fn parse(flag: &str, value: Option<&str>) -> Result<Option<Self>, AdapterError> {
        let rule = match flag {
            "--lib" => Self::Library,
            "--bins" => Self::Kind(TargetKind::Binary),
            "--examples" => Self::Kind(TargetKind::Example),
            "--tests" => Self::Tested,
            "--benches" => Self::Benched,
            "--all-targets" => Self::AllTargets,
            "--bin" | "--test" | "--example" | "--bench" => {
                let kind = match flag {
                    "--bin" => TargetKind::Binary,
                    "--test" => TargetKind::Test,
                    "--example" => TargetKind::Example,
                    "--bench" => TargetKind::Bench,
                    _ => unreachable!(),
                };
                let value = value.expect("named target flag was validated as requiring a value");
                let pattern = glob::Pattern::new(value).map_err(|error| {
                    AdapterError::Protocol(format!(
                        "invalid {flag} target pattern {value:?}: {error}"
                    ))
                })?;
                Self::Named { kind, pattern }
            }
            _ => return Ok(None),
        };
        Ok(Some(rule))
    }
}
